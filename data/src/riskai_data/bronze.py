"""Append-only Bronze loaders for FRED and ECB observations.

All writes are INSERT-only so prior ``data_vintage`` rows and macro revisions
are preserved. Each load writes an audit row to ``raw.ingestion_runs`` with
status ``succeeded`` or ``failed`` plus row count and metadata.
"""

from __future__ import annotations

import uuid
from collections.abc import Mapping, Sequence
from datetime import UTC, date, datetime
from typing import Any

from psycopg import Connection
from psycopg.types.json import Jsonb

from riskai_data.extractors.base import IngestionRun, RawRecord
from riskai_data.extractors.http import redact_api_key

FRED_SOURCE = "FRED"
ECB_SOURCE = "ECB"
SUPPORTED_SOURCES = {FRED_SOURCE, ECB_SOURCE}


def make_run_id(source: str, data_vintage: str) -> str:
    """Build a unique run id for one append-only ingestion run."""
    stamp = datetime.now(UTC).strftime("%Y%m%dT%H%M%S%fZ")
    return f"{source.lower()}-{data_vintage}-{stamp}-{uuid.uuid4().hex[:8]}"


def load_bronze_records(
    conn: Connection[Any],
    records: Sequence[RawRecord],
    *,
    source: str | None = None,
    data_vintage: str | None = None,
    run_id: str | None = None,
    started_at: datetime | None = None,
    finished_at: datetime | None = None,
    metadata: Mapping[str, Any] | None = None,
) -> IngestionRun:
    """Append records to the source Bronze table and write a run audit row.

    On write failure the partial batch is rolled back, a ``failed`` audit row
    is inserted, and the original exception is re-raised.
    """
    record_list = list(records)
    resolved_source = source or (record_list[0].source if record_list else None)
    resolved_vintage = data_vintage or (record_list[0].data_vintage if record_list else None)
    if not resolved_source:
        raise ValueError("source is required when loading an empty record batch")
    if not resolved_vintage:
        raise ValueError("data_vintage is required when loading an empty record batch")
    normalized_source = str(resolved_source).strip()
    if normalized_source not in SUPPORTED_SOURCES:
        raise ValueError(
            f"unsupported Bronze source {normalized_source!r}; "
            f"expected one of {sorted(SUPPORTED_SOURCES)}"
        )
    vintage_text = str(resolved_vintage).strip()
    if not vintage_text:
        raise ValueError("data_vintage must be non-empty")

    mixed_sources = {
        str(record.source).strip()
        for record in record_list
        if str(record.source).strip() != normalized_source
    }
    if mixed_sources:
        raise ValueError(
            f"record batch mixes sources {sorted(mixed_sources | {normalized_source})}"
        )

    run_started = (
        _ensure_utc(started_at)
        if started_at is not None
        else (record_list[0].ingested_at if record_list else datetime.now(UTC))
    )
    effective_run_id = run_id or make_run_id(normalized_source, vintage_text)
    base_metadata = dict(metadata or {})

    try:
        with conn.cursor() as cur:
            for record in record_list:
                record_vintage = data_vintage or record.data_vintage
                if normalized_source == FRED_SOURCE:
                    _insert_fred_record(cur, record, record_vintage)
                else:
                    _insert_ecb_record(cur, record, record_vintage)
            succeeded = IngestionRun(
                run_id=effective_run_id,
                source=normalized_source,
                data_vintage=vintage_text,
                started_at=run_started,
                finished_at=_ensure_utc(finished_at) if finished_at else datetime.now(UTC),
                status="succeeded",
                row_count=len(record_list),
                metadata=base_metadata,
            )
            _insert_ingestion_run(cur, succeeded)
        _commit(conn)
        return succeeded
    except Exception as exc:
        _rollback(conn)
        failure_metadata = {
            **base_metadata,
            "error": redact_api_key(str(exc)),
            "error_type": type(exc).__name__,
            "attempted_rows": len(record_list),
        }
        failed = IngestionRun(
            run_id=effective_run_id,
            source=normalized_source,
            data_vintage=vintage_text,
            started_at=run_started,
            finished_at=_ensure_utc(finished_at) if finished_at else datetime.now(UTC),
            status="failed",
            row_count=0,
            metadata=failure_metadata,
        )
        try:
            record_ingestion_run(conn, failed)
        except Exception:
            _rollback(conn)
        raise


def load_with_audit(
    conn: Connection[Any],
    fetch_fn: Any,
    *,
    source: str,
    data_vintage: str,
    run_id: str | None = None,
    started_at: datetime | None = None,
    metadata: Mapping[str, Any] | None = None,
) -> tuple[list[RawRecord], IngestionRun]:
    """Run ``fetch_fn`` and append its rows, auditing fetch failures too."""
    effective_run_id = run_id or make_run_id(source, data_vintage)
    run_started = _ensure_utc(started_at) if started_at else datetime.now(UTC)
    try:
        records = list(fetch_fn())
    except Exception as exc:
        record_failed_run(
            conn,
            source=source,
            data_vintage=data_vintage,
            run_id=effective_run_id,
            started_at=run_started,
            metadata={
                **dict(metadata or {}),
                "error": redact_api_key(str(exc)),
                "error_type": type(exc).__name__,
            },
        )
        raise
    run = load_bronze_records(
        conn,
        records,
        source=source,
        data_vintage=data_vintage,
        run_id=effective_run_id,
        started_at=run_started,
        metadata=metadata,
    )
    return records, run


def record_ingestion_run(conn: Connection[Any], run: IngestionRun) -> None:
    """Append one ``raw.ingestion_runs`` audit row."""
    with conn.cursor() as cur:
        _insert_ingestion_run(cur, run)
    _commit(conn)


def record_failed_run(
    conn: Connection[Any],
    *,
    source: str,
    data_vintage: str,
    run_id: str | None = None,
    started_at: datetime | None = None,
    finished_at: datetime | None = None,
    metadata: Mapping[str, Any] | None = None,
) -> IngestionRun:
    """Append a failed ingestion audit row and return it."""
    started = _ensure_utc(started_at) if started_at else datetime.now(UTC)
    run = IngestionRun(
        run_id=run_id or make_run_id(source, data_vintage),
        source=source,
        data_vintage=data_vintage,
        started_at=started,
        finished_at=_ensure_utc(finished_at) if finished_at else datetime.now(UTC),
        status="failed",
        row_count=0,
        metadata=dict(metadata or {}),
    )
    record_ingestion_run(conn, run)
    return run


def _insert_fred_record(cur: Any, record: RawRecord, data_vintage: str) -> None:
    payload = _json_safe(dict(record.payload))
    value = _record_value(record)
    realtime_start = record.realtime_start or _payload_date(record, "realtime_start")
    realtime_end = record.realtime_end or _payload_date(record, "realtime_end")
    cur.execute(
        """
        INSERT INTO raw.fred_observations
            (series_id, obs_date, value, realtime_start, realtime_end,
             source, data_vintage, ingested_at, payload)
        VALUES (%s, %s, %s, %s, %s, %s, %s, %s, %s)
        """,
        (
            record.vendor_id,
            record.obs_date,
            value,
            realtime_start,
            realtime_end,
            FRED_SOURCE,
            data_vintage,
            _ensure_utc(record.ingested_at),
            Jsonb(payload),
        ),
    )


def _insert_ecb_record(cur: Any, record: RawRecord, data_vintage: str) -> None:
    payload = _json_safe(dict(record.payload))
    value = _record_value(record)
    cur.execute(
        """
        INSERT INTO raw.ecb_observations
            (series_key, obs_date, value, source, data_vintage, ingested_at, payload)
        VALUES (%s, %s, %s, %s, %s, %s, %s)
        """,
        (
            record.vendor_id,
            record.obs_date,
            value,
            ECB_SOURCE,
            data_vintage,
            _ensure_utc(record.ingested_at),
            Jsonb(payload),
        ),
    )


def _insert_ingestion_run(cur: Any, run: IngestionRun) -> None:
    cur.execute(
        """
        INSERT INTO raw.ingestion_runs
            (run_id, source, data_vintage, started_at, finished_at, status,
             row_count, metadata)
        VALUES (%s, %s, %s, %s, %s, %s, %s, %s)
        """,
        (
            run.run_id,
            run.source,
            run.data_vintage,
            _ensure_utc(run.started_at),
            _ensure_utc(run.finished_at) if run.finished_at else None,
            run.status,
            run.row_count,
            Jsonb(_json_safe(dict(run.metadata))),
        ),
    )


def _record_value(record: RawRecord) -> str | None:
    if record.value is not None:
        return record.value
    payload = record.payload or {}
    for key in ("value", "OBS_VALUE"):
        if key in payload:
            value = payload.get(key)
            if value is None:
                return None
            text = str(value)
            return None if text == "" else text
    return None


def _payload_date(record: RawRecord, key: str) -> date | None:
    payload = record.payload or {}
    raw = payload.get(key)
    if raw is None or raw == "":
        return None
    if isinstance(raw, datetime):
        return raw.date()
    if isinstance(raw, date):
        return raw
    return date.fromisoformat(str(raw))


def _json_safe(value: Any) -> Any:
    if isinstance(value, datetime):
        return value.isoformat()
    if isinstance(value, date):
        return value.isoformat()
    if isinstance(value, Mapping):
        return {str(key): _json_safe(item) for key, item in value.items()}
    if isinstance(value, (list, tuple)):
        return [_json_safe(item) for item in value]
    return value


def _ensure_utc(value: datetime) -> datetime:
    if value.tzinfo is None:
        return value.replace(tzinfo=UTC)
    return value.astimezone(UTC)


def _commit(conn: Any) -> None:
    commit = getattr(conn, "commit", None)
    if callable(commit):
        commit()


def _rollback(conn: Any) -> None:
    rollback = getattr(conn, "rollback", None)
    if callable(rollback):
        rollback()
