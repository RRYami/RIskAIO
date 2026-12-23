"""Append-only Bronze loader and Dagster asset for Databento daily OHLCV."""

import warnings
from collections.abc import Mapping, Sequence
from datetime import UTC, date, datetime, timedelta
from decimal import Decimal, InvalidOperation
from typing import Any

from dagster import (
    AssetExecutionContext,
    AssetKey,
    BackfillPolicy,
    BetaWarning,
    DailyPartitionsDefinition,
    MaterializeResult,
    MetadataValue,
    asset,
    define_asset_job,
)
from psycopg import Connection
from psycopg.types.json import Jsonb

from riskai_data.extractors.base import RawRecord
from riskai_data.registry import load_sources_registry
from riskai_data.resources import DatabentoResource, PostgresResource

SOURCE = "DATABENTO"
DATABENTO_DAILY_PARTITIONS = DailyPartitionsDefinition(start_date="2020-01-01")
DAILY_PARTITIONS = DATABENTO_DAILY_PARTITIONS
DATABENTO_BRONZE_ASSET_KEY = AssetKey(["bronze", "databento_ohlcv"])


def load_databento_ohlcv(
    conn: Connection[Any],
    records: Sequence[RawRecord],
    *,
    run_id: str | None = None,
    data_vintage: str | None = None,
    started_at: datetime | None = None,
    finished_at: datetime | None = None,
    status: str = "succeeded",
    metadata: Mapping[str, Any] | None = None,
    commit: bool = True,
) -> int:
    """Append new Databento bars and record one `raw.ingestion_runs` audit row.

    Duplicate keys `(symbol, dataset, obs_date, data_vintage)` are collapsed
    in Python and guarded in SQL with `INSERT ... SELECT ... WHERE NOT
    EXISTS`; existing Bronze rows are never updated or deleted.
    """
    deduped: dict[tuple[str, str, date, str], RawRecord] = {}
    for record in records:
        payload = record.payload
        symbol = str(payload.get("symbol") or record.vendor_id)
        dataset = str(payload.get("dataset") or "")
        key = (symbol, dataset, record.obs_date, str(record.data_vintage))
        deduped[key] = record

    insert_sql = """
        INSERT INTO raw.databento_ohlcv
            (symbol, dataset, obs_date, open, high, low, close, volume,
             currency, source, data_vintage, ingested_at, payload)
        SELECT %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s
        WHERE NOT EXISTS (
            SELECT 1
            FROM raw.databento_ohlcv
            WHERE symbol = %s
              AND dataset = %s
              AND obs_date = %s
              AND data_vintage = %s
        )
    """
    now = datetime.now(UTC)
    started = started_at or now
    if started.tzinfo is None:
        started = started.replace(tzinfo=UTC)
    inserted = 0
    run_source = SOURCE
    run_vintage = data_vintage or (
        str(records[0].data_vintage) if records else started.date().isoformat()
    )
    with conn.cursor() as cur:
        for record in deduped.values():
            payload = dict(record.payload)
            symbol = str(payload.get("symbol") or record.vendor_id)
            dataset = str(payload.get("dataset") or "")
            row = {
                "symbol": symbol,
                "dataset": dataset,
                "obs_date": record.obs_date,
                "open": _payload_decimal(payload.get("open")),
                "high": _payload_decimal(payload.get("high")),
                "low": _payload_decimal(payload.get("low")),
                "close": _payload_decimal(payload.get("close")),
                "volume": _payload_volume(payload.get("volume")),
                "currency": (
                    str(payload["currency"])
                    if payload.get("currency") is not None
                    else None
                ),
                "source": record.source or SOURCE,
                "data_vintage": str(record.data_vintage),
                "ingested_at": record.ingested_at,
                "payload": _jsonable(payload),
            }
            run_source = row["source"]
            run_vintage = row["data_vintage"]
            cur.execute(
                insert_sql,
                (
                    row["symbol"],
                    row["dataset"],
                    row["obs_date"],
                    row["open"],
                    row["high"],
                    row["low"],
                    row["close"],
                    row["volume"],
                    row["currency"],
                    row["source"],
                    row["data_vintage"],
                    row["ingested_at"],
                    Jsonb(row["payload"]),
                    row["symbol"],
                    row["dataset"],
                    row["obs_date"],
                    row["data_vintage"],
                ),
            )
            rowcount = getattr(cur, "rowcount", None)
            if isinstance(rowcount, int) and rowcount >= 0:
                inserted += rowcount
            else:
                inserted += 1

        audit_metadata = dict(metadata or {})
        audit_metadata.setdefault("fetched_rows", len(records))
        audit_metadata["inserted_rows"] = inserted
        effective_run_id = run_id or f"databento-{run_vintage}"
        _upsert_ingestion_run(
            cur,
            run_id=effective_run_id,
            source=run_source,
            data_vintage=run_vintage,
            started_at=started,
            finished_at=finished_at or datetime.now(UTC),
            status=status,
            row_count=inserted,
            metadata=audit_metadata,
        )
    if commit:
        conn.commit()
    return inserted


def record_ingestion_run(
    conn: Connection[Any],
    *,
    run_id: str,
    source: str = SOURCE,
    data_vintage: str,
    started_at: datetime | None = None,
    finished_at: datetime | None = None,
    status: str = "succeeded",
    row_count: int | None = None,
    metadata: Mapping[str, Any] | None = None,
    commit: bool = True,
) -> None:
    """Upsert one audit row in `raw.ingestion_runs`."""
    started = started_at or datetime.now(UTC)
    with conn.cursor() as cur:
        _upsert_ingestion_run(
            cur,
            run_id=run_id,
            source=source,
            data_vintage=data_vintage,
            started_at=started,
            finished_at=finished_at or datetime.now(UTC),
            status=status,
            row_count=row_count,
            metadata=metadata or {},
        )
    if commit:
        conn.commit()


def _upsert_ingestion_run(
    cur: Any,
    *,
    run_id: str,
    source: str,
    data_vintage: str,
    started_at: datetime,
    finished_at: datetime,
    status: str,
    row_count: int | None,
    metadata: Mapping[str, Any],
) -> None:
    cur.execute(
        """
        INSERT INTO raw.ingestion_runs
            (run_id, source, data_vintage, started_at, finished_at, status,
             row_count, metadata)
        VALUES (%s, %s, %s, %s, %s, %s, %s, %s)
        ON CONFLICT (run_id) DO UPDATE SET
            source = EXCLUDED.source,
            data_vintage = EXCLUDED.data_vintage,
            started_at = EXCLUDED.started_at,
            finished_at = EXCLUDED.finished_at,
            status = EXCLUDED.status,
            row_count = EXCLUDED.row_count,
            metadata = EXCLUDED.metadata
        """,
        (
            run_id,
            source,
            data_vintage,
            started_at,
            finished_at,
            status,
            row_count,
            Jsonb(_jsonable(dict(metadata))),
        ),
    )


def partition_date_window(context: Any) -> tuple[date, date]:
    """Resolve an inclusive `[start_date, end_date]` for a daily partition run."""
    try:
        key_range = context.partition_key_range
    except Exception:
        key_range = None
    if key_range is not None:
        start_key = getattr(key_range, "start", None)
        end_key = getattr(key_range, "end", None)
        if start_key is not None and end_key is not None:
            try:
                return date.fromisoformat(str(start_key)), date.fromisoformat(
                    str(end_key)
                )
            except ValueError:
                pass

    try:
        window = context.partition_time_window
    except Exception:
        window = None
    if window is not None:
        start_value = getattr(window, "start", None)
        end_value = getattr(window, "end", None)
        if start_value is not None and end_value is not None:
            start_date = _coerce_date(start_value)
            end_date = _coerce_date(end_value, exclusive_end=True)
            return start_date, end_date

    try:
        keys = list(context.partition_keys)
    except Exception:
        keys = []
    if keys:
        return date.fromisoformat(str(keys[0])), date.fromisoformat(str(keys[-1]))

    try:
        key = str(context.partition_key)
    except Exception as exc:
        raise RuntimeError("Databento asset requires a daily partition key/range") from exc
    single = date.fromisoformat(key)
    return single, single


def _coerce_date(value: Any, *, exclusive_end: bool = False) -> date:
    if isinstance(value, datetime):
        if exclusive_end:
            return (value - timedelta(days=1)).date()
        return value.date()
    if isinstance(value, date):
        if exclusive_end:
            return value - timedelta(days=1)
        return value
    text = str(value)
    parsed = date.fromisoformat(text[:10])
    if exclusive_end:
        return parsed - timedelta(days=1)
    return parsed


def databento_ohlcv_bronze(
    context: AssetExecutionContext,
    postgres: PostgresResource,
    databento: DatabentoResource,
) -> MaterializeResult:
    """Fetch meta-symbol daily OHLCV bars and append them to Bronze."""
    start_date, end_date = partition_date_window(context)
    vintage = datetime.now(UTC).date().isoformat()
    started_at = datetime.now(UTC)
    registry = load_sources_registry()
    specs = registry.series_for("databento")
    extractor = databento.build_extractor()
    records = extractor.fetch(specs, start_date, end_date, vintage)
    run_id = (
        f"databento-{vintage}-{start_date.isoformat()}-{end_date.isoformat()}"
    )
    with postgres.connect() as conn:
        inserted = load_databento_ohlcv(
            conn,
            records,
            run_id=run_id,
            data_vintage=vintage,
            started_at=started_at,
            metadata={
                "start_date": start_date.isoformat(),
                "end_date": end_date.isoformat(),
            },
        )
    context.log.info(
        "databento bronze appended %s rows (%s fetched) for %s..%s vintage %s",
        inserted,
        len(records),
        start_date,
        end_date,
        vintage,
    )
    return MaterializeResult(
        metadata={
            "start_date": start_date.isoformat(),
            "end_date": end_date.isoformat(),
            "data_vintage": vintage,
            "fetched_rows": len(records),
            "inserted_rows": inserted,
            "run_id": run_id,
            "symbols": MetadataValue.json(
                sorted({str(record.vendor_id) for record in records})
            ),
        }
    )


with warnings.catch_warnings():
    warnings.filterwarnings(
        "ignore",
        category=BetaWarning,
        message="Parameter `backfill_policy`.*",
    )
    databento_ohlcv_bronze = asset(
        key=DATABENTO_BRONZE_ASSET_KEY,
        group_name="bronze",
        partitions_def=DATABENTO_DAILY_PARTITIONS,
        backfill_policy=BackfillPolicy.single_run(),
    )(databento_ohlcv_bronze)


databento_daily_ohlcv_job = define_asset_job(
    name="databento_daily_ohlcv_job",
    selection=[DATABENTO_BRONZE_ASSET_KEY],
)


def _payload_decimal(value: Any) -> Decimal | None:
    if value is None:
        return None
    if isinstance(value, Decimal):
        return value
    if isinstance(value, bool):
        raise ValueError(f"Invalid Databento numeric payload value: {value!r}")
    if isinstance(value, int):
        return Decimal(value)
    if isinstance(value, str):
        stripped = value.strip()
        if not stripped:
            return None
        try:
            return Decimal(stripped)
        except InvalidOperation as exc:
            raise ValueError(f"Invalid Databento numeric payload value: {value!r}") from exc
    raise ValueError(
        f"Databento numeric payload values must be exact Decimal/string, got {type(value).__name__}"
    )


def _payload_volume(value: Any) -> int | None:
    if value is None:
        return None
    if isinstance(value, bool):
        raise ValueError(f"Invalid Databento volume: {value!r}")
    if isinstance(value, int):
        return value
    if isinstance(value, Decimal):
        integral = value.to_integral_value()
        if value != integral:
            raise ValueError(f"Non-integral Databento volume: {value!r}")
        return int(integral)
    if isinstance(value, str):
        stripped = value.strip()
        if not stripped:
            return None
        return int(stripped)
    raise ValueError(f"Invalid Databento volume: {value!r}")


def _jsonable(value: Any) -> Any:
    if isinstance(value, Decimal):
        return format(value, "f")
    if isinstance(value, (datetime, date)):
        return value.isoformat()
    if isinstance(value, Mapping):
        return {str(key): _jsonable(item) for key, item in value.items()}
    if isinstance(value, (list, tuple)):
        return [_jsonable(item) for item in value]
    return value
