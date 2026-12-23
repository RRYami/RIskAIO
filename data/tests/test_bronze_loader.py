from __future__ import annotations

from collections.abc import Mapping, Sequence
from contextlib import AbstractContextManager
from datetime import UTC, date, datetime
from typing import Any

import pytest

from riskai_data.bronze import (
    load_bronze_records,
    load_with_audit,
    record_failed_run,
)
from riskai_data.extractors.base import RawRecord


class RecordingCursor(AbstractContextManager["RecordingCursor"]):
    def __init__(self, conn: FakeConnection) -> None:
        self.conn = conn

    def __enter__(self) -> RecordingCursor:
        return self

    def __exit__(self, *args: object) -> None:
        return None

    def close(self) -> None:
        return None

    def execute(self, sql: str, params: tuple[Any, ...] | None = None) -> None:
        if self.conn.fail_on_execute is not None:
            if self.conn.fail_on_execute(sql, params):
                self.conn.fail_on_execute = None
                raise RuntimeError("simulated insert failure")
        self.conn.statements.append((sql, params))


class FakeConnection:
    def __init__(self, fail_on_execute: Any | None = None) -> None:
        self.statements: list[tuple[str, tuple[Any, ...] | None]] = []
        self.commits = 0
        self.rollbacks = 0
        self.fail_on_execute = fail_on_execute

    def cursor(self) -> RecordingCursor:
        return RecordingCursor(self)

    def commit(self) -> None:
        self.commits += 1

    def rollback(self) -> None:
        self.rollbacks += 1


def _record(
    *,
    source: str,
    vendor_id: str,
    obs_date: date,
    value: str | None,
    vintage: str,
    ingested_at: datetime,
    payload: Mapping[str, Any],
    realtime_start: date | None = None,
    realtime_end: date | None = None,
) -> RawRecord:
    return RawRecord(
        source=source,
        data_vintage=vintage,
        ingested_at=ingested_at,
        obs_date=obs_date,
        vendor_id=vendor_id,
        payload=payload,
        value=value,
        realtime_start=realtime_start,
        realtime_end=realtime_end,
    )


def _json_value(param: Any) -> Any:
    return getattr(param, "obj", param)


def test_fred_append_only_load_keeps_both_vintages_and_audits() -> None:
    conn = FakeConnection()
    v1_time = datetime(2026, 12, 22, 8, 0, tzinfo=UTC)
    v2_time = datetime(2026, 12, 23, 8, 0, tzinfo=UTC)
    records_v1 = [
        _record(
            source="FRED",
            vendor_id="DGS10",
            obs_date=date(2026, 12, 21),
            value="4.25",
            vintage="2026-12-22",
            ingested_at=v1_time,
            realtime_start=date(2026, 12, 22),
            realtime_end=date(2026, 12, 22),
            payload={"value": "4.25", "date": "2026-12-21", "canonical_id": "GOV:US:USD"},
        )
    ]
    records_v2 = [
        _record(
            source="FRED",
            vendor_id="DGS10",
            obs_date=date(2026, 12, 21),
            value="4.30",
            vintage="2026-12-23",
            ingested_at=v2_time,
            realtime_start=date(2026, 12, 23),
            realtime_end=date(2026, 12, 23),
            payload={"value": "4.30", "date": "2026-12-21", "canonical_id": "GOV:US:USD"},
        ),
        _record(
            source="FRED",
            vendor_id="DGS10",
            obs_date=date(2026, 12, 22),
            value=".",
            vintage="2026-12-23",
            ingested_at=v2_time,
            realtime_start=date(2026, 12, 23),
            realtime_end=date(2026, 12, 23),
            payload={"value": ".", "date": "2026-12-22", "canonical_id": "GOV:US:USD"},
        ),
    ]
    run1 = load_bronze_records(
        conn,
        records_v1,
        source="FRED",
        data_vintage="2026-12-22",
        run_id="fred-v1",
        metadata={"part": "first"},
    )
    run2 = load_bronze_records(
        conn,
        records_v2,
        source="FRED",
        data_vintage="2026-12-23",
        run_id="fred-v2",
    )
    assert run1.status == "succeeded"
    assert run1.row_count == 1
    assert run2.status == "succeeded"
    assert run2.row_count == 2

    sql = [statement for statement, _ in conn.statements]
    assert all("INSERT INTO raw." in statement for statement in sql)
    assert not any(
        keyword in statement.upper()
        for statement in sql
        for keyword in ("UPDATE", "DELETE", "TRUNCATE")
    )
    obs_inserts = [
        params
        for statement, params in conn.statements
        if "raw.fred_observations" in statement
    ]
    assert len(obs_inserts) == 3
    # Same (series_id, obs_date) from both vintages is retained.
    assert [row[6] for row in obs_inserts] == ["2026-12-22", "2026-12-23", "2026-12-23"]
    assert [row[2] for row in obs_inserts] == ["4.25", "4.30", "."]
    assert obs_inserts[0][3] == date(2026, 12, 22)
    assert obs_inserts[0][4] == date(2026, 12, 22)
    assert _json_value(obs_inserts[1][8])["canonical_id"] == "GOV:US:USD"
    assert _json_value(obs_inserts[1][8])["value"] == "4.30"

    audit_rows = [
        params
        for statement, params in conn.statements
        if "raw.ingestion_runs" in statement
    ]
    assert len(audit_rows) == 2
    assert audit_rows[0][0] == "fred-v1"
    assert audit_rows[0][5] == "succeeded"
    assert audit_rows[0][6] == 1
    assert _json_value(audit_rows[0][7]) == {"part": "first"}
    assert audit_rows[1][4] is not None
    assert conn.rollbacks == 0


def test_ecb_append_only_load_writes_source_shape_and_audit() -> None:
    conn = FakeConnection()
    ingested = datetime(2026, 12, 23, 9, 0, tzinfo=UTC)
    records = [
        _record(
            source="ECB",
            vendor_id="EXR.D.USD.EUR.SP00.A",
            obs_date=date(2026, 12, 22),
            value="1.0876543210",
            vintage="2026-12-23",
            ingested_at=ingested,
            payload={
                "OBS_VALUE": "1.0876543210",
                "KEY": "D.USD.EUR.SP00.A",
                "canonical_id": "FX:USD",
            },
        ),
        _record(
            source="ECB",
            vendor_id="EXR.D.USD.EUR.SP00.A",
            obs_date=date(2026, 12, 21),
            value=None,
            vintage="2026-12-23",
            ingested_at=ingested,
            payload={"OBS_VALUE": "", "canonical_id": "FX:USD"},
        ),
    ]
    run = load_bronze_records(
        conn,
        records,
        source="ECB",
        data_vintage="2026-12-23",
        run_id="ecb-run",
    )
    assert run.row_count == 2
    obs_inserts = [
        params
        for statement, params in conn.statements
        if "raw.ecb_observations" in statement
    ]
    assert len(obs_inserts) == 2
    assert obs_inserts[0][0] == "EXR.D.USD.EUR.SP00.A"
    assert obs_inserts[0][2] == "1.0876543210"
    assert obs_inserts[0][3] == "ECB"
    assert obs_inserts[0][4] == "2026-12-23"
    assert obs_inserts[1][2] is None
    assert _json_value(obs_inserts[0][6])["canonical_id"] == "FX:USD"


def test_loader_records_failed_audit_row_on_insert_error() -> None:
    conn = FakeConnection(
        fail_on_execute=lambda sql, params: "raw.fred_observations" in sql
    )
    record = _record(
        source="FRED",
        vendor_id="DGS10",
        obs_date=date(2026, 12, 22),
        value="4.25",
        vintage="2026-12-23",
        ingested_at=datetime(2026, 12, 23, 9, 0, tzinfo=UTC),
        payload={"value": "4.25"},
    )
    with pytest.raises(RuntimeError, match="simulated insert failure"):
        load_bronze_records(
            conn,
            [record],
            source="FRED",
            data_vintage="2026-12-23",
            run_id="fred-fail",
            metadata={"requested": 1},
        )
    assert conn.rollbacks >= 1
    audit_rows = [
        params
        for statement, params in conn.statements
        if "raw.ingestion_runs" in statement
    ]
    assert len(audit_rows) == 1
    assert audit_rows[0][0] == "fred-fail"
    assert audit_rows[0][5] == "failed"
    assert audit_rows[0][6] == 0
    metadata = _json_value(audit_rows[0][7])
    assert metadata["requested"] == 1
    assert metadata["error_type"] == "RuntimeError"
    assert "simulated insert failure" in metadata["error"]


def test_load_with_audit_records_fetch_failure() -> None:
    conn = FakeConnection()

    def failing_fetch() -> Sequence[RawRecord]:
        raise RuntimeError("vendor down")

    with pytest.raises(RuntimeError, match="vendor down"):
        load_with_audit(
            conn,
            failing_fetch,
            source="ECB",
            data_vintage="2026-12-23",
            run_id="ecb-fetch-fail",
            metadata={"veneer": "ecb"},
        )
    audit_rows = [
        params
        for statement, params in conn.statements
        if "raw.ingestion_runs" in statement
    ]
    assert len(audit_rows) == 1
    assert audit_rows[0][0] == "ecb-fetch-fail"
    assert audit_rows[0][5] == "failed"
    assert "vendor down" in _json_value(audit_rows[0][7])["error"]


def test_record_failed_run_inserts_audit_only() -> None:
    conn = FakeConnection()
    run = record_failed_run(
        conn,
        source="FRED",
        data_vintage="2026-12-23",
        run_id="explicit-fail",
        metadata={"reason": "manual"},
    )
    assert run.status == "failed"
    assert len(conn.statements) == 1
    assert "raw.ingestion_runs" in conn.statements[0][0]
    assert conn.statements[0][1][0] == "explicit-fail"
