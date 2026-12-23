import base64
import json
import os
from collections.abc import Iterator
from contextlib import contextmanager
from datetime import UTC, date, datetime
from decimal import Decimal
from typing import Any
from urllib.error import URLError

import psycopg
import pytest
from dagster import MaterializeResult, PartitionKeyRange, build_asset_context, materialize
from dagster_dbt import DbtCliResource
from psycopg.types.json import Jsonb

from riskai_data.databento_assets import (
    DATABENTO_BRONZE_ASSET_KEY,
    databento_ohlcv_bronze,
    load_databento_ohlcv,
    partition_date_window,
)
from riskai_data.dbt_project import DBT_PROFILES_DIR, DBT_PROJECT_DIR
from riskai_data.extractors import DatabentoExtractor, Extractor, RawRecord
from riskai_data.registry import load_sources_registry
from riskai_data.resources import (
    DatabentoResource,
    PostgresResource,
    database_url_from_env,
)


def _ndjson(*records: dict[str, Any]) -> str:
    return "\n".join(json.dumps(record) for record in records)


def _static_transport(body: bytes | str, status: int = 200, calls: list[Any] | None = None):
    def transport(url: str, params: dict[str, str], headers: dict[str, str]):
        if calls is not None:
            calls.append({"url": url, "params": dict(params), "headers": dict(headers)})
        return status, body

    return transport


def _specs():
    return load_sources_registry().series_for("databento")


def _record_payload(**overrides: Any) -> dict[str, Any]:
    payload: dict[str, Any] = {
        "dataset": "EQUS.SUMMARY",
        "symbol": "SPY",
        "canonical_id": "SPY",
        "currency": "USD",
        "open": "1.0",
        "high": "2.0",
        "low": "0.5",
        "close": "1.5",
        "volume": 100,
    }
    payload.update(overrides)
    return payload


class _FakeCursor:
    def __init__(self, conn: "_FakeConnection") -> None:
        self.conn = conn
        self.rowcount = -1

    def __enter__(self) -> "_FakeCursor":
        return self

    def __exit__(self, exc_type, exc, tb) -> bool:
        return False

    def execute(self, sql: str, params: tuple[Any, ...] | None = None) -> None:
        normalized = " ".join(sql.split())
        self.conn.statements.append(normalized)
        if normalized.startswith("INSERT INTO raw.databento_ohlcv"):
            assert params is not None
            assert "WHERE NOT EXISTS" in normalized
            (
                symbol,
                dataset,
                obs_date,
                open_price,
                high_price,
                low_price,
                close_price,
                volume,
                currency,
                source,
                data_vintage,
                ingested_at,
                payload,
                key_symbol,
                key_dataset,
                key_obs_date,
                key_vintage,
            ) = params
            key = (
                str(key_symbol),
                str(key_dataset),
                key_obs_date,
                str(key_vintage),
            )
            assert key == (str(symbol), str(dataset), obs_date, str(data_vintage))
            if key in self.conn.databento_rows:
                self.rowcount = 0
                return
            self.conn.databento_rows[key] = {
                "symbol": symbol,
                "dataset": dataset,
                "obs_date": obs_date,
                "open": open_price,
                "high": high_price,
                "low": low_price,
                "close": close_price,
                "volume": volume,
                "currency": currency,
                "source": source,
                "data_vintage": data_vintage,
                "ingested_at": ingested_at,
                "payload": payload.obj if isinstance(payload, Jsonb) else payload,
            }
            self.rowcount = 1
            return
        if normalized.startswith("INSERT INTO raw.ingestion_runs"):
            assert params is not None
            (
                run_id,
                source,
                data_vintage,
                started_at,
                finished_at,
                status,
                row_count,
                metadata,
            ) = params
            self.conn.ingestion_runs[str(run_id)] = {
                "run_id": run_id,
                "source": source,
                "data_vintage": data_vintage,
                "started_at": started_at,
                "finished_at": finished_at,
                "status": status,
                "row_count": row_count,
                "metadata": metadata.obj if isinstance(metadata, Jsonb) else metadata,
            }
            self.rowcount = 1
            return
        raise AssertionError(f"Unexpected SQL in fake cursor: {normalized}")


class _FakeConnection:
    def __init__(self) -> None:
        self.databento_rows: dict[tuple[str, str, date, str], dict[str, Any]] = {}
        self.ingestion_runs: dict[str, dict[str, Any]] = {}
        self.statements: list[str] = []
        self.commits = 0

    def cursor(self) -> _FakeCursor:
        return _FakeCursor(self)

    def commit(self) -> None:
        self.commits += 1


def test_extractor_protocol_and_request_contract() -> None:
    calls: list[Any] = []
    body = _ndjson(
        {
            "ts_event": "2024-01-02T14:30:00Z",
            "symbol": "SPY",
            "open": "512.340000",
            "high": "513.000000",
            "low": "511.500000",
            "close": "512.750000",
            "volume": 1_000_000,
            "rtype": 33,
            "instrument_id": 7,
        }
    )
    extractor = DatabentoExtractor(
        api_key="test-key",
        transport=_static_transport(body, calls=calls),
    )
    assert isinstance(extractor, Extractor)
    assert extractor.source == "DATABENTO"

    rows = extractor.fetch(_specs(), date(2024, 1, 1), date(2024, 1, 5), "2024-01-06")
    assert len(rows) == 1
    row = rows[0]
    assert row.source == "DATABENTO"
    assert row.data_vintage == "2024-01-06"
    assert row.ingested_at.tzinfo is not None
    assert row.ingested_at.utcoffset() == UTC.utcoffset(row.ingested_at)
    assert row.obs_date == date(2024, 1, 2)
    assert row.vendor_id == "SPY"
    assert row.payload["dataset"] == "EQUS.SUMMARY"
    assert row.payload["symbol"] == "SPY"
    assert row.payload["canonical_id"] == "SPY"
    assert row.payload["currency"] == "USD"
    assert row.payload["open"] == "512.340000"
    assert row.payload["close"] == "512.750000"
    assert row.payload["volume"] == 1_000_000

    assert len(calls) == 1
    call = calls[0]
    assert call["url"] == "https://hist.databento.com/v0/timeseries.get_range"
    assert call["params"] == {
        "dataset": "EQUS.SUMMARY",
        "symbols": "SPY,SOXX,AAPL,MSFT",
        "map_symbols": "true",
        "schema": "ohlcv-1d",
        "stype_in": "raw_symbol",
        "encoding": "json",
        "pretty_px": "true",
        "pretty_ts": "true",
        "start": "2024-01-01",
        "end": "2024-01-06",
    }
    assert call["params"]["map_symbols"] == "true"
    expected_auth = base64.b64encode(b"test-key:").decode("ascii")
    assert call["headers"]["Authorization"] == f"Basic {expected_auth}"


def test_extractor_record_missing_symbol_raises_value_error() -> None:
    body = _ndjson(
        {
            "ts_event": "2024-01-02T14:30:00Z",
            "open": "1.0",
            "high": "2.0",
            "low": "0.5",
            "close": "1.5",
            "volume": 10,
        }
    )
    extractor = DatabentoExtractor(api_key="unit", transport=_static_transport(body))
    with pytest.raises(ValueError, match="missing symbol"):
        extractor.fetch(_specs(), date(2024, 1, 2), date(2024, 1, 2), "v1")


def test_extractor_retries_503_with_exponential_backoff() -> None:
    responses: list[tuple[int, str | bytes]] = [
        (503, "service unavailable"),
        (200, _ndjson(
            {
                "ts_event": "2024-01-02T14:30:00Z",
                "symbol": "SPY",
                "open": "1.0",
                "high": "2.0",
                "low": "0.5",
                "close": "1.5",
                "volume": 10,
            }
        )),
    ]
    calls: list[dict[str, str]] = []
    sleeps: list[float] = []

    def transport(url: str, params: dict[str, str], headers: dict[str, str]):
        calls.append(dict(params))
        return responses[len(calls) - 1]

    extractor = DatabentoExtractor(
        api_key="unit", transport=transport, sleep=sleeps.append
    )
    rows = extractor.fetch(_specs(), date(2024, 1, 2), date(2024, 1, 2), "v1")
    assert len(rows) == 1
    assert len(calls) == 2
    assert calls[1]["map_symbols"] == "true"
    assert sleeps == [0.5]


def test_extractor_retries_exhausted_raises() -> None:
    calls: list[dict[str, str]] = []
    sleeps: list[float] = []

    def transport(url: str, params: dict[str, str], headers: dict[str, str]):
        calls.append(dict(params))
        return 503, "service unavailable"

    extractor = DatabentoExtractor(
        api_key="unit", transport=transport, sleep=sleeps.append
    )
    with pytest.raises(RuntimeError, match="503"):
        extractor.fetch(_specs(), date(2024, 1, 2), date(2024, 1, 2), "v1")
    assert len(calls) == 4
    assert sleeps == [0.5, 1.0, 2.0]


def test_extractor_retries_urlerror_with_backoff() -> None:
    calls = 0
    sleeps: list[float] = []
    body = _ndjson(
        {
            "ts_event": "2024-01-02T14:30:00Z",
            "symbol": "SPY",
            "open": "1.0",
            "high": "2.0",
            "low": "0.5",
            "close": "1.5",
            "volume": 10,
        }
    )

    def transport(url: str, params: dict[str, str], headers: dict[str, str]):
        nonlocal calls
        calls += 1
        if calls == 1:
            raise URLError("temporary network failure")
        return 200, body

    extractor = DatabentoExtractor(
        api_key="unit", transport=transport, sleep=sleeps.append
    )
    rows = extractor.fetch(_specs(), date(2024, 1, 2), date(2024, 1, 2), "v1")
    assert len(rows) == 1
    assert calls == 2
    assert sleeps == [0.5]


def test_extractor_422_end_past_available_retries_without_end() -> None:
    calls: list[dict[str, str]] = []
    body = _ndjson(
        {
            "ts_event": "2024-01-02T14:30:00Z",
            "symbol": "SPY",
            "open": "1.0",
            "high": "2.0",
            "low": "0.5",
            "close": "1.5",
            "volume": 10,
        }
    )

    def transport(url: str, params: dict[str, str], headers: dict[str, str]):
        calls.append(dict(params))
        if "end" in params:
            return 422, json.dumps(
                {"detail": "data_end_after_available_end: end is after available end"}
            )
        return 200, body

    extractor = DatabentoExtractor(
        api_key="unit", transport=transport, sleep=lambda _: None
    )
    rows = extractor.fetch(_specs(), date(2024, 1, 2), date(2024, 1, 2), "v1")
    assert len(rows) == 1
    assert len(calls) == 2
    assert "end" in calls[0]
    assert "end" not in calls[1]
    assert calls[1]["map_symbols"] == "true"


def test_extractor_422_start_past_available_returns_empty() -> None:
    calls: list[dict[str, str]] = []

    def transport(url: str, params: dict[str, str], headers: dict[str, str]):
        calls.append(dict(params))
        if "end" in params:
            return 422, json.dumps(
                {"detail": "data_end_after_available_end: end is after available end"}
            )
        return 422, json.dumps(
            {"detail": "data_start_after_available_end: start is after available end"}
        )

    extractor = DatabentoExtractor(
        api_key="unit", transport=transport, sleep=lambda _: None
    )
    rows = extractor.fetch(_specs(), date(2024, 1, 2), date(2024, 1, 2), "v1")
    assert rows == []
    assert len(calls) == 2
    assert "end" in calls[0]
    assert "end" not in calls[1]


def test_extractor_422_other_errors_raise() -> None:
    calls: list[dict[str, str]] = []

    def transport(url: str, params: dict[str, str], headers: dict[str, str]):
        calls.append(dict(params))
        return 422, json.dumps({"detail": "invalid symbol 'NOPE'"})

    extractor = DatabentoExtractor(
        api_key="unit", transport=transport, sleep=lambda _: None
    )
    with pytest.raises(RuntimeError, match="422"):
        extractor.fetch(_specs(), date(2024, 1, 2), date(2024, 1, 2), "v1")
    assert len(calls) == 1


def test_extractor_422_retry_other_error_raises() -> None:
    calls: list[dict[str, str]] = []

    def transport(url: str, params: dict[str, str], headers: dict[str, str]):
        calls.append(dict(params))
        if "end" in params:
            return 422, json.dumps(
                {"detail": "data_end_after_available_end: end is after available end"}
            )
        return 422, json.dumps({"detail": "invalid symbol 'NOPE'"})

    extractor = DatabentoExtractor(
        api_key="unit", transport=transport, sleep=lambda _: None
    )
    with pytest.raises(RuntimeError, match="422"):
        extractor.fetch(_specs(), date(2024, 1, 2), date(2024, 1, 2), "v1")
    assert len(calls) == 2


def test_extractor_parses_pretty_nanodollar_prices_and_timestamps() -> None:
    body = _ndjson(
        {
            "ts_event": "2024-01-02T14:30:00.123456789Z",
            "symbol": "SPY",
            "open": "592.345678901",
            "high": "0.2",
            "low": "0.1",
            "close": "0.3",
            "volume": 42,
        },
        {
            "ts_event": 1704205800000000000,
            "symbol": "MSFT",
            "open": 592345678901,
            "high": 600100000000,
            "low": 9223372036854775807,
            "close": 9223372036854775807,
            "volume": None,
        },
        {
            "hd": {"ts_event": "2024-01-03T15:00:00Z", "rtype": 33, "instrument_id": 9},
            "symbol": "AAPL",
            "open": "1.000000000",
            "high": "2.000000000",
            "low": "0.500000000",
            "close": "1.500000000",
            "volume": "123",
        },
    )
    extractor = DatabentoExtractor(
        api_key="unit", transport=_static_transport(body)
    )
    rows = extractor.fetch(_specs(), date(2024, 1, 1), date(2024, 1, 5), "v1")
    by_symbol = {row.vendor_id: row for row in rows}
    assert set(by_symbol) == {"SPY", "MSFT", "AAPL"}

    spy = by_symbol["SPY"]
    assert spy.obs_date == date(2024, 1, 2)
    assert spy.payload["open"] == "592.345678901"
    assert spy.payload["low"] == "0.1"
    assert spy.payload["high"] == "0.2"
    assert spy.payload["close"] == "0.3"

    msft = by_symbol["MSFT"]
    assert msft.obs_date == date(2024, 1, 2)
    assert msft.payload["open"] == "592.345678901"
    assert msft.payload["high"] == "600.1"
    assert msft.payload["low"] is None
    assert msft.payload["close"] is None
    assert msft.payload["volume"] is None

    aapl = by_symbol["AAPL"]
    assert aapl.obs_date == date(2024, 1, 3)
    assert aapl.payload["open"] == "1.000000000"
    assert aapl.payload["volume"] == 123
    assert aapl.payload["hd"]["ts_event"] == "2024-01-03T15:00:00Z"


def test_extractor_deduplicates_batch_latest_bar_wins() -> None:
    body = _ndjson(
        {
            "ts_event": "2024-01-02T14:30:00Z",
            "symbol": "SPY",
            "open": "1",
            "high": "2",
            "low": "0.5",
            "close": "1.5",
            "volume": 10,
        },
        {
            "ts_event": "2024-01-02T14:30:00Z",
            "symbol": "SPY",
            "open": "1",
            "high": "2",
            "low": "0.5",
            "close": "9.5",
            "volume": 20,
        },
    )
    extractor = DatabentoExtractor(api_key="unit", transport=_static_transport(body))
    rows = extractor.fetch(_specs(), date(2024, 1, 2), date(2024, 1, 2), "v1")
    assert len(rows) == 1
    assert rows[0].payload["close"] == "9.5"
    assert rows[0].payload["volume"] == 20


@pytest.mark.parametrize(
    ("status", "body"),
    [
        (200, ""),
        (200, "   \n"),
        (200, "[]"),
        (200, "null"),
        (204, ""),
        (204, b""),
    ],
)
def test_extractor_handles_empty_weekend_responses(status: int, body: str | bytes) -> None:
    extractor = DatabentoExtractor(
        api_key="unit", transport=_static_transport(body, status=status)
    )
    assert extractor.fetch(_specs(), date(2024, 1, 6), date(2024, 1, 7), "v1") == []


def test_missing_api_key_raises_only_on_live_http_attempt(monkeypatch) -> None:
    monkeypatch.delenv("DATABENTO_API_KEY", raising=False)
    resource = DatabentoResource()
    extractor = resource.build_extractor()
    assert isinstance(extractor, DatabentoExtractor)
    with pytest.raises(RuntimeError, match="DATABENTO_API_KEY"):
        extractor.fetch(_specs(), date(2024, 1, 2), date(2024, 1, 2), "v1")

    calls: list[Any] = []
    mocked = DatabentoExtractor(
        transport=_static_transport(_ndjson(), calls=calls)
    )
    assert mocked.fetch(_specs(), date(2024, 1, 2), date(2024, 1, 2), "v1") == []
    assert "Authorization" not in calls[0]["headers"]


def test_loader_passes_exact_decimal_and_is_append_only_idempotent() -> None:
    body = _ndjson(
        {
            "ts_event": "2024-01-02T14:30:00Z",
            "symbol": "SPY",
            "open": "0.1",
            "high": "0.2",
            "low": "592.345678901",
            "close": "592.345678901234567",
            "volume": 77,
        }
    )
    extractor = DatabentoExtractor(api_key="unit", transport=_static_transport(body))
    records = extractor.fetch(_specs(), date(2024, 1, 2), date(2024, 1, 2), "2024-01-06")
    assert len(records) == 1
    assert records[0].payload["open"] == "0.1"
    assert records[0].payload["close"] == "592.345678901234567"

    conn = _FakeConnection()
    assert load_databento_ohlcv(conn, records, run_id="run-v1") == 1
    assert load_databento_ohlcv(conn, records, run_id="run-v1") == 0
    assert len(conn.databento_rows) == 1
    row = next(iter(conn.databento_rows.values()))
    assert isinstance(row["open"], Decimal)
    assert isinstance(row["close"], Decimal)
    assert row["open"] == Decimal("0.1")
    assert row["low"] == Decimal("592.345678901")
    assert row["close"] == Decimal("592.345678901234567")
    assert all(
        not isinstance(row[field], float)
        for field in ("open", "high", "low", "close")
    )
    assert row["payload"]["close"] == "592.345678901234567"
    assert row["source"] == "DATABENTO"
    assert conn.commits == 2
    assert all(
        "UPDATE raw.databento_ohlcv" not in sql
        and "DELETE FROM raw.databento_ohlcv" not in sql
        and "WHERE NOT EXISTS" in sql
        for sql in conn.statements
        if "raw.databento_ohlcv" in sql
    )
    audit = conn.ingestion_runs["run-v1"]
    assert audit["source"] == "DATABENTO"
    assert audit["data_vintage"] == "2024-01-06"
    assert audit["status"] == "succeeded"
    assert audit["row_count"] == 0
    assert audit["metadata"]["fetched_rows"] == 1
    assert audit["metadata"]["inserted_rows"] == 0


def test_loader_dedupes_batch_and_appends_newer_vintage_without_overwrite() -> None:
    ingested = datetime(2026, 12, 23, 12, 0, tzinfo=UTC)
    earlier = RawRecord(
        source="DATABENTO",
        data_vintage="v1",
        ingested_at=ingested,
        obs_date=date(2024, 1, 2),
        vendor_id="SPY",
        payload=_record_payload(close="1.0"),
    )
    later = RawRecord(
        source="DATABENTO",
        data_vintage="v1",
        ingested_at=ingested,
        obs_date=date(2024, 1, 2),
        vendor_id="SPY",
        payload=_record_payload(close="2.0"),
    )
    conn = _FakeConnection()
    assert load_databento_ohlcv(conn, [earlier, later], run_id="run-v1") == 1
    key_v1 = ("SPY", "EQUS.SUMMARY", date(2024, 1, 2), "v1")
    assert conn.databento_rows[key_v1]["close"] == Decimal("2.0")

    newer = RawRecord(
        source="DATABENTO",
        data_vintage="v2",
        ingested_at=ingested,
        obs_date=date(2024, 1, 2),
        vendor_id="SPY",
        payload=_record_payload(close="3.0"),
    )
    assert load_databento_ohlcv(conn, [newer], run_id="run-v2") == 1
    key_v2 = ("SPY", "EQUS.SUMMARY", date(2024, 1, 2), "v2")
    assert conn.databento_rows[key_v2]["close"] == Decimal("3.0")
    assert conn.databento_rows[key_v1]["close"] == Decimal("2.0")
    assert load_databento_ohlcv(conn, [newer], run_id="run-v2") == 0
    assert len(conn.databento_rows) == 2
    assert len(conn.ingestion_runs) == 2


def test_dagster_single_day_materialization_and_partition_range(monkeypatch) -> None:
    jan2 = {
        "ts_event": "2024-01-02T14:30:00Z",
        "symbol": "SPY",
        "open": "100.1",
        "high": "101.2",
        "low": "99.3",
        "close": "100.4",
        "volume": 5,
    }
    jan5 = {
        "ts_event": "2024-01-05T14:30:00Z",
        "symbol": "SPY",
        "open": "100.1",
        "high": "101.2",
        "low": "99.3",
        "close": "100.4",
        "volume": 5,
    }
    calls: list[Any] = []

    def transport(url: str, params: dict[str, str], headers: dict[str, str]):
        calls.append({"url": url, "params": dict(params), "headers": dict(headers)})
        if params["end"] == "2024-01-03":
            return 200, _ndjson(jan2)
        return 200, _ndjson(jan2, jan5)

    extractor = DatabentoExtractor(api_key="unit", transport=transport)
    monkeypatch.setattr(
        DatabentoResource,
        "build_extractor",
        lambda self, *, transport=None: extractor,
    )
    conn = _FakeConnection()

    @contextmanager
    def fake_connect(self) -> Iterator[_FakeConnection]:
        yield conn

    monkeypatch.setattr(PostgresResource, "connect", fake_connect)

    resources = {
        "postgres": PostgresResource(database_url="postgresql://unused"),
        "databento": DatabentoResource(api_key="unit"),
    }
    result = materialize(
        [databento_ohlcv_bronze],
        partition_key="2024-01-02",
        resources=resources,
    )
    assert result.success
    assert calls[-1]["params"]["start"] == "2024-01-02"
    assert calls[-1]["params"]["end"] == "2024-01-03"
    assert len(conn.databento_rows) == 1
    result = materialize(
        [databento_ohlcv_bronze],
        partition_key="2024-01-02",
        resources=resources,
    )
    assert result.success
    assert len(conn.databento_rows) == 1
    assert len(conn.ingestion_runs) == 1

    context = build_asset_context(
        partition_key_range=PartitionKeyRange(start="2024-01-02", end="2024-01-05")
    )
    assert partition_date_window(context) == (date(2024, 1, 2), date(2024, 1, 5))
    compute_fn = databento_ohlcv_bronze.op.compute_fn.decorated_fn
    backfill_result = compute_fn(
        context,
        resources["postgres"],
        resources["databento"],
    )
    assert isinstance(backfill_result, MaterializeResult)
    assert calls[-1]["params"]["start"] == "2024-01-02"
    assert calls[-1]["params"]["end"] == "2024-01-06"
    assert backfill_result.metadata is not None
    assert "2024-01-05" in str(backfill_result.metadata)
    assert len(conn.databento_rows) == 2
    assert DATABENTO_BRONZE_ASSET_KEY.to_user_string() == "bronze/databento_ohlcv"


def _db_available() -> bool:
    try:
        with psycopg.connect(database_url_from_env(), connect_timeout=3) as conn:
            with conn.cursor() as cur:
                cur.execute("SELECT 1")
                cur.fetchone()
        return True
    except Exception:
        return False


requires_db = pytest.mark.skipif(
    not _db_available() and os.environ.get("RISKAI_REQUIRE_DB") != "1",
    reason="TimescaleDB is not reachable",
)


def _cleanup_e2e_vintage(vintage: str) -> None:
    with psycopg.connect(database_url_from_env()) as conn:
        with conn.cursor() as cur:
            cur.execute(
                "DELETE FROM raw.databento_ohlcv WHERE data_vintage = %s",
                (vintage,),
            )
            cur.execute(
                "DELETE FROM raw.ecb_observations WHERE data_vintage = %s",
                (vintage,),
            )
            cur.execute(
                "DELETE FROM raw.ingestion_runs WHERE data_vintage = %s",
                (vintage,),
            )
        conn.commit()


@requires_db
def test_databento_e2e_bronze_to_gold_exact_numeric_and_idempotent() -> None:
    if not _db_available():
        pytest.fail("RISKAI_REQUIRE_DB=1 but TimescaleDB is not reachable")

    vintage = "ris9-databento-e2e-v1"
    run_id = "ris9-databento-e2e-run-v1"
    obs_date = date(2026, 12, 15)
    _cleanup_e2e_vintage(vintage)
    try:
        body = _ndjson(
            {
                "ts_event": "2026-12-15T14:30:00Z",
                "symbol": "SPY",
                "open": "0.1",
                "high": "592.345678901",
                "low": "0.2",
                "close": "592.345678901234567",
                "volume": 1234,
                "rtype": 33,
                "instrument_id": 1,
            }
        )
        extractor = DatabentoExtractor(
            api_key="unit", transport=_static_transport(body)
        )
        records = extractor.fetch(_specs(), obs_date, obs_date, vintage)
        assert len(records) == 1

        started_at = datetime(2026, 12, 23, 12, 0, tzinfo=UTC)
        with psycopg.connect(database_url_from_env()) as conn:
            with conn.cursor() as cur:
                cur.execute(
                    """
                    INSERT INTO raw.ecb_observations
                        (series_key, obs_date, value, source, data_vintage,
                         ingested_at, payload)
                    VALUES (%s, %s, %s, 'ECB', %s, %s, %s)
                    """,
                    (
                        "EXR.D.USD.EUR.SP00.A",
                        obs_date,
                        "1.0876543210",
                        vintage,
                        started_at,
                        Jsonb({"test": "ris9"}),
                    ),
                )
            conn.commit()
        with psycopg.connect(database_url_from_env()) as conn:
            assert (
                load_databento_ohlcv(
                    conn,
                    records,
                    run_id=run_id,
                    started_at=started_at,
                    metadata={"test": "ris9"},
                )
                == 1
            )
        with psycopg.connect(database_url_from_env()) as conn:
            assert (
                load_databento_ohlcv(
                    conn,
                    records,
                    run_id=run_id,
                    started_at=started_at,
                    metadata={"test": "ris9"},
                )
                == 0
            )

        with psycopg.connect(database_url_from_env()) as conn:
            with conn.cursor() as cur:
                cur.execute(
                    """
                    SELECT count(*), min(close::text), min(open::text)
                    FROM raw.databento_ohlcv
                    WHERE symbol = 'SPY'
                      AND dataset = 'EQUS.SUMMARY'
                      AND obs_date = %s
                      AND data_vintage = %s
                    """,
                    (obs_date, vintage),
                )
                raw_row = cur.fetchone()
                assert raw_row == (1, "592.345678901234567", "0.1")
                cur.execute(
                    """
                    SELECT source, data_vintage, status, row_count, metadata
                    FROM raw.ingestion_runs
                    WHERE run_id = %s
                    """,
                    (run_id,),
                )
                audit = cur.fetchone()
                assert audit is not None
                assert audit[0] == "DATABENTO"
                assert audit[1] == vintage
                assert audit[2] == "succeeded"
                assert audit[3] == 0
                assert audit[4]["fetched_rows"] == 1
                assert audit[4]["test"] == "ris9"
                cur.execute(
                    """
                    SELECT data_type
                    FROM information_schema.columns
                    WHERE table_schema = 'raw'
                      AND table_name = 'databento_ohlcv'
                      AND column_name = 'close'
                    """
                )
                assert cur.fetchone() == ("numeric",)

        dbt = DbtCliResource(
            project_dir=str(DBT_PROJECT_DIR),
            profiles_dir=str(DBT_PROFILES_DIR),
        )
        invocation = dbt.cli(["build", "--select", "+market_prices +market_fx"])
        invocation.wait()
        assert invocation.is_successful()

        with psycopg.connect(database_url_from_env()) as conn:
            with conn.cursor() as cur:
                cur.execute(
                    """
                    SELECT close::text
                    FROM market_prices
                    WHERE instrument_id = 'SPY' AND date = %s
                    """,
                    (obs_date,),
                )
                market_row = cur.fetchone()
                assert market_row == ("592.345678901234567",)
                cur.execute(
                    """
                    SELECT close
                    FROM v_prices
                    WHERE instrument_id = 'SPY' AND date = %s
                    """,
                    (obs_date.isoformat(),),
                )
                view_row = cur.fetchone()
                assert view_row == ("592.345678901234567",)
    finally:
        _cleanup_e2e_vintage(vintage)
