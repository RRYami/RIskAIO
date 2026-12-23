from __future__ import annotations

from contextlib import contextmanager
from datetime import UTC, date, datetime
from types import SimpleNamespace
from typing import Any

from dagster import AssetKey, BackfillPolicy, DailyPartitionsDefinition, materialize

from riskai_data import connectors
from riskai_data.connectors import (
    EcbExtractorResource,
    FredExtractorResource,
    MacroIngestionConfig,
    raw_ecb_observations,
    raw_fred_observations,
    resolve_ingestion_window,
)
from riskai_data.defs import defs
from riskai_data.extractors.base import IngestionRun, RawRecord
from riskai_data.resources import PostgresResource

FIXED_NOW = datetime(2026, 12, 23, 14, 0, tzinfo=UTC)


class FakePostgres:
    @contextmanager
    def connect(self):
        yield object()


class FakeLog:
    def __init__(self) -> None:
        self.messages: list[str] = []

    def info(self, message: str, *args: Any) -> None:
        self.messages.append(message % args if args else message)

    def warning(self, message: str, *args: Any) -> None:
        self.messages.append(message % args if args else message)


class FakeExtractor:
    def __init__(self, source: str) -> None:
        self.source = source
        self.calls: list[dict[str, Any]] = []

    def fetch(self, series_specs, start_date, end_date, data_vintage):
        self.calls.append(
            {
                "series_specs": list(series_specs),
                "start_date": start_date,
                "end_date": end_date,
                "data_vintage": data_vintage,
            }
        )
        return [
            RawRecord(
                source=self.source,
                data_vintage=data_vintage,
                ingested_at=FIXED_NOW,
                obs_date=end_date,
                vendor_id=series_specs[0].vendor_id,
                value="1.23",
                payload={"value": "1.23"},
            )
        ]


def _patch_runtime(monkeypatch, extractor: FakeExtractor, loaded: list[dict[str, Any]]):
    @contextmanager
    def fake_connect(self):
        yield object()

    monkeypatch.setattr(PostgresResource, "connect", fake_connect)
    monkeypatch.setattr(
        FredExtractorResource, "get_extractor", lambda self: extractor
    )
    monkeypatch.setattr(EcbExtractorResource, "get_extractor", lambda self: extractor)

    def fake_loader(conn, records, **kwargs):
        loaded.append({"records": list(records), **kwargs})
        return IngestionRun(
            run_id=kwargs["run_id"],
            source=kwargs["source"],
            data_vintage=kwargs["data_vintage"],
            started_at=kwargs["started_at"],
            finished_at=FIXED_NOW,
            status="succeeded",
            row_count=len(records),
            metadata=kwargs.get("metadata", {}),
        )

    monkeypatch.setattr(connectors, "load_bronze_records", fake_loader)


def test_daily_partition_materializes_fred_with_partition_window(
    monkeypatch,
) -> None:
    extractor = FakeExtractor("FRED")
    loaded: list[dict[str, Any]] = []
    _patch_runtime(monkeypatch, extractor, loaded)

    result = materialize(
        [raw_fred_observations],
        partition_key="2026-12-22",
        resources={
            "postgres": PostgresResource(),
            "fred_extractor": FredExtractorResource(api_key="test-key"),
        },
    )
    assert result.success
    assert len(extractor.calls) == 1
    call = extractor.calls[0]
    assert call["start_date"] == date(2026, 12, 22)
    assert call["end_date"] == date(2026, 12, 22)
    assert call["data_vintage"] == "2026-12-22"
    assert {spec.vendor_id for spec in call["series_specs"]} >= {"DGS10", "VIXCLS"}
    assert len(loaded) == 1
    assert loaded[0]["source"] == "FRED"
    assert loaded[0]["data_vintage"] == "2026-12-22"
    assert loaded[0]["metadata"]["partition_key"] == "2026-12-22"


def test_daily_partition_materializes_ecb_and_supports_vintage_override(
    monkeypatch,
) -> None:
    extractor = FakeExtractor("ECB")
    loaded: list[dict[str, Any]] = []
    _patch_runtime(monkeypatch, extractor, loaded)

    result = materialize(
        [raw_ecb_observations],
        partition_key="2026-12-22",
        resources={
            "postgres": PostgresResource(),
            "ecb_extractor": EcbExtractorResource(),
        },
    )
    assert result.success
    assert extractor.calls[0]["start_date"] == date(2026, 12, 22)
    assert extractor.calls[0]["end_date"] == date(2026, 12, 22)
    assert extractor.calls[0]["data_vintage"] == "2026-12-22"
    assert {spec.vendor_id for spec in extractor.calls[0]["series_specs"]} >= {
        "YC.B.U2.EUR.4F.G_N_A.SV_C_YM.SR_10Y",
        "EXR.D.USD.EUR.SP00.A",
    }

    override = materialize(
        [raw_ecb_observations],
        partition_key="2026-12-22",
        run_config={
            "ops": {
                "bronze__ecb_observations": {
                    "config": {"data_vintage": "2026-12-20"}
                }
            }
        },
        resources={
            "postgres": PostgresResource(),
            "ecb_extractor": EcbExtractorResource(),
        },
    )
    assert override.success
    assert extractor.calls[1]["data_vintage"] == "2026-12-20"


def test_multiday_backfill_window_runs_single_range_fetch(monkeypatch) -> None:
    extractor = FakeExtractor("FRED")
    loaded: list[dict[str, Any]] = []
    _patch_runtime(monkeypatch, extractor, loaded)

    class RangeContext:
        def __init__(self) -> None:
            self.partition_time_window = SimpleNamespace(
                start=datetime(2026, 12, 20, tzinfo=UTC),
                end=datetime(2026, 12, 23, tzinfo=UTC),
            )
            self.log = FakeLog()

        @property
        def partition_key(self) -> str:
            raise RuntimeError("multi-partition range has no single partition_key")

    result = raw_fred_observations.op.compute_fn.decorated_fn(
        RangeContext(),
        MacroIngestionConfig(),
        FakePostgres(),
        FredExtractorResource(api_key="test-key"),
    )
    assert result.metadata["row_count"] == 1
    assert len(extractor.calls) == 1
    assert extractor.calls[0]["start_date"] == date(2026, 12, 20)
    assert extractor.calls[0]["end_date"] == date(2026, 12, 22)
    assert extractor.calls[0]["data_vintage"] == "2026-12-22"
    assert loaded[0]["source"] == "FRED"
    assert loaded[0]["data_vintage"] == "2026-12-22"
    assert loaded[0]["metadata"]["start_date"] == "2026-12-20"
    assert loaded[0]["metadata"]["end_date"] == "2026-12-22"


def test_resolve_ingestion_window_supports_today_and_explicit_range() -> None:
    context = SimpleNamespace(
        partition_time_window=SimpleNamespace(
            start=datetime(2026, 12, 22, tzinfo=UTC),
            end=datetime(2026, 12, 23, tzinfo=UTC),
        )
    )
    window = resolve_ingestion_window(
        context,
        MacroIngestionConfig(use_today_vintage=True),
        today=date(2026, 12, 23),
    )
    assert window.start_date == date(2026, 12, 22)
    assert window.end_date == date(2026, 12, 22)
    assert window.data_vintage == "2026-12-23"

    explicit = resolve_ingestion_window(
        context,
        MacroIngestionConfig(
            start_date="2026-12-18",
            end_date="2026-12-20",
            data_vintage="2026-12-21",
        ),
        today=date(2026, 12, 23),
    )
    assert explicit.start_date == date(2026, 12, 18)
    assert explicit.end_date == date(2026, 12, 20)
    assert explicit.data_vintage == "2026-12-21"


def test_new_bronze_assets_align_with_dbt_and_stay_fixture_isolated() -> None:
    graph = defs.resolve_asset_graph()
    fred_key = AssetKey(["bronze", "fred_observations"])
    ecb_key = AssetKey(["bronze", "ecb_observations"])
    assert raw_fred_observations.key == fred_key
    assert raw_ecb_observations.key == ecb_key
    assert isinstance(raw_fred_observations.partitions_def, DailyPartitionsDefinition)
    assert isinstance(raw_ecb_observations.partitions_def, DailyPartitionsDefinition)
    assert raw_fred_observations.backfill_policy == BackfillPolicy.single_run()
    assert raw_ecb_observations.backfill_policy == BackfillPolicy.single_run()
    assert graph.get(fred_key).parent_keys == set()
    assert graph.get(ecb_key).parent_keys == set()
    stg_fred = graph.get(AssetKey(["staging", "stg_fred_observations"]))
    stg_ecb = graph.get(AssetKey(["staging", "stg_ecb_observations"]))
    assert fred_key in stg_fred.parent_keys
    assert ecb_key in stg_ecb.parent_keys

    for key in graph.get_all_asset_keys():
        parents = {parent.to_user_string() for parent in graph.get(key).parent_keys}
        assert "bronze_fixture_rows" not in parents
        assert "load_bronze_fixture_rows" not in parents
    assert defs.resolve_job_def("fred_bronze_job") is not None
    assert defs.resolve_job_def("ecb_bronze_job") is not None
    assert defs.resolve_job_def("macro_bronze_job") is not None
    assert defs.resolve_job_def("bronze_gold_fixture_job") is not None
    assert "fred_extractor" in defs.resources
    assert "ecb_extractor" in defs.resources
