from collections.abc import Sequence
from datetime import UTC, date, datetime

from riskai_data.extractors.base import Extractor, IngestionRun, RawRecord
from riskai_data.registry import SeriesMapping, load_sources_registry


class SampleFredExtractor:
    """In-memory stand-in that satisfies the Extractor protocol."""

    source = "FRED"

    def fetch(
        self,
        series_specs: Sequence[SeriesMapping],
        start_date: date,
        end_date: date,
        data_vintage: str,
    ) -> list[RawRecord]:
        ingested_at = datetime(2026, 12, 23, 12, 0, tzinfo=UTC)
        records: list[RawRecord] = []
        for spec in series_specs:
            records.append(
                RawRecord(
                    source=self.source,
                    data_vintage=data_vintage,
                    ingested_at=ingested_at,
                    obs_date=end_date,
                    vendor_id=spec.vendor_id,
                    payload={
                        "kind": spec.kind,
                        "canonical_id": spec.canonical_id,
                        "tenor": spec.tenor,
                        "start_date": start_date.isoformat(),
                        "value": "4.25",
                    },
                )
            )
        return records


def test_sample_extractor_satisfies_protocol() -> None:
    extractor = SampleFredExtractor()
    assert isinstance(extractor, Extractor)

    registry = load_sources_registry()
    specs = [m for m in registry.series_for("fred") if m.vendor_id in {"DGS2", "DGS10"}]
    start = date(2026, 12, 1)
    end = date(2026, 12, 22)
    vintage = "2026-12-23"
    rows = extractor.fetch(specs, start, end, vintage)

    assert len(rows) == 2
    assert {row.vendor_id for row in rows} == {"DGS2", "DGS10"}
    for row in rows:
        assert row.source == "FRED"
        assert row.data_vintage == vintage
        assert row.ingested_at.tzinfo is not None
        assert row.obs_date == end
        assert row.payload["canonical_id"] == "GOV:US:USD"


def test_ingestion_run_matches_bronze_columns() -> None:
    run = IngestionRun(
        run_id="fred-2026-12-23",
        source="FRED",
        data_vintage="2026-12-23",
        started_at=datetime(2026, 12, 23, 11, 0, tzinfo=UTC),
        status="running",
    )
    assert run.finished_at is None
    assert run.row_count is None
    assert dict(run.metadata) == {}
