"""Dagster resources, partitioned assets, and jobs for FRED/ECB Bronze loads.

Daily partitions drive incremental loads. ``context.partition_time_window`` is
used for both single-day partitions and multi-day backfill runs, so a window
becomes an inclusive ``[start_date, end_date]`` fetch. The default
``data_vintage`` is the window end date (same as the partition date for a
single-day run); it can be overridden with ``config.data_vintage`` or stamped
with today's UTC date via ``config.use_today_vintage = true``.
"""

import os
from dataclasses import dataclass
from datetime import UTC, date, datetime, timedelta
from typing import Any

from dagster import (
    AssetExecutionContext,
    AssetKey,
    AssetSelection,
    BackfillPolicy,
    Config,
    ConfigurableResource,
    DailyPartitionsDefinition,
    MaterializeResult,
    MetadataValue,
    asset,
    define_asset_job,
)

from riskai_data.bronze import load_bronze_records, make_run_id, record_failed_run
from riskai_data.extractors.ecb import DEFAULT_ECB_BASE_URL, EcbExtractor
from riskai_data.extractors.fred import DEFAULT_FRED_BASE_URL, FRED_API_KEY_ENV, FredExtractor
from riskai_data.extractors.http import redact_api_key
from riskai_data.registry import load_sources_registry
from riskai_data.resources import PostgresResource

DAILY_PARTITIONS = DailyPartitionsDefinition(start_date="2000-01-01")
FRED_PARTITIONS = DAILY_PARTITIONS
ECB_PARTITIONS = DAILY_PARTITIONS


class MacroIngestionConfig(Config):
    """Run config for Bronze connector assets."""

    data_vintage: str | None = None
    use_today_vintage: bool = False
    start_date: str | None = None
    end_date: str | None = None


@dataclass(frozen=True, slots=True)
class IngestionWindow:
    """Inclusive date window and vintage label for one ingestion fetch."""

    start_date: date
    end_date: date
    data_vintage: str


class FredExtractorResource(ConfigurableResource):
    """Construct a FRED extractor lazily; API key is only required at fetch."""

    api_key: str = ""
    base_url: str = DEFAULT_FRED_BASE_URL
    timeout_seconds: float = 30.0
    max_retries: int = 3
    backoff_seconds: float = 0.5
    use_realtime: bool = True

    def get_extractor(self) -> FredExtractor:
        return FredExtractor(
            api_key=self.api_key or os.environ.get(FRED_API_KEY_ENV),
            base_url=self.base_url,
            timeout=self.timeout_seconds,
            max_retries=self.max_retries,
            backoff_seconds=self.backoff_seconds,
            use_realtime=self.use_realtime,
        )

    def build_extractor(self) -> FredExtractor:
        return self.get_extractor()


class EcbExtractorResource(ConfigurableResource):
    """Construct an ECB extractor lazily; the ECB API needs no key."""

    base_url: str = DEFAULT_ECB_BASE_URL
    format: str = "csvdata"
    timeout_seconds: float = 30.0
    max_retries: int = 3
    backoff_seconds: float = 0.5

    def get_extractor(self) -> EcbExtractor:
        return EcbExtractor(
            base_url=self.base_url,
            format=self.format,
            timeout=self.timeout_seconds,
            max_retries=self.max_retries,
            backoff_seconds=self.backoff_seconds,
        )

    def build_extractor(self) -> EcbExtractor:
        return self.get_extractor()


def resolve_ingestion_window(
    context: AssetExecutionContext,
    config: MacroIngestionConfig,
    *,
    today: date | None = None,
) -> IngestionWindow:
    """Resolve an inclusive date window and vintage from config/partitions."""
    today_value = today or datetime.now(UTC).date()
    if config.start_date is not None or config.end_date is not None:
        if config.start_date is None or config.end_date is None:
            raise ValueError("config.start_date and config.end_date must be set together")
        start_date = _parse_date(config.start_date, field="config.start_date")
        end_date = _parse_date(config.end_date, field="config.end_date")
    else:
        start_date, end_date = _partition_window_dates(context)
    if start_date > end_date:
        raise ValueError(
            f"start_date {start_date.isoformat()} is after end_date {end_date.isoformat()}"
        )

    if config.data_vintage is not None and config.data_vintage.strip():
        raw_vintage = config.data_vintage.strip()
        if raw_vintage.lower() == "today":
            vintage = today_value.isoformat()
        else:
            vintage = _parse_date(raw_vintage, field="config.data_vintage").isoformat()
    elif config.use_today_vintage:
        vintage = today_value.isoformat()
    else:
        vintage = end_date.isoformat()
    return IngestionWindow(start_date=start_date, end_date=end_date, data_vintage=vintage)


def _partition_window_dates(context: AssetExecutionContext) -> tuple[date, date]:
    try:
        window = context.partition_time_window
    except Exception as exc:  # non-partitioned run without explicit config dates
        raise ValueError(
            "asset run is not partitioned; set config.start_date/config.end_date "
            "or materialize a daily partition"
        ) from exc
    start_dt = window.start
    end_dt = window.end
    start_date = start_dt.date() if isinstance(start_dt, datetime) else start_dt
    if not isinstance(end_dt, datetime):
        end_date = end_dt
    elif end_dt <= start_dt:
        end_date = start_date
    else:
        end_date = (end_dt - timedelta(microseconds=1)).date()
    return start_date, end_date


def _parse_date(value: str, *, field: str) -> date:
    try:
        return date.fromisoformat(str(value).strip())
    except ValueError as exc:
        raise ValueError(f"{field} must be ISO YYYY-MM-DD, got {value!r}") from exc


def _run_connector_asset(
    context: AssetExecutionContext,
    *,
    source: str,
    specs: Any,
    extractor: Any,
    window: IngestionWindow,
    postgres: PostgresResource,
    metadata_extra: dict[str, Any] | None = None,
) -> MaterializeResult:
    started_at = datetime.now(UTC)
    run_id = make_run_id(source, window.data_vintage)
    partition_key: str | None = None
    try:
        partition_key = context.partition_key
    except Exception:
        partition_key = None
    run_metadata: dict[str, Any] = {
        "start_date": window.start_date.isoformat(),
        "end_date": window.end_date.isoformat(),
        "data_vintage": window.data_vintage,
        "series_count": len(specs),
        **(metadata_extra or {}),
    }
    if partition_key is not None:
        run_metadata["partition_key"] = partition_key

    try:
        records = extractor.fetch(
            specs,
            window.start_date,
            window.end_date,
            window.data_vintage,
        )
    except Exception as exc:
        try:
            with postgres.connect() as conn:
                record_failed_run(
                    conn,
                    source=source,
                    data_vintage=window.data_vintage,
                    run_id=run_id,
                    started_at=started_at,
                    metadata={
                        **run_metadata,
                        "error": redact_api_key(str(exc)),
                        "error_type": type(exc).__name__,
                    },
                )
        except Exception:
            context.log.warning("failed to record failed %s ingestion audit row", source)
        raise

    with postgres.connect() as conn:
        run = load_bronze_records(
            conn,
            records,
            source=source,
            data_vintage=window.data_vintage,
            run_id=run_id,
            started_at=started_at,
            metadata=run_metadata,
        )
    context.log.info(
        "%s bronze load %s -> %s rows, vintage=%s",
        source,
        run_id,
        run.row_count,
        window.data_vintage,
    )
    return MaterializeResult(
        metadata={
            "source": source,
            "start_date": MetadataValue.text(window.start_date.isoformat()),
            "end_date": MetadataValue.text(window.end_date.isoformat()),
            "data_vintage": MetadataValue.text(window.data_vintage),
            "row_count": int(run.row_count or 0),
            "run_id": MetadataValue.text(run.run_id),
        }
    )


@asset(
    key=AssetKey(["bronze", "fred_observations"]),
    group_name="bronze",
    partitions_def=FRED_PARTITIONS,
    backfill_policy=BackfillPolicy.single_run(),
)
def raw_fred_observations(
    context: AssetExecutionContext,
    config: MacroIngestionConfig,
    postgres: PostgresResource,
    fred_extractor: FredExtractorResource,
) -> MaterializeResult:
    """Fetch FRED/ALFRED observations for the partition window into Bronze."""
    window = resolve_ingestion_window(context, config)
    specs = load_sources_registry().series_for("fred")
    extractor = fred_extractor.get_extractor()
    return _run_connector_asset(
        context,
        source="FRED",
        specs=specs,
        extractor=extractor,
        window=window,
        postgres=postgres,
    )


@asset(
    key=AssetKey(["bronze", "ecb_observations"]),
    group_name="bronze",
    partitions_def=ECB_PARTITIONS,
    backfill_policy=BackfillPolicy.single_run(),
)
def raw_ecb_observations(
    context: AssetExecutionContext,
    config: MacroIngestionConfig,
    postgres: PostgresResource,
    ecb_extractor: EcbExtractorResource,
) -> MaterializeResult:
    """Fetch ECB Data Portal observations for the partition window into Bronze."""
    window = resolve_ingestion_window(context, config)
    specs = load_sources_registry().series_for("ecb")
    extractor = ecb_extractor.get_extractor()
    return _run_connector_asset(
        context,
        source="ECB",
        specs=specs,
        extractor=extractor,
        window=window,
        postgres=postgres,
    )


fred_bronze_job = define_asset_job(
    name="fred_bronze_job",
    selection=AssetSelection.assets(raw_fred_observations),
)
ecb_bronze_job = define_asset_job(
    name="ecb_bronze_job",
    selection=AssetSelection.assets(raw_ecb_observations),
)
macro_bronze_job = define_asset_job(
    name="macro_bronze_job",
    selection=AssetSelection.assets(raw_fred_observations, raw_ecb_observations),
)


def fred_extractor_resource() -> FredExtractorResource:
    return FredExtractorResource()


def ecb_extractor_resource() -> EcbExtractorResource:
    return EcbExtractorResource()
