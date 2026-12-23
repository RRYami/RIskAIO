"""Registry-driven placeholder assets.

Vendor extract and Bronze loads land in follow-on issues. These assets prove
the Dagster location loads and that `sources.yaml` is readable.
"""

from dagster import AssetExecutionContext, MaterializeResult, MetadataValue, asset

from riskai_data.registry import load_sources_registry
from riskai_data.resources import PostgresResource


@asset(group_name="registry")
def sources_registry_health(context: AssetExecutionContext) -> MaterializeResult:
    """Load and validate `sources.yaml`; fail the run if the registry is bad."""
    registry = load_sources_registry()
    vendor_counts = {
        vendor: len(block.series) for vendor, block in registry.vendors.items()
    }
    context.log.info("sources registry ok: %s", vendor_counts)
    return MaterializeResult(
        metadata={
            "version": registry.version,
            "vendors": MetadataValue.json(sorted(registry.vendors)),
            "series_count": registry.series_count,
            "series_by_vendor": MetadataValue.json(vendor_counts),
        }
    )


@asset(group_name="registry", deps=[sources_registry_health])
def postgres_contract_ping(postgres: PostgresResource) -> MaterializeResult:
    """Confirm TimescaleDB is reachable and the Bronze `raw` schema exists."""
    with postgres.connect() as conn:
        with conn.cursor() as cur:
            cur.execute("SELECT 1")
            cur.fetchone()
            cur.execute(
                "SELECT COUNT(*) FROM information_schema.tables "
                "WHERE table_schema = 'raw'"
            )
            raw_tables = cur.fetchone()
    count = int(raw_tables[0]) if raw_tables is not None else 0
    if count == 0:
        raise RuntimeError("Bronze schema raw.* is missing; run make db-migrate")
    return MaterializeResult(metadata={"reachable": True, "raw_table_count": count})
