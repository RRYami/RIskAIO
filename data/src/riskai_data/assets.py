"""Dagster assets for registry health and Gold dbt builds.

Fixture Bronze loads live in a test/dev-only job (`bronze_gold_fixture_job`) so
production Gold materializations never insert synthetic `raw.*` rows.
"""

from pathlib import Path

from dagster import (
    AssetExecutionContext,
    MaterializeResult,
    MetadataValue,
    asset,
    job,
    op,
)
from dagster_dbt import DbtCliResource, DbtProject, dbt_assets

from riskai_data.connectors import (  # noqa: F401 - re-exported asset definitions
    ecb_bronze_job,
    macro_bronze_job,
    raw_ecb_observations,
    raw_fred_observations,
)
from riskai_data.connectors import fred_bronze_job as fred_bronze_job
from riskai_data.dbt_project import (
    DBT_PROFILES_DIR,
    DBT_PROJECT_DIR,
    dbt_manifest_path,
    ensure_dbt_environment,
)
from riskai_data.fixtures import load_bronze_fixtures
from riskai_data.registry import load_sources_registry
from riskai_data.resources import PostgresResource

ensure_dbt_environment()

DBT_PROJECT = DbtProject(
    project_dir=DBT_PROJECT_DIR,
    profiles_dir=DBT_PROFILES_DIR,
)
DBT_PROJECT.prepare_if_dev()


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


def _ensure_manifest() -> Path:
    manifest = dbt_manifest_path()
    if not manifest.is_file():
        DBT_PROJECT.prepare_if_dev()
        if not manifest.is_file():
            # `dagster definitions validate` is not `dagster dev`; parse explicitly.
            from dagster_dbt import DbtCliResource as _DbtCliResource

            resource = _DbtCliResource(
                project_dir=str(DBT_PROJECT_DIR),
                profiles_dir=str(DBT_PROFILES_DIR),
            )
            invocation = resource.cli(["parse"], manifest=manifest)
            invocation.wait()
    if not manifest.is_file():
        raise RuntimeError(
            f"dbt manifest missing at {manifest}; run `dbt parse --project-dir {DBT_PROJECT_DIR}`"
        )
    return manifest


@dbt_assets(
    manifest=_ensure_manifest(),
    project=DBT_PROJECT,
)
def riskai_dbt_assets(context: AssetExecutionContext, dbt: DbtCliResource):
    """Run `dbt build` so Gold models and contract tests publish together."""
    yield from dbt.cli(["build"], context=context).stream()


@op(required_resource_keys={"postgres"})
def load_bronze_fixture_rows(context) -> dict[str, int]:
    """Test/dev-only Bronze fixture load. Not part of the production asset graph."""
    postgres: PostgresResource = context.resources.postgres
    with postgres.connect() as conn:
        counts = load_bronze_fixtures(conn)
    context.log.info("loaded Bronze fixture rows: %s", counts)
    return counts


@op(required_resource_keys={"dbt"})
def run_dbt_build(context, fixture_counts: dict[str, int]) -> dict[str, int]:
    """Run `dbt build` after the test/dev fixture load."""
    context.resources.dbt.cli(["build"], context=context).wait()
    return fixture_counts


@job
def bronze_gold_fixture_job():
    """Dev/test job: load fixture Bronze rows, then publish Gold with dbt."""
    run_dbt_build(load_bronze_fixture_rows())
