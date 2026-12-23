"""Dagster assets for registry health, Bronze fixtures, and Gold dbt builds."""

from pathlib import Path

from dagster import (
    AssetExecutionContext,
    AssetKey,
    AssetSelection,
    MaterializeResult,
    MetadataValue,
    asset,
    define_asset_job,
)
from dagster_dbt import DagsterDbtTranslator, DbtCliResource, DbtProject, dbt_assets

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


class RiskaiDbtTranslator(DagsterDbtTranslator):
    """Tie dbt Bronze sources to the fixture load used for local Gold builds."""

    def get_asset_spec(self, manifest, unique_id, project):  # type: ignore[no-untyped-def]
        spec = super().get_asset_spec(manifest, unique_id, project)
        catalog = manifest["sources"] if unique_id.startswith("source.") else manifest["nodes"]
        resource_type = catalog[unique_id]["resource_type"]
        # Source AssetSpecs are registered as external keys; attach the fixture
        # load to staging models so Dagster runs Bronze before `dbt build`.
        needs_bronze = resource_type == "source" or unique_id.startswith("model.riskai.stg_")
        if needs_bronze:
            return spec.replace_attributes(
                deps=[*spec.deps, AssetKey("bronze_fixture_rows")]
            )
        return spec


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


@asset(group_name="bronze", deps=[postgres_contract_ping, sources_registry_health])
def bronze_fixture_rows(
    context: AssetExecutionContext, postgres: PostgresResource
) -> MaterializeResult:
    """Load deterministic fixture Bronze rows for local Gold / dbt verification."""
    with postgres.connect() as conn:
        counts = load_bronze_fixtures(conn)
    context.log.info("loaded Bronze fixture rows: %s", counts)
    return MaterializeResult(metadata={k: int(v) for k, v in counts.items()})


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
    dagster_dbt_translator=RiskaiDbtTranslator(),
)
def riskai_dbt_assets(context: AssetExecutionContext, dbt: DbtCliResource):
    """Run `dbt build` so Gold models and contract tests publish together."""
    yield from dbt.cli(["build"], context=context).stream()


bronze_gold_fixture_job = define_asset_job(
    name="bronze_gold_fixture",
    selection=AssetSelection.assets(bronze_fixture_rows, riskai_dbt_assets).upstream(),
)
