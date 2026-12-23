"""Dagster Definitions for the RiskAI data platform."""

from dagster import Definitions
from dagster_dbt import DbtCliResource

from riskai_data.assets import (
    bronze_gold_fixture_job,
    postgres_contract_ping,
    riskai_dbt_assets,
    sources_registry_health,
)
from riskai_data.databento_assets import (
    databento_daily_ohlcv_job,
    databento_ohlcv_bronze,
)
from riskai_data.dbt_project import DBT_PROFILES_DIR, DBT_PROJECT_DIR, ensure_dbt_environment
from riskai_data.resources import DatabentoResource, postgres_resource

ensure_dbt_environment()

defs = Definitions(
    assets=[
        sources_registry_health,
        postgres_contract_ping,
        databento_ohlcv_bronze,
        riskai_dbt_assets,
    ],
    jobs=[bronze_gold_fixture_job, databento_daily_ohlcv_job],
    resources={
        "postgres": postgres_resource(),
        "dbt": DbtCliResource(
            project_dir=str(DBT_PROJECT_DIR),
            profiles_dir=str(DBT_PROFILES_DIR),
        ),
        "databento": DatabentoResource(),
    },
)
