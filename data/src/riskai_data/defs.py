"""Dagster Definitions for the RiskAI data platform."""

from dagster import Definitions

from riskai_data.assets import postgres_contract_ping, sources_registry_health
from riskai_data.resources import postgres_resource

defs = Definitions(
    assets=[sources_registry_health, postgres_contract_ping],
    resources={"postgres": postgres_resource()},
)
