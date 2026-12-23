from dagster import Definitions

from riskai_data.definitions import defs
from riskai_data.resources import database_url_from_env


def test_definitions_are_loadable() -> None:
    Definitions.validate_loadable(defs)
    asset_keys = {key.to_user_string() for key in defs.resolve_asset_graph().get_all_asset_keys()}
    assert "sources_registry_health" in asset_keys
    assert "postgres_contract_ping" in asset_keys
    assert "bronze_fixture_rows" not in asset_keys
    assert "public/market_prices" in asset_keys
    assert "public/market_fx" in asset_keys
    assert "public/market_curves" in asset_keys
    assert "public/market_vols" not in asset_keys
    graph = defs.resolve_asset_graph()
    for key in graph.get_all_asset_keys():
        parents = {parent.to_user_string() for parent in graph.get(key).parent_keys}
        assert "bronze_fixture_rows" not in parents
        assert "load_bronze_fixture_rows" not in parents
    assert "postgres" in defs.resources
    assert "dbt" in defs.resources
    assert defs.resolve_job_def("bronze_gold_fixture_job").name == "bronze_gold_fixture_job"


def test_database_url_defaults_match_env_example(monkeypatch) -> None:
    monkeypatch.delenv("DATABASE_URL", raising=False)
    monkeypatch.delenv("POSTGRES_USER", raising=False)
    monkeypatch.delenv("POSTGRES_PASSWORD", raising=False)
    monkeypatch.delenv("POSTGRES_HOST", raising=False)
    monkeypatch.delenv("POSTGRES_PORT", raising=False)
    monkeypatch.delenv("POSTGRES_DB", raising=False)
    assert database_url_from_env() == "postgresql://riskai:riskai@127.0.0.1:5432/riskai"


def test_database_url_prefers_database_url(monkeypatch) -> None:
    monkeypatch.setenv("DATABASE_URL", "postgresql://example:secret@db:5432/riskai")
    assert database_url_from_env() == "postgresql://example:secret@db:5432/riskai"
