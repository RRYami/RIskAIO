import csv
from pathlib import Path

from riskai_data.dbt_project import DBT_PROJECT_DIR
from riskai_data.registry import load_sources_registry

DATA_ROOT = Path(__file__).resolve().parents[1]
SEED_PATH = DBT_PROJECT_DIR / "seeds" / "sources_map.csv"
Q14_PATH = DBT_PROJECT_DIR / "seeds" / "q14_tenors.csv"


def test_dbt_project_files_exist() -> None:
    assert (DBT_PROJECT_DIR / "dbt_project.yml").is_file()
    assert (DBT_PROJECT_DIR / "profiles.yml").is_file()
    assert (DBT_PROJECT_DIR / "macros" / "gold_contract.sql").is_file()
    assert SEED_PATH.is_file()
    assert Q14_PATH.is_file()


def test_sources_map_seed_matches_registry() -> None:
    registry = load_sources_registry(DATA_ROOT / "sources.yaml")
    expected = {
        (
            vendor,
            mapping.vendor_id,
            mapping.kind,
            mapping.canonical_id,
            mapping.tenor or "",
            mapping.currency or "",
            mapping.dataset or "",
        )
        for vendor, mapping in registry.iter_series()
    }
    with SEED_PATH.open(encoding="utf-8", newline="") as handle:
        rows = list(csv.DictReader(handle))
    actual = {
        (
            row["vendor"],
            row["vendor_id"],
            row["kind"],
            row["canonical_id"],
            row["tenor"],
            row["currency"],
            row["dataset"],
        )
        for row in rows
    }
    assert actual == expected


def test_q14_seed_matches_engine_grid() -> None:
    with Q14_PATH.open(encoding="utf-8", newline="") as handle:
        rows = list(csv.DictReader(handle))
    tenors = [row["tenor"] for row in rows]
    assert tenors == [
        "1M",
        "3M",
        "6M",
        "1Y",
        "2Y",
        "3Y",
        "5Y",
        "7Y",
        "10Y",
        "15Y",
        "20Y",
        "30Y",
    ]
