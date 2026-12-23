from pathlib import Path

import pytest
import yaml

from riskai_data.registry import RegistryError, load_sources_registry


def test_sources_yaml_loads(sources_yaml: Path) -> None:
    registry = load_sources_registry(sources_yaml)
    assert registry.version == 1
    assert set(registry.vendors) == {"fred", "ecb", "databento"}
    fred_ids = {m.vendor_id for m in registry.series_for("fred")}
    assert {"DGS2", "DGS10", "VIXCLS", "DEXUSEU"} <= fred_ids
    dgs10 = next(m for m in registry.series_for("fred") if m.vendor_id == "DGS10")
    assert dgs10.canonical_id == "GOV:US:USD"
    assert dgs10.tenor == "10Y"
    ecb_ids = {m.canonical_id for m in registry.series_for("ecb")}
    assert {"GOV:EA_AAA:EUR", "GOV:EA:EUR", "FX:USD"} <= ecb_ids
    assert "SWAP:EUR" not in ecb_ids
    assert "GOV:DE:EUR" not in ecb_ids
    ecb_curve_keys = [
        m.vendor_id for m in registry.series_for("ecb") if m.kind == "curve"
    ]
    assert ecb_curve_keys
    assert all(".SR_" in key and ".PY_" not in key for key in ecb_curve_keys)
    prices = {m.canonical_id for m in registry.series_for("databento")}
    assert {"SPY", "SOXX"} <= prices
    assert registry.series_count >= 20


def _write_registry(tmp_path: Path, document: dict) -> Path:
    path = tmp_path / "sources.yaml"
    path.write_text(yaml.safe_dump(document), encoding="utf-8")
    return path


def _minimal_registry(**overrides: object) -> dict:
    document: dict = {
        "version": 1,
        "vendors": {
            "fred": {
                "source": "FRED",
                "series": [
                    {
                        "vendor_id": "DGS10",
                        "kind": "curve",
                        "canonical_id": "GOV:US:USD",
                        "tenor": "10Y",
                    }
                ],
            }
        },
    }
    document.update(overrides)
    return document


def test_malformed_canonical_curve_id(tmp_path: Path) -> None:
    document = _minimal_registry()
    document["vendors"]["fred"]["series"][0]["canonical_id"] = "USD-GOV"
    with pytest.raises(RegistryError, match="curve id"):
        load_sources_registry(_write_registry(tmp_path, document))


def test_malformed_swap_id(tmp_path: Path) -> None:
    document = _minimal_registry()
    document["vendors"]["fred"]["series"][0]["canonical_id"] = "SWAP:EURO"
    with pytest.raises(RegistryError, match="curve id"):
        load_sources_registry(_write_registry(tmp_path, document))


def test_invalid_q14_tenor(tmp_path: Path) -> None:
    document = _minimal_registry()
    document["vendors"]["fred"]["series"][0]["tenor"] = "4Y"
    with pytest.raises(RegistryError, match="Q14 tenor"):
        load_sources_registry(_write_registry(tmp_path, document))


def test_duplicate_vendor_id(tmp_path: Path) -> None:
    document = _minimal_registry()
    document["vendors"]["fred"]["series"].append(
        {
            "vendor_id": "DGS10",
            "kind": "curve",
            "canonical_id": "GOV:US:USD",
            "tenor": "2Y",
        }
    )
    with pytest.raises(RegistryError, match="duplicate vendor_id"):
        load_sources_registry(_write_registry(tmp_path, document))


def test_duplicate_canonical_mapping(tmp_path: Path) -> None:
    document = _minimal_registry()
    document["vendors"]["fred"]["series"].append(
        {
            "vendor_id": "DGS10_ALT",
            "kind": "curve",
            "canonical_id": "GOV:US:USD",
            "tenor": "10Y",
        }
    )
    with pytest.raises(RegistryError, match="duplicate canonical mapping"):
        load_sources_registry(_write_registry(tmp_path, document))


def test_unknown_vendor_name(tmp_path: Path) -> None:
    document = _minimal_registry()
    document["vendors"]["bloomberg"] = {
        "source": "BLOOMBERG",
        "series": [
            {
                "vendor_id": "USGG10YR",
                "kind": "curve",
                "canonical_id": "GOV:US:USD",
                "tenor": "10Y",
            }
        ],
    }
    with pytest.raises(RegistryError, match="unknown vendor"):
        load_sources_registry(_write_registry(tmp_path, document))


def test_missing_registry_file(tmp_path: Path) -> None:
    with pytest.raises(RegistryError, match="not found"):
        load_sources_registry(tmp_path / "missing.yaml")
