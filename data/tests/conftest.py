from pathlib import Path

import pytest

DATA_ROOT = Path(__file__).resolve().parents[1]
SOURCES_YAML = DATA_ROOT / "sources.yaml"


@pytest.fixture
def sources_yaml() -> Path:
    return SOURCES_YAML
