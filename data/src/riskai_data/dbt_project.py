"""Paths and environment helpers for the `data/dbt` project."""

from __future__ import annotations

import os
from pathlib import Path
from urllib.parse import unquote, urlparse

from riskai_data.resources import database_url_from_env

DATA_ROOT = Path(__file__).resolve().parents[2]
DBT_PROJECT_DIR = DATA_ROOT / "dbt"
DBT_PROFILES_DIR = DBT_PROJECT_DIR
DBT_MANIFEST_PATH = DBT_PROJECT_DIR / "target" / "manifest.json"


def ensure_dbt_environment() -> None:
    """Point dbt at `data/dbt/profiles.yml` and expand `DATABASE_URL` if needed."""
    os.environ.setdefault("DBT_PROFILES_DIR", str(DBT_PROFILES_DIR))
    url = os.environ.get("DATABASE_URL") or database_url_from_env()
    parsed = urlparse(url)
    if parsed.hostname:
        os.environ.setdefault("POSTGRES_HOST", parsed.hostname)
    if parsed.port:
        os.environ.setdefault("POSTGRES_PORT", str(parsed.port))
    if parsed.username:
        os.environ.setdefault("POSTGRES_USER", unquote(parsed.username))
    if parsed.password:
        os.environ.setdefault("POSTGRES_PASSWORD", unquote(parsed.password))
    dbname = parsed.path.lstrip("/")
    if dbname:
        os.environ.setdefault("POSTGRES_DB", dbname)


def dbt_manifest_path() -> Path:
    ensure_dbt_environment()
    return DBT_MANIFEST_PATH
