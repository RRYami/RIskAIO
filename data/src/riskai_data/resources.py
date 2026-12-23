"""Dagster resources configured from the same env vars as `.env.example`."""

from __future__ import annotations

import os
from collections.abc import Iterator
from contextlib import contextmanager
from typing import Any
from urllib.parse import quote_plus

import psycopg
from dagster import ConfigurableResource
from psycopg import Connection


def database_url_from_env() -> str:
    """Build a Postgres URL from `DATABASE_URL` or `POSTGRES_*` (`.env.example`)."""
    explicit = os.environ.get("DATABASE_URL")
    if explicit:
        return explicit
    user = os.environ.get("POSTGRES_USER", "riskai")
    password = os.environ.get("POSTGRES_PASSWORD", "riskai")
    host = os.environ.get("POSTGRES_HOST", "127.0.0.1")
    port = os.environ.get("POSTGRES_PORT", "5432")
    dbname = os.environ.get("POSTGRES_DB", "riskai")
    return (
        f"postgresql://{quote_plus(user)}:{quote_plus(password)}"
        f"@{host}:{port}/{dbname}"
    )


class PostgresResource(ConfigurableResource):
    """Lazy TimescaleDB/Postgres handle. Connecting is deferred until use."""

    database_url: str = ""

    def resolved_url(self) -> str:
        return self.database_url or database_url_from_env()

    @contextmanager
    def connect(self) -> Iterator[Connection[Any]]:
        with psycopg.connect(self.resolved_url()) as conn:
            yield conn


def postgres_resource() -> PostgresResource:
    return PostgresResource(database_url=database_url_from_env())
