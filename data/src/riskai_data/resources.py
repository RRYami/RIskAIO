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
from pydantic import Field

from riskai_data.extractors.databento import (
    DATABENTO_TIMESERIES_URL,
    DatabentoExtractor,
    DatabentoTransport,
)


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


class DatabentoResource(ConfigurableResource):
    """Databento Historical client configuration.

    `DATABENTO_API_KEY` is optional at definition/load time; a live fetch
    without it raises a clear RuntimeError from the extractor.
    """

    api_key: str | None = Field(
        default_factory=lambda: os.environ.get("DATABENTO_API_KEY") or None
    )
    base_url: str = DATABENTO_TIMESERIES_URL
    timeout: float = 30.0

    def resolved_api_key(self) -> str | None:
        key = self.api_key or os.environ.get("DATABENTO_API_KEY")
        if key is None:
            return None
        stripped = key.strip()
        return stripped or None

    def build_extractor(
        self,
        *,
        transport: DatabentoTransport | None = None,
    ) -> DatabentoExtractor:
        return DatabentoExtractor(
            api_key=self.resolved_api_key(),
            transport=transport,
            base_url=self.base_url,
            timeout=self.timeout,
        )

    def extractor(
        self,
        *,
        transport: DatabentoTransport | None = None,
    ) -> DatabentoExtractor:
        return self.build_extractor(transport=transport)


def databento_resource() -> DatabentoResource:
    return DatabentoResource()
