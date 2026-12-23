"""Minimal vendor extractor contract.

Extractors fetch vendor-shaped rows and stamp Bronze metadata
(`source`, `data_vintage`, `ingested_at`). They do not write Postgres;
Dagster assets own the append-only Bronze load.
"""

from __future__ import annotations

from collections.abc import Mapping, Sequence
from dataclasses import dataclass, field
from datetime import date, datetime
from typing import Any, Protocol, runtime_checkable

from riskai_data.registry import SeriesMapping


@dataclass(frozen=True, slots=True)
class RawRecord:
    """One Bronze observation. Common stamps match `db/bronze.sql`."""

    source: str
    data_vintage: str
    ingested_at: datetime
    obs_date: date
    vendor_id: str
    payload: Mapping[str, Any] = field(default_factory=dict)
    # Optional source-shaped fields written to dedicated Bronze columns.
    # `payload` still carries the full vendor row/metadata.
    value: str | None = None
    realtime_start: date | None = None
    realtime_end: date | None = None


@dataclass(frozen=True, slots=True)
class IngestionRun:
    """One `raw.ingestion_runs` row."""

    run_id: str
    source: str
    data_vintage: str
    started_at: datetime
    status: str
    finished_at: datetime | None = None
    row_count: int | None = None
    metadata: Mapping[str, Any] = field(default_factory=dict)


@runtime_checkable
class Extractor(Protocol):
    """Fetch vendor rows for a date window and vintage label."""

    @property
    def source(self) -> str:
        """Vendor / dataset id written to Bronze `source`."""

    def fetch(
        self,
        series_specs: Sequence[SeriesMapping],
        start_date: date,
        end_date: date,
        data_vintage: str,
    ) -> list[RawRecord]:
        """Return source-shaped records for `series_specs` in `[start_date, end_date]`."""
