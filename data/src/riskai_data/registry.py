"""Typed loader for `data/sources.yaml`.

Maps vendor series ids onto canonical engine ids (`GOV:US:USD`, `SWAP:EUR`,
`FX:USD`, instrument tickers, macro `series_id`s). Validation is structural:
canonical-id shape, Q14 tenors, known vendors, and duplicate keys.
"""

from __future__ import annotations

import os
import re
from collections.abc import Iterator
from pathlib import Path
from typing import Literal

import yaml
from pydantic import BaseModel, ConfigDict, Field, ValidationError, field_validator, model_validator

VENDOR_KEYS = ("fred", "ecb", "databento")
VENDOR_SOURCES = {
    "fred": "FRED",
    "ecb": "ECB",
    "databento": "DATABENTO",
}
Q14_TENORS = (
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
)

SERIES_ID_RE = re.compile(r"^[A-Z0-9:_-]+$")
CCY_RE = re.compile(r"^[A-Z]{3}$")
SWAP_ID_RE = re.compile(r"^SWAP:[A-Z]{3}$")
GOV_ID_RE = re.compile(r"^GOV:[A-Z0-9_-]+:[A-Z]{3}$")
ISSUER_ID_RE = re.compile(r"^ISSUER:[A-Z0-9._-]+:[A-Z]{3}$")
RATING_ID_RE = re.compile(r"^RATING:[A-Z0-9_+-]+:[A-Z]{3}$")
FX_ID_RE = re.compile(r"^FX:[A-Z]{3}$")
INSTRUMENT_ID_RE = re.compile(r"^[A-Z0-9._-]+$")

Kind = Literal["curve", "fx", "macro", "price"]


class RegistryError(ValueError):
    """Raised when `sources.yaml` is missing or fails validation."""


class SeriesMapping(BaseModel):
    """One vendor series → canonical id mapping."""

    model_config = ConfigDict(extra="forbid", frozen=True)

    vendor_id: str = Field(min_length=1)
    kind: Kind
    canonical_id: str = Field(min_length=1)
    tenor: str | None = None
    currency: str | None = None
    dataset: str | None = None

    @field_validator("vendor_id", "canonical_id", "tenor", "currency", "dataset")
    @classmethod
    def _strip_optional(cls, value: str | None) -> str | None:
        if value is None:
            return None
        stripped = value.strip()
        if not stripped:
            raise ValueError("must be non-empty")
        return stripped

    @model_validator(mode="after")
    def _check_canonical_shape(self) -> SeriesMapping:
        cid = self.canonical_id
        if self.kind == "curve":
            if not _is_curve_id(cid):
                raise ValueError(
                    f"canonical_id {cid!r} is not a curve id "
                    "(SWAP:<CCY>, GOV:<COUNTRY>:<CCY>, ISSUER:<issuer>:<CCY>, "
                    "RATING:<rating>:<CCY>)"
                )
            if self.tenor not in Q14_TENORS:
                raise ValueError(
                    f"curve mapping {self.vendor_id!r} needs a Q14 tenor, got {self.tenor!r}"
                )
        elif self.kind == "fx":
            if not FX_ID_RE.fullmatch(cid):
                raise ValueError(f"canonical_id {cid!r} is not an FX id (FX:<CCY>)")
            ccy = cid.split(":", 1)[1]
            if self.currency is not None and self.currency != ccy:
                raise ValueError(
                    f"FX mapping {self.vendor_id!r} currency {self.currency!r} "
                    f"does not match {cid}"
                )
            if self.tenor is not None:
                raise ValueError(f"FX mapping {self.vendor_id!r} must not set tenor")
        elif self.kind == "macro":
            if not SERIES_ID_RE.fullmatch(cid):
                raise ValueError(
                    f"canonical_id {cid!r} must match series_id pattern ^[A-Z0-9:_-]+$"
                )
            if self.tenor is not None:
                raise ValueError(f"macro mapping {self.vendor_id!r} must not set tenor")
        elif self.kind == "price":
            if not INSTRUMENT_ID_RE.fullmatch(cid):
                raise ValueError(
                    f"canonical_id {cid!r} is not an instrument id "
                    "(A-Z, 0-9, '.', '_', '-')"
                )
            if self.currency is not None and not CCY_RE.fullmatch(self.currency):
                raise ValueError(f"price mapping {self.vendor_id!r} has invalid currency")
            if self.tenor is not None:
                raise ValueError(f"price mapping {self.vendor_id!r} must not set tenor")
        return self


class VendorBlock(BaseModel):
    """All series for one vendor."""

    model_config = ConfigDict(extra="forbid", frozen=True)

    source: str
    series: list[SeriesMapping] = Field(min_length=1)

    @field_validator("source")
    @classmethod
    def _source_upper(cls, value: str) -> str:
        stripped = value.strip()
        if not stripped:
            raise ValueError("source must be non-empty")
        return stripped


class SourcesRegistry(BaseModel):
    """Validated `sources.yaml` document."""

    model_config = ConfigDict(extra="forbid", frozen=True)

    version: Literal[1]
    vendors: dict[str, VendorBlock]

    @field_validator("vendors")
    @classmethod
    def _known_vendors(cls, vendors: dict[str, VendorBlock]) -> dict[str, VendorBlock]:
        if not vendors:
            raise ValueError("vendors must not be empty")
        unknown = sorted(set(vendors) - set(VENDOR_KEYS))
        if unknown:
            raise ValueError(
                f"unknown vendor name(s) {unknown}; expected one of {list(VENDOR_KEYS)}"
            )
        return vendors

    @model_validator(mode="after")
    def _check_sources_and_duplicates(self) -> SourcesRegistry:
        for vendor_key, block in self.vendors.items():
            expected = VENDOR_SOURCES[vendor_key]
            if block.source != expected:
                raise ValueError(
                    f"vendor {vendor_key!r} source must be {expected!r}, got {block.source!r}"
                )
            local_ids: set[str] = set()
            local_canonical: set[tuple[str, str, str | None]] = set()
            for mapping in block.series:
                if mapping.vendor_id in local_ids:
                    raise ValueError(
                        f"duplicate vendor_id {mapping.vendor_id!r} in vendor {vendor_key!r}"
                    )
                local_ids.add(mapping.vendor_id)
                canon_key = (mapping.kind, mapping.canonical_id, mapping.tenor)
                if canon_key in local_canonical:
                    tenor = f" tenor {mapping.tenor}" if mapping.tenor else ""
                    raise ValueError(
                        f"duplicate canonical mapping {mapping.canonical_id}{tenor} "
                        f"in vendor {vendor_key!r}"
                    )
                local_canonical.add(canon_key)
        return self

    def iter_series(self) -> Iterator[tuple[str, SeriesMapping]]:
        for vendor_key, block in self.vendors.items():
            for mapping in block.series:
                yield vendor_key, mapping

    @property
    def series_count(self) -> int:
        return sum(len(block.series) for block in self.vendors.values())

    def series_for(self, vendor_key: str) -> list[SeriesMapping]:
        try:
            return list(self.vendors[vendor_key].series)
        except KeyError as exc:
            raise RegistryError(f"vendor {vendor_key!r} is not in the registry") from exc


def default_sources_path() -> Path:
    """Resolve `sources.yaml`: env override, then walk up from this package."""
    override = os.environ.get("RISKAI_SOURCES_YAML")
    if override:
        return Path(override)
    here = Path(__file__).resolve()
    for parent in here.parents:
        candidate = parent / "sources.yaml"
        if candidate.is_file():
            return candidate
    cwd_candidate = Path.cwd() / "sources.yaml"
    if cwd_candidate.is_file():
        return cwd_candidate
    raise RegistryError(
        "sources.yaml not found; set RISKAI_SOURCES_YAML or run from the data/ package"
    )


def load_sources_registry(path: str | Path | None = None) -> SourcesRegistry:
    """Load and validate the declarative vendor → canonical registry."""
    yaml_path = Path(path) if path is not None else default_sources_path()
    if not yaml_path.is_file():
        raise RegistryError(f"sources registry not found: {yaml_path}")
    try:
        raw = yaml.safe_load(yaml_path.read_text(encoding="utf-8"))
    except yaml.YAMLError as exc:
        raise RegistryError(f"invalid YAML in {yaml_path}: {exc}") from exc
    if not isinstance(raw, dict):
        raise RegistryError(f"{yaml_path} must contain a mapping at the top level")
    try:
        return SourcesRegistry.model_validate(raw)
    except ValidationError as exc:
        raise RegistryError(f"invalid sources registry {yaml_path}: {exc}") from exc


def _is_curve_id(canonical_id: str) -> bool:
    return bool(
        SWAP_ID_RE.fullmatch(canonical_id)
        or GOV_ID_RE.fullmatch(canonical_id)
        or ISSUER_ID_RE.fullmatch(canonical_id)
        or RATING_ID_RE.fullmatch(canonical_id)
    )
