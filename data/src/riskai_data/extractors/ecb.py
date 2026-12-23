"""ECB Data Portal SDMX REST extractor.

Fetches ``/service/data/{flow}/{key}`` for yield-curve (``YC``) and FX
(``EXR``) series. Supports CSV (default) and SDMX-JSON responses; no API key
is required. Values stay TEXT and full vendor metadata is preserved in
``RawRecord.payload``.
"""

from __future__ import annotations

import csv
import io
import json
from collections.abc import Callable, Mapping, Sequence
from datetime import UTC, date, datetime
from typing import Any

from riskai_data.extractors.base import RawRecord
from riskai_data.extractors.http import HttpTransport, HttpTransportError
from riskai_data.registry import SeriesMapping

DEFAULT_ECB_BASE_URL = "https://data-api.ecb.europa.eu/service/data"
CSV_FORMATS = {"csv", "csvdata"}
JSON_FORMATS = {"json", "jsondata", "sdmx-json", "sdmx_json"}


class EcbExtractorError(RuntimeError):
    """Base error for ECB extraction failures."""


class EcbAPIError(EcbExtractorError):
    """Raised on ECB HTTP, payload, or parsing errors."""


class EcbExtractor:
    """Thin ECB Data Portal extractor implementing the ``Extractor`` protocol."""

    def __init__(
        self,
        *,
        base_url: str = DEFAULT_ECB_BASE_URL,
        format: str = "csvdata",
        timeout: float = 30.0,
        max_retries: int = 3,
        backoff_seconds: float = 0.5,
        fetcher: Callable[..., Any] | None = None,
        http_client: Any | None = None,
        transport: Any | None = None,
        clock: Callable[[], datetime] | None = None,
    ) -> None:
        if transport is not None and fetcher is None and http_client is None:
            if callable(transport) and not hasattr(transport, "get"):
                fetcher = transport
            else:
                http_client = transport
        normalized = format.lower().strip()
        if normalized in CSV_FORMATS:
            self._parse_format = "csv"
            self._request_format = "csvdata"
        elif normalized in JSON_FORMATS:
            self._parse_format = "json"
            self._request_format = "sdmx-json" if normalized == "sdmx-json" else "jsondata"
        else:
            raise ValueError(
                f"unsupported ECB format {format!r}; expected one of "
                f"{sorted(CSV_FORMATS | JSON_FORMATS)}"
            )
        self._base_url = base_url.rstrip("/")
        self._transport = HttpTransport(
            timeout=timeout,
            max_retries=max_retries,
            backoff_seconds=backoff_seconds,
            http_client=http_client,
            fetcher=fetcher,
        )
        self._clock = clock or (lambda: datetime.now(UTC))

    @property
    def source(self) -> str:
        return "ECB"

    def fetch(
        self,
        series_specs: Sequence[SeriesMapping],
        start_date: date,
        end_date: date,
        data_vintage: str,
    ) -> list[RawRecord]:
        if not series_specs:
            return []
        if start_date > end_date:
            raise EcbExtractorError(
                f"start_date {start_date.isoformat()} is after end_date {end_date.isoformat()}"
            )
        vintage = _parse_iso_date(data_vintage, field="data_vintage")
        vintage_text = vintage.isoformat()
        ingested_at = _ensure_utc(self._clock())
        records: list[RawRecord] = []

        for spec in series_specs:
            dataflow, series_key = parse_ecb_series_key(spec.vendor_id)
            url = f"{self._base_url}/{dataflow}/{series_key}"
            params = {
                "startPeriod": start_date.isoformat(),
                "endPeriod": end_date.isoformat(),
                "format": self._request_format,
            }
            accept = "text/csv" if self._parse_format == "csv" else "application/json"
            try:
                body = self._transport.get(
                    url, params=params, headers={"Accept": accept}
                )
            except HttpTransportError as exc:
                if exc.status_code == 404:
                    continue
                raise EcbAPIError(
                    f"ECB request failed for {spec.vendor_id}: {exc}"
                ) from None

            if self._parse_format == "csv":
                rows = _parse_csv_body(body, spec.vendor_id)
            else:
                rows = _parse_sdmx_json_body(body, spec.vendor_id)

            for obs_date_text, value_text, row_payload in rows:
                obs_date = _parse_iso_date(obs_date_text, field="TIME_PERIOD")
                payload: dict[str, Any] = dict(row_payload)
                payload.update(
                    {
                        "vendor_id": spec.vendor_id,
                        "series_key": spec.vendor_id,
                        "dataflow": dataflow,
                        "canonical_id": spec.canonical_id,
                        "kind": spec.kind,
                    }
                )
                if spec.tenor is not None:
                    payload["tenor"] = spec.tenor
                if spec.currency is not None:
                    payload["currency"] = spec.currency
                if spec.dataset is not None:
                    payload["dataset"] = spec.dataset
                records.append(
                    RawRecord(
                        source=self.source,
                        data_vintage=vintage_text,
                        ingested_at=ingested_at,
                        obs_date=obs_date,
                        vendor_id=spec.vendor_id,
                        value=value_text,
                        payload=payload,
                    )
                )
        return records


def parse_ecb_series_key(series_key: str) -> tuple[str, str]:
    """Split ``FLOW.KEY...`` into ``(dataflow, series_key_without_flow)``."""
    stripped = series_key.strip()
    if "." not in stripped:
        raise EcbExtractorError(
            f"ECB series key {series_key!r} must start with a dataflow (FLOW.KEY...)"
        )
    dataflow, rest = stripped.split(".", 1)
    if not dataflow or not rest:
        raise EcbExtractorError(
            f"ECB series key {series_key!r} must start with a dataflow (FLOW.KEY...)"
        )
    return dataflow, rest


def _parse_csv_body(body: bytes, vendor_id: str) -> list[tuple[str, str | None, dict[str, Any]]]:
    try:
        text = body.decode("utf-8-sig")
    except UnicodeDecodeError as exc:
        raise EcbAPIError(f"invalid ECB CSV body for {vendor_id}: {exc}") from exc
    if not text.strip():
        return []
    reader = csv.DictReader(io.StringIO(text))
    if reader.fieldnames is None:
        raise EcbAPIError(f"ECB CSV response for {vendor_id} has no header")
    reader.fieldnames = [name.strip() for name in reader.fieldnames]
    fields = set(reader.fieldnames)
    if "TIME_PERIOD" not in fields or "OBS_VALUE" not in fields:
        raise EcbAPIError(
            f"ECB CSV response for {vendor_id} needs TIME_PERIOD and OBS_VALUE columns"
        )
    rows: list[tuple[str, str | None, dict[str, Any]]] = []
    for row in reader:
        time_period = (row.get("TIME_PERIOD") or "").strip()
        if not time_period:
            raise EcbAPIError(f"ECB CSV row for {vendor_id} is missing TIME_PERIOD")
        raw_value = row.get("OBS_VALUE")
        value_text = None if raw_value is None else str(raw_value).strip()
        if value_text == "":
            value_text = None
        rows.append((time_period, value_text, dict(row)))
    return rows


def _parse_sdmx_json_body(
    body: bytes, vendor_id: str
) -> list[tuple[str, str | None, dict[str, Any]]]:
    try:
        text = body.decode("utf-8")
    except UnicodeDecodeError as exc:
        raise EcbAPIError(f"invalid ECB JSON response for {vendor_id}: {exc}") from exc
    if not text.strip():
        return []
    try:
        payload = json.loads(text)
    except json.JSONDecodeError as exc:
        raise EcbAPIError(f"invalid ECB JSON response for {vendor_id}: {exc}") from exc
    if not isinstance(payload, dict):
        raise EcbAPIError(f"ECB JSON response for {vendor_id} must be an object")
    datasets = payload.get("dataSets")
    structure = payload.get("structure")
    if not isinstance(datasets, list) or not isinstance(structure, Mapping):
        raise EcbAPIError(
            f"ECB SDMX-JSON response for {vendor_id} is missing dataSets/structure"
        )
    dimensions = structure.get("dimensions", {})
    if not isinstance(dimensions, Mapping):
        raise EcbAPIError(f"ECB SDMX-JSON response for {vendor_id} has invalid dimensions")
    observation_dims = dimensions.get("observation", [])
    series_dims = dimensions.get("series", [])
    time_dim = next(
        (
            dim
            for dim in observation_dims
            if isinstance(dim, Mapping) and dim.get("id") == "TIME_PERIOD"
        ),
        None,
    )
    if time_dim is None:
        raise EcbAPIError(
            f"ECB SDMX-JSON response for {vendor_id} has no TIME_PERIOD dimension"
        )
    time_values = [
        str(value.get("id", value.get("start", "")))
        for value in time_dim.get("values", [])
        if isinstance(value, Mapping)
    ]
    header = payload.get("header", {})
    rows: list[tuple[str, str | None, dict[str, Any]]] = []
    for dataset in datasets:
        if not isinstance(dataset, Mapping):
            continue
        series_map = dataset.get("series", {})
        if not isinstance(series_map, Mapping):
            continue
        for series_index, series_obj in series_map.items():
            if not isinstance(series_obj, Mapping):
                continue
            dims_meta: dict[str, Any] = {}
            index_parts = str(series_index).split(":")
            for dim, raw_index in zip(series_dims, index_parts, strict=False):
                if not isinstance(dim, Mapping):
                    continue
                try:
                    idx = int(raw_index)
                except ValueError:
                    continue
                values = dim.get("values", [])
                if isinstance(values, list) and 0 <= idx < len(values):
                    value = values[idx]
                    if isinstance(value, Mapping):
                        dims_meta[str(dim.get("id", "DIMENSION"))] = value.get(
                            "id", value.get("name")
                        )
            observations = series_obj.get("observations", {})
            if not isinstance(observations, Mapping):
                continue
            for obs_index, obs_values in observations.items():
                try:
                    idx = int(obs_index)
                except ValueError as exc:
                    raise EcbAPIError(
                        f"invalid ECB observation index {obs_index!r} for {vendor_id}"
                    ) from exc
                if idx < 0 or idx >= len(time_values) or not time_values[idx]:
                    raise EcbAPIError(
                        f"ECB observation index {idx} outside TIME_PERIOD for {vendor_id}"
                    )
                raw_value: Any = None
                if isinstance(obs_values, list) and obs_values:
                    raw_value = obs_values[0]
                elif isinstance(obs_values, Mapping):
                    raw_value = obs_values.get("value")
                value_text = None if raw_value is None else str(raw_value).strip()
                if value_text == "":
                    value_text = None
                row_meta = {
                    "TIME_PERIOD": time_values[idx],
                    "OBS_VALUE": value_text,
                    "dimensions": dims_meta,
                    "header": header,
                    "series_index": str(series_index),
                }
                rows.append((time_values[idx], value_text, row_meta))
    return rows


def _parse_iso_date(value: str, *, field: str) -> date:
    try:
        return date.fromisoformat(str(value).strip())
    except ValueError as exc:
        raise EcbExtractorError(f"{field} must be ISO YYYY-MM-DD, got {value!r}") from exc


def _ensure_utc(value: datetime) -> datetime:
    if value.tzinfo is None:
        return value.replace(tzinfo=UTC)
    return value.astimezone(UTC)
