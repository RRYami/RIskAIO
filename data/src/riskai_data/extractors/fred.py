"""FRED / ALFRED observations extractor.

Fetches ``/fred/series/observations`` JSON as-of a ``data_vintage`` date,
passing ALFRED ``realtime_start`` / ``realtime_end`` parameters. Values stay
TEXT so FRED missing markers (``'.'``) survive the Bronze load.
"""

from __future__ import annotations

import json
import os
from collections.abc import Callable, Mapping, Sequence
from datetime import UTC, date, datetime
from typing import Any

from riskai_data.extractors.base import RawRecord
from riskai_data.extractors.http import HttpTransport, HttpTransportError, redact_api_key
from riskai_data.registry import SeriesMapping

DEFAULT_FRED_BASE_URL = "https://api.stlouisfed.org/fred/series/observations"
FRED_API_KEY_ENV = "FRED_API_KEY"


class FredExtractorError(RuntimeError):
    """Base error for FRED extraction failures."""


class MissingFredAPIKeyError(FredExtractorError):
    """Raised only when a FRED fetch is invoked without an API key."""


class FredAPIError(FredExtractorError):
    """Raised on FRED HTTP, JSON, or payload-shape errors."""


class FredExtractor:
    """Thin FRED/ALFRED extractor implementing the ``Extractor`` protocol."""

    def __init__(
        self,
        api_key: str | None = None,
        *,
        base_url: str = DEFAULT_FRED_BASE_URL,
        timeout: float = 30.0,
        max_retries: int = 3,
        backoff_seconds: float = 0.5,
        fetcher: Callable[..., Any] | None = None,
        http_client: Any | None = None,
        transport: Any | None = None,
        clock: Callable[[], datetime] | None = None,
        use_realtime: bool = True,
    ) -> None:
        if transport is not None and fetcher is None and http_client is None:
            if callable(transport) and not hasattr(transport, "get"):
                fetcher = transport
            else:
                http_client = transport
        self._api_key = api_key
        self._base_url = base_url
        self._transport = HttpTransport(
            timeout=timeout,
            max_retries=max_retries,
            backoff_seconds=backoff_seconds,
            http_client=http_client,
            fetcher=fetcher,
        )
        self._clock = clock or (lambda: datetime.now(UTC))
        self._use_realtime = use_realtime

    @property
    def source(self) -> str:
        return "FRED"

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
            raise FredExtractorError(
                f"start_date {start_date.isoformat()} is after end_date {end_date.isoformat()}"
            )
        api_key = self._resolve_api_key()
        vintage = _parse_iso_date(data_vintage, field="data_vintage")
        vintage_text = vintage.isoformat()
        ingested_at = _ensure_utc(self._clock())

        records: list[RawRecord] = []
        for spec in series_specs:
            params = {
                "series_id": spec.vendor_id,
                "api_key": api_key,
                "file_type": "json",
                "observation_start": start_date.isoformat(),
                "observation_end": end_date.isoformat(),
            }
            if self._use_realtime:
                params["realtime_start"] = vintage_text
                params["realtime_end"] = vintage_text

            transport_failure: FredAPIError | None = None
            try:
                body = self._transport.get(
                    self._base_url,
                    params=params,
                    headers={"Accept": "application/json"},
                )
            except HttpTransportError as exc:
                transport_failure = FredAPIError(
                    redact_api_key(
                        f"FRED request failed for {spec.vendor_id}: {exc}",
                        api_key,
                    )
                )
            if transport_failure is not None:
                raise transport_failure from None

            payload = _parse_json_object(body, spec.vendor_id, api_key=api_key)
            observations = payload.get("observations")
            if not isinstance(observations, list):
                raise FredAPIError(
                    f"FRED response for {spec.vendor_id} has no observations list"
                )

            response_meta = {
                key: value
                for key, value in payload.items()
                if key != "observations"
            }
            for observation in observations:
                if not isinstance(observation, Mapping):
                    raise FredAPIError(
                        f"FRED observation for {spec.vendor_id} is not an object"
                    )
                obs_date_value = observation.get("date")
                if obs_date_value is None:
                    raise FredAPIError(
                        f"FRED observation for {spec.vendor_id} is missing date"
                    )
                obs_date = _parse_iso_date(str(obs_date_value), field="observation date")
                raw_value = observation.get("value")
                value_text = None if raw_value is None else str(raw_value)
                realtime_start_raw = observation.get(
                    "realtime_start", payload.get("realtime_start", vintage_text)
                )
                realtime_end_raw = observation.get(
                    "realtime_end", payload.get("realtime_end", vintage_text)
                )
                realtime_start = (
                    _parse_iso_date(str(realtime_start_raw), field="realtime_start")
                    if realtime_start_raw is not None
                    else None
                )
                realtime_end = (
                    _parse_iso_date(str(realtime_end_raw), field="realtime_end")
                    if realtime_end_raw is not None
                    else None
                )
                record_payload: dict[str, Any] = dict(observation)
                record_payload.update(
                    {
                        "vendor_id": spec.vendor_id,
                        "canonical_id": spec.canonical_id,
                        "kind": spec.kind,
                        "response_meta": response_meta,
                    }
                )
                if spec.tenor is not None:
                    record_payload["tenor"] = spec.tenor
                if spec.currency is not None:
                    record_payload["currency"] = spec.currency
                if spec.dataset is not None:
                    record_payload["dataset"] = spec.dataset

                records.append(
                    RawRecord(
                        source=self.source,
                        data_vintage=vintage_text,
                        ingested_at=ingested_at,
                        obs_date=obs_date,
                        vendor_id=spec.vendor_id,
                        value=value_text,
                        realtime_start=realtime_start,
                        realtime_end=realtime_end,
                        payload=record_payload,
                    )
                )
        return records

    def _resolve_api_key(self) -> str:
        api_key = self._api_key if self._api_key is not None else os.environ.get(FRED_API_KEY_ENV)
        if api_key is None or not str(api_key).strip():
            raise MissingFredAPIKeyError(
                "FRED_API_KEY is required for live FRED/ALFRED extraction; "
                "pass api_key or set the FRED_API_KEY environment variable"
            )
        return str(api_key).strip()


def _parse_json_object(
    body: bytes, vendor_id: str, *, api_key: str | None = None
) -> dict[str, Any]:
    decode_failure: FredAPIError | None = None
    try:
        payload = json.loads(body.decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        decode_failure = FredAPIError(
            redact_api_key(
                f"invalid FRED JSON response for {vendor_id}: {exc}", api_key
            )
        )
    if decode_failure is not None:
        raise decode_failure from None
    if not isinstance(payload, dict):
        raise FredAPIError(f"FRED response for {vendor_id} must be a JSON object")
    if "error_message" in payload or "error_code" in payload:
        message = payload.get("error_message") or payload.get("error_code")
        raise FredAPIError(
            redact_api_key(f"FRED API error for {vendor_id}: {message}", api_key)
        )
    return payload


def _parse_iso_date(value: str, *, field: str) -> date:
    try:
        return date.fromisoformat(str(value).strip())
    except ValueError as exc:
        raise FredExtractorError(f"{field} must be ISO YYYY-MM-DD, got {value!r}") from exc


def _ensure_utc(value: datetime) -> datetime:
    if value.tzinfo is None:
        return value.replace(tzinfo=UTC)
    return value.astimezone(UTC)
