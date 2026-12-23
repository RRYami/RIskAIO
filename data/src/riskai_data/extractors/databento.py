"""Databento Historical daily OHLCV extractor.

Fetches `ohlcv-1d` bars from the Databento Historical HTTP API using only the
Python standard library and stamps Bronze metadata (`RawRecord`). Prices and
timestamps are parsed with exact Decimal arithmetic so NUMERIC values never
round-trip through float64.
"""

from __future__ import annotations

import base64
import inspect
import json
import os
import re
import time
from collections.abc import Callable, Mapping, Sequence
from dataclasses import dataclass, field
from datetime import UTC, date, datetime, timedelta
from decimal import Decimal, InvalidOperation
from typing import Any
from urllib import error, parse, request

from riskai_data.extractors.base import RawRecord
from riskai_data.registry import SeriesMapping

SOURCE = "DATABENTO"
DATABENTO_TIMESERIES_URL = "https://hist.databento.com/v0/timeseries.get_range"
DATABENTO_SCHEMA = "ohlcv-1d"
DATABENTO_DATASET_DEFAULT = "EQUS.SUMMARY"
NANODOLLAR_SCALE = Decimal("1000000000")
UNDEF_PRICE = 9223372036854775807
MAX_RETRIES = 3
RETRY_BASE_DELAY_SECONDS = 0.5


@dataclass(frozen=True, slots=True)
class DatabentoRequest:
    """One HTTP request handed to an injectable transport callable."""

    url: str
    params: Mapping[str, str] = field(default_factory=dict)
    headers: Mapping[str, str] = field(default_factory=dict)
    method: str = "GET"

    @property
    def full_url(self) -> str:
        query = parse.urlencode(self.params)
        return f"{self.url}?{query}" if query else self.url


@dataclass(frozen=True, slots=True)
class DatabentoResponse:
    """Minimal HTTP response shape accepted from a transport callable."""

    status_code: int
    body: bytes | str = b""


DatabentoTransport = Callable[..., Any]


def _now_utc() -> datetime:
    return datetime.now(UTC)


class DatabentoExtractor:
    """Databento Historical extractor for daily OHLCV bars."""

    def __init__(
        self,
        api_key: str | None = None,
        *,
        transport: DatabentoTransport | None = None,
        http_transport: DatabentoTransport | None = None,
        base_url: str = DATABENTO_TIMESERIES_URL,
        endpoint_url: str | None = None,
        timeout: float = 30.0,
        now: Callable[[], datetime] | None = None,
        sleep: Callable[[float], None] = time.sleep,
    ) -> None:
        if transport is not None and http_transport is not None:
            raise ValueError("pass only one of transport or http_transport")
        self.api_key = api_key
        self.transport = transport if transport is not None else http_transport
        self.base_url = endpoint_url or base_url
        self.timeout = timeout
        self._now = now or _now_utc
        self._sleep = sleep

    @property
    def source(self) -> str:
        return SOURCE

    def fetch(
        self,
        series_specs: Sequence[SeriesMapping],
        start_date: date,
        end_date: date,
        data_vintage: str,
    ) -> list[RawRecord]:
        specs_by_dataset: dict[str, list[SeriesMapping]] = {}
        for spec in series_specs:
            dataset = spec.dataset or DATABENTO_DATASET_DEFAULT
            specs_by_dataset.setdefault(dataset, []).append(spec)

        if not specs_by_dataset:
            return []

        ingested_at = self._now()
        if ingested_at.tzinfo is None:
            ingested_at = ingested_at.replace(tzinfo=UTC)
        else:
            ingested_at = ingested_at.astimezone(UTC)

        headers = self._build_headers()
        deduped: dict[tuple[str, str, date, str], RawRecord] = {}
        for dataset, dataset_specs in specs_by_dataset.items():
            symbols = [spec.vendor_id for spec in dataset_specs]
            params = {
                "dataset": dataset,
                "symbols": ",".join(symbols),
                "map_symbols": "true",
                "schema": DATABENTO_SCHEMA,
                "stype_in": "raw_symbol",
                "encoding": "json",
                "pretty_px": "true",
                "pretty_ts": "true",
                "start": start_date.isoformat(),
                "end": (end_date + timedelta(days=1)).isoformat(),
            }
            records = self._request_records(params, headers)
            specs_by_symbol = {spec.vendor_id: spec for spec in dataset_specs}
            for raw in records:
                record = self._parse_record(
                    raw,
                    dataset=dataset,
                    specs_by_symbol=specs_by_symbol,
                    data_vintage=data_vintage,
                    ingested_at=ingested_at,
                )
                if record is None:
                    continue
                symbol = str(record.payload["symbol"])
                record_dataset = str(record.payload.get("dataset") or dataset)
                key = (symbol, record_dataset, record.obs_date, record.data_vintage)
                deduped[key] = record
        return list(deduped.values())

    def _resolved_api_key(self) -> str | None:
        key = self.api_key if self.api_key is not None else os.environ.get("DATABENTO_API_KEY")
        if key is None:
            return None
        stripped = key.strip()
        return stripped or None

    def _build_headers(self) -> dict[str, str]:
        headers = {"Accept": "application/json, application/x-ndjson"}
        key = self._resolved_api_key()
        if key is not None:
            token = base64.b64encode(f"{key}:".encode()).decode("ascii")
            headers["Authorization"] = f"Basic {token}"
        return headers

    def _request_records(
        self,
        params: Mapping[str, str],
        headers: Mapping[str, str],
    ) -> list[Mapping[str, Any]]:
        transport = self.transport
        if transport is None:
            key = self._resolved_api_key()
            if key is None:
                raise RuntimeError(
                    "DATABENTO_API_KEY is required for live Databento Historical HTTP requests"
                )
            transport = self._live_transport

        result = self._invoke_with_retry(transport, params, headers)
        status, body, direct = _interpret_transport_result(result)
        if direct is not None:
            return direct
        if status == 422:
            text = _body_text(body)
            if _is_end_after_available(text) and "end" in params:
                retry_params = {key: value for key, value in params.items() if key != "end"}
                result = self._invoke_with_retry(transport, retry_params, headers)
                status, body, direct = _interpret_transport_result(result)
                if direct is not None:
                    return direct
                if status == 422 and _is_start_after_available(_body_text(body)):
                    return []
        assert status is not None
        return _records_from_body(status, body)

    def _invoke_with_retry(
        self,
        transport: DatabentoTransport,
        params: Mapping[str, str],
        headers: Mapping[str, str],
    ) -> Any:
        attempts = MAX_RETRIES + 1
        delay = RETRY_BASE_DELAY_SECONDS
        for attempt in range(attempts):
            try:
                result = self._invoke_transport(transport, self.base_url, params, headers)
            except error.URLError as exc:
                if attempt + 1 >= attempts:
                    raise RuntimeError(f"Databento request failed: {exc}") from exc
                self._sleep(delay)
                delay *= 2
                continue
            status = _result_status(result)
            if status is not None and _is_transient_status(status):
                if attempt + 1 >= attempts:
                    return result
                self._sleep(delay)
                delay *= 2
                continue
            return result
        raise AssertionError("unreachable")

    def _live_transport(
        self,
        url: str,
        params: Mapping[str, str],
        headers: Mapping[str, str],
    ) -> DatabentoResponse:
        full_url = f"{url}?{parse.urlencode(params)}" if params else url
        req = request.Request(full_url, headers=dict(headers), method="GET")
        try:
            with request.urlopen(req, timeout=self.timeout) as response:
                status = getattr(response, "status", None)
                if status is None:
                    getcode = getattr(response, "getcode", None)
                    status = getcode() if callable(getcode) else 200
                return DatabentoResponse(int(status or 200), response.read())
        except error.HTTPError as exc:
            try:
                body = exc.read()
            except Exception:
                body = b""
            return DatabentoResponse(int(exc.code), body)

    @staticmethod
    def _invoke_transport(
        transport: DatabentoTransport,
        url: str,
        params: Mapping[str, str],
        headers: Mapping[str, str],
    ) -> Any:
        try:
            signature = inspect.signature(transport)
        except (TypeError, ValueError):
            return transport(url, params, headers)
        positional = [
            parameter
            for parameter in signature.parameters.values()
            if parameter.kind
            in (
                inspect.Parameter.POSITIONAL_ONLY,
                inspect.Parameter.POSITIONAL_OR_KEYWORD,
            )
        ]
        has_varargs = any(
            parameter.kind == inspect.Parameter.VAR_POSITIONAL
            for parameter in signature.parameters.values()
        )
        if has_varargs or len(positional) >= 3:
            return transport(url, params, headers)
        if len(positional) == 2:
            return transport(url, params)
        if len(positional) == 1:
            return transport(DatabentoRequest(url=url, params=params, headers=headers))
        return transport()

    @staticmethod
    def _parse_record(
        raw: Mapping[str, Any],
        *,
        dataset: str,
        specs_by_symbol: Mapping[str, SeriesMapping],
        data_vintage: str,
        ingested_at: datetime,
    ) -> RawRecord | None:
        symbol_value = raw.get("symbol")
        if symbol_value is None:
            symbol_value = raw.get("raw_symbol")
        if symbol_value is None:
            raise ValueError(f"Databento record missing symbol: {dict(raw)!r}")
        symbol = str(symbol_value)
        spec = specs_by_symbol.get(symbol)
        if spec is None:
            return None

        raw_ts = _extract_ts_event(raw)
        obs_date = _event_date(raw_ts)
        open_price = _parse_price(raw.get("open"))
        high_price = _parse_price(raw.get("high"))
        low_price = _parse_price(raw.get("low"))
        close_price = _parse_price(raw.get("close"))
        volume = _parse_volume(raw.get("volume"))

        header = raw.get("hd")
        header_map = header if isinstance(header, Mapping) else {}
        record_dataset = str(raw.get("dataset") or spec.dataset or dataset)
        payload: dict[str, Any] = {
            "dataset": record_dataset,
            "symbol": symbol,
            "canonical_id": spec.canonical_id,
            "currency": spec.currency,
            "open": _decimal_text(open_price),
            "high": _decimal_text(high_price),
            "low": _decimal_text(low_price),
            "close": _decimal_text(close_price),
            "volume": volume,
            "schema": DATABENTO_SCHEMA,
            "ts_event": _json_scalar(raw_ts),
            "rtype": _json_scalar(raw.get("rtype", header_map.get("rtype"))),
            "publisher_id": _json_scalar(
                raw.get("publisher_id", header_map.get("publisher_id"))
            ),
            "instrument_id": _json_scalar(
                raw.get("instrument_id", header_map.get("instrument_id"))
            ),
        }
        raw_symbol = raw.get("raw_symbol")
        if raw_symbol is not None:
            payload["raw_symbol"] = str(raw_symbol)
        if header_map:
            payload["hd"] = {
                str(key): _json_scalar(value)
                for key, value in header_map.items()
                if _is_json_scalar(value)
            }

        return RawRecord(
            source=SOURCE,
            data_vintage=str(data_vintage),
            ingested_at=ingested_at,
            obs_date=obs_date,
            vendor_id=symbol,
            payload=payload,
        )


def _is_transient_status(status: int) -> bool:
    return status == 429 or 500 <= status <= 599


def _result_status(result: Any) -> int | None:
    if isinstance(result, DatabentoResponse):
        return int(result.status_code)
    if isinstance(result, tuple) and len(result) == 2 and isinstance(result[0], int):
        return int(result[0])
    if isinstance(result, Mapping):
        if not _looks_like_response(result):
            return None
        return int(result.get("status_code", result.get("status", 200)))
    if isinstance(result, (str, bytes, bytearray, list)):
        return None
    status = getattr(result, "status_code", None)
    if status is None:
        status = getattr(result, "status", None)
    if status is not None and not callable(status):
        return int(status)
    getcode = getattr(result, "getcode", None)
    if callable(getcode):
        code = getcode()
        if code is not None:
            return int(code)
    return None


def _interpret_transport_result(
    result: Any,
) -> tuple[int | None, Any, list[Mapping[str, Any]] | None]:
    if isinstance(result, Mapping) and _looks_like_response(result):
        status, body = _coerce_response(result)
        return status, body, None
    if isinstance(result, list) and all(isinstance(item, Mapping) for item in result):
        return None, None, [dict(item) for item in result]
    status, body = _coerce_response(result)
    return status, body, None


def _is_end_after_available(text: str) -> bool:
    lowered = text.lower()
    return (
        "data_end_after_available_end" in lowered
        or "available end" in lowered
        or ("after_available_end" in lowered and "start" not in lowered)
    )


def _is_start_after_available(text: str) -> bool:
    lowered = text.lower()
    return (
        "data_start_after_available_end" in lowered
        or "start_after_available_end" in lowered
        or "start after available" in lowered
        or ("available end" in lowered and "start" in lowered)
        or ("available_end" in lowered and "start" in lowered)
    )


def _looks_like_response(value: Mapping[str, Any]) -> bool:
    return any(
        key in value
        for key in ("status_code", "status", "body", "read", "getcode")
    )


def _coerce_response(result: Any) -> tuple[int, bytes | str]:
    if isinstance(result, DatabentoResponse):
        return int(result.status_code), result.body
    if isinstance(result, tuple) and len(result) == 2 and isinstance(result[0], int):
        status, body = result
        return int(status), body
    if isinstance(result, (str, bytes, bytearray)):
        return 200, bytes(result) if isinstance(result, bytearray) else result
    if isinstance(result, Mapping):
        if "status_code" in result or "status" in result:
            status = int(result.get("status_code", result.get("status", 200)))
            body = result.get("body", b"")
            return status, body
        return 200, result  # type: ignore[return-value]
    status = getattr(result, "status_code", None)
    if status is None:
        status = getattr(result, "status", None)
    if status is None:
        getcode = getattr(result, "getcode", None)
        status = getcode() if callable(getcode) else 200
    body = getattr(result, "body", None)
    if body is None:
        reader = getattr(result, "read", None)
        body = reader() if callable(reader) else b""
    return int(status), body


def _records_from_body(status: int, body: Any) -> list[Mapping[str, Any]]:
    if status == 204:
        return []
    if status < 200 or status >= 300:
        text = _body_text(body)
        detail = text[:500] if text else ""
        suffix = f": {detail}" if detail else ""
        raise RuntimeError(f"Databento HTTP request failed with status {status}{suffix}")
    if isinstance(body, Mapping):
        return [body]
    if isinstance(body, list):
        return [item for item in body if isinstance(item, Mapping)]
    text = _body_text(body).strip()
    if not text:
        return []
    try:
        parsed = json.loads(text, parse_float=Decimal)
    except json.JSONDecodeError:
        records: list[Mapping[str, Any]] = []
        for line_number, line in enumerate(text.splitlines(), start=1):
            stripped = line.strip()
            if not stripped:
                continue
            try:
                item = json.loads(stripped, parse_float=Decimal)
            except json.JSONDecodeError as exc:
                raise RuntimeError(
                    f"Invalid Databento JSON on line {line_number}: {exc}"
                ) from exc
            if isinstance(item, Mapping):
                records.append(item)
            elif isinstance(item, list):
                records.extend(entry for entry in item if isinstance(entry, Mapping))
            else:
                raise RuntimeError(
                    f"Invalid Databento record on line {line_number}: expected object"
                ) from None
        return records
    if parsed is None:
        return []
    if isinstance(parsed, Mapping):
        return [parsed]
    if isinstance(parsed, list):
        return [item for item in parsed if isinstance(item, Mapping)]
    raise RuntimeError("Invalid Databento JSON response: expected object or array")


def _body_text(body: Any) -> str:
    if body is None:
        return ""
    if isinstance(body, str):
        return body
    if isinstance(body, (bytes, bytearray, memoryview)):
        return bytes(body).decode("utf-8", errors="replace")
    if isinstance(body, Mapping):
        return json.dumps(body, default=str)
    if isinstance(body, list):
        return json.dumps(body, default=str)
    return str(body)


def _extract_ts_event(raw: Mapping[str, Any]) -> Any:
    ts_event = raw.get("ts_event")
    if ts_event is None:
        ts_event = raw.get("hd.ts_event")
    if ts_event is None:
        header = raw.get("hd")
        if isinstance(header, Mapping):
            ts_event = header.get("ts_event")
    if ts_event is None:
        raise ValueError("Databento record missing ts_event / hd.ts_event")
    return ts_event


def _event_date(value: Any) -> date:
    if isinstance(value, bool):
        raise ValueError(f"Invalid Databento ts_event: {value!r}")
    if isinstance(value, int):
        return _date_from_nanoseconds(value)
    if isinstance(value, Decimal):
        return _date_from_nanoseconds(int(value))
    if isinstance(value, str):
        text = value.strip()
        if not text:
            raise ValueError("Empty Databento ts_event")
        if re.fullmatch(r"-?\d+", text):
            return _date_from_nanoseconds(int(text))
        normalized = text.replace("Z", "+00:00")
        try:
            parsed_dt = datetime.fromisoformat(normalized)
        except ValueError:
            match = re.match(
                r"^(\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2})\.(\d+)(.*)$",
                normalized,
            )
            if match is None:
                try:
                    return date.fromisoformat(text[:10])
                except ValueError as exc:
                    raise ValueError(f"Invalid Databento ts_event: {value!r}") from exc
            fraction = (match.group(2) + "000000")[:6]
            parsed_dt = datetime.fromisoformat(
                f"{match.group(1)}.{fraction}{match.group(3)}"
            )
        if parsed_dt.tzinfo is None:
            parsed_dt = parsed_dt.replace(tzinfo=UTC)
        else:
            parsed_dt = parsed_dt.astimezone(UTC)
        return parsed_dt.date()
    raise ValueError(f"Invalid Databento ts_event: {value!r}")


def _date_from_nanoseconds(value: int) -> date:
    seconds = value // 1_000_000_000
    return datetime.fromtimestamp(seconds, tz=UTC).date()


def _parse_price(value: Any) -> Decimal | None:
    if value is None:
        return None
    if isinstance(value, bool):
        raise ValueError(f"Invalid Databento price: {value!r}")
    if isinstance(value, int):
        if value == UNDEF_PRICE:
            return None
        return Decimal(value) / NANODOLLAR_SCALE
    if isinstance(value, Decimal):
        if value == UNDEF_PRICE:
            return None
        if not value.is_finite():
            return None
        return value
    if isinstance(value, str):
        stripped = value.strip()
        if not stripped:
            return None
        try:
            parsed = Decimal(stripped)
        except InvalidOperation as exc:
            raise ValueError(f"Invalid Databento price: {value!r}") from exc
        if not parsed.is_finite():
            return None
        return parsed
    if isinstance(value, float):
        raise ValueError(
            f"Float Databento price is not allowed (exact decimal required): {value!r}"
        )
    raise ValueError(f"Invalid Databento price: {value!r}")


def _parse_volume(value: Any) -> int | None:
    if value is None:
        return None
    if isinstance(value, bool):
        raise ValueError(f"Invalid Databento volume: {value!r}")
    if isinstance(value, int):
        return value
    if isinstance(value, Decimal):
        integral = value.to_integral_value()
        if value != integral:
            raise ValueError(f"Non-integral Databento volume: {value!r}")
        return int(integral)
    if isinstance(value, str):
        stripped = value.strip()
        if not stripped:
            return None
        return int(stripped)
    raise ValueError(f"Invalid Databento volume: {value!r}")


def _decimal_text(value: Decimal | None) -> str | None:
    if value is None:
        return None
    return format(value, "f")


def _json_scalar(value: Any) -> Any:
    if isinstance(value, Decimal):
        return format(value, "f")
    if value is None or isinstance(value, (str, int, bool)):
        return value
    return str(value)


def _is_json_scalar(value: Any) -> bool:
    return value is None or isinstance(value, (str, int, bool, Decimal))
