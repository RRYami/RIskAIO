from __future__ import annotations

import io
import json
from datetime import UTC, date, datetime
from typing import Any
from urllib.error import HTTPError, URLError

import pytest

from riskai_data.extractors import (
    Extractor,
    FredAPIError,
    FredExtractor,
    MissingFredAPIKeyError,
)
from riskai_data.registry import load_sources_registry

FIXED_NOW = datetime(2026, 12, 23, 12, 30, tzinfo=UTC)


def _fred_payload(series_id: str, observations: list[dict[str, Any]]) -> dict[str, Any]:
    return {
        "realtime_start": "2026-12-22",
        "realtime_end": "2026-12-22",
        "observation_start": "2026-12-20",
        "observation_end": "2026-12-22",
        "series_id": series_id,
        "units": "percent",
        "observations": observations,
    }


def _specs(ids: set[str] | None = None) -> list:
    specs = load_sources_registry().series_for("fred")
    if ids is not None:
        specs = [spec for spec in specs if spec.vendor_id in ids]
    return specs


class FakeResponse:
    def __init__(self, status_code: int, content: bytes) -> None:
        self.status_code = status_code
        self.content = content


class FakeHttpClient:
    def __init__(self, responses: list[FakeResponse]) -> None:
        self.responses = list(responses)
        self.calls: list[dict[str, Any]] = []

    def get(
        self,
        url: str,
        params: dict[str, str] | None = None,
        headers: dict[str, str] | None = None,
        timeout: float | None = None,
    ) -> FakeResponse:
        self.calls.append(
            {"url": url, "params": params, "headers": headers, "timeout": timeout}
        )
        return self.responses.pop(0)


def test_fred_extractor_satisfies_protocol_and_parses_alfred_rows() -> None:
    calls: list[dict[str, Any]] = []

    def fetcher(url: str, params: dict[str, str], headers: dict[str, str]) -> str:
        calls.append({"url": url, "params": params, "headers": headers})
        return json.dumps(
            _fred_payload(
                params["series_id"],
                [
                    {
                        "realtime_start": "2026-12-20",
                        "realtime_end": "2026-12-22",
                        "date": "2026-12-21",
                        "value": "4.25",
                    },
                    {
                        "realtime_start": "2026-12-20",
                        "realtime_end": "2026-12-22",
                        "date": "2026-12-22",
                        "value": ".",
                    },
                ],
            )
        )

    extractor = FredExtractor(
        api_key="test-key",
        fetcher=fetcher,
        clock=lambda: FIXED_NOW,
    )
    assert isinstance(extractor, Extractor)
    assert extractor.source == "FRED"

    specs = _specs({"DGS10"})
    rows = extractor.fetch(
        specs,
        date(2026, 12, 20),
        date(2026, 12, 22),
        "2026-12-22",
    )
    assert len(calls) == 1
    params = calls[0]["params"]
    assert calls[0]["url"].endswith("/fred/series/observations")
    assert params["series_id"] == "DGS10"
    assert params["api_key"] == "test-key"
    assert params["file_type"] == "json"
    assert params["observation_start"] == "2026-12-20"
    assert params["observation_end"] == "2026-12-22"
    assert params["realtime_start"] == "2026-12-22"
    assert params["realtime_end"] == "2026-12-22"

    assert len(rows) == 2
    first, second = rows
    assert first.source == "FRED"
    assert first.data_vintage == "2026-12-22"
    assert first.ingested_at == FIXED_NOW
    assert first.ingested_at.tzinfo is not None
    assert first.obs_date == date(2026, 12, 21)
    assert first.vendor_id == "DGS10"
    assert first.value == "4.25"
    assert first.realtime_start == date(2026, 12, 20)
    assert first.realtime_end == date(2026, 12, 22)
    assert first.payload["canonical_id"] == "GOV:US:USD"
    assert first.payload["tenor"] == "10Y"
    assert first.payload["kind"] == "curve"
    assert first.payload["value"] == "4.25"
    assert first.payload["response_meta"]["units"] == "percent"

    assert second.value == "."
    assert second.obs_date == date(2026, 12, 22)
    assert second.payload["value"] == "."


def test_fred_extractor_filters_requested_series_specs() -> None:
    requested: list[str] = []

    def fetcher(url: str, params: dict[str, str]) -> dict[str, Any]:
        requested.append(params["series_id"])
        return _fred_payload(
            params["series_id"],
            [{"date": "2026-12-22", "value": "1.23"}],
        )

    extractor = FredExtractor(api_key="test-key", fetcher=fetcher, clock=lambda: FIXED_NOW)
    specs = _specs({"DGS2", "DGS10", "VIXCLS"})
    rows = extractor.fetch(specs, date(2026, 12, 22), date(2026, 12, 22), "2026-12-22")
    assert requested == [spec.vendor_id for spec in specs]
    assert {row.vendor_id for row in rows} == {"DGS2", "DGS10", "VIXCLS"}
    assert len(rows) == 3


def test_fred_extractor_uses_env_key_and_fails_only_when_invoked(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    monkeypatch.delenv("FRED_API_KEY", raising=False)
    extractor = FredExtractor(
        fetcher=lambda url, params, headers: _fred_payload(
            "DGS10", [{"date": "2026-12-22", "value": "4.25"}]
        )
    )
    with pytest.raises(MissingFredAPIKeyError, match="FRED_API_KEY"):
        extractor.fetch(
            _specs({"DGS10"}),
            date(2026, 12, 22),
            date(2026, 12, 22),
            "2026-12-22",
        )

    monkeypatch.setenv("FRED_API_KEY", "env-key")
    calls: list[dict[str, str]] = []

    def fetcher(url: str, params: dict[str, str]) -> dict[str, Any]:
        calls.append(params)
        return _fred_payload(params["series_id"], [{"date": "2026-12-22", "value": "4.25"}])

    rows = FredExtractor(fetcher=fetcher).fetch(
        _specs({"DGS10"}),
        date(2026, 12, 22),
        date(2026, 12, 22),
        "2026-12-22",
    )
    assert len(rows) == 1
    assert calls[0]["api_key"] == "env-key"


def test_fred_extractor_retries_transient_http_and_errors_cleanly() -> None:
    body = json.dumps(
        _fred_payload("DGS10", [{"date": "2026-12-22", "value": "4.25"}])
    ).encode()
    client = FakeHttpClient(
        [
            FakeResponse(503, b"unavailable"),
            FakeResponse(200, body),
        ]
    )
    extractor = FredExtractor(
        api_key="test-key",
        http_client=client,
        max_retries=1,
        backoff_seconds=0,
        clock=lambda: FIXED_NOW,
    )
    rows = extractor.fetch(
        _specs({"DGS10"}),
        date(2026, 12, 22),
        date(2026, 12, 22),
        "2026-12-22",
    )
    assert len(rows) == 1
    assert len(client.calls) == 2

    bad_client = FakeHttpClient([FakeResponse(400, b"bad request")])
    bad = FredExtractor(
        api_key="test-key",
        http_client=bad_client,
        max_retries=3,
        backoff_seconds=0,
    )
    with pytest.raises(FredAPIError, match="HTTP 400"):
        bad.fetch(
            _specs({"DGS10"}),
            date(2026, 12, 22),
            date(2026, 12, 22),
            "2026-12-22",
        )
    assert len(bad_client.calls) == 1


def test_fred_extractor_rejects_malformed_responses_and_vintage() -> None:
    extractor = FredExtractor(
        api_key="test-key",
        fetcher=lambda url, params: json.dumps({"error_code": 400, "error_message": "bad key"}),
    )
    specs = _specs({"DGS10"})
    with pytest.raises(FredAPIError, match="bad key"):
        extractor.fetch(specs, date(2026, 12, 22), date(2026, 12, 22), "2026-12-22")

    with pytest.raises(Exception, match="data_vintage"):
        FredExtractor(
            api_key="test-key",
            fetcher=lambda url, params: _fred_payload("DGS10", []),
        ).fetch(specs, date(2026, 12, 22), date(2026, 12, 22), "not-a-date")


def test_fred_extractor_can_disable_realtime_params() -> None:
    seen: list[dict[str, str]] = []

    def fetcher(url: str, params: dict[str, str]) -> dict[str, Any]:
        seen.append(params)
        return _fred_payload(params["series_id"], [])

    extractor = FredExtractor(
        api_key="test-key",
        fetcher=fetcher,
        use_realtime=False,
    )
    assert extractor.fetch(
        _specs({"DGS10"}), date(2026, 12, 22), date(2026, 12, 22), "2026-12-22"
    ) == []
    assert "realtime_start" not in seen[0]
    assert "realtime_end" not in seen[0]


def _assert_api_key_not_in_exception_chain(exc: BaseException, api_key: str) -> None:
    pending: list[BaseException] = [exc]
    seen: set[int] = set()
    while pending:
        current = pending.pop()
        if id(current) in seen:
            continue
        seen.add(id(current))
        assert api_key not in str(current)
        assert api_key not in repr(current)
        if current.__cause__ is not None:
            pending.append(current.__cause__)
        if current.__context__ is not None:
            pending.append(current.__context__)


def test_fred_extractor_redacts_api_key_on_http_error(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    api_key = "secret-http-api-key-12345"

    def fake_urlopen(request: Any, timeout: float | None = None) -> Any:
        url = request.full_url
        body = f"rejected api_key={api_key} for {url}".encode()
        raise HTTPError(url, 400, f"Bad request for {url}", None, io.BytesIO(body))

    monkeypatch.setattr("urllib.request.urlopen", fake_urlopen)
    extractor = FredExtractor(
        api_key=api_key,
        max_retries=0,
        backoff_seconds=0,
        clock=lambda: FIXED_NOW,
    )
    with pytest.raises(FredAPIError) as exc_info:
        extractor.fetch(
            _specs({"DGS10"}),
            date(2026, 12, 22),
            date(2026, 12, 22),
            "2026-12-22",
        )
    exc = exc_info.value
    _assert_api_key_not_in_exception_chain(exc, api_key)
    assert "api_key=REDACTED" in str(exc)


def test_fred_extractor_redacts_api_key_on_url_error(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    api_key = "secret-url-api-key-67890"

    def fake_urlopen(request: Any, timeout: float | None = None) -> Any:
        raise URLError(f"unreachable {request.full_url} api_key={api_key}")

    monkeypatch.setattr("urllib.request.urlopen", fake_urlopen)
    extractor = FredExtractor(
        api_key=api_key,
        max_retries=0,
        backoff_seconds=0,
        clock=lambda: FIXED_NOW,
    )
    with pytest.raises(FredAPIError) as exc_info:
        extractor.fetch(
            _specs({"DGS10"}),
            date(2026, 12, 22),
            date(2026, 12, 22),
            "2026-12-22",
        )
    exc = exc_info.value
    _assert_api_key_not_in_exception_chain(exc, api_key)
    assert "api_key=REDACTED" in str(exc)
