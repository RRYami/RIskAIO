from __future__ import annotations

import json
from datetime import UTC, date, datetime

import pytest

from riskai_data.extractors import (
    EcbAPIError,
    EcbExtractor,
    Extractor,
    parse_ecb_series_key,
)
from riskai_data.registry import load_sources_registry

FIXED_NOW = datetime(2026, 12, 23, 13, 0, tzinfo=UTC)

YC_CSV = (
    "KEY,FREQ,REF_AREA,TIME_PERIOD,OBS_VALUE,OBS_STATUS,TITLE\n"
    "B.U2.EUR.4F.G_N_C.SV_C_YM.SR_10Y,B,U2,2026-12-21,2.60,A,AAA 10Y\n"
    "B.U2.EUR.4F.G_N_C.SV_C_YM.SR_10Y,B,U2,2026-12-22,,M,AAA 10Y\n"
)

EXR_CSV = (
    "KEY,FREQ,CURRENCY,CURRENCY_DENOM,EXR_TYPE,EXR_SUFFIX,TIME_PERIOD,"
    "OBS_VALUE,OBS_STATUS\n"
    "D.USD.EUR.SP00.A,D,USD,EUR,SP00,A,2026-12-22,1.0876543210,A\n"
)


def _body_fetcher(body: str):
    def fetcher(url: str, params: dict[str, str]) -> str:
        return body

    return fetcher


def _specs(ids: set[str]) -> list:
    return [
        spec
        for spec in load_sources_registry().series_for("ecb")
        if spec.vendor_id in ids
    ]


def test_ecb_extractor_parses_yc_csv_and_date_window() -> None:
    calls: list[dict] = []

    def fetcher(url: str, params: dict[str, str], headers: dict[str, str]) -> str:
        calls.append({"url": url, "params": params, "headers": headers})
        return YC_CSV

    extractor = EcbExtractor(fetcher=fetcher, clock=lambda: FIXED_NOW)
    assert isinstance(extractor, Extractor)
    assert extractor.source == "ECB"
    rows = extractor.fetch(
        _specs({"YC.B.U2.EUR.4F.G_N_C.SV_C_YM.SR_10Y"}),
        date(2026, 12, 20),
        date(2026, 12, 22),
        "2026-12-22",
    )
    assert len(calls) == 1
    url = calls[0]["url"]
    assert url.endswith(
        "/YC/B.U2.EUR.4F.G_N_C.SV_C_YM.SR_10Y"
    )
    assert calls[0]["params"] == {
        "startPeriod": "2026-12-20",
        "endPeriod": "2026-12-22",
        "format": "csvdata",
    }
    assert len(rows) == 2
    first, missing = rows
    assert first.source == "ECB"
    assert first.data_vintage == "2026-12-22"
    assert first.ingested_at == FIXED_NOW
    assert first.obs_date == date(2026, 12, 21)
    assert first.vendor_id == "YC.B.U2.EUR.4F.G_N_C.SV_C_YM.SR_10Y"
    assert first.value == "2.60"
    assert first.payload["canonical_id"] == "GOV:EA_AAA:EUR"
    assert first.payload["tenor"] == "10Y"
    assert first.payload["dataflow"] == "YC"
    assert first.payload["OBS_STATUS"] == "A"
    assert first.payload["TITLE"] == "AAA 10Y"

    assert missing.obs_date == date(2026, 12, 22)
    assert missing.value is None
    assert missing.payload["OBS_STATUS"] == "M"


def test_ecb_extractor_parses_exr_fx_and_preserves_text_value() -> None:
    seen: list[str] = []

    def fetcher(url: str, params: dict[str, str]) -> str:
        seen.append(url)
        return EXR_CSV

    extractor = EcbExtractor(fetcher=fetcher, clock=lambda: FIXED_NOW)
    rows = extractor.fetch(
        _specs({"EXR.D.USD.EUR.SP00.A"}),
        date(2026, 12, 21),
        date(2026, 12, 22),
        "2026-12-22",
    )
    assert seen == [
        "https://data-api.ecb.europa.eu/service/data/EXR/D.USD.EUR.SP00.A"
    ]
    assert len(rows) == 1
    row = rows[0]
    assert row.value == "1.0876543210"
    assert row.obs_date == date(2026, 12, 22)
    assert row.payload["canonical_id"] == "FX:USD"
    assert row.payload["currency"] == "USD"
    assert row.payload["dataflow"] == "EXR"
    assert row.payload["CURRENCY"] == "USD"


def test_ecb_extractor_parses_sdmx_json_response() -> None:
    sdmx_payload = {
        "header": {"prepared": "2026-12-23T10:00:00Z"},
        "dataSets": [
            {
                "series": {
                    "0:0": {
                        "observations": {
                            "0": [2.65, 0],
                            "1": [None, 0],
                        }
                    }
                }
            }
        ],
        "structure": {
            "dimensions": {
                "series": [
                    {
                        "id": "REF_AREA",
                        "values": [{"id": "U2", "name": "Euro area"}],
                    }
                ],
                "observation": [
                    {
                        "id": "TIME_PERIOD",
                        "values": [
                            {"id": "2026-12-21"},
                            {"id": "2026-12-22"},
                        ],
                    }
                ],
            }
        },
    }
    seen_params: list[dict[str, str]] = []

    def fetcher(url: str, params: dict[str, str]) -> str:
        seen_params.append(params)
        return json.dumps(sdmx_payload)

    extractor = EcbExtractor(format="sdmx-json", fetcher=fetcher, clock=lambda: FIXED_NOW)
    rows = extractor.fetch(
        _specs({"YC.B.U2.EUR.4F.G_N_A.SV_C_YM.SR_2Y"}),
        date(2026, 12, 21),
        date(2026, 12, 22),
        "2026-12-22",
    )
    assert seen_params[0]["format"] == "sdmx-json"
    assert seen_params[0]["startPeriod"] == "2026-12-21"
    assert seen_params[0]["endPeriod"] == "2026-12-22"
    assert len(rows) == 2
    assert rows[0].obs_date == date(2026, 12, 21)
    assert rows[0].value == "2.65"
    assert rows[0].payload["dimensions"] == {"REF_AREA": "U2"}
    assert rows[0].payload["header"]["prepared"] == "2026-12-23T10:00:00Z"
    assert rows[0].payload["canonical_id"] == "GOV:EA:EUR"
    assert rows[1].value is None


def test_parse_ecb_series_key_splits_flow_and_key() -> None:
    assert parse_ecb_series_key("EXR.D.USD.EUR.SP00.A") == (
        "EXR",
        "D.USD.EUR.SP00.A",
    )
    assert parse_ecb_series_key("YC.B.U2.EUR.4F.G_N_A.SV_C_YM.SR_3M") == (
        "YC",
        "B.U2.EUR.4F.G_N_A.SV_C_YM.SR_3M",
    )
    with pytest.raises(Exception, match="dataflow"):
        parse_ecb_series_key("MISSING_DOT")


def test_ecb_extractor_retries_and_reports_errors() -> None:
    calls = 0

    def fetcher(url: str, params: dict[str, str]) -> str:
        nonlocal calls
        calls += 1
        if calls == 1:
            raise RuntimeError("transient")
        return EXR_CSV

    extractor = EcbExtractor(
        fetcher=fetcher,
        max_retries=1,
        backoff_seconds=0,
        clock=lambda: FIXED_NOW,
    )
    rows = extractor.fetch(
        _specs({"EXR.D.USD.EUR.SP00.A"}),
        date(2026, 12, 22),
        date(2026, 12, 22),
        "2026-12-22",
    )
    assert len(rows) == 1
    assert calls == 2

    bad = EcbExtractor(
        fetcher=lambda url, params: "NOT_A_CSV_HEADER",
        max_retries=0,
    )
    with pytest.raises(EcbAPIError, match="TIME_PERIOD"):
        bad.fetch(
            _specs({"EXR.D.USD.EUR.SP00.A"}),
            date(2026, 12, 22),
            date(2026, 12, 22),
            "2026-12-22",
        )

    with pytest.raises(ValueError, match="unsupported ECB format"):
        EcbExtractor(format="xml")


def test_ecb_extractor_rejects_bad_vintage_and_window() -> None:
    extractor = EcbExtractor(fetcher=lambda url, params: EXR_CSV)
    specs = _specs({"EXR.D.USD.EUR.SP00.A"})
    with pytest.raises(Exception, match="start_date"):
        extractor.fetch(specs, date(2026, 12, 23), date(2026, 12, 22), "2026-12-22")
    with pytest.raises(Exception, match="data_vintage"):
        extractor.fetch(specs, date(2026, 12, 22), date(2026, 12, 22), "bad")


class _FakeResponse:
    def __init__(self, status_code: int, content: bytes = b"") -> None:
        self.status_code = status_code
        self.content = content


class _FakeHttpClient:
    def __init__(self, response: _FakeResponse) -> None:
        self.response = response
        self.calls = 0

    def get(
        self,
        url: str,
        params: dict[str, str] | None = None,
        headers: dict[str, str] | None = None,
        timeout: float | None = None,
    ) -> _FakeResponse:
        self.calls += 1
        return self.response


def test_ecb_extractor_empty_csv_body_returns_no_rows() -> None:
    specs = _specs({"EXR.D.USD.EUR.SP00.A"})
    for body in ("", "  \n\t "):
        extractor = EcbExtractor(fetcher=_body_fetcher(body), clock=lambda: FIXED_NOW)
        rows = extractor.fetch(
            specs,
            date(2026, 12, 22),
            date(2026, 12, 22),
            "2026-12-22",
        )
        assert rows == []


def test_ecb_extractor_empty_json_body_returns_no_rows() -> None:
    specs = _specs({"YC.B.U2.EUR.4F.G_N_A.SV_C_YM.SR_2Y"})
    for body in ("", "  \n "):
        extractor = EcbExtractor(
            format="sdmx-json",
            fetcher=_body_fetcher(body),
            clock=lambda: FIXED_NOW,
        )
        rows = extractor.fetch(
            specs,
            date(2026, 12, 21),
            date(2026, 12, 22),
            "2026-12-22",
        )
        assert rows == []


def test_ecb_extractor_http_404_returns_no_rows() -> None:
    client = _FakeHttpClient(_FakeResponse(404, b""))
    extractor = EcbExtractor(
        http_client=client,
        max_retries=3,
        backoff_seconds=0,
        clock=lambda: FIXED_NOW,
    )
    rows = extractor.fetch(
        _specs({"EXR.D.USD.EUR.SP00.A"}),
        date(2026, 12, 22),
        date(2026, 12, 22),
        "2026-12-22",
    )
    assert rows == []
    assert client.calls == 1
