#!/usr/bin/env python3
"""Fetch the real-market snapshot for the AI Tech Hedged portfolio.

Run with:

    uv run --with yfinance python3 scripts/fetch_ai_tech_hedged.py

The script pulls REAL market data strictly <= 2026-12-15 and writes the dated
snapshot under ``fixtures/ai-tech-hedged-2026-12-15/``:

* Yahoo Finance daily closes (``auto_adjust=False``) for NVDA, AVGO, TXN, MU,
  AMD, MRVL, MSFT, GOOGL, ^NDX, ^VXN, EURUSD=X and QQQ;
* US Treasury daily par yield curves (2025 + 2026), bootstrapped to continuous
  zeros on the Q14 grid with the exact algorithm in
  ``data/src/riskai_data/curves.py`` and stored as curve ``GOV:US:USD``;
* ECB euro area AAA government bond Svensson continuously compounded spot
  rates (YC/B.U2.EUR.4F.G_N_C.SV_C_YM.SR_*), converted from percent to decimal
  and stored as ``GOV:EA_AAA:EUR``; the ECB 1M point is the 3M value
  flat-extrapolated (ECB publishes no SR_1M point in this series);
* ECB EXR USD/EUR cross-check of the 2026-12-15 EURUSD close, recorded in the
  manifest.

The date axis is the TARGET2 business-day calendar from 2025-07-22 through
2026-12-15 (360 days).  2025-07-22 is Demo's first TARGET2 day, so this axis is
an exact superset of Demo's 300 days and also extends 60 business days past
Demo's 2026-09-22 as-of date.  On closed-exchange holidays that are TARGET2
business days the prior observed real close/rate is carried forward (zero
return on the closed exchange); no synthetic values are fabricated.  Both
2025-07-23 and 2026-12-15 are asserted to have exact real observations in every
source series.

Option strikes are listed-grid strikes: the NDX 95% and 115% legs round to
the nearest 100-point strike, the NDX 85% leg uses the 500-point listed grid
(21,869.21 -> 22,000, a listed strike), and the NVDA 90% leg uses 5-point
strikes.

``holdings.json`` is written with quantities and equity values; option
premiums, FX-forward MTM and the offsetting CASH-EUR balance are populated by
the OCaml engine pricer (``dune exec bin/price_ai_tech_hedged.exe --
--fixture fixtures/ai-tech-hedged-2026-12-15 --write``) after this script.
"""

from __future__ import annotations

import csv
import hashlib
import importlib.util
import io
import json
import math
import statistics
import urllib.request
from datetime import date, timedelta
from decimal import Decimal
from pathlib import Path
from typing import Any

ROOT = Path(__file__).resolve().parents[1]
OUT_DIR = ROOT / "fixtures" / "ai-tech-hedged-2026-12-15"

AS_OF = "2026-12-15"
FX_SETTLE = date(2027, 6, 15)
FX_BUY_NOTIONAL = 10_000_000.0
YAHOO_START = "2025-07-01"
YAHOO_END = "2026-12-16"  # exclusive; all rows are filtered <= 2026-12-15

# Demo's 300 TARGET2 days end on 2026-09-22 and start on 2025-07-22.  This
# 360-day axis is the exact superset of Demo's dates plus 60 more days.
AXIS_START = date(2025, 7, 22)
AXIS_END = date(2026, 12, 15)
EXPECTED_AXIS_DAYS = 360

YAHOO_TICKERS = [
    "NVDA",
    "AVGO",
    "TXN",
    "MU",
    "AMD",
    "MRVL",
    "MSFT",
    "GOOGL",
    "^NDX",
    "^VXN",
    "EURUSD=X",
    "QQQ",
]
EQUITY_TICKERS = ["NVDA", "AVGO", "TXN", "MU", "AMD", "MRVL", "MSFT", "GOOGL"]

TENORS = [
    ("1M", 1.0 / 12.0),
    ("3M", 0.25),
    ("6M", 0.5),
    ("1Y", 1.0),
    ("2Y", 2.0),
    ("3Y", 3.0),
    ("5Y", 5.0),
    ("7Y", 7.0),
    ("10Y", 10.0),
    ("15Y", 15.0),
    ("20Y", 20.0),
    ("30Y", 30.0),
]

TREASURY_COLUMNS = {
    "1 Mo": "DGS1MO",
    "3 Mo": "DGS3MO",
    "6 Mo": "DGS6MO",
    "1 Yr": "DGS1",
    "2 Yr": "DGS2",
    "3 Yr": "DGS3",
    "5 Yr": "DGS5",
    "7 Yr": "DGS7",
    "10 Yr": "DGS10",
    "20 Yr": "DGS20",
    "30 Yr": "DGS30",
}
TREASURY_URLS = [
    "https://home.treasury.gov/resource-center/data-chart-center/interest-rates/"
    "daily-treasury-rates.csv/2025/all?type=daily_treasury_yield_curve"
    "&field_tdr_date_value=2025&page&_format=csv",
    "https://home.treasury.gov/resource-center/data-chart-center/interest-rates/"
    "daily-treasury-rates.csv/2026/all?type=daily_treasury_yield_curve"
    "&field_tdr_date_value=2026&page&_format=csv",
]
ECB_CURVE_URL = (
    "https://data-api.ecb.europa.eu/service/data/YC/"
    "B.U2.EUR.4F.G_N_C.SV_C_YM."
    "SR_3M+SR_6M+SR_1Y+SR_2Y+SR_3Y+SR_5Y+SR_7Y+SR_10Y+SR_15Y+SR_20Y+SR_30Y"
    "?startPeriod=2025-07-01&endPeriod=2026-12-15&format=csvdata"
)
ECB_EXR_URL = (
    "https://data-api.ecb.europa.eu/service/data/EXR/D.USD.EUR.SP00.A"
    "?startPeriod=2026-12-10&endPeriod=2026-12-15&format=csvdata"
)
ECB_TENORS = {
    "SR_3M": "3M",
    "SR_6M": "6M",
    "SR_1Y": "1Y",
    "SR_2Y": "2Y",
    "SR_3Y": "3Y",
    "SR_5Y": "5Y",
    "SR_7Y": "7Y",
    "SR_10Y": "10Y",
    "SR_15Y": "15Y",
    "SR_20Y": "20Y",
    "SR_30Y": "30Y",
}

# Exact real observations required on these dates in every source series.
ASSERT_EXACT_DATES = ("2025-07-23", "2026-12-15")

TARGET_WEIGHTS = {
    "NVDA": 1_800_000.0,
    "AVGO": 1_400_000.0,
    "TXN": 1_000_000.0,
    "MU": 800_000.0,
    "AMD": 800_000.0,
    "MRVL": 700_000.0,
    "MSFT": 2_000_000.0,
    "GOOGL": 1_500_000.0,
}

COMPANY_INFO = {
    "NVDA": ("NVIDIA Corporation", "semiconductors", "XNAS"),
    "AVGO": ("Broadcom Inc.", "semiconductors", "XNAS"),
    "TXN": ("Texas Instruments Incorporated", "semiconductors", "XNAS"),
    "MU": ("Micron Technology, Inc.", "semiconductors", "XNAS"),
    "AMD": ("Advanced Micro Devices, Inc.", "semiconductors", "XNAS"),
    "MRVL": ("Marvell Technology, Inc.", "semiconductors", "XNAS"),
    "MSFT": ("Microsoft Corporation", "software", "XNAS"),
    "GOOGL": ("Alphabet Inc.", "internet", "XNAS"),
}


# --- TARGET2 calendar (same rules as python/export_fixtures.py) -------------


def easter_sunday(year: int) -> date:
    a = year % 19
    b, c = divmod(year, 100)
    d, e = divmod(b, 4)
    f = (b + 8) // 25
    g = (b - f + 1) // 3
    h = (19 * a + b - d - g + 15) % 30
    i, k = divmod(c, 4)
    ell = (32 + 2 * e + 2 * i - h - k) % 7
    m = (a + 11 * h + 22 * ell) // 451
    month, day = divmod(h + ell - 7 * m + 114, 31)
    return date(year, month, day + 1)


def target2_holidays(year: int) -> set[date]:
    e = easter_sunday(year)
    return {
        date(year, 1, 1),
        e - timedelta(days=2),
        e + timedelta(days=1),
        date(year, 5, 1),
        date(year, 12, 25),
        date(year, 12, 26),
    }


def is_business_day(d: date) -> bool:
    return d.weekday() < 5 and d not in target2_holidays(d.year)


def target2_axis(start: date, end: date) -> list[date]:
    out = []
    d = start
    while d <= end:
        if is_business_day(d):
            out.append(d)
        d += timedelta(days=1)
    return out


# --- exact US Treasury par-to-zero bootstrap from data/src/riskai_data/curves.py


def _load_curves_module():
    path = ROOT / "data" / "src" / "riskai_data" / "curves.py"
    spec = importlib.util.spec_from_file_location("riskai_curves", path)
    if spec is None or spec.loader is None:
        raise RuntimeError(f"cannot load {path}")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


CURVES = _load_curves_module()


# --- HTTP helpers -----------------------------------------------------------


def fetch_text(url: str) -> str:
    req = urllib.request.Request(
        url, headers={"User-Agent": "risk-ai/fetch_ai_tech_hedged.py"}
    )
    with urllib.request.urlopen(req, timeout=60) as resp:
        return resp.read().decode("utf-8")


def date_key(value: Any) -> str:
    if hasattr(value, "date") and callable(value.date):
        d = value.date()
        if isinstance(d, date):
            return d.isoformat()
    if isinstance(value, date):
        return value.isoformat()
    return str(value)[:10]


# --- Yahoo Finance ----------------------------------------------------------


def fetch_yahoo_closes() -> tuple[dict[str, dict[str, float]], dict[str, float]]:
    import yfinance as yf

    raw = yf.download(
        YAHOO_TICKERS,
        start=YAHOO_START,
        end=YAHOO_END,
        auto_adjust=False,
        progress=False,
        threads=True,
    )
    if raw is None or raw.empty:
        raise RuntimeError("yfinance returned no data")

    def close_series(ticker: str):
        cols = raw.columns
        if getattr(cols, "nlevels", 1) > 1:
            if ("Close", ticker) in cols:
                return raw[("Close", ticker)]
            if (ticker, "Close") in cols:
                return raw[(ticker, "Close")]
            for col in cols:
                parts = [str(x) for x in col] if isinstance(col, tuple) else [str(col)]
                if ticker in parts and "Close" in parts:
                    return raw[col]
            raise KeyError(f"Close column missing for {ticker}")
        return raw["Close"]

    out: dict[str, dict[str, float]] = {}
    for ticker in YAHOO_TICKERS:
        series = close_series(ticker).dropna()
        mapping: dict[str, float] = {}
        for idx, val in series.items():
            ds = date_key(idx)
            if ds <= AS_OF:
                mapping[ds] = float(val)
        if not mapping:
            raise RuntimeError(f"yfinance returned no closes for {ticker}")
        out[ticker] = mapping

    # Fetch dividend history separately (trailing twelve months).
    divs: dict[str, dict[str, float]] = {}
    for ticker in EQUITY_TICKERS + ["QQQ"]:
        rd = yf.Ticker(ticker).dividends
        per_date: dict[str, float] = {}
        if rd is not None and len(rd) > 0:
            for idx, val in rd.items():
                ds = date_key(idx)
                if ds <= AS_OF:
                    per_date[ds] = float(val)
        divs[ticker] = per_date
    return out, divs


# --- Treasury ---------------------------------------------------------------


def parse_us_date(s: str) -> str:
    month, day, year = (int(x) for x in s.strip().split("/"))
    return date(year, month, day).isoformat()


def fetch_treasury_par() -> dict[str, dict[str, float]]:
    by_date: dict[str, dict[str, float]] = {}
    for url in TREASURY_URLS:
        text = fetch_text(url)
        reader = csv.DictReader(io.StringIO(text))
        for row in reader:
            ds = parse_us_date(row["Date"])
            if ds > AS_OF:
                continue
            par: dict[str, float] = {}
            for col, dgs in TREASURY_COLUMNS.items():
                raw = (row.get(col) or "").strip()
                if raw:
                    par[dgs] = float(raw)
            if par:
                by_date[ds] = par
    if not by_date:
        raise RuntimeError("Treasury curve returned no rows")
    return by_date


def treasury_zero_curve(par: dict[str, float]) -> dict[str, float]:
    missing = set(CURVES.DGS_TENOR_YEARS) - set(par)
    if missing:
        raise RuntimeError(f"Treasury row missing DGS tenors: {sorted(missing)}")
    return {
        tenor: CURVES.treasury_zero_from_dgs(par, tenor)
        for tenor, _years in TENORS
    }


# --- ECB --------------------------------------------------------------------


def fetch_ecb_curve() -> dict[str, dict[str, float]]:
    text = fetch_text(ECB_CURVE_URL)
    reader = csv.DictReader(io.StringIO(text))
    by_date: dict[str, dict[str, float]] = {}
    for row in reader:
        key = row["KEY"]
        ds = row["TIME_PERIOD"]
        if not key.startswith("YC.B.U2.EUR.4F.G_N_C.SV_C_YM.SR_"):
            raise RuntimeError(f"unexpected ECB curve series for GOV:EA_AAA:EUR: {key}")
        if ds > AS_OF:
            continue
        suffix = key.rsplit(".", 1)[-1]
        tenor = ECB_TENORS.get(suffix)
        if tenor is None:
            continue
        val = (row.get("OBS_VALUE") or "").strip()
        if not val:
            continue
        by_date.setdefault(ds, {})[tenor] = float(val) / 100.0
    if not by_date:
        raise RuntimeError("ECB curve returned no rows")
    return by_date


def fetch_ecb_eurusd() -> float:
    text = fetch_text(ECB_EXR_URL)
    reader = csv.DictReader(io.StringIO(text))
    for row in reader:
        if row["TIME_PERIOD"] == AS_OF:
            return float(row["OBS_VALUE"])
    raise RuntimeError(f"ECB EXR has no observation on {AS_OF}")


# --- alignment --------------------------------------------------------------


def assert_exact_observations(obs: dict[str, Any], label: str) -> None:
    for ds in ASSERT_EXACT_DATES:
        if ds not in obs:
            raise RuntimeError(f"{label}: missing exact real observation on {ds}")
    for ds in (AXIS_START.isoformat(), AXIS_END.isoformat()):
        if ds not in obs:
            raise RuntimeError(f"{label}: missing exact real observation on {ds}")


def align_to_axis(obs: dict[str, Any], axis: list[date], label: str) -> dict[str, Any]:
    """Carry forward the latest real observation on TARGET2 days without one."""
    assert_exact_observations(obs, label)
    ordered = sorted(obs.items())
    out: dict[str, Any] = {}
    ptr = 0
    last = None
    for d in axis:
        ds = d.isoformat()
        while ptr < len(ordered) and ordered[ptr][0] <= ds:
            last = ordered[ptr][1]
            ptr += 1
        if last is None:
            raise RuntimeError(f"{label}: no observation on or before {ds}")
        out[ds] = last
    return out


# --- realised vol / dividends ----------------------------------------------


def realised_vol(closes: dict[str, float], label: str) -> float:
    ordered = sorted((ds, px) for ds, px in closes.items() if ds <= AS_OF)
    if len(ordered) < 253:
        raise RuntimeError(f"{label}: need 253 observed closes, got {len(ordered)}")
    recent = [px for _ds, px in ordered[-253:]]
    rets = [
        math.log(recent[i] / recent[i - 1]) for i in range(1, len(recent))
    ]
    return statistics.stdev(rets) * math.sqrt(252.0)


def trailing_dividend_yield(
    divs: dict[str, float], close_dec15: float, label: str
) -> float:
    start = "2025-12-15"
    total = sum(v for ds, v in divs.items() if start < ds <= AS_OF)
    if total <= 0.0:
        return 0.0
    return math.log1p(total / close_dec15)


# --- fixture construction ---------------------------------------------------


def make_identifier(iid: str, scheme: str, value: str) -> list[dict[str, Any]]:
    return [
        {
            "instrument_id": iid,
            "scheme": scheme,
            "value": value,
            "valid_from": "2020-01-01",
            "valid_to": None,
            "overlay": False,
        }
    ]


def build_config() -> dict[str, Any]:
    return {
        "method": "historical",
        "confidences": [0.99],
        "horizons": [1, 20],
        "horizon_method": "sqrt_h",
        "history_days": 359,
        "weighting": "equal",
        "brw_lambda": 0.99,
        "covariance": "ewma",
        "ewma_lambda": 0.97,
        "curve_pcs": 3,
        "distribution": "gaussian",
        "nu": 5.0,
        "n_scenarios": 10000,
        "seed": 0,
        "component_confidence": 0.99,
        "ucits_limit": 0.20,
        "var_limit": {
            "type": "pct_nav",
            "value": "0.05",
            "horizon_days": 20,
            "confidence": 0.99,
        },
        "stress": [
            {
                "id": "EQ_DOWN_20",
                "label": "Equities \u221220%",
                "shocks": [
                    {"kind": "equity", "size": -0.20, "scope": "all", "target": None}
                ],
                "horizon_days": 1,
            },
            {
                "id": "RATES_UP_100",
                "label": "Rates +100bp parallel",
                "shocks": [
                    {"kind": "rates", "size": 100.0, "scope": "all", "target": None}
                ],
                "horizon_days": 1,
            },
            {
                "id": "EUR_UP_10",
                "label": "EUR +10% vs all",
                "shocks": [
                    {
                        "kind": "fx",
                        "size": (1.0 / 1.1) - 1.0,
                        "scope": "all",
                        "target": None,
                    }
                ],
                "horizon_days": 1,
            },
            {
                "id": "RISK_OFF",
                "label": "Risk-off: equities \u221215%, rates \u221250bp, vol +10pts, safe havens +5% vs EUR",
                "shocks": [
                    {"kind": "equity", "size": -0.15, "scope": "all", "target": None},
                    {"kind": "rates", "size": -50.0, "scope": "all", "target": None},
                    {"kind": "vol", "size": 10.0, "scope": "all", "target": None},
                    {"kind": "fx", "size": 0.05, "scope": "currency", "target": "USD"},
                    {"kind": "fx", "size": 0.05, "scope": "currency", "target": "CHF"},
                    {"kind": "fx", "size": 0.05, "scope": "currency", "target": "JPY"},
                ],
                "horizon_days": 1,
            },
        ],
        "stress_macro": [],
        "historical_windows": [],
        "worst_window_days": 20,
        "worst_window_horizon_days": 1,
        "chunk_size": 2000,
        "vol_model": "frozen",
        "vol_pcs": 0,
        "vol_universe": [],
    }


def sha256_hex(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def linear_zero_rate(tenor_rates: dict[str, float], t_years: float) -> float:
    """Engine Market.linear_zero_weights: linear on zeros, flat outside."""
    labels = [tenor for tenor, _years in TENORS]
    times = [years for _tenor, years in TENORS]
    tc = min(max(t_years, times[0]), times[-1])
    j = 0
    while j < len(times) and times[j] < tc:
        j += 1
    hi = min(max(j, 1), len(times) - 1)
    lo = hi - 1
    frac = (tc - times[lo]) / (times[hi] - times[lo])
    return tenor_rates[labels[lo]] * (1.0 - frac) + tenor_rates[labels[hi]] * frac


def build_snapshot() -> dict[str, Any]:
    axis = target2_axis(AXIS_START, AXIS_END)
    if len(axis) != EXPECTED_AXIS_DAYS:
        raise RuntimeError(
            f"TARGET2 axis {axis[0]}..{axis[-1]} has {len(axis)} days, "
            f"expected {EXPECTED_AXIS_DAYS}"
        )
    if axis[0] != AXIS_START or axis[-1] != AXIS_END:
        raise RuntimeError("TARGET2 axis endpoints differ from expected")
    axis_s = [d.isoformat() for d in axis]

    yahoo, dividends_raw = fetch_yahoo_closes()
    for ticker in YAHOO_TICKERS:
        assert_exact_observations(yahoo[ticker], f"Yahoo {ticker}")
    aligned_yahoo = {
        ticker: align_to_axis(yahoo[ticker], axis, f"Yahoo {ticker}")
        for ticker in YAHOO_TICKERS
    }

    treasury_par = fetch_treasury_par()
    assert_exact_observations(treasury_par, "US Treasury par curve")
    aligned_treasury_par = align_to_axis(
        treasury_par, axis, "US Treasury par curve"
    )

    ecb_curve = fetch_ecb_curve()
    assert_exact_observations(ecb_curve, "ECB AAA curve")
    for ds, row in ecb_curve.items():
        missing = set(ECB_TENORS.values()) - set(row)
        if missing:
            raise RuntimeError(f"ECB curve row {ds} missing {sorted(missing)}")
    aligned_ecb_curve = align_to_axis(ecb_curve, axis, "ECB AAA curve")

    ecb_eurusd = fetch_ecb_eurusd()

    eurusd_close = aligned_yahoo["EURUSD=X"][AS_OF]
    ndx_close = aligned_yahoo["^NDX"][AS_OF]
    vxn_close = aligned_yahoo["^VXN"][AS_OF]
    nvda_close = aligned_yahoo["NVDA"][AS_OF]
    qqq_close = aligned_yahoo["QQQ"][AS_OF]

    # --- at-market six-month EURUSD forward via covered interest parity ---
    # No quoted EURUSD 6M forward/swap points dated <= 2026-12-15 were
    # available (Yahoo EURUSD6M=X and other forward tickers return no data;
    # 6E=F is a nearby CME futures contract, not a 2027-06-15 forward).  Use
    # F = S * exp((r_USD - r_EUR) * T) on the committed snapshot curves with
    # the engine's linear-zero grid interpolation and ACT/365 day count.
    fx_days = (FX_SETTLE - AXIS_END).days
    fx_t = fx_days / 365.0
    us_zero_asof = treasury_zero_curve(aligned_treasury_par[AS_OF])
    ecb_asof = aligned_ecb_curve[AS_OF]
    eu_zero_asof = {"1M": ecb_asof["3M"]}
    for tenor, _years in TENORS:
        if tenor != "1M":
            eu_zero_asof[tenor] = ecb_asof[tenor]
    r_usd = linear_zero_rate(us_zero_asof, fx_t)
    r_eur = linear_zero_rate(eu_zero_asof, fx_t)
    fx_spot = 1.074322  # 2026-12-15 EURUSD close (Yahoo 1.0743216276168823)
    fair_forward = fx_spot * math.exp((r_usd - r_eur) * fx_t)
    fx_sell_notional = round(FX_BUY_NOTIONAL * fair_forward, 2)
    fx_forward_info = {
        "instrument_id": "FXFWD01",
        "pair": "EURUSD",
        "as_of": AS_OF,
        "settlement_date": FX_SETTLE.isoformat(),
        "buy_currency": "EUR",
        "buy_notional": FX_BUY_NOTIONAL,
        "sell_currency": "USD",
        "sell_notional": fx_sell_notional,
        "contract_rate": fx_sell_notional / FX_BUY_NOTIONAL,
        "fair_forward_rate": fair_forward,
        "source": (
            "Covered interest parity on the committed 2026-12-15 snapshot; "
            "no quoted EURUSD 6M forward or swap points dated on or before "
            "2026-12-15 available"
        ),
        "quoted_sources_tried": [
            {
                "source": "Yahoo Finance via yfinance",
                "tickers": [
                    "EURUSD6M=X",
                    "EURUSD3M=X",
                    "EURUSD1M=X",
                    "EURUSD12M=X",
                    "EURUSD1Y=X",
                    "EUR6M=X",
                    "EURUSD=F",
                ],
                "result": "no data / delisted",
            },
            {
                "source": "Yahoo Finance via yfinance",
                "tickers": ["6E=F"],
                "result": (
                    "CME Euro FX nearby quarterly futures close 1.07890 on "
                    "2026-12-15; not a six-month 2027-06-15 forward, not used"
                ),
            },
            {
                "source": "Yahoo Finance symbol search",
                "query": "EURUSD6M / EURUSD forward",
                "result": "no matching quotes",
            },
            {
                "source": "Stooq",
                "url": "https://stooq.com/q/d/l/?s=eurusd&i=d",
                "result": "JavaScript challenge, no forward quote",
            },
        ],
        "formula": "F = S * exp((r_USD - r_EUR) * T)",
        "inputs": {
            "S_eurusd": fx_spot,
            "S_source": (
                "Yahoo Finance EURUSD=X close 2026-12-15 1.0743216276168823 "
                "rounded to 1.074322 (ECB EXR D.USD.EUR.SP00.A cross-check "
                "1.0733)"
            ),
            "r_USD_cc": r_usd,
            "r_EUR_cc": r_eur,
            "US_curve": "GOV:US:USD",
            "EUR_curve": "GOV:EA_AAA:EUR",
            "interpolation": (
                "linear on zero rates over Q14 grid (3M 0.25Y to 6M 0.5Y)"
            ),
            "day_count": "ACT/365",
            "days": fx_days,
            "T_years": fx_t,
        },
    }

    # --- currencies: rate_to_eur = EUR per unit of currency ---
    # Align EURUSD on the axis too (carry-forward on TARGET2 days without FX).
    aligned_eurusd = aligned_yahoo["EURUSD=X"]
    usd_rate = 1.0 / eurusd_close
    fx_rows: list[dict[str, Any]] = []
    for ds in axis_s:
        fx_rows.append({"date": ds, "currency": "EUR", "rate_to_eur": "1.0"})
        fx_rows.append(
            {
                "date": ds,
                "currency": "USD",
                "rate_to_eur": repr(1.0 / aligned_eurusd[ds]),
            }
        )

    # --- curve rows ---
    curve_rows: list[dict[str, Any]] = []
    for ds in axis_s:
        par = aligned_treasury_par[ds]
        us_zero = treasury_zero_curve(par)
        ecb_tenors = aligned_ecb_curve[ds]
        eu_zero = {"1M": ecb_tenors["3M"]}
        for tenor, _years in TENORS:
            if tenor != "1M":
                eu_zero[tenor] = ecb_tenors[tenor]
        for tenor, years in TENORS:
            curve_rows.append(
                {
                    "date": ds,
                    "curve_id": "GOV:EA_AAA:EUR",
                    "tenor": tenor,
                    "tenor_years": years,
                    "zero_rate": eu_zero[tenor],
                }
            )
        for tenor, years in TENORS:
            curve_rows.append(
                {
                    "date": ds,
                    "curve_id": "GOV:US:USD",
                    "tenor": tenor,
                    "tenor_years": years,
                    "zero_rate": us_zero[tenor],
                }
            )

    # --- prices ---
    def fmt_price(x: float) -> str:
        return f"{x:.6f}"

    price_rows: list[dict[str, Any]] = []
    price_series: dict[str, list[str]] = {}
    for ticker in EQUITY_TICKERS:
        price_series[ticker] = [
            fmt_price(aligned_yahoo[ticker][ds]) for ds in axis_s
        ]
    price_series["NDX"] = [
        fmt_price(aligned_yahoo["^NDX"][ds]) for ds in axis_s
    ]
    for opt in ("OPT01", "OPT02", "OPT03"):
        price_series[opt] = list(price_series["NDX"])
    price_series["OPT04"] = list(price_series["NVDA"])
    price_series["FXFWD01"] = ["1.0"] * len(axis_s)
    price_series["CASH-EUR"] = ["1.0"] * len(axis_s)

    instrument_ccy = {ticker: "USD" for ticker in EQUITY_TICKERS}
    instrument_ccy["NDX"] = "USD"
    for opt in ("OPT01", "OPT02", "OPT03", "OPT04"):
        instrument_ccy[opt] = "USD"
    instrument_ccy["FXFWD01"] = "EUR"
    instrument_ccy["CASH-EUR"] = "EUR"

    for iid, series in price_series.items():
        for ds, close in zip(axis_s, series):
            price_rows.append(
                {
                    "instrument_id": iid,
                    "date": ds,
                    "close": close,
                    "currency": instrument_ccy[iid],
                }
            )

    # --- vols ---
    realised_vols: dict[str, float] = {}
    for ticker in EQUITY_TICKERS:
        realised_vols[ticker] = round(realised_vol(yahoo[ticker], ticker), 6)
    ndx_vol = round(vxn_close / 100.0, 6)
    vol_rows: list[dict[str, Any]] = []
    vol_sources: dict[str, str] = {}
    for ticker in EQUITY_TICKERS:
        vol_rows.append(
            {"instrument_id": ticker, "atm_vol_30d": realised_vols[ticker]}
        )
        if ticker == "NVDA":
            vol_sources[ticker] = (
                "1-year realised volatility (252 trading-day log returns "
                "ending 2026-12-15; yfinance live option chain reflects "
                "today, not 2026-12-15)"
            )
        else:
            vol_sources[ticker] = (
                "1-year realised volatility (252 trading-day log returns "
                "ending 2026-12-15)"
            )
    vol_rows.append({"instrument_id": "NDX", "atm_vol_30d": ndx_vol})
    vol_sources["NDX"] = (
        "Yahoo Finance ^VXN close on 2026-12-15 (CBOE Nasdaq-100 "
        "Volatility Index)"
    )
    for iid in ("OPT01", "OPT02", "OPT03", "OPT04", "FXFWD01", "CASH-EUR"):
        vol_rows.append({"instrument_id": iid, "atm_vol_30d": 0.0})
        vol_sources[iid] = "non-vol instrument: 0.0"

    # --- dividends ---
    div_rows: list[dict[str, Any]] = []
    for ticker in EQUITY_TICKERS:
        close = yahoo[ticker][AS_OF]
        dy = trailing_dividend_yield(
            dividends_raw[ticker], close, f"{ticker} dividends"
        )
        div_rows.append({"instrument_id": ticker, "dividend_yield": round(dy, 6)})
    ndx_dy = trailing_dividend_yield(
        dividends_raw["QQQ"], qqq_close, "QQQ dividends"
    )
    div_rows.append({"instrument_id": "NDX", "dividend_yield": round(ndx_dy, 6)})
    for iid in ("OPT01", "OPT02", "OPT03", "OPT04", "FXFWD01", "CASH-EUR"):
        div_rows.append({"instrument_id": iid, "dividend_yield": 0.0})

    # --- spreads: zero for every instrument ---
    all_instrument_ids = (
        EQUITY_TICKERS
        + ["NDX"]
        + ["OPT01", "OPT02", "OPT03", "OPT04", "FXFWD01", "CASH-EUR"]
    )
    spread_rows = [
        {"instrument_id": iid, "spread": 0.0} for iid in all_instrument_ids
    ]

    # --- strikes / quantities from real 2026-12-15 spots ---
    def round_to(x: float, step: float) -> float:
        return float(round(x / step) * step)

    opt01_strike = round_to(ndx_close * 0.95, 100.0)
    opt02_strike = round_to(ndx_close * 0.85, 500.0)
    opt03_strike = round_to(ndx_close * 1.15, 100.0)
    opt04_strike = round_to(nvda_close * 0.90, 5.0)
    if (
        abs(opt01_strike - 24400.0) > 1e-9
        or abs(opt02_strike - 22000.0) > 1e-9
        or abs(opt03_strike - 29600.0) > 1e-9
        or abs(opt04_strike - 105.0) > 1e-9
    ):
        raise RuntimeError(
            "option strikes moved from expected listed increments: "
            f"{opt01_strike}, {opt02_strike}, {opt03_strike}, {opt04_strike}"
        )
    opt01_qty = round(11_500_000.0 / (ndx_close * 100.0))
    opt04_qty = round(1_100_000.0 * eurusd_close / (nvda_close * 100.0))
    if opt01_qty != 4 or opt04_qty != 99:
        raise RuntimeError(
            f"option quantities moved from expected: OPT01={opt01_qty}, "
            f"OPT04={opt04_qty}"
        )
    opt02_qty = -4
    opt03_qty = -4

    # --- instruments ---
    instruments: list[dict[str, Any]] = []
    for ticker in EQUITY_TICKERS:
        issuer, sector, exchange = COMPANY_INFO[ticker]
        instruments.append(
            {
                "instrument_id": ticker,
                "type": "EQUITY",
                "currency": "USD",
                "terms": {
                    "issuer": issuer,
                    "country": "US",
                    "sector": sector,
                    "exchange": exchange,
                },
                "overlay": False,
                "base_instrument_id": None,
                "identifiers": make_identifier(ticker, "BBG_TICKER", ticker),
            }
        )
    instruments.append(
        {
            "instrument_id": "NDX",
            "type": "EQUITY",
            "currency": "USD",
            "terms": {
                "issuer": "Nasdaq-100 Index",
                "country": "US",
                "sector": "index",
                "exchange": "XNAS",
            },
            "overlay": False,
            "base_instrument_id": None,
            "identifiers": make_identifier("NDX", "BBG_TICKER", "^NDX"),
        }
    )
    option_specs = [
        ("OPT01", "NDX", opt01_strike, "EUROPEAN", "PUT", opt01_qty),
        ("OPT02", "NDX", opt02_strike, "EUROPEAN", "PUT", opt02_qty),
        ("OPT03", "NDX", opt03_strike, "EUROPEAN", "CALL", opt03_qty),
        ("OPT04", "NVDA", opt04_strike, "AMERICAN", "PUT", opt04_qty),
    ]
    for iid, underlying, strike, style, call_put, _qty in option_specs:
        instruments.append(
            {
                "instrument_id": iid,
                "type": "LISTED_OPTION",
                "currency": "USD",
                "terms": {
                    "underlying_instrument_id": underlying,
                    "strike": strike,
                    "expiry": "2027-06-18",
                    "call_put": call_put,
                    "style": style,
                    "multiplier": 100,
                },
                "overlay": False,
                "base_instrument_id": None,
                "identifiers": make_identifier(iid, "OCC", iid),
            }
        )
    instruments.append(
        {
            "instrument_id": "FXFWD01",
            "type": "FX_FORWARD",
            "currency": "EUR",
            "terms": {
                "buy_currency": "EUR",
                "buy_notional": FX_BUY_NOTIONAL,
                "sell_currency": "USD",
                "sell_notional": fx_sell_notional,
                "settlement_date": FX_SETTLE.isoformat(),
            },
            "overlay": False,
            "base_instrument_id": None,
            "identifiers": make_identifier(
                "FXFWD01", "BBG_TICKER", "EURUSD 2027-06-15 FWD"
            ),
        }
    )
    instruments.append(
        {
            "instrument_id": "CASH-EUR",
            "type": "CASH",
            "currency": "EUR",
            "terms": {},
            "overlay": False,
            "base_instrument_id": None,
            "identifiers": make_identifier("CASH-EUR", "BBG_TICKER", "EUR CASH"),
        }
    )

    # --- holdings (options/FX/cash values are finalized by the OCaml pricer) ---
    holdings: list[dict[str, Any]] = []
    for ticker in EQUITY_TICKERS:
        close_str = price_series[ticker][-1]
        close_dec = Decimal(close_str)
        shares = round(
            TARGET_WEIGHTS[ticker] * eurusd_close / yahoo[ticker][AS_OF]
        )
        mv = Decimal(int(shares)) * close_dec
        holdings.append(
            {
                "instrument_id": ticker,
                "quantity": str(int(shares)),
                "market_value_local": format(mv, "f"),
                "currency": "USD",
                "price": close_str,
                "raw_identifier": ticker,
                "raw_identifier_type": "BBG_TICKER",
            }
        )
    for iid, underlying, _strike, _style, _call_put, qty in option_specs:
        close_str = (
            price_series["NVDA"][-1]
            if underlying == "NVDA"
            else price_series["NDX"][-1]
        )
        holdings.append(
            {
                "instrument_id": iid,
                "quantity": str(qty),
                "market_value_local": "0",
                "currency": "USD",
                "price": close_str,
                "raw_identifier": iid,
                "raw_identifier_type": "OCC",
            }
        )
    holdings.append(
        {
            "instrument_id": "FXFWD01",
            "quantity": "1",
            "market_value_local": "0",
            "currency": "EUR",
            "price": "1.0",
            "raw_identifier": "EURUSD 2027-06-15 FWD",
            "raw_identifier_type": "BBG_TICKER",
        }
    )
    holdings.append(
        {
            "instrument_id": "CASH-EUR",
            "quantity": "0",
            "market_value_local": "0",
            "currency": "EUR",
            "price": "1.0",
            "raw_identifier": "EUR CASH",
            "raw_identifier_type": "BBG_TICKER",
        }
    )

    marketdata = {
        "prices": price_rows,
        "fx": fx_rows,
        "curves": curve_rows,
        "vols": vol_rows,
        "spreads": spread_rows,
        "dividends": div_rows,
    }

    fx_cross_check = {
        "pair": "EURUSD",
        "date": AS_OF,
        "yfinance_ticker": "EURUSD=X",
        "yfinance_close": eurusd_close,
        "ecb_series": "EXR/D.USD.EUR.SP00.A",
        "ecb_reference_rate": ecb_eurusd,
        "abs_diff": abs(eurusd_close - ecb_eurusd),
        "rel_diff": abs(eurusd_close - ecb_eurusd) / ecb_eurusd,
        "market_fx_rate_to_eur_usd": repr(usd_rate),
    }

    manifest: dict[str, Any] = {
        "generator": "risk-ai/fetch_ai_tech_hedged.py",
        "version": "ai-tech-hedged-2026-12-15",
        "as_of": AS_OF,
        "business_days": len(axis),
        "date_axis": {
            "calendar": "TARGET2",
            "start": axis_s[0],
            "end": axis_s[-1],
            "business_days": len(axis),
        },
        "counts": {
            "instruments": len(instruments),
            "holdings": len(holdings),
            **{k: len(v) for k, v in marketdata.items()},
        },
        "fx_cross_check": fx_cross_check,
        "fx_forward": fx_forward_info,
        "sources": {
            "equities_ndx_vxn_fx": (
                "Yahoo Finance via yfinance (auto_adjust=False), daily "
                "closes 2025-07-01..2026-12-15"
            ),
            "us_treasury": (
                "US Treasury daily Treasury par yield curve rates (2025, "
                "2026), bootstrapped to continuous zeros with "
                "data/src/riskai_data/curves.py::treasury_zero_from_dgs"
            ),
            "ecb_curve": (
                "ECB Data Portal YC/B.U2.EUR.4F.G_N_C.SV_C_YM (AAA "
                "government bond Svensson continuous spot rates)"
            ),
            "ecb_exr": "ECB Data Portal EXR/D.USD.EUR.SP00.A",
            "fx_forward": (
                "Covered interest parity F = S * exp((r_USD - r_EUR) * T) "
                "on the committed 2026-12-15 snapshot curves; no quoted "
                "EURUSD 6M forward/swap points dated <= 2026-12-15"
            ),
        },
        "vol_sources": vol_sources,
        "method": {
            "date_axis": (
                "TARGET2 business days 2025-07-22..2026-12-15 (360 days; "
                "superset of Demo's 300 days). On closed-exchange holidays "
                "prior real observations are carried forward."
            ),
            "us_treasury_zero_curve": "GOV:US:USD",
            "ecb_curve": (
                "ECB YC/B.U2.EUR.4F.G_N_C.SV_C_YM.SR_* stored as "
                "GOV:EA_AAA:EUR; the ECB 1M point is the 3M value "
                "flat-extrapolated (no SR_1M point in this series)"
            ),
            "ndx_option_strikes": (
                "OPT01 (95%) and OPT03 (115%) NDX strikes round to the "
                "nearest 100-point listed strike; OPT02 (85%) uses the "
                "500-point listed grid (21,869.21 -> 22,000, a listed "
                "strike); OPT04 (90% NVDA) uses 5-point strikes"
            ),
            "fx": "rate_to_eur = EUR per 1 unit; USD = 1 / EURUSD close",
            "fx_forward": (
                "FXFWD01 buys EUR 10,000,000 and sells USD 10,000,000 * F "
                "rounded to cents; F = S * exp((r_USD - r_EUR) * T) with "
                "S = 2026-12-15 EURUSD close, r_USD/r_EUR linearly "
                "interpolated on the Q14 zero grid, T = 182/365 ACT/365 "
                "to 2027-06-15"
            ),
            "realised_vol": (
                "sample stdev (ddof=1) of 252 observed trading-day log "
                "returns * sqrt(252)"
            ),
            "dividends": (
                "ln(1 + sum(dividends in (2025-12-15, 2026-12-15]) / "
                "unadjusted close on 2026-12-15)"
            ),
        },
        "engine_pricing": None,
    }
    return {
        "instruments": instruments,
        "holdings": holdings,
        "marketdata": marketdata,
        "config": build_config(),
        "manifest": manifest,
    }


def write_snapshot(snapshot: dict[str, Any], out_dir: Path = OUT_DIR) -> None:
    out_dir.mkdir(parents=True, exist_ok=True)
    files: dict[str, bytes] = {}

    def put(name: str, data: bytes) -> None:
        files[name] = data

    put(
        "instruments.json",
        json.dumps(snapshot["instruments"], indent=2, sort_keys=True).encode(),
    )
    put(
        "holdings.json",
        json.dumps(snapshot["holdings"], indent=2, sort_keys=True).encode(),
    )
    password_cols = [
        "instrument_id",
        "quantity",
        "market_value_local",
        "currency",
        "price",
        "raw_identifier",
        "raw_identifier_type",
    ]
    csv_lines = [",".join(password_cols)]
    for h in snapshot["holdings"]:
        csv_lines.append(",".join(str(h[c]) for c in password_cols))
    put("holdings.csv", ("\n".join(csv_lines) + "\n").encode())
    put(
        "marketdata.json",
        json.dumps(snapshot["marketdata"], indent=2, sort_keys=True).encode(),
    )
    put(
        "config.json",
        json.dumps(snapshot["config"], indent=2, sort_keys=True).encode(),
    )

    md_cols = {
        "prices": ("instrument_id", "date", "close", "currency"),
        "fx": ("date", "currency", "rate_to_eur"),
        "curves": ("date", "curve_id", "tenor", "tenor_years", "zero_rate"),
        "vols": ("instrument_id", "atm_vol_30d"),
        "spreads": ("instrument_id", "spread"),
        "dividends": ("instrument_id", "dividend_yield"),
    }
    for name, cols in md_cols.items():
        lines = [",".join(cols)]
        for row in snapshot["marketdata"][name]:
            lines.append(",".join(str(row[c]) for c in cols))
        put(f"marketdata/{name}.csv", ("\n".join(lines) + "\n").encode())

    manifest = dict(snapshot["manifest"])
    manifest["files"] = {
        name: {"sha256": sha256_hex(data), "bytes": len(data)}
        for name, data in sorted(files.items())
    }
    manifest_bytes = json.dumps(manifest, indent=2, sort_keys=True).encode()
    files["manifest.json"] = manifest_bytes

    for name, data in sorted(files.items()):
        path = out_dir / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(data)

    # Self-verify round-trip + hashes.
    for name, data in files.items():
        path = out_dir / name
        if path.read_bytes() != data:
            raise RuntimeError(f"roundtrip mismatch: {name}")
    man = json.loads((out_dir / "manifest.json").read_text())
    for name, meta in man["files"].items():
        if sha256_hex((out_dir / name).read_bytes()) != meta["sha256"]:
            raise RuntimeError(f"sha mismatch: {name}")


def main() -> int:
    snapshot = build_snapshot()
    write_snapshot(snapshot)
    c = snapshot["manifest"]["counts"]
    print(
        f"ai-tech-hedged-2026-12-15 as_of={AS_OF} "
        f"days={snapshot['manifest']['business_days']}: "
        f"{c['instruments']} instruments, {c['holdings']} holdings, "
        f"prices={c['prices']} fx={c['fx']} curves={c['curves']} "
        f"vols={c['vols']} spreads={c['spreads']} dividends={c['dividends']}"
    )
    print(f"wrote {OUT_DIR}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
