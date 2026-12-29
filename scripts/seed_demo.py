#!/usr/bin/env python3
"""Idempotently seed the Demo entity/portfolio and its market/factor inputs.

RIS-23: the Demo portfolio uses the same public tables and load path as any
client portfolio. The script:

* regenerates the deterministic Gold-curve fixture
  (``python/export_fixtures.py --seed 42 --curve-profile gold``) and the
  contract-v1 synthetic stress panel
  (``python/gen_stress_panel.py --seed 42 --days 750``);
* inserts the Demo entity, portfolio, one EUR share class, the 16 fixture
  positions, the 16 shared reference instruments, all six market-data sets,
  and the persisted factor definitions/observations used by macro stress;
* uses deterministic UUIDs (uuid5) and ``ON CONFLICT DO NOTHING`` so re-running
  never duplicates rows and never overwrites later user edits;
* compares the existing conflicting rows after inserting and prints a clear
  warning (without overwriting them) when values differ.

Connection uses ``DATABASE_URL`` when set, otherwise ``PG*`` / ``POSTGRES_*``
with the same defaults as ``db/migrate.sh``. Only stdlib Python + psql.
"""

from __future__ import annotations

import csv
import hashlib
import json
import math
import os
import subprocess
import sys
import uuid
from pathlib import Path
from typing import Any

ROOT = Path(__file__).resolve().parents[1]
FIXTURE_DIR = ROOT / "fixtures" / "demo-v1"
PANEL_DIR = ROOT / "fixtures" / "stress-synthetic-v1"

DEMO_NS = uuid.uuid5(uuid.NAMESPACE_URL, "riskai:seed:demo:portfolio-schema:v1")


def demo_uuid(name: str) -> str:
    return str(uuid.uuid5(DEMO_NS, name))


ENTITY_ID = demo_uuid("entity:demo")
PORTFOLIO_ID = demo_uuid("portfolio:demo")
SHARE_CLASS_ID = demo_uuid("share_class:demo:eur")

SPEC_VERSION = "v2"
DEMO_STRESS_MACRO = [
    {
        "id": "risk_off",
        "label": "Risk-off",
        "kind": "hypothetical",
        "horizon_days": 1,
        "shocks": [
            {"factor_id": "EQ_WORLD", "value": -0.10, "unit": "decimal"},
            {"factor_id": "RATE_EUR_LEVEL", "value": -0.005, "unit": "diff"},
            {"factor_id": "CRED_IG", "value": 0.0015, "unit": "diff"},
            {"factor_id": "VOL_EQ_VIX", "value": 10.0, "unit": "vol_pts"},
        ],
        "window": None,
    }
]

# ---------------------------------------------------------------------------
# Factor definitions mirroring lib/engine/factors.ml (MVP specs + H1 order).
# ---------------------------------------------------------------------------

TENORS = ("3M", "2Y", "5Y", "10Y", "30Y")


def _weighted(constituents: list[str], weights: list[float]) -> dict[str, Any]:
    return {"tag": "weighted", "constituents": constituents, "weights": weights}


def _curve_pc(series_ids: list[str], pc_index: int) -> dict[str, Any]:
    return {"tag": "curve_pc", "series_ids": series_ids, "pc_index": pc_index}


def _diff_series(series_id: str) -> dict[str, Any]:
    return {"tag": "diff_series", "series_id": series_id}


MVP_SPECS: list[dict[str, Any]] = []
MVP_SPECS.extend(
    [
        {
            "id": "EQ_WORLD",
            "family": "equity",
            "construct": _weighted(
                ["IDX:SPX", "IDX:SXXP", "IDX:TOPIX", "IDX:FTSE", "IDX:HSI"],
                [0.2, 0.2, 0.2, 0.2, 0.2],
            ),
            "ret_type": "log",
        },
        {
            "id": "FX_USD_BASKET",
            "family": "fx",
            "construct": _weighted(["FX:USD"], [1.0]),
            "ret_type": "log",
        },
        {
            "id": "FX_EUR_BASKET",
            "family": "fx",
            "construct": _weighted(["FX:GBP", "FX:JPY"], [0.5, 0.5]),
            "ret_type": "log",
        },
        {
            "id": "EQ_EUROPE",
            "family": "equity",
            "construct": _weighted(["IDX:SXXP"], [1.0]),
            "ret_type": "log",
        },
        {
            "id": "EQ_US",
            "family": "equity",
            "construct": _weighted(["IDX:SPX"], [1.0]),
            "ret_type": "log",
        },
        {
            "id": "EQ_JP",
            "family": "equity",
            "construct": _weighted(["IDX:TOPIX"], [1.0]),
            "ret_type": "log",
        },
    ]
)
for _bloc in ("USD", "EUR", "GBP", "JPY"):
    _series = [f"YLD:{_bloc}:{tenor}" for tenor in TENORS]
    for _pc, _suffix in ((0, "LEVEL"), (1, "SLOPE"), (2, "CURV")):
        MVP_SPECS.append(
            {
                "id": f"RATE_{_bloc}_{_suffix}",
                "family": "rates",
                "construct": _curve_pc(_series, _pc),
                "ret_type": "diff",
            }
        )
MVP_SPECS.extend(
    [
        {
            "id": "CRED_IG",
            "family": "credit",
            "construct": _diff_series("SPRD:IG_USD"),
            "ret_type": "diff",
        },
        {
            "id": "CRED_HY",
            "family": "credit",
            "construct": _diff_series("SPRD:HY_USD"),
            "ret_type": "diff",
        },
        {
            "id": "VOL_EQ_VIX",
            "family": "vol",
            "construct": _diff_series("VOL:VIX"),
            "ret_type": "diff",
        },
        {
            "id": "CMD_OIL",
            "family": "commodity",
            "construct": _weighted(["FUT:OIL"], [1.0]),
            "ret_type": "log",
        },
    ]
)

H1_HIERARCHY = [
    "EQ_WORLD",
    "FX_USD_BASKET",
    "FX_EUR_BASKET",
    "FX_EM_BASKET",
    "FX_CARRY",
    "FX_VALUE",
    "FX_TS_MOM",
    "FX_CS_MOM",
    "EQ_EUROPE",
    "EQ_ASIA_EX_JP",
    "EQ_LATAM",
    "EQ_MEA",
    "EQ_US",
    "EQ_JP",
    "EQ_UK",
    "EQ_CN_HK",
    "RATE_USD_LEVEL",
    "RATE_EUR_LEVEL",
    "RATE_GBP_LEVEL",
    "RATE_JPY_LEVEL",
    "RATE_USD_SLOPE",
    "RATE_EUR_SLOPE",
    "RATE_GBP_SLOPE",
    "RATE_JPY_SLOPE",
    "RATE_USD_CURV",
    "RATE_EUR_CURV",
    "RATE_GBP_CURV",
    "RATE_JPY_CURV",
    "CRED_IG",
    "CRED_HY",
    "VOL_EQ_VIX",
    "VOL_EQ_TERM",
    "VOL_RATES",
    "VOL_FX",
    "CMD_OIL",
    "CMD_GAS",
    "CMD_METALS",
    "CMD_AGRI",
    "EQ_STYLE_VALUE",
    "EQ_STYLE_MOM",
    "EQ_STYLE_SIZE",
    "EQ_STYLE_QUALITY",
    "EQ_STYLE_LOWVOL",
    "EQ_STYLE_LEVERAGE",
    "EQ_SEC_FIN",
    "EQ_SEC_ENERGY",
    "EQ_SEC_TECH",
    "EQ_SEC_HEALTH",
    "EQ_SEC_INDUSTRIALS",
    "EQ_SEC_MATERIALS",
    "EQ_SEC_CONSUMER",
    "EQ_SEC_UTIL_RE",
]


def _factor_spec_json(spec: dict[str, Any]) -> dict[str, Any]:
    return {
        "id": spec["id"],
        "family": spec["family"],
        "construct": spec["construct"],
        "return_type": spec["ret_type"],
        "calendar": "intersection",
        "lag": 0,
        "zscore": False,
    }


def compute_factor_panel(
    panel_dir: Path,
) -> tuple[list[str], list[str], dict[str, list[float]], str]:
    """Build the MVP factor panel (contract-v1 panel -> daily factor changes).

    Mirrors lib/engine/factors.ml: intersection alignment per factor, log/diff
    transforms, weighted baskets, signed curve PCs, then intersection of the
    built factor date axes in frozen hierarchy order.
    """
    manifest = json.loads((panel_dir / "manifest.json").read_text())
    if manifest.get("contract_version") != 1:
        raise RuntimeError(f"unsupported stress panel contract: {manifest.get('contract_version')}")
    vintage = str(manifest["vintage"])
    series: dict[str, list[tuple[str, float]]] = {}
    with (panel_dir / "series_panel.csv").open(newline="") as fh:
        for row in csv.DictReader(fh):
            series.setdefault(row["series_id"], []).append((row["date"], float(row["value"])))
    for obs in series.values():
        obs.sort(key=lambda item: item[0])

    def aligned(ids: list[str]) -> tuple[list[str], list[list[float]]]:
        per = [(sid, dict(series[sid]), [d for d, _ in series[sid]]) for sid in ids]
        first_dates = per[0][2]
        dates: list[str] = []
        rows: list[list[float]] = []
        for d in first_dates:
            if all(d in lookup for _, lookup, _ in per):
                dates.append(d)
                rows.append([lookup[d] for _, lookup, _ in per])
        return dates, rows

    def transform(ret_type: str, levels: list[list[float]]) -> list[list[float]]:
        out = []
        for i in range(len(levels) - 1):
            a_row, b_row = levels[i], levels[i + 1]
            if ret_type == "log":
                out.append(
                    [math.log(b / a) for a, b in zip(a_row, b_row, strict=True)]
                )
            elif ret_type == "diff":
                out.append([b - a for a, b in zip(a_row, b_row, strict=True)])
            elif ret_type == "simple":
                out.append(
                    [(b / a) - 1.0 for a, b in zip(a_row, b_row, strict=True)]
                )
            else:
                raise RuntimeError(f"unknown return_type {ret_type}")
        return out

    def sample_covariance(rows: list[list[float]]) -> list[list[float]]:
        n = len(rows)
        k = len(rows[0])
        mean = [sum(rows[i][j] for i in range(n)) / n for j in range(k)]
        cov = [[0.0] * k for _ in range(k)]
        denom = float(n - 1)
        for i in range(n):
            da = [rows[i][a] - mean[a] for a in range(k)]
            for a in range(k):
                for b in range(k):
                    cov[a][b] += da[a] * (rows[i][b] - mean[b]) / denom
        return cov

    def jacobi_eigh(matrix: list[list[float]]) -> tuple[list[float], list[list[float]]]:
        n = len(matrix)
        a = [row[:] for row in matrix]
        v = [[1.0 if i == j else 0.0 for j in range(n)] for i in range(n)]

        def off_norm() -> float:
            total = 0.0
            for i in range(n):
                for j in range(i):
                    total += a[i][j] * a[i][j]
            return math.sqrt(total)

        for _sweep in range(100):
            if off_norm() < 1e-15:
                break
            for p in range(n - 1):
                for q in range(p + 1, n):
                    apq = a[p][q]
                    if abs(apq) > 1e-300:
                        app = a[p][p]
                        aqq = a[q][q]
                        theta = (aqq - app) / (2.0 * apq)
                        t = (1.0 if theta >= 0.0 else -1.0) / (
                            abs(theta) + math.sqrt(theta * theta + 1.0)
                        )
                        c = 1.0 / math.sqrt(t * t + 1.0)
                        s = t * c
                        for k in range(n):
                            if k != p and k != q:
                                akp = a[k][p]
                                akq = a[k][q]
                                nkp = c * akp - s * akq
                                nkq = s * akp + c * akq
                                a[k][p] = nkp
                                a[p][k] = nkp
                                a[k][q] = nkq
                                a[q][k] = nkq
                        a[p][p] = c * c * app - 2.0 * c * s * apq + s * s * aqq
                        a[q][q] = s * s * app + 2.0 * c * s * apq + c * c * aqq
                        a[p][q] = 0.0
                        a[q][p] = 0.0
                        for k in range(n):
                            vkp = v[k][p]
                            vkq = v[k][q]
                            v[k][p] = c * vkp - s * vkq
                            v[k][q] = s * vkp + c * vkq
        return [a[i][i] for i in range(n)], v

    def parse_tenor_years(sid: str) -> float | None:
        if ":" not in sid:
            return None
        token = sid.rsplit(":", 1)[1]
        if len(token) < 2:
            return None
        unit = token[-1]
        mult = {"D": 1.0 / 365.0, "W": 7.0 / 365.0, "M": 1.0 / 12.0, "Y": 1.0}.get(unit)
        if mult is None:
            return None
        try:
            value = float(token[:-1])
        except ValueError:
            return None
        if math.isfinite(value) and value > 0.0:
            return value * mult
        return None

    def signed_largest_sign(loadings: list[float]) -> float:
        amax = 0.0
        for value in loadings:
            if abs(value) > abs(amax):
                amax = value
        return 1.0 if amax >= 0.0 else -1.0

    def pc_sign(pc_index: int, series_ids: list[str], loadings: list[float]) -> float:
        maturities = [parse_tenor_years(sid) for sid in series_ids]
        if any(m is None for m in maturities) or len(set(maturities)) != len(maturities):
            return signed_largest_sign(loadings)
        order = sorted(range(len(series_ids)), key=lambda j: float(maturities[j]))
        if pc_index == 1:
            diff = loadings[order[-1]] - loadings[order[0]]
            if abs(diff) < 1e-12:
                return signed_largest_sign(loadings)
            return 1.0 if diff > 0.0 else -1.0
        if pc_index == 2:
            belly = loadings[order[(len(order) - 1) // 2]]
            if abs(belly) < 1e-12:
                return signed_largest_sign(loadings)
            return 1.0 if belly > 0.0 else -1.0
        return signed_largest_sign(loadings)

    def build_one(spec: dict[str, Any]) -> tuple[list[str], list[float]]:
        construct = spec["construct"]
        tag = construct["tag"]
        if tag == "weighted":
            ids = list(construct["constituents"])
            weights = [float(w) for w in construct["weights"]]
            sw = sum(weights)
            weights = [w / sw for w in weights]
            dates, levels = aligned(ids)
            rets = transform(spec["ret_type"], levels)
            col = []
            for row in rets:
                total = 0.0
                for j, weight in enumerate(weights):
                    total += row[j] * weight
                col.append(total)
            return dates[1:], col
        if tag == "diff_series":
            dates, levels = aligned([construct["series_id"]])
            diffs = transform("diff", levels)
            return dates[1:], [row[0] for row in diffs]
        if tag == "curve_pc":
            ids = list(construct["series_ids"])
            pc_index = int(construct["pc_index"])
            dates, levels = aligned(ids)
            diffs = transform("diff", levels)
            vals, vecs = jacobi_eigh(sample_covariance(diffs))
            order = sorted(range(len(ids)), key=lambda j: vals[j], reverse=True)
            t = order[pc_index]
            loadings = [vecs[j][t] for j in range(len(ids))]
            sign = pc_sign(pc_index, ids, loadings)
            oriented = [sign * x for x in loadings]
            col = []
            for row in diffs:
                total = 0.0
                for j, loading in enumerate(oriented):
                    total += row[j] * loading
                col.append(total)
            return dates[1:], col
        raise RuntimeError(f"unsupported construct tag {tag}")

    built: list[tuple[str, list[str], list[float]]] = []
    for spec in MVP_SPECS:
        dates, col = build_one(spec)
        built.append((spec["id"], dates, col))
    lookup: dict[tuple[str, str], float] = {}
    for fid, dates, col in built:
        for d, value in zip(dates, col, strict=True):
            lookup[(fid, d)] = value
    built_ids = {fid for fid, _, _ in built}
    ordered_ids = [fid for fid in H1_HIERARCHY if fid in built_ids]
    first_dates = built[0][1]
    common = [
        d
        for d in first_dates
        if all((fid, d) in lookup for fid in ordered_ids)
    ]
    if not common:
        raise RuntimeError("factor panel date intersection is empty")
    values = {
        fid: [lookup[(fid, d)] for d in common]
        for fid in ordered_ids
    }
    return ordered_ids, common, values, vintage


# ---------------------------------------------------------------------------
# Fixture + stress panel generation and SQL staging.
# ---------------------------------------------------------------------------

def generate_inputs() -> None:
    run = subprocess.run(
        [
            sys.executable,
            str(ROOT / "python" / "export_fixtures.py"),
            "--out",
            str(FIXTURE_DIR),
            "--seed",
            "42",
            "--curve-profile",
            "gold",
        ],
        check=True,
        capture_output=True,
        text=True,
    )
    print(run.stdout.strip())
    run = subprocess.run(
        [
            sys.executable,
            str(ROOT / "python" / "gen_stress_panel.py"),
            "--out",
            str(PANEL_DIR),
            "--seed",
            "42",
            "--days",
            "750",
        ],
        check=True,
        capture_output=True,
        text=True,
    )
    print(run.stdout.strip())


def copy_value(value: Any) -> str:
    if value is None:
        return r"\N"
    if isinstance(value, bool):
        return "true" if value else "false"
    text = str(value)
    return (
        text.replace("\\", "\\\\")
        .replace("\t", "\\t")
        .replace("\n", "\\n")
        .replace("\r", "\\r")
    )


def emit_copy(lines: list[str], table: str, columns: list[str], rows: list[list[Any]]) -> None:
    lines.append(
        f"COPY {table} ({', '.join(columns)}) FROM STDIN WITH (FORMAT text, NULL '\\N');"
    )
    for row in rows:
        lines.append("\t".join(copy_value(v) for v in row))
    lines.append(r"\.")


def emit_conflict(
    lines: list[str], table: str, cte_body: str
) -> None:
    lines.append(
        f"""
WITH conf AS (
{cte_body}
)
SELECT '__CONFLICT__', '{table}', count(*),
       coalesce((
         SELECT string_agg(k, ', ' ORDER BY k)
         FROM (SELECT k FROM conf ORDER BY k LIMIT 5) z
       ), '')
FROM conf;
"""
    )


def build_seed_sql() -> tuple[str, dict[str, list[Any]]]:
    instruments_fixture = json.loads((FIXTURE_DIR / "instruments.json").read_text())
    holdings_fixture = json.loads((FIXTURE_DIR / "holdings.json").read_text())
    marketdata = json.loads((FIXTURE_DIR / "marketdata.json").read_text())
    manifest = json.loads((FIXTURE_DIR / "manifest.json").read_text())
    as_of = str(manifest["as_of"])

    factor_ids, factor_dates, factor_values, data_vintage = compute_factor_panel(PANEL_DIR)

    entity_rows = [[ENTITY_ID, "Demo"]]

    var_limit = {
        "type": "pct_nav",
        "value": "0.05",
        "horizon_days": 20,
        "confidence": 0.99,
    }
    run_config = {"stress_macro": DEMO_STRESS_MACRO}
    portfolio_rows = [
        [
            PORTFOLIO_ID,
            ENTITY_ID,
            "Demo",
            "Multi-asset",
            "EUR",
            "LU",
            json.dumps([1, 20], separators=(",", ":")),
            "0.99",
            "sqrt_h",
            json.dumps(var_limit, separators=(",", ":")),
            json.dumps(run_config, separators=(",", ":")),
            1,
        ]
    ]

    share_class_rows = [
        [
            SHARE_CLASS_ID,
            ENTITY_ID,
            PORTFOLIO_ID,
            "DEMO-EUR",
            "Demo EUR Accumulating",
            "EUR",
            "accumulating",
            False,
        ]
    ]

    instrument_rows = []
    for inst in instruments_fixture:
        identifiers = inst.get("identifiers", [])
        instrument_rows.append(
            [
                inst["instrument_id"],
                None,  # shared/global reference instrument
                inst["type"],
                inst["currency"],
                json.dumps(inst.get("terms", {}), separators=(",", ":"), sort_keys=True),
                bool(inst.get("overlay", False)),
                inst.get("base_instrument_id"),
                json.dumps(identifiers, separators=(",", ":"), sort_keys=True),
            ]
        )

    position_rows = []
    for holding in holdings_fixture:
        position_rows.append(
            [
                demo_uuid(f"position:demo:{as_of}:{holding['instrument_id']}"),
                ENTITY_ID,
                PORTFOLIO_ID,
                SHARE_CLASS_ID,
                as_of,
                holding["instrument_id"],
                holding["quantity"],
                holding["market_value_local"],
                holding["currency"],
                holding.get("price"),
                holding.get("raw_identifier", ""),
                holding.get("raw_identifier_type", ""),
            ]
        )

    prices_rows = [
        [r["instrument_id"], r["date"], r["close"], r["currency"]]
        for r in marketdata["prices"]
    ]
    fx_rows = [
        [r["date"], r["currency"], r["rate_to_eur"]] for r in marketdata["fx"]
    ]
    curve_rows = [
        [
            r["date"],
            r["curve_id"],
            r["tenor"],
            r["tenor_years"],
            r["zero_rate"],
        ]
        for r in marketdata["curves"]
    ]
    vol_rows = [
        [r["instrument_id"], r["atm_vol_30d"]] for r in marketdata["vols"]
    ]
    spread_rows = [[r["instrument_id"], r["spread"]] for r in marketdata["spreads"]]
    dividend_rows = [
        [r["instrument_id"], r["dividend_yield"]]
        for r in marketdata["dividends"]
    ]

    factor_definition_rows = []
    for spec in MVP_SPECS:
        spec_json = _factor_spec_json(spec)
        spec_text = json.dumps(spec_json, separators=(",", ":"), ensure_ascii=False)
        spec_hash = "md5:" + hashlib.md5(spec_text.encode()).hexdigest()
        factor_definition_rows.append(
            [
                spec["id"],
                SPEC_VERSION,
                spec["family"],
                spec_text,
                spec_hash,
            ]
        )

    factor_observation_rows = []
    for fid in factor_ids:
        for d, value in zip(factor_dates, factor_values[fid], strict=True):
            factor_observation_rows.append(
                [fid, SPEC_VERSION, data_vintage, d, None, repr(value)]
            )

    hierarchy_rows = [
        [
            "H1",
            json.dumps(H1_HIERARCHY, separators=(",", ":")),
            factor_dates[0] if factor_dates else "2023-01-02",
            "seeded by scripts/seed_demo.py",
        ]
    ]

    lines: list[str] = []
    lines.append("\\set ON_ERROR_STOP on")
    lines.append("BEGIN;")

    temp_tables = [
        ("_seed_entities", ["id", "name"], entity_rows),
        (
            "_seed_portfolios",
            [
                "id",
                "entity_id",
                "name",
                "strategy",
                "base_currency",
                "domicile",
                "var_horizons",
                "confidence",
                "horizon_method",
                "var_limit",
                "run_config",
                "version",
            ],
            portfolio_rows,
        ),
        (
            "_seed_share_classes",
            [
                "id",
                "entity_id",
                "portfolio_id",
                "code",
                "name",
                "currency",
                "distribution_policy",
                "hedged",
            ],
            share_class_rows,
        ),
        (
            "_seed_instruments",
            [
                "instrument_id",
                "entity_id",
                "type",
                "currency",
                "terms",
                "overlay",
                "base_instrument_id",
                "identifiers",
            ],
            instrument_rows,
        ),
        (
            "_seed_positions",
            [
                "id",
                "entity_id",
                "portfolio_id",
                "share_class_id",
                "as_of",
                "instrument_id",
                "quantity",
                "market_value_local",
                "currency",
                "price",
                "raw_identifier",
                "raw_identifier_type",
            ],
            position_rows,
        ),
        (
            "_seed_market_prices",
            ["instrument_id", "date", "close", "currency"],
            prices_rows,
        ),
        ("_seed_market_fx", ["date", "currency", "rate_to_eur"], fx_rows),
        (
            "_seed_market_curves",
            ["date", "curve_id", "tenor", "tenor_years", "zero_rate"],
            curve_rows,
        ),
        ("_seed_market_vols", ["instrument_id", "atm_vol_30d"], vol_rows),
        ("_seed_market_spreads", ["instrument_id", "spread"], spread_rows),
        ("_seed_market_dividends", ["instrument_id", "dividend_yield"], dividend_rows),
        (
            "_seed_factor_definitions",
            ["factor_id", "spec_version", "family", "spec", "spec_hash"],
            factor_definition_rows,
        ),
        (
            "_seed_factor_observations",
            ["factor_id", "spec_version", "data_vintage", "date", "level", "ret"],
            factor_observation_rows,
        ),
        (
            "_seed_hierarchy",
            ["version_id", "factors", "effective_from", "change_log"],
            hierarchy_rows,
        ),
    ]
    for table, columns, rows in temp_tables:
        lines.append(
            f"CREATE TEMP TABLE {table} ({', '.join(f'{c} text' for c in columns)}) ON COMMIT DROP;"
        )
        emit_copy(lines, table, columns, rows)

    # Inserts: plain rows into the same tables client imports use.
    lines.extend(
        [
            """
INSERT INTO entities (id, name)
SELECT id, name FROM _seed_entities
ON CONFLICT DO NOTHING;

INSERT INTO portfolios
  (id, entity_id, name, strategy, base_currency, domicile, var_horizons,
   confidence, horizon_method, var_limit, run_config, version)
SELECT id, entity_id, name, strategy, base_currency, domicile,
       var_horizons::jsonb, confidence::double precision, horizon_method,
       var_limit::jsonb, run_config::jsonb, version::int
FROM _seed_portfolios
ON CONFLICT DO NOTHING;

INSERT INTO share_classes
  (id, entity_id, portfolio_id, code, name, currency, distribution_policy, hedged)
SELECT id, entity_id, portfolio_id, code, name, currency,
       distribution_policy, hedged::boolean
FROM _seed_share_classes
ON CONFLICT DO NOTHING;

INSERT INTO instruments
  (instrument_id, entity_id, type, currency, terms, overlay, base_instrument_id, identifiers)
SELECT instrument_id, entity_id, type, currency, terms::jsonb,
       overlay::boolean, base_instrument_id, identifiers::jsonb
FROM _seed_instruments
ON CONFLICT DO NOTHING;

INSERT INTO portfolio_positions
  (id, entity_id, portfolio_id, share_class_id, as_of, instrument_id, quantity,
   market_value_local, currency, price, raw_identifier, raw_identifier_type)
SELECT id, entity_id, portfolio_id, share_class_id,
       as_of::date, instrument_id, quantity::numeric, market_value_local::numeric,
       currency, price::numeric, raw_identifier, raw_identifier_type
FROM _seed_positions
ON CONFLICT DO NOTHING;

INSERT INTO market_prices (instrument_id, date, close, currency)
SELECT instrument_id, date::date, close::numeric, currency
FROM _seed_market_prices
ON CONFLICT DO NOTHING;

INSERT INTO market_fx (date, currency, rate_to_eur)
SELECT date::date, currency, rate_to_eur::numeric
FROM _seed_market_fx
ON CONFLICT DO NOTHING;

INSERT INTO market_curves (date, curve_id, tenor, tenor_years, zero_rate)
SELECT date::date, curve_id, tenor, tenor_years::double precision,
       zero_rate::double precision
FROM _seed_market_curves
ON CONFLICT DO NOTHING;

INSERT INTO market_vols (instrument_id, atm_vol_30d)
SELECT instrument_id, atm_vol_30d::double precision
FROM _seed_market_vols
ON CONFLICT DO NOTHING;

INSERT INTO market_spreads (instrument_id, spread)
SELECT instrument_id, spread::double precision
FROM _seed_market_spreads
ON CONFLICT DO NOTHING;

INSERT INTO market_dividends (instrument_id, dividend_yield)
SELECT instrument_id, dividend_yield::double precision
FROM _seed_market_dividends
ON CONFLICT DO NOTHING;

INSERT INTO hierarchy_version (version_id, factors, effective_from, change_log)
SELECT version_id, factors::jsonb, effective_from::date, change_log
FROM _seed_hierarchy
ON CONFLICT DO NOTHING;

INSERT INTO factor_definition (factor_id, spec_version, family, spec, spec_hash)
SELECT factor_id, spec_version, family, spec::jsonb, spec_hash
FROM _seed_factor_definitions
ON CONFLICT DO NOTHING;

INSERT INTO factor_observations
  (factor_id, spec_version, data_vintage, date, level, ret)
SELECT factor_id, spec_version, data_vintage, date::date,
       level::double precision, ret::double precision
FROM _seed_factor_observations
ON CONFLICT DO NOTHING;
"""
        ]
    )

    # Conflict detection after inserts (existing rows left untouched).
    emit_conflict(
        lines,
        "entities",
        """
  SELECT s.id AS k
  FROM _seed_entities s
  JOIN entities t ON t.id = s.id
  WHERE t.name IS DISTINCT FROM s.name
""",
    )
    emit_conflict(
        lines,
        "portfolios",
        """
  SELECT s.id AS k
  FROM _seed_portfolios s
  JOIN portfolios t ON t.id = s.id
  WHERE t.entity_id IS DISTINCT FROM s.entity_id
     OR t.name IS DISTINCT FROM s.name
     OR t.strategy IS DISTINCT FROM s.strategy
     OR t.base_currency IS DISTINCT FROM s.base_currency
     OR t.domicile IS DISTINCT FROM s.domicile
     OR t.var_horizons IS DISTINCT FROM s.var_horizons::jsonb
     OR t.confidence IS DISTINCT FROM s.confidence::double precision
     OR t.horizon_method IS DISTINCT FROM s.horizon_method
     OR t.var_limit IS DISTINCT FROM s.var_limit::jsonb
     OR t.run_config IS DISTINCT FROM s.run_config::jsonb
     OR t.version IS DISTINCT FROM s.version::int
     OR t.archived_at IS NOT NULL
""",
    )
    emit_conflict(
        lines,
        "share_classes",
        """
  SELECT s.id AS k
  FROM _seed_share_classes s
  JOIN share_classes t ON t.id = s.id
  WHERE t.entity_id IS DISTINCT FROM s.entity_id
     OR t.portfolio_id IS DISTINCT FROM s.portfolio_id
     OR t.code IS DISTINCT FROM s.code
     OR t.name IS DISTINCT FROM s.name
     OR t.currency IS DISTINCT FROM s.currency
     OR t.distribution_policy IS DISTINCT FROM s.distribution_policy
     OR t.hedged IS DISTINCT FROM s.hedged::boolean
""",
    )
    emit_conflict(
        lines,
        "instruments",
        """
  SELECT s.instrument_id AS k
  FROM _seed_instruments s
  JOIN instruments t
    ON t.instrument_id = s.instrument_id AND t.entity_id IS NULL
  WHERE t.type IS DISTINCT FROM s.type
     OR t.currency IS DISTINCT FROM s.currency
     OR t.terms IS DISTINCT FROM s.terms::jsonb
     OR t.overlay IS DISTINCT FROM s.overlay::boolean
     OR t.base_instrument_id IS DISTINCT FROM s.base_instrument_id
     OR t.identifiers IS DISTINCT FROM s.identifiers::jsonb
""",
    )
    emit_conflict(
        lines,
        "portfolio_positions",
        """
  SELECT s.portfolio_id || ':' || s.as_of || ':' || s.instrument_id AS k
  FROM _seed_positions s
  JOIN portfolio_positions t
    ON t.portfolio_id = s.portfolio_id
   AND t.as_of = s.as_of::date
   AND t.instrument_id = s.instrument_id
   AND t.share_class_id IS NOT DISTINCT FROM s.share_class_id
  WHERE t.id IS DISTINCT FROM s.id
     OR t.entity_id IS DISTINCT FROM s.entity_id
     OR t.quantity IS DISTINCT FROM s.quantity::numeric
     OR t.market_value_local IS DISTINCT FROM s.market_value_local::numeric
     OR t.currency IS DISTINCT FROM s.currency
     OR t.price IS DISTINCT FROM s.price::numeric
     OR t.raw_identifier IS DISTINCT FROM s.raw_identifier
     OR t.raw_identifier_type IS DISTINCT FROM s.raw_identifier_type
""",
    )
    emit_conflict(
        lines,
        "market_prices",
        """
  SELECT s.instrument_id || '@' || s.date AS k
  FROM _seed_market_prices s
  JOIN market_prices t
    ON t.instrument_id = s.instrument_id AND t.date = s.date::date
  WHERE t.close IS DISTINCT FROM s.close::numeric
     OR t.currency IS DISTINCT FROM s.currency
""",
    )
    emit_conflict(
        lines,
        "market_fx",
        """
  SELECT s.date || ':' || s.currency AS k
  FROM _seed_market_fx s
  JOIN market_fx t
    ON t.date = s.date::date AND t.currency = s.currency
  WHERE t.rate_to_eur IS DISTINCT FROM s.rate_to_eur::numeric
""",
    )
    emit_conflict(
        lines,
        "market_curves",
        """
  SELECT s.date || ':' || s.curve_id || ':' || s.tenor AS k
  FROM _seed_market_curves s
  JOIN market_curves t
    ON t.date = s.date::date
   AND t.curve_id = s.curve_id
   AND t.tenor = s.tenor
  WHERE t.tenor_years IS DISTINCT FROM s.tenor_years::double precision
     OR t.zero_rate IS DISTINCT FROM s.zero_rate::double precision
""",
    )
    emit_conflict(
        lines,
        "market_vols",
        """
  SELECT s.instrument_id AS k
  FROM _seed_market_vols s
  JOIN market_vols t ON t.instrument_id = s.instrument_id
  WHERE t.atm_vol_30d IS DISTINCT FROM s.atm_vol_30d::double precision
""",
    )
    emit_conflict(
        lines,
        "market_spreads",
        """
  SELECT s.instrument_id AS k
  FROM _seed_market_spreads s
  JOIN market_spreads t ON t.instrument_id = s.instrument_id
  WHERE t.spread IS DISTINCT FROM s.spread::double precision
""",
    )
    emit_conflict(
        lines,
        "market_dividends",
        """
  SELECT s.instrument_id AS k
  FROM _seed_market_dividends s
  JOIN market_dividends t ON t.instrument_id = s.instrument_id
  WHERE t.dividend_yield IS DISTINCT FROM s.dividend_yield::double precision
""",
    )
    emit_conflict(
        lines,
        "factor_definition",
        """
  SELECT s.factor_id || '@' || s.spec_version AS k
  FROM _seed_factor_definitions s
  JOIN factor_definition t
    ON t.factor_id = s.factor_id AND t.spec_version = s.spec_version
  WHERE t.family IS DISTINCT FROM s.family
     OR t.spec IS DISTINCT FROM s.spec::jsonb
     OR t.spec_hash IS DISTINCT FROM s.spec_hash
""",
    )
    emit_conflict(
        lines,
        "factor_observations",
        """
  SELECT s.factor_id || '@' || s.date AS k
  FROM _seed_factor_observations s
  JOIN factor_observations t
    ON t.factor_id = s.factor_id
   AND t.spec_version = s.spec_version
   AND t.data_vintage = s.data_vintage
   AND t.date = s.date::date
  WHERE t.level IS DISTINCT FROM s.level::double precision
     OR t.ret IS DISTINCT FROM s.ret::double precision
""",
    )
    emit_conflict(
        lines,
        "hierarchy_version",
        """
  SELECT s.version_id AS k
  FROM _seed_hierarchy s
  JOIN hierarchy_version t ON t.version_id = s.version_id
  WHERE t.factors IS DISTINCT FROM s.factors::jsonb
     OR t.effective_from IS DISTINCT FROM s.effective_from::date
     OR t.change_log IS DISTINCT FROM s.change_log
""",
    )

    lines.append("COMMIT;")
    summary = {
        "entities": len(entity_rows),
        "portfolios": len(portfolio_rows),
        "share_classes": len(share_class_rows),
        "instruments": len(instrument_rows),
        "positions": len(position_rows),
        "prices": len(prices_rows),
        "fx": len(fx_rows),
        "curves": len(curve_rows),
        "vols": len(vol_rows),
        "spreads": len(spread_rows),
        "dividends": len(dividend_rows),
        "factor_definitions": len(factor_definition_rows),
        "factor_observations": len(factor_observation_rows),
        "factor_ids": factor_ids,
        "data_vintage": data_vintage,
    }
    return "\n".join(lines) + "\n", summary


def load_dotenv(env: dict[str, str]) -> None:
    path = ROOT / ".env"
    if not path.exists():
        return
    for raw in path.read_text().splitlines():
        line = raw.strip()
        if not line or line.startswith("#") or "=" not in line:
            continue
        key, value = line.split("=", 1)
        key = key.strip()
        value = value.strip().strip("'\"")
        env.setdefault(key, value)


def psql_invocation() -> tuple[list[str], dict[str, str]]:
    env = os.environ.copy()
    load_dotenv(env)
    args = ["psql", "-X", "-q", "-v", "ON_ERROR_STOP=1", "-A", "-t", "-F", "\t", "-f", "-"]
    url = env.get("DATABASE_URL", "").strip()
    if url:
        args.extend(["-d", url])
    else:
        env.setdefault("PGHOST", env.get("POSTGRES_HOST", "127.0.0.1"))
        env.setdefault("PGPORT", env.get("POSTGRES_PORT", "5432"))
        env.setdefault("PGUSER", env.get("POSTGRES_USER", "riskai"))
        env.setdefault("PGPASSWORD", env.get("POSTGRES_PASSWORD", "riskai"))
        env.setdefault("PGDATABASE", env.get("POSTGRES_DB", "riskai"))
    return args, env


def main() -> int:
    generate_inputs()
    sql, summary = build_seed_sql()
    args, env = psql_invocation()
    completed = subprocess.run(
        args,
        input=sql,
        capture_output=True,
        text=True,
        env=env,
    )
    if completed.returncode != 0:
        sys.stderr.write(completed.stderr)
        sys.stderr.write(completed.stdout)
        print("seed_demo: psql failed", file=sys.stderr)
        return completed.returncode or 1

    conflicts: list[tuple[str, int, str]] = []
    for line in completed.stdout.splitlines():
        if not line.startswith("__CONFLICT__\t"):
            continue
        parts = line.split("\t")
        if len(parts) >= 3:
            table = parts[1]
            count = int(parts[2] or "0")
            sample = parts[3] if len(parts) > 3 else ""
            if count > 0:
                conflicts.append((table, count, sample))

    print(
        "Demo seeded: "
        f"{summary['positions']} positions, {summary['instruments']} instruments, "
        f"prices={summary['prices']} fx={summary['fx']} curves={summary['curves']} "
        f"vols={summary['vols']} spreads={summary['spreads']} dividends={summary['dividends']}, "
        f"factor_definitions={summary['factor_definitions']} "
        f"factor_observations={summary['factor_observations']} "
        f"(spec_version={SPEC_VERSION}, data_vintage={summary['data_vintage']})"
    )
    if conflicts:
        total = sum(count for _, count, _ in conflicts)
        print(
            f"WARNING: seed_demo found {total} conflicting existing row(s); "
            "left them unchanged (no overwrite):",
            file=sys.stderr,
        )
        for table, count, sample in conflicts:
            suffix = f" [{sample}]" if sample else ""
            print(f"  - {table}: {count}{suffix}", file=sys.stderr)
    return 0


if __name__ == "__main__":
    sys.exit(main())
