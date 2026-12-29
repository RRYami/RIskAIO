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
  and the raw contract-v1 stress-panel series as persisted factor definitions
  and observations (levels in ``level``, ``ret`` NULL) for macro stress;
* ``--schema NAME`` sets a transaction-local ``search_path`` so the seed can
  run inside an isolated schema without writing to ``public``;
* uses deterministic UUIDs (uuid5) and ``ON CONFLICT DO NOTHING`` so re-running
  never duplicates rows and never overwrites later user edits;
* compares the existing conflicting rows after inserting and prints a clear
  warning (without overwriting them) when values differ.

Connection uses ``DATABASE_URL`` when set, otherwise ``PG*`` / ``POSTGRES_*``
with the same defaults as ``db/migrate.sh``. Only stdlib Python + psql.
"""

from __future__ import annotations

import argparse
import csv
import hashlib
import json
import os
import re
import subprocess
import sys
import tempfile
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

# Old derived-factor ids written by the previous seed version. Used only to
# clean up those exact rows when re-seeding an existing database.
OLD_DERIVED_FACTOR_IDS = (
    "EQ_WORLD",
    "FX_USD_BASKET",
    "FX_EUR_BASKET",
    "EQ_EUROPE",
    "EQ_US",
    "EQ_JP",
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
    "CMD_OIL",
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


def load_raw_panel(panel_dir: Path) -> tuple[list[dict[str, str]], list[dict[str, str]], str]:
    """Load the raw contract-v1 panel meta/levels and manifest vintage."""
    manifest = json.loads((panel_dir / "manifest.json").read_text())
    if manifest.get("contract_version") != 1:
        raise RuntimeError(
            f"unsupported stress panel contract: {manifest.get('contract_version')}"
        )
    vintage = str(manifest["vintage"])
    with (panel_dir / "series_meta.csv").open(newline="") as fh:
        meta = list(csv.DictReader(fh))
    with (panel_dir / "series_panel.csv").open(newline="") as fh:
        rows = list(csv.DictReader(fh))
    meta_ids = {m["series_id"] for m in meta}
    row_ids = {r["series_id"] for r in rows}
    if meta_ids - row_ids:
        raise RuntimeError(
            f"panel series without observations: {sorted(meta_ids - row_ids)}"
        )
    if row_ids - meta_ids:
        raise RuntimeError(
            f"panel observations without meta: {sorted(row_ids - meta_ids)}"
        )
    return meta, rows, vintage


# ---------------------------------------------------------------------------
# Fixture + stress panel generation and SQL staging.
# ---------------------------------------------------------------------------

def _install_tree(src_dir: Path, dst_dir: Path) -> None:
    dst_dir.mkdir(parents=True, exist_ok=True)
    for path in sorted(src_dir.rglob("*")):
        if path.is_file():
            target = dst_dir / path.relative_to(src_dir)
            target.parent.mkdir(parents=True, exist_ok=True)
            os.replace(path, target)


def generate_inputs() -> None:
    fixtures_root = ROOT / "fixtures"
    fixtures_root.mkdir(parents=True, exist_ok=True)
    # Generate into a private staging dir and atomically replace each output
    # file so concurrent test processes reading the shared fixtures never see
    # a truncated file.
    with tempfile.TemporaryDirectory(
        prefix=".seed-fixtures-", dir=str(fixtures_root)
    ) as tmp:
        fixture_tmp = Path(tmp) / "demo-v1"
        panel_tmp = Path(tmp) / "stress-synthetic-v1"
        run = subprocess.run(
            [
                sys.executable,
                str(ROOT / "python" / "export_fixtures.py"),
                "--out",
                str(fixture_tmp),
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
                str(panel_tmp),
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
        _install_tree(fixture_tmp, FIXTURE_DIR)
        _install_tree(panel_tmp, PANEL_DIR)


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


def build_seed_sql(schema: str | None = None) -> tuple[str, dict[str, list[Any]]]:
    instruments_fixture = json.loads((FIXTURE_DIR / "instruments.json").read_text())
    holdings_fixture = json.loads((FIXTURE_DIR / "holdings.json").read_text())
    marketdata = json.loads((FIXTURE_DIR / "marketdata.json").read_text())
    manifest = json.loads((FIXTURE_DIR / "manifest.json").read_text())
    fixture_config = json.loads((FIXTURE_DIR / "config.json").read_text())
    as_of = str(manifest["as_of"])

    panel_meta, panel_rows, data_vintage = load_raw_panel(PANEL_DIR)

    entity_rows = [[ENTITY_ID, "Demo"]]

    var_limit = {
        "type": "pct_nav",
        "value": "0.05",
        "horizon_days": 20,
        "confidence": 0.99,
    }
    history_days = int(fixture_config["history_days"])
    run_config = {
        "history_days": history_days,
        "stress_macro": DEMO_STRESS_MACRO,
    }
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

    raw_spec_text = "{}"
    raw_spec_hash = "md5:" + hashlib.md5(raw_spec_text.encode()).hexdigest()
    factor_ids = sorted({m["series_id"] for m in panel_meta})
    family_by_id = {m["series_id"]: m["family"] for m in panel_meta}
    factor_definition_rows = [
        [fid, SPEC_VERSION, family_by_id[fid], raw_spec_text, raw_spec_hash]
        for fid in factor_ids
    ]

    factor_observation_rows = [
        [
            row["series_id"],
            SPEC_VERSION,
            data_vintage,
            row["date"],
            row["value"],
            None,
        ]
        for row in sorted(panel_rows, key=lambda r: (r["date"], r["series_id"]))
    ]

    panel_dates = sorted({row["date"] for row in panel_rows})
    h1_effective_from = (
        panel_dates[1]
        if len(panel_dates) > 1
        else panel_dates[0] if panel_dates else "2023-01-02"
    )
    hierarchy_rows = [
        [
            "H1",
            json.dumps(H1_HIERARCHY, separators=(",", ":")),
            h1_effective_from,
            "seeded by scripts/seed_demo.py",
        ]
    ]

    lines: list[str] = []
    lines.append("\\set ON_ERROR_STOP on")
    lines.append("BEGIN;")
    if schema:
        quoted_schema = '"' + schema.replace('"', '""') + '"'
        lines.append(f"SET LOCAL search_path TO {quoted_schema};")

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

    old_ids_sql = ", ".join(f"'{fid}'" for fid in OLD_DERIVED_FACTOR_IDS)
    lines.append(
        f"""
-- Replace only the previous seed's derived factor rows; leave all other data.
DELETE FROM factor_observations
WHERE factor_id = ANY (ARRAY[{old_ids_sql}]::text[])
  AND spec_version = 'v2'
  AND data_vintage = 'synthetic-v1'
  AND level IS NULL;

DELETE FROM factor_definition f
WHERE f.factor_id = ANY (ARRAY[{old_ids_sql}]::text[])
  AND f.spec_version = 'v2'
  AND jsonb_typeof(f.spec) = 'object'
  AND f.spec ?& ARRAY[
    'id', 'family', 'construct', 'return_type', 'calendar', 'lag', 'zscore'
  ]
  AND CASE
    WHEN jsonb_typeof(f.spec) = 'object'
      THEN (SELECT count(*) FROM jsonb_object_keys(f.spec)) = 7
    ELSE false
  END
  AND f.spec ->> 'id' = f.factor_id
  AND f.spec ->> 'family' = f.family
  AND jsonb_typeof(f.spec -> 'construct') = 'object'
  AND (f.spec ->> 'return_type') IN ('simple', 'log', 'diff')
  AND (f.spec ->> 'calendar') = 'intersection'
  AND (f.spec -> 'lag') = '0'::jsonb
  AND (f.spec -> 'zscore') = 'false'::jsonb
  AND NOT EXISTS (
    SELECT 1 FROM factor_observations o
    WHERE o.factor_id = f.factor_id AND o.spec_version = f.spec_version
  )
  AND NOT EXISTS (
    SELECT 1 FROM factor_membership m
    WHERE m.factor_id = f.factor_id AND m.spec_version = f.spec_version
  )
  AND NOT EXISTS (
    SELECT 1 FROM stress_scenario_shock s
    WHERE s.factor_id = f.factor_id
      AND s.factor_spec_version = f.spec_version
  )
  AND NOT EXISTS (
    SELECT 1 FROM factor_beta b
    WHERE b.factor_id = f.factor_id AND b.spec_version = f.spec_version
  )
  AND NOT EXISTS (
    SELECT 1 FROM factor_diagnostics d
    WHERE d.factor_id = f.factor_id AND d.spec_version = f.spec_version
  );
"""
    )

    # Inserts: plain rows into the same tables client imports use.
    lines.extend(
        [
            f"""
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

-- Upgrade only the seed-owned Demo portfolio when it predates history_days.
-- Other rows and user-edited Demo rows that already carry history_days stay
-- untouched.
UPDATE portfolios
   SET run_config = jsonb_set(run_config, '{{history_days}}',
                              to_jsonb({history_days}))
 WHERE id = '{PORTFOLIO_ID}'
   AND entity_id = '{ENTITY_ID}'
   AND NOT (run_config ? 'history_days');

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


def parse_args(argv: list[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description="Idempotently seed the RiskAI Demo portfolio."
    )
    parser.add_argument(
        "--schema",
        default=None,
        help=(
            "Target PostgreSQL schema (search_path) for this seed; "
            "default uses the connection default."
        ),
    )
    args = parser.parse_args(argv)
    if args.schema is not None and not re.fullmatch(
        r"[A-Za-z_][A-Za-z0-9_]*", args.schema
    ):
        parser.error("--schema must be a valid unquoted PostgreSQL identifier")
    return args


def main() -> int:
    args = parse_args(sys.argv[1:])
    if os.environ.get("RISK_AI_SEED_SKIP_GENERATE") != "1":
        generate_inputs()
    sql, summary = build_seed_sql(schema=args.schema)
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
