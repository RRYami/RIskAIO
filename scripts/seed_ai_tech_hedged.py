#!/usr/bin/env python3
"""Idempotently seed the AI Tech Hedged entity/portfolio and its inputs.

Reads ONLY the committed real-market snapshot under
``fixtures/ai-tech-hedged-2026-12-15/`` (never generates fixtures and never
calls yfinance or any network endpoint).

The script inserts, with deterministic uuid5 ids:

* the shared Demo entity (same ENTITY_ID as ``scripts/seed_demo.py``);
* the "AI Tech Hedged" portfolio and its single EUR share class;
* the 15 shared reference instruments (entity_id NULL);
* the 2026-12-15 position snapshot (14 positions);
* all six market-data sets from the fixture snapshot.

Real ``market_curves`` (GOV:EA_AAA:EUR, GOV:US:USD) and ``market_fx`` rows are
upserted with ``ON CONFLICT DO UPDATE`` so the real snapshot wins over Demo's
overlapping synthetic curves/FX regardless of seed order. All other rows use
``ON CONFLICT DO NOTHING``; existing conflicting non-overwritten rows are left
unchanged and reported as warnings.

The committed snapshot manifest is verified (``as_of`` plus every file's
sha256/byte count) before any SQL is built, and no network access is performed.

Curve sources: GOV:EA_AAA:EUR is ECB YC/B.U2.EUR.4F.G_N_C.SV_C_YM.SR_*
(AAA euro-area government bonds); GOV:US:USD is the US Treasury curve.

``--schema NAME`` sets a transaction-local ``search_path`` so the seed can run
inside an isolated schema without writing to ``public``. Connection uses
``DATABASE_URL`` when set, otherwise ``PG*`` / ``POSTGRES_*`` with the same
defaults as ``db/migrate.sh``. Only stdlib Python + psql.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import subprocess
import sys
import uuid
from pathlib import Path
from typing import Any

ROOT = Path(__file__).resolve().parents[1]
FIXTURE_DIR = ROOT / "fixtures" / "ai-tech-hedged-2026-12-15"
EXPECTED_AS_OF = "2026-12-15"

# Same namespace as scripts/seed_demo.py so the Demo entity is shared.
DEMO_NS = uuid.uuid5(uuid.NAMESPACE_URL, "riskai:seed:demo:portfolio-schema:v1")
ENTITY_ID = str(uuid.uuid5(DEMO_NS, "entity:demo"))

AI_NS = uuid.uuid5(
    uuid.NAMESPACE_URL, "riskai:seed:ai-tech-hedged:portfolio-schema:v1"
)


def ai_uuid(name: str) -> str:
    return str(uuid.uuid5(AI_NS, name))


PORTFOLIO_ID = ai_uuid("portfolio:ai-tech-hedged")
SHARE_CLASS_ID = ai_uuid("share_class:ai-tech-hedged:eur")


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


def emit_copy(
    lines: list[str], table: str, columns: list[str], rows: list[list[Any]]
) -> None:
    lines.append(
        f"COPY {table} ({', '.join(columns)}) FROM STDIN WITH (FORMAT text, NULL '\\N');"
    )
    for row in rows:
        lines.append("\t".join(copy_value(v) for v in row))
    lines.append(r"\.")


def emit_conflict(lines: list[str], table: str, cte_body: str) -> None:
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


def verify_committed_snapshot() -> dict[str, Any]:
    """Validate manifest as_of and every committed file's sha256/bytes."""
    manifest_path = FIXTURE_DIR / "manifest.json"
    if not manifest_path.is_file():
        raise RuntimeError(f"missing committed snapshot manifest: {manifest_path}")
    manifest = json.loads(manifest_path.read_text())
    as_of = str(manifest.get("as_of", ""))
    if as_of != EXPECTED_AS_OF:
        raise RuntimeError(
            f"snapshot manifest as_of={as_of!r}, expected {EXPECTED_AS_OF!r}"
        )
    files = manifest.get("files")
    if not isinstance(files, dict) or not files:
        raise RuntimeError("snapshot manifest has no files hash table")
    fixture_root = FIXTURE_DIR.resolve()
    for rel, meta in sorted(files.items()):
        if not isinstance(meta, dict) or not isinstance(meta.get("sha256"), str):
            raise RuntimeError(f"manifest files[{rel!r}] is missing sha256")
        path = (FIXTURE_DIR / rel).resolve()
        try:
            path.relative_to(fixture_root)
        except ValueError as exc:
            raise RuntimeError(f"snapshot file escapes fixture dir: {rel}") from exc
        if not path.is_file():
            raise RuntimeError(f"snapshot file missing: {rel}")
        data = path.read_bytes()
        actual = hashlib.sha256(data).hexdigest()
        if actual != meta["sha256"]:
            raise RuntimeError(
                f"sha256 mismatch for {rel}: manifest={meta['sha256']} actual={actual}"
            )
        if "bytes" in meta and int(meta["bytes"]) != len(data):
            raise RuntimeError(
                f"byte count mismatch for {rel}: manifest={meta['bytes']} actual={len(data)}"
            )
    return manifest


def build_seed_sql(schema: str | None = None) -> tuple[str, dict[str, Any]]:
    manifest = verify_committed_snapshot()
    instruments_fixture = json.loads(
        (FIXTURE_DIR / "instruments.json").read_text()
    )
    holdings_fixture = json.loads((FIXTURE_DIR / "holdings.json").read_text())
    marketdata = json.loads((FIXTURE_DIR / "marketdata.json").read_text())
    fixture_config = json.loads((FIXTURE_DIR / "config.json").read_text())
    as_of = str(manifest["as_of"])

    eur_source = manifest.get("sources", {}).get("ecb_curve", "")
    if not eur_source.startswith("ECB Data Portal YC/B.U2.EUR.4F.G_N_C.SV_C_YM "):
        raise RuntimeError(
            "GOV:EA_AAA:EUR must come from ECB YC/B.U2.EUR.4F.G_N_C.SV_C_YM"
        )
    curve_ids = {r["curve_id"] for r in marketdata["curves"]}
    if curve_ids != {"GOV:EA_AAA:EUR", "GOV:US:USD"}:
        raise RuntimeError(f"unexpected curve ids in snapshot: {sorted(curve_ids)}")
    for name in ("prices", "fx", "curves"):
        if any(str(r["date"]) > as_of for r in marketdata[name]):
            raise RuntimeError(f"{name} contains data after {as_of}")

    entity_rows = [[ENTITY_ID, "Demo"]]

    var_limit = {
        "type": "pct_nav",
        "value": "0.05",
        "horizon_days": 20,
        "confidence": 0.99,
    }
    history_days = int(fixture_config["history_days"])
    run_config = {"history_days": history_days}
    portfolio_rows = [
        [
            PORTFOLIO_ID,
            ENTITY_ID,
            "AI Tech Hedged",
            "US AI/semis long equity with an index collar",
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
            "AITECH-EUR",
            "AI Tech Hedged EUR Accumulating",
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
                json.dumps(
                    inst.get("terms", {}), separators=(",", ":"), sort_keys=True
                ),
                bool(inst.get("overlay", False)),
                inst.get("base_instrument_id"),
                json.dumps(
                    identifiers, separators=(",", ":"), sort_keys=True
                ),
            ]
        )

    position_rows = []
    for holding in holdings_fixture:
        position_rows.append(
            [
                ai_uuid(
                    f"position:ai-tech-hedged:{as_of}:{holding['instrument_id']}"
                ),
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
        (
            "_seed_market_dividends",
            ["instrument_id", "dividend_yield"],
            dividend_rows,
        ),
    ]
    for table, columns, rows in temp_tables:
        lines.append(
            f"CREATE TEMP TABLE {table} ({', '.join(f'{c} text' for c in columns)}) ON COMMIT DROP;"
        )
        emit_copy(lines, table, columns, rows)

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
ON CONFLICT (date, currency) DO UPDATE
SET rate_to_eur = EXCLUDED.rate_to_eur;

INSERT INTO market_curves (date, curve_id, tenor, tenor_years, zero_rate)
SELECT date::date, curve_id, tenor, tenor_years::double precision,
       zero_rate::double precision
FROM _seed_market_curves
ON CONFLICT (date, curve_id, tenor) DO UPDATE
SET tenor_years = EXCLUDED.tenor_years,
    zero_rate = EXCLUDED.zero_rate;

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
"""
        ]
    )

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
        description="Idempotently seed the RiskAI AI Tech Hedged portfolio."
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
    if not (FIXTURE_DIR / "manifest.json").exists():
        print(
            f"seed_ai_tech_hedged: missing committed snapshot {FIXTURE_DIR}",
            file=sys.stderr,
        )
        return 2
    try:
        sql, summary = build_seed_sql(schema=args.schema)
    except RuntimeError as exc:
        print(f"seed_ai_tech_hedged: {exc}", file=sys.stderr)
        return 2
    invoke, env = psql_invocation()
    completed = subprocess.run(
        invoke,
        input=sql,
        capture_output=True,
        text=True,
        env=env,
    )
    if completed.returncode != 0:
        sys.stderr.write(completed.stderr)
        sys.stderr.write(completed.stdout)
        print("seed_ai_tech_hedged: psql failed", file=sys.stderr)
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

    total_conflicts = sum(count for _, count, _ in conflicts)
    print(
        "AI Tech Hedged seeded: "
        f"{summary['positions']} positions, {summary['instruments']} instruments, "
        f"prices={summary['prices']} fx={summary['fx']} curves={summary['curves']} "
        f"vols={summary['vols']} spreads={summary['spreads']} "
        f"dividends={summary['dividends']}; conflicts={total_conflicts}"
    )
    if conflicts:
        print(
            f"WARNING: seed_ai_tech_hedged found {total_conflicts} conflicting "
            "existing row(s); left them unchanged (no overwrite):",
            file=sys.stderr,
        )
        for table, count, sample in conflicts:
            suffix = f" [{sample}]" if sample else ""
            print(f"  - {table}: {count}{suffix}", file=sys.stderr)
    return 0


if __name__ == "__main__":
    sys.exit(main())
