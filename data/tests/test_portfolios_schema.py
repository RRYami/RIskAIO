"""RIS-23 portfolio/entity schema, Demo seed and DB constraint integration tests."""

from __future__ import annotations

import csv
import hashlib
import json
import os
import subprocess
import sys
import uuid
from pathlib import Path
from typing import Any

import psycopg
import pytest
from psycopg.types.json import Jsonb

from riskai_data.resources import database_url_from_env

ROOT = Path(__file__).resolve().parents[2]
FIXTURE_DIR = ROOT / "fixtures" / "demo-v1"
PANEL_DIR = ROOT / "fixtures" / "stress-synthetic-v1"
SEED_SCRIPT = ROOT / "scripts" / "seed_demo.py"

DEMO_NS = uuid.uuid5(uuid.NAMESPACE_URL, "riskai:seed:demo:portfolio-schema:v1")
DEMO_ENTITY_ID = str(uuid.uuid5(DEMO_NS, "entity:demo"))
DEMO_PORTFOLIO_ID = str(uuid.uuid5(DEMO_NS, "portfolio:demo"))
DEMO_SHARE_CLASS_ID = str(uuid.uuid5(DEMO_NS, "share_class:demo:eur"))
DEMO_STRESS_MACRO_FACTOR_IDS = {
    "EQ_WORLD",
    "RATE_EUR_LEVEL",
    "CRED_IG",
    "VOL_EQ_VIX",
}


def _db_available() -> bool:
    try:
        with psycopg.connect(database_url_from_env(), connect_timeout=3) as conn:
            with conn.cursor() as cur:
                cur.execute("SELECT 1")
                cur.fetchone()
        return True
    except Exception:
        return False


requires_db = pytest.mark.skipif(
    not _db_available() and os.environ.get("RISKAI_REQUIRE_DB") != "1",
    reason="TimescaleDB is not reachable",
)


def _env() -> dict[str, str]:
    env = os.environ.copy()
    env["DATABASE_URL"] = database_url_from_env()
    return env


def _run_migrations() -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["bash", str(ROOT / "db" / "migrate.sh")],
        cwd=ROOT,
        env=_env(),
        capture_output=True,
        text=True,
    )


def _run_seed() -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [sys.executable, str(SEED_SCRIPT)],
        cwd=ROOT,
        env=_env(),
        capture_output=True,
        text=True,
    )


def _fixture() -> dict[str, Any]:
    return {
        "instruments": json.loads((FIXTURE_DIR / "instruments.json").read_text()),
        "holdings": json.loads((FIXTURE_DIR / "holdings.json").read_text()),
        "marketdata": json.loads((FIXTURE_DIR / "marketdata.json").read_text()),
        "manifest": json.loads((FIXTURE_DIR / "manifest.json").read_text()),
    }


def _panel() -> dict[str, Any]:
    with (PANEL_DIR / "series_meta.csv").open(newline="") as fh:
        meta = list(csv.DictReader(fh))
    with (PANEL_DIR / "series_panel.csv").open(newline="") as fh:
        rows = list(csv.DictReader(fh))
    manifest = json.loads((PANEL_DIR / "manifest.json").read_text())
    return {"meta": meta, "rows": rows, "manifest": manifest}


@pytest.fixture(scope="module", autouse=True)
def migrations_twice() -> Any:
    if not _db_available():
        yield None
        return
    first = _run_migrations()
    assert first.returncode == 0, first.stderr + first.stdout
    second = _run_migrations()
    assert second.returncode == 0, second.stderr + second.stdout
    yield None


def _snapshot_before_seed() -> dict[str, Any]:
    with psycopg.connect(database_url_from_env()) as conn:
        with conn.cursor() as cur:
            cur.execute("SELECT 1 FROM entities WHERE id = %s", (DEMO_ENTITY_ID,))
            had_demo = cur.fetchone() is not None
            cur.execute(
                "SELECT factor_id FROM factor_definition WHERE spec_version = 'v2'"
            )
            had_factor_defs = {row[0] for row in cur.fetchall()}
            cur.execute(
                "SELECT DISTINCT factor_id FROM factor_observations "
                "WHERE spec_version = 'v2' AND data_vintage = 'synthetic-v1'"
            )
            had_obs_factor_ids = {row[0] for row in cur.fetchall()}
            cur.execute("SELECT 1 FROM hierarchy_version WHERE version_id = 'H1'")
            had_h1 = cur.fetchone() is not None
    return {
        "had_demo": had_demo,
        "had_factor_defs": had_factor_defs,
        "had_obs_factor_ids": had_obs_factor_ids,
        "had_h1": had_h1,
    }


def _cleanup_seed(before: dict[str, Any]) -> None:
    if before["had_demo"] or not FIXTURE_DIR.exists():
        return
    fixture = _fixture()
    instrument_ids = [i["instrument_id"] for i in fixture["instruments"]]
    dates = sorted({p["date"] for p in fixture["marketdata"]["prices"]})
    first_date, last_date = dates[0], dates[-1]
    curve_ids = sorted({c["curve_id"] for c in fixture["marketdata"]["curves"]})
    fx_ccys = sorted({r["currency"] for r in fixture["marketdata"]["fx"]})
    with psycopg.connect(database_url_from_env()) as conn:
        with conn.cursor() as cur:
            cur.execute("DELETE FROM entities WHERE id = %s", (DEMO_ENTITY_ID,))
            cur.execute(
                "DELETE FROM instruments WHERE entity_id IS NULL "
                "AND instrument_id = ANY(%s)",
                (instrument_ids,),
            )
            cur.execute(
                "DELETE FROM market_prices WHERE instrument_id = ANY(%s) "
                "AND date BETWEEN %s AND %s",
                (instrument_ids, first_date, last_date),
            )
            cur.execute(
                "DELETE FROM market_fx WHERE currency = ANY(%s) "
                "AND date BETWEEN %s AND %s",
                (fx_ccys, first_date, last_date),
            )
            cur.execute(
                "DELETE FROM market_curves WHERE curve_id = ANY(%s) "
                "AND date BETWEEN %s AND %s",
                (curve_ids, first_date, last_date),
            )
            cur.execute(
                "DELETE FROM market_vols WHERE instrument_id = ANY(%s)",
                (instrument_ids,),
            )
            cur.execute(
                "DELETE FROM market_spreads WHERE instrument_id = ANY(%s)",
                (instrument_ids,),
            )
            cur.execute(
                "DELETE FROM market_dividends WHERE instrument_id = ANY(%s)",
                (instrument_ids,),
            )
            panel = _panel()
            raw_ids = {m["series_id"] for m in panel["meta"]}
            vintage = panel["manifest"]["vintage"]
            new_obs_ids = sorted(raw_ids - before["had_obs_factor_ids"])
            if new_obs_ids:
                cur.execute(
                    "DELETE FROM factor_observations "
                    "WHERE factor_id = ANY(%s) AND spec_version = 'v2' "
                    "AND data_vintage = %s",
                    (new_obs_ids, vintage),
                )
            new_defs = sorted(raw_ids - before["had_factor_defs"])
            if new_defs:
                cur.execute(
                    "DELETE FROM factor_definition "
                    "WHERE factor_id = ANY(%s) AND spec_version = 'v2'",
                    (new_defs,),
                )
            if not before["had_h1"]:
                cur.execute(
                    "DELETE FROM hierarchy_version WHERE version_id = 'H1'"
                )
        conn.commit()


@pytest.fixture(scope="module")
def seeded() -> Any:
    if not _db_available():
        yield None
        return
    before = _snapshot_before_seed()
    result = _run_seed()
    assert result.returncode == 0, result.stderr + result.stdout
    yield {"before": before, "fixture": _fixture(), "first": result}
    _cleanup_seed(before)


@requires_db
def test_migrations_apply_twice_and_risk_runs_shape() -> None:
    with psycopg.connect(database_url_from_env()) as conn:
        with conn.cursor() as cur:
            cur.execute(
                """
                SELECT table_name FROM information_schema.tables
                WHERE table_schema = 'public'
                AND table_name IN (
                    'entities', 'portfolios', 'share_classes',
                    'portfolio_positions', 'instruments'
                )
                ORDER BY table_name
                """
            )
            assert [row[0] for row in cur.fetchall()] == [
                "entities",
                "instruments",
                "portfolio_positions",
                "portfolios",
                "share_classes",
            ]
            cur.execute(
                """
                SELECT column_name, data_type, is_nullable
                FROM information_schema.columns
                WHERE table_schema = 'public' AND table_name = 'risk_runs'
                AND column_name IN ('entity_id', 'portfolio_id')
                ORDER BY column_name
                """
            )
            assert cur.fetchall() == [
                ("entity_id", "text", "YES"),
                ("portfolio_id", "text", "YES"),
            ]


@requires_db
def test_seed_creates_demo_portfolio_market_data_and_factors(seeded: Any) -> None:
    fixture = seeded["fixture"]
    manifest = fixture["manifest"]
    marketdata = fixture["marketdata"]
    holdings = fixture["holdings"]
    instruments = fixture["instruments"]
    instrument_ids = [i["instrument_id"] for i in instruments]
    dates = sorted({p["date"] for p in marketdata["prices"]})
    first_date, last_date = dates[0], dates[-1]

    assert manifest["as_of"] == "2026-09-22"
    assert len(holdings) == 16
    assert len(instruments) == 16
    assert len(marketdata["prices"]) == 4800
    assert len(marketdata["fx"]) == 900
    assert len(marketdata["curves"]) == 25200  # 7 Gold curves * 300 days * 12 tenors
    assert len(marketdata["vols"]) == 10
    assert len(marketdata["spreads"]) == 2
    assert len(marketdata["dividends"]) == 10
    curve_ids = sorted({c["curve_id"] for c in marketdata["curves"]})
    assert "GOV:EA:EUR" in curve_ids
    assert "GOV:EA_AAA:EUR" in curve_ids
    assert not any(c.startswith("SWAP:") for c in curve_ids)
    assert "GOV:DE:EUR" not in curve_ids

    with psycopg.connect(database_url_from_env()) as conn:
        with conn.cursor() as cur:
            cur.execute(
                "SELECT count(*), min(name) FROM entities WHERE id = %s",
                (DEMO_ENTITY_ID,),
            )
            assert cur.fetchone() == (1, "Demo")

            cur.execute(
                """
                SELECT name, strategy, base_currency, domicile, var_horizons,
                       confidence, horizon_method, var_limit, run_config, version,
                       archived_at
                FROM portfolios WHERE id = %s AND entity_id = %s
                """,
                (DEMO_PORTFOLIO_ID, DEMO_ENTITY_ID),
            )
            row = cur.fetchone()
            assert row is not None
            (
                name,
                strategy,
                base_ccy,
                domicile,
                var_horizons,
                confidence,
                horizon_method,
                var_limit,
                run_config,
                version,
                archived_at,
            ) = row
            assert name == "Demo"
            assert strategy == "Multi-asset"
            assert base_ccy == "EUR"
            assert domicile == "LU"
            assert var_horizons == [1, 20]
            assert confidence == pytest.approx(0.99)
            assert horizon_method == "sqrt_h"
            assert var_limit == {
                "type": "pct_nav",
                "value": "0.05",
                "horizon_days": 20,
                "confidence": 0.99,
            }
            assert version == 1
            assert archived_at is None
            assert "stress_macro" in run_config
            scenarios = run_config["stress_macro"]
            assert len(scenarios) == 1
            assert scenarios[0]["kind"] == "hypothetical"
            assert scenarios[0]["horizon_days"] == 1
            assert scenarios[0]["window"] is None
            assert {s["factor_id"] for s in scenarios[0]["shocks"]} == (
                DEMO_STRESS_MACRO_FACTOR_IDS
            )

            cur.execute(
                """
                SELECT code, name, currency, distribution_policy, hedged
                FROM share_classes WHERE portfolio_id = %s
                """,
                (DEMO_PORTFOLIO_ID,),
            )
            sc_rows = cur.fetchall()
            assert len(sc_rows) == 1
            assert sc_rows[0][2] == "EUR"
            assert sc_rows[0][3] in ("accumulating", "distributing")
            assert sc_rows[0][4] is False

            cur.execute(
                """
                SELECT instrument_id, quantity::text, market_value_local::text,
                       currency, price::text, raw_identifier, raw_identifier_type,
                       as_of::text
                FROM portfolio_positions WHERE portfolio_id = %s
                """,
                (DEMO_PORTFOLIO_ID,),
            )
            pos_rows = cur.fetchall()
            assert len(pos_rows) == 16
            assert all(row[7] == "2026-09-22" for row in pos_rows)
            holdings_by_id = {h["instrument_id"]: h for h in holdings}
            for (
                instrument_id,
                quantity,
                market_value_local,
                currency,
                price,
                raw_identifier,
                raw_identifier_type,
                _as_of,
            ) in pos_rows:
                holding = holdings_by_id[instrument_id]
                assert quantity == holding["quantity"]
                assert market_value_local == holding["market_value_local"]
                assert currency == holding["currency"]
                assert price == holding["price"]
                assert raw_identifier == holding["raw_identifier"]
                assert raw_identifier_type == holding["raw_identifier_type"]

            cur.execute(
                """
                SELECT instrument_id, type, currency, terms, overlay,
                       base_instrument_id, identifiers
                FROM instruments
                WHERE entity_id IS NULL AND instrument_id = ANY(%s)
                """,
                (instrument_ids,),
            )
            inst_rows = cur.fetchall()
            assert len(inst_rows) == 16
            fixtures_by_id = {i["instrument_id"]: i for i in instruments}
            for iid, inst_type, ccy, terms, overlay, base_id, identifiers in inst_rows:
                source = fixtures_by_id[iid]
                assert inst_type == source["type"]
                assert ccy == source["currency"]
                assert terms == source["terms"]
                assert overlay == source["overlay"]
                assert base_id == source["base_instrument_id"]
                assert identifiers == source["identifiers"]

            cur.execute(
                "SELECT count(*) FROM market_prices "
                "WHERE instrument_id = ANY(%s) AND date BETWEEN %s AND %s",
                (instrument_ids, first_date, last_date),
            )
            assert cur.fetchone()[0] == 4800
            cur.execute(
                "SELECT count(*) FROM market_fx "
                "WHERE currency = ANY(%s) AND date BETWEEN %s AND %s",
                (sorted({r["currency"] for r in marketdata["fx"]}), first_date, last_date),
            )
            assert cur.fetchone()[0] == 900
            cur.execute(
                "SELECT count(*) FROM market_curves "
                "WHERE curve_id = ANY(%s) AND date BETWEEN %s AND %s",
                (curve_ids, first_date, last_date),
            )
            assert cur.fetchone()[0] == 25200
            cur.execute(
                "SELECT count(*) FROM market_vols WHERE instrument_id = ANY(%s)",
                (instrument_ids,),
            )
            assert cur.fetchone()[0] == 10
            cur.execute(
                "SELECT count(*) FROM market_spreads WHERE instrument_id = ANY(%s)",
                (instrument_ids,),
            )
            assert cur.fetchone()[0] == 2
            cur.execute(
                "SELECT count(*) FROM market_dividends WHERE instrument_id = ANY(%s)",
                (instrument_ids,),
            )
            assert cur.fetchone()[0] == 10

            cur.execute(
                "SELECT DISTINCT curve_id FROM market_curves "
                "WHERE date BETWEEN %s AND %s ORDER BY curve_id",
                (first_date, last_date),
            )
            seeded_curve_ids = [row[0] for row in cur.fetchall()]
            assert "GOV:EA:EUR" in seeded_curve_ids
            assert "GOV:EA_AAA:EUR" in seeded_curve_ids
            assert not any(c.startswith("SWAP:") for c in seeded_curve_ids)

            # Exact NUMERIC text round-trip on market money columns.
            cur.execute(
                "SELECT instrument_id, date::text, close::text, currency "
                "FROM market_prices WHERE instrument_id = ANY(%s) "
                "AND date = %s",
                (instrument_ids, manifest["as_of"]),
            )
            prices_on_asof = cur.fetchall()
            expected_asof = {
                p["instrument_id"]: p
                for p in marketdata["prices"]
                if p["date"] == manifest["as_of"]
            }
            assert len(prices_on_asof) == 16
            for iid, date_text, close_text, ccy in prices_on_asof:
                assert date_text == manifest["as_of"]
                assert ccy == expected_asof[iid]["currency"]
                assert close_text == expected_asof[iid]["close"]
            cur.execute(
                "SELECT date::text, currency, rate_to_eur::text FROM market_fx "
                "WHERE currency = 'USD' AND date = %s",
                (manifest["as_of"],),
            )
            fx_row = cur.fetchone()
            expected_fx = next(
                r
                for r in marketdata["fx"]
                if r["currency"] == "USD" and r["date"] == manifest["as_of"]
            )
            assert fx_row == (
                expected_fx["date"],
                expected_fx["currency"],
                expected_fx["rate_to_eur"],
            )

            panel = _panel()
            raw_ids = {m["series_id"] for m in panel["meta"]}
            raw_families = {m["series_id"]: m["family"] for m in panel["meta"]}
            panel_vintage = panel["manifest"]["vintage"]
            expected_counts: dict[str, int] = {}
            for panel_row in panel["rows"]:
                sid = panel_row["series_id"]
                expected_counts[sid] = expected_counts.get(sid, 0) + 1

            cur.execute(
                """
                SELECT factor_id, family, spec, spec_hash
                FROM factor_definition
                WHERE spec_version = 'v2' AND factor_id = ANY(%s)
                """,
                (sorted(raw_ids),),
            )
            defs = {row[0]: row[1:] for row in cur.fetchall()}
            assert set(defs) == raw_ids
            expected_spec_hash = "md5:" + hashlib.md5(b"{}").hexdigest()
            for fid, (family, spec, spec_hash) in defs.items():
                assert family == raw_families[fid]
                assert spec == {}
                assert spec_hash == expected_spec_hash

            cur.execute(
                """
                SELECT factor_id, count(*), count(level), count(ret),
                       count(*) FILTER (
                         WHERE level IS NOT NULL
                           AND level::text IN ('Infinity', '-Infinity', 'NaN')
                       )
                FROM v_factor_observations
                WHERE spec_version = 'v2'
                  AND data_vintage = %s
                  AND factor_id = ANY(%s)
                GROUP BY factor_id
                """,
                (panel_vintage, sorted(raw_ids)),
            )
            persisted = {
                row[0]: (row[1], row[2], row[3], row[4])
                for row in cur.fetchall()
            }
            assert set(persisted) == raw_ids
            total_rows = 0
            for fid in raw_ids:
                rows_count, level_count, ret_count, nonfinite_count = persisted[fid]
                assert rows_count == expected_counts[fid]
                assert level_count == rows_count
                assert ret_count == 0
                assert nonfinite_count == 0
                total_rows += rows_count
            assert total_rows == len(panel["rows"])
            cur.execute(
                "SELECT count(*) FROM hierarchy_version WHERE version_id = 'H1'"
            )
            assert cur.fetchone()[0] == 1


@requires_db
def test_reseed_preserves_user_edits_and_reports_market_conflicts(seeded: Any) -> None:
    fixture = seeded["fixture"]
    instrument_ids = [i["instrument_id"] for i in fixture["instruments"]]
    dates = sorted({p["date"] for p in fixture["marketdata"]["prices"]})
    first_date, last_date = dates[0], dates[-1]

    with psycopg.connect(database_url_from_env()) as conn:
        with conn.cursor() as cur:
            cur.execute(
                "SELECT name FROM entities WHERE id = %s", (DEMO_ENTITY_ID,)
            )
            original_entity_name = cur.fetchone()[0]
            cur.execute(
                "SELECT strategy FROM portfolios WHERE id = %s",
                (DEMO_PORTFOLIO_ID,),
            )
            original_strategy = cur.fetchone()[0]
            cur.execute(
                "SELECT name FROM share_classes WHERE id = %s",
                (DEMO_SHARE_CLASS_ID,),
            )
            original_sc_name = cur.fetchone()[0]
            cur.execute(
                "SELECT id, quantity::text FROM portfolio_positions "
                "WHERE portfolio_id = %s ORDER BY instrument_id LIMIT 1",
                (DEMO_PORTFOLIO_ID,),
            )
            edited_pos_id, original_quantity = cur.fetchone()
            cur.execute(
                "SELECT instrument_id, terms FROM instruments "
                "WHERE entity_id IS NULL AND instrument_id = ANY(%s) "
                "AND terms ? 'issuer' ORDER BY instrument_id LIMIT 1",
                (instrument_ids,),
            )
            edited_inst_id, original_terms = cur.fetchone()
            cur.execute(
                "SELECT instrument_id, atm_vol_30d FROM market_vols "
                "WHERE instrument_id = ANY(%s) ORDER BY instrument_id LIMIT 1",
                (instrument_ids,),
            )
            edited_vol_id, original_vol = cur.fetchone()

            cur.execute(
                "UPDATE entities SET name = 'Demo Edited' WHERE id = %s",
                (DEMO_ENTITY_ID,),
            )
            cur.execute(
                "UPDATE portfolios SET strategy = 'Edited strategy' WHERE id = %s",
                (DEMO_PORTFOLIO_ID,),
            )
            cur.execute(
                "UPDATE share_classes SET name = 'Edited share class' WHERE id = %s",
                (DEMO_SHARE_CLASS_ID,),
            )
            cur.execute(
                "UPDATE portfolio_positions SET quantity = quantity + 1 WHERE id = %s",
                (edited_pos_id,),
            )
            edited_terms = dict(original_terms)
            edited_terms["issuer"] = "Edited issuer"
            cur.execute(
                "UPDATE instruments SET terms = %s WHERE instrument_id = %s "
                "AND entity_id IS NULL",
                (Jsonb(edited_terms), edited_inst_id),
            )
            # Conflicting existing market data must not be overwritten.
            cur.execute(
                "UPDATE market_vols SET atm_vol_30d = 0.424242 "
                "WHERE instrument_id = %s",
                (edited_vol_id,),
            )
        conn.commit()

    second = _run_seed()
    assert second.returncode == 0, second.stderr + second.stdout
    combined = second.stdout + second.stderr
    assert "WARNING" in second.stderr
    assert "market_vols" in combined

    try:
        with psycopg.connect(database_url_from_env()) as conn:
            with conn.cursor() as cur:
                cur.execute(
                    "SELECT name FROM entities WHERE id = %s", (DEMO_ENTITY_ID,)
                )
                assert cur.fetchone()[0] == "Demo Edited"
                cur.execute(
                    "SELECT strategy FROM portfolios WHERE id = %s",
                    (DEMO_PORTFOLIO_ID,),
                )
                assert cur.fetchone()[0] == "Edited strategy"
                cur.execute(
                    "SELECT name FROM share_classes WHERE id = %s",
                    (DEMO_SHARE_CLASS_ID,),
                )
                assert cur.fetchone()[0] == "Edited share class"
                cur.execute(
                    "SELECT quantity::text FROM portfolio_positions WHERE id = %s",
                    (edited_pos_id,),
                )
                assert cur.fetchone()[0] != original_quantity
                cur.execute(
                    "SELECT terms->>'issuer' FROM instruments "
                    "WHERE instrument_id = %s AND entity_id IS NULL",
                    (edited_inst_id,),
                )
                assert cur.fetchone()[0] == "Edited issuer"
                cur.execute(
                    "SELECT atm_vol_30d FROM market_vols WHERE instrument_id = %s",
                    (edited_vol_id,),
                )
                assert cur.fetchone()[0] == pytest.approx(0.424242)

                # No duplicate rows after the second seed.
                for table, key_col, key_val, expected in [
                    ("entities", "id", DEMO_ENTITY_ID, 1),
                    ("portfolios", "id", DEMO_PORTFOLIO_ID, 1),
                    ("share_classes", "id", DEMO_SHARE_CLASS_ID, 1),
                ]:
                    cur.execute(
                        f"SELECT count(*) FROM {table} WHERE {key_col} = %s",
                        (key_val,),
                    )
                    assert cur.fetchone()[0] == expected
                cur.execute(
                    "SELECT count(*) FROM portfolio_positions WHERE portfolio_id = %s",
                    (DEMO_PORTFOLIO_ID,),
                )
                assert cur.fetchone()[0] == 16
                cur.execute(
                    "SELECT count(*) FROM instruments WHERE entity_id IS NULL "
                    "AND instrument_id = ANY(%s)",
                    (instrument_ids,),
                )
                assert cur.fetchone()[0] == 16
                cur.execute(
                    "SELECT count(*) FROM market_prices WHERE instrument_id = ANY(%s) "
                    "AND date BETWEEN %s AND %s",
                    (instrument_ids, first_date, last_date),
                )
                assert cur.fetchone()[0] == 4800
                cur.execute(
                    "SELECT count(*) FROM market_curves WHERE date BETWEEN %s AND %s",
                    (first_date, last_date),
                )
                assert cur.fetchone()[0] == 25200
    finally:
        # Restore the canonical Demo rows for any later test/verification.
        with psycopg.connect(database_url_from_env()) as conn:
            with conn.cursor() as cur:
                cur.execute(
                    "UPDATE entities SET name = %s WHERE id = %s",
                    (original_entity_name, DEMO_ENTITY_ID),
                )
                cur.execute(
                    "UPDATE portfolios SET strategy = %s WHERE id = %s",
                    (original_strategy, DEMO_PORTFOLIO_ID),
                )
                cur.execute(
                    "UPDATE share_classes SET name = %s WHERE id = %s",
                    (original_sc_name, DEMO_SHARE_CLASS_ID),
                )
                cur.execute(
                    "UPDATE portfolio_positions SET quantity = %s::numeric WHERE id = %s",
                    (original_quantity, edited_pos_id),
                )
                cur.execute(
                    "UPDATE instruments SET terms = %s WHERE instrument_id = %s "
                    "AND entity_id IS NULL",
                    (Jsonb(original_terms), edited_inst_id),
                )
                cur.execute(
                    "UPDATE market_vols SET atm_vol_30d = %s WHERE instrument_id = %s",
                    (original_vol, edited_vol_id),
                )
            conn.commit()


@requires_db
def test_second_demo_style_client_uses_same_tables() -> None:
    suffix = uuid.uuid4().hex[:8]
    entity_id = str(uuid.uuid4())
    portfolio_id = str(uuid.uuid4())
    sc_id = str(uuid.uuid4())
    pos_id = str(uuid.uuid4())
    inst_id = f"CLIENT-{suffix}"
    run_id = f"RIS23-SECOND-{suffix}"
    conn = psycopg.connect(database_url_from_env())
    try:
        conn.execute("SELECT 1")
        with conn.cursor() as cur:
            cur.execute(
                "INSERT INTO entities (id, name) VALUES (%s, %s)",
                (entity_id, f"Client {suffix}"),
            )
            cur.execute(
                """
                INSERT INTO portfolios
                  (id, entity_id, name, strategy, base_currency, domicile,
                   var_horizons, confidence, horizon_method, var_limit, run_config)
                VALUES (%s, %s, %s, %s, %s, %s, %s::jsonb, %s, %s, %s::jsonb, %s::jsonb)
                """,
                (
                    portfolio_id,
                    entity_id,
                    f"Client portfolio {suffix}",
                    "Multi-asset",
                    "USD",
                    "US",
                    json.dumps([1, 5]),
                    0.975,
                    "overlapping",
                    json.dumps(
                        {
                            "type": "amount",
                            "value": 1000000,
                            "horizon_days": 5,
                            "confidence": 0.975,
                        }
                    ),
                    json.dumps({}),
                ),
            )
            cur.execute(
                """
                INSERT INTO share_classes
                  (id, entity_id, portfolio_id, code, name, currency,
                   distribution_policy, hedged)
                VALUES (%s, %s, %s, %s, %s, %s, %s, %s)
                """,
                (
                    sc_id,
                    entity_id,
                    portfolio_id,
                    "A",
                    "Class A",
                    "USD",
                    "distributing",
                    True,
                ),
            )
            cur.execute(
                """
                INSERT INTO instruments
                  (instrument_id, entity_id, type, currency, terms, identifiers)
                VALUES (%s, %s, %s, %s, %s::jsonb, %s::jsonb)
                """,
                (
                    inst_id,
                    entity_id,
                    "EQUITY",
                    "USD",
                    json.dumps({"issuer": "Client private issuer"}),
                    json.dumps([{"scheme": "TICKER", "value": "PRIV"}]),
                ),
            )
            cur.execute(
                """
                INSERT INTO portfolio_positions
                  (id, entity_id, portfolio_id, share_class_id, as_of,
                   instrument_id, quantity, market_value_local, currency, price)
                VALUES (%s, %s, %s, %s, DATE '2026-09-22', %s, 10, 1234.56, 'USD', 123.456)
                """,
                (pos_id, entity_id, portfolio_id, sc_id, inst_id),
            )
            cur.execute(
                """
                INSERT INTO risk_runs (id, status, updated, payload, entity_id, portfolio_id)
                VALUES (%s, 'done', 1.0, '{}'::jsonb, %s, %s)
                """,
                (run_id, entity_id, portfolio_id),
            )
            cur.execute(
                "SELECT (SELECT count(*) FROM portfolios WHERE entity_id = %s), "
                "(SELECT count(*) FROM share_classes WHERE portfolio_id = %s), "
                "(SELECT count(*) FROM portfolio_positions WHERE portfolio_id = %s), "
                "(SELECT count(*) FROM instruments WHERE entity_id = %s)",
                (entity_id, portfolio_id, portfolio_id, entity_id),
            )
            assert cur.fetchone() == (1, 1, 1, 1)
    finally:
        conn.rollback()
        conn.close()


@requires_db
def test_database_constraints_reject_bad_or_cross_entity_rows() -> None:
    suffix = uuid.uuid4().hex[:8]
    entity_a = str(uuid.uuid4())
    entity_b = str(uuid.uuid4())
    portfolio_a = str(uuid.uuid4())
    conn = psycopg.connect(database_url_from_env())
    try:
        conn.execute("SELECT 1")  # open outer transaction (rolled back at end)
        conn.execute(
            "INSERT INTO entities (id, name) VALUES (%s, %s), (%s, %s)",
            (entity_a, f"Entity A {suffix}", entity_b, f"Entity B {suffix}"),
        )
        conn.execute(
            """
            INSERT INTO portfolios
              (id, entity_id, name, strategy, base_currency, domicile,
               var_horizons, confidence, horizon_method, var_limit, run_config)
            VALUES (%s, %s, 'P-A', '', 'EUR', '', '[1,20]'::jsonb, 0.99,
                    'sqrt_h', NULL, '{}'::jsonb)
            """,
            (portfolio_a, entity_a),
        )

        # Cross-entity children are rejected by composite foreign keys.
        with pytest.raises(psycopg.errors.ForeignKeyViolation):
            with conn.transaction():
                conn.execute(
                    """
                    INSERT INTO share_classes
                      (entity_id, portfolio_id, code, name, currency,
                       distribution_policy)
                    VALUES (%s, %s, 'X', 'Cross', 'EUR', 'accumulating')
                    """,
                    (entity_b, portfolio_a),
                )
        with pytest.raises(psycopg.errors.ForeignKeyViolation):
            with conn.transaction():
                conn.execute(
                    """
                    INSERT INTO portfolio_positions
                      (entity_id, portfolio_id, as_of, instrument_id,
                       quantity, market_value_local, currency)
                    VALUES (%s, %s, DATE '2026-09-22', 'X', 1, 1, 'EUR')
                    """,
                    (entity_b, portfolio_a),
                )
        with pytest.raises(psycopg.errors.ForeignKeyViolation):
            with conn.transaction():
                conn.execute(
                    """
                    INSERT INTO risk_runs
                      (id, status, updated, payload, entity_id, portfolio_id)
                    VALUES (%s, 'done', 1.0, '{}'::jsonb, %s, %s)
                    """,
                    (f"RUN-CROSS-{suffix}", entity_b, portfolio_a),
                )

        # A run must set both links or neither.
        with pytest.raises(psycopg.errors.CheckViolation):
            with conn.transaction():
                conn.execute(
                    """
                    INSERT INTO risk_runs
                      (id, status, updated, payload, entity_id, portfolio_id)
                    VALUES (%s, 'done', 1.0, '{}'::jsonb, %s, NULL)
                    """,
                    (f"RUN-HALF-A-{suffix}", entity_a),
                )
        with pytest.raises(psycopg.errors.CheckViolation):
            with conn.transaction():
                conn.execute(
                    """
                    INSERT INTO risk_runs
                      (id, status, updated, payload, entity_id, portfolio_id)
                    VALUES (%s, 'done', 1.0, '{}'::jsonb, NULL, %s)
                    """,
                    (f"RUN-HALF-B-{suffix}", portfolio_a),
                )

        # Legacy run rows with both links NULL stay readable.
        legacy_id = f"RUN-LEGACY-{suffix}"
        conn.execute(
            """
            INSERT INTO risk_runs (id, status, updated, payload, entity_id, portfolio_id)
            VALUES (%s, 'done', 1.0, '{"legacy":true}'::jsonb, NULL, NULL)
            """,
            (legacy_id,),
        )
        row = conn.execute(
            "SELECT payload->>'legacy' FROM risk_runs WHERE id = %s", (legacy_id,)
        ).fetchone()
        assert row == ("true",)

        # Invalid horizons are rejected (empty, non-positive, non-integer,
        # string, duplicate, non-integer number encoding, or above 3650 days).
        for bad_horizons in (
            "[]",
            "[0]",
            "[-1]",
            "[1.5]",
            '["1"]',
            "[1, 0]",
            "[1, 1]",
            "[1.0]",
            "[1, 20, 20]",
            "[3651]",
            "[1, 3651]",
            "[999999999999999999999]",
        ):
            with pytest.raises(psycopg.errors.CheckViolation):
                with conn.transaction():
                    conn.execute(
                        """
                        INSERT INTO portfolios
                          (entity_id, name, base_currency, var_horizons,
                           confidence, horizon_method)
                        VALUES (%s, 'bad-horizon', 'EUR', %s::jsonb, 0.99, 'sqrt_h')
                        """,
                        (entity_a, bad_horizons),
                    )

        # Unknown / malformed currencies are rejected.
        for bad_currency in ("ZZZ", "eur", "EURO", "12X"):
            with pytest.raises(psycopg.errors.CheckViolation):
                with conn.transaction():
                    conn.execute(
                        """
                        INSERT INTO portfolios
                          (entity_id, name, base_currency, var_horizons,
                           confidence, horizon_method)
                        VALUES (%s, 'bad-ccy', %s, '[1]'::jsonb, 0.99, 'sqrt_h')
                        """,
                        (entity_a, bad_currency),
                    )
        with pytest.raises(psycopg.errors.CheckViolation):
            with conn.transaction():
                conn.execute(
                    """
                    INSERT INTO share_classes
                      (entity_id, portfolio_id, code, name, currency,
                       distribution_policy)
                    VALUES (%s, %s, 'BAD', 'Bad ccy', 'ZZZ', 'accumulating')
                    """,
                    (entity_a, portfolio_a),
                )
        with pytest.raises(psycopg.errors.CheckViolation):
            with conn.transaction():
                conn.execute(
                    """
                    INSERT INTO instruments
                      (instrument_id, entity_id, type, currency)
                    VALUES ('BAD-CCY', %s, 'EQUITY', 'ZZZ')
                    """,
                    (entity_a,),
                )

        # Invalid VaR limit shape is rejected; distribution policy is closed.
        with pytest.raises(psycopg.errors.CheckViolation):
            with conn.transaction():
                conn.execute(
                    """
                    INSERT INTO portfolios
                      (entity_id, name, base_currency, var_horizons,
                       confidence, horizon_method, var_limit)
                    VALUES (%s, 'bad-limit', 'EUR', '[1]'::jsonb, 0.99,
                            'sqrt_h', '{"type":"bogus"}'::jsonb)
                    """,
                    (entity_a,),
                )
        with pytest.raises(psycopg.errors.CheckViolation):
            with conn.transaction():
                conn.execute(
                    """
                    INSERT INTO share_classes
                      (entity_id, portfolio_id, code, name, currency,
                       distribution_policy)
                    VALUES (%s, %s, 'BAD', 'Bad policy', 'EUR', 'bogus')
                    """,
                    (entity_a, portfolio_a),
                )
    finally:
        conn.rollback()
        conn.close()


@requires_db
def test_var_limit_and_horizon_constraints() -> None:
    suffix = uuid.uuid4().hex[:8]
    entity_id = str(uuid.uuid4())
    conn = psycopg.connect(database_url_from_env())
    try:
        conn.execute("SELECT 1")
        conn.execute(
            "INSERT INTO entities (id, name) VALUES (%s, %s)",
            (entity_id, f"Var entity {suffix}"),
        )

        def insert_portfolio(
            horizons: str, confidence: float, var_limit: str | None
        ) -> str:
            portfolio_id = str(uuid.uuid4())
            conn.execute(
                """
                INSERT INTO portfolios
                  (id, entity_id, name, base_currency, var_horizons,
                   confidence, horizon_method, var_limit)
                VALUES (%s, %s, %s, 'EUR', %s::jsonb, %s, 'sqrt_h', %s::jsonb)
                """,
                (
                    portfolio_id,
                    entity_id,
                    f"Var {portfolio_id[:8]}",
                    horizons,
                    confidence,
                    var_limit,
                ),
            )
            return portfolio_id

        valid_limit = {
            "type": "pct_nav",
            "value": "0.05",
            "horizon_days": 20,
            "confidence": 0.99,
        }

        def limit_json(**overrides: Any) -> str:
            return json.dumps({**valid_limit, **overrides})

        incomplete_type = dict(valid_limit)
        del incomplete_type["type"]
        incomplete_confidence = dict(valid_limit)
        del incomplete_confidence["confidence"]
        incomplete_value = dict(valid_limit)
        del incomplete_value["value"]
        incomplete_horizon = dict(valid_limit)
        del incomplete_horizon["horizon_days"]

        bad_limits = [
            json.dumps(incomplete_type),
            json.dumps(incomplete_confidence),
            json.dumps(incomplete_value),
            json.dumps(incomplete_horizon),
            '{"type":"pct_nav","value":1e400,"horizon_days":20,"confidence":0.99}',
            limit_json(value="1e400"),
            limit_json(value="inf"),
            limit_json(value="NaN"),
            limit_json(value=0),
            limit_json(value="-1"),
            limit_json(value="0"),
            limit_json(horizon_days=0),
            limit_json(horizon_days=1.5),
            limit_json(horizon_days="20"),
            limit_json(horizon_days=3651),
            limit_json(horizon_days=999999999999999999999),
            limit_json(confidence=0.5),
            limit_json(confidence=1.0),
            limit_json(horizon_days=5),
            limit_json(confidence=0.95),
            json.dumps({"type": "bogus"}),
            # Tiny / underflowing / denormal values reject in both encodings.
            '{"type":"pct_nav","value":1e-400,"horizon_days":20,"confidence":0.99}',
            '{"type":"pct_nav","value":"1e-400","horizon_days":20,"confidence":0.99}',
            '{"type":"pct_nav","value":5e-324,"horizon_days":20,"confidence":0.99}',
            '{"type":"pct_nav","value":"5e-324","horizon_days":20,"confidence":0.99}',
            # Just below the 1e-6 floor, number and decimal-string encodings.
            '{"type":"pct_nav","value":0.000000999999999,'
            '"horizon_days":20,"confidence":0.99}',
            '{"type":"pct_nav","value":"0.000000999999999",'
            '"horizon_days":20,"confidence":0.99}',
        ]
        for bad_limit in bad_limits:
            with pytest.raises(psycopg.errors.CheckViolation):
                with conn.transaction():
                    insert_portfolio("[1, 20]", 0.99, bad_limit)

        # Valid settings: Demo shape, NULL limit, single/x-day horizon, [1e2] -> [100].
        insert_portfolio("[1, 20]", 0.99, json.dumps(valid_limit))
        insert_portfolio("[1, 20]", 0.99, None)
        insert_portfolio(
            "[5]",
            0.975,
            json.dumps(
                {
                    "type": "amount",
                    "value": 1000000,
                    "horizon_days": 5,
                    "confidence": 0.975,
                }
            ),
        )
        exp_id = insert_portfolio("[1e2]", 0.99, None)
        exp_horizons = conn.execute(
            "SELECT var_horizons FROM portfolios WHERE id = %s", (exp_id,)
        ).fetchone()
        assert exp_horizons == ([100],)

        # Boundary values accepted: 3650-day ceiling and 1e-6 value floor.
        boundary_number = (
            '{"type":"pct_nav","value":0.000001,'
            '"horizon_days":3650,"confidence":0.99}'
        )
        boundary_string = (
            '{"type":"pct_nav","value":"0.000001",'
            '"horizon_days":3650,"confidence":0.99}'
        )
        insert_portfolio("[3650]", 0.99, boundary_number)
        insert_portfolio("[3650]", 0.99, boundary_string)

        # Cross-column rule is enforced on UPDATE paths too.
        held_id = insert_portfolio("[1, 20]", 0.99, json.dumps(valid_limit))
        bad_updates = [
            ("UPDATE portfolios SET var_horizons = '[1]'::jsonb WHERE id = %s", (held_id,)),
            ("UPDATE portfolios SET confidence = 0.95 WHERE id = %s", (held_id,)),
            (
                "UPDATE portfolios SET var_limit = %s::jsonb WHERE id = %s",
                (limit_json(horizon_days=5), held_id),
            ),
        ]
        for sql, params in bad_updates:
            with pytest.raises(psycopg.errors.CheckViolation):
                with conn.transaction():
                    conn.execute(sql, params)

        conn.execute(
            """
            UPDATE portfolios
            SET var_horizons = '[1, 20, 5]'::jsonb,
                var_limit = %s::jsonb
            WHERE id = %s
            """,
            (limit_json(horizon_days=5), held_id),
        )
        conn.execute(
            "UPDATE portfolios SET var_limit = NULL WHERE id = %s", (held_id,)
        )
    finally:
        conn.rollback()
        conn.close()


@requires_db
def test_position_instrument_scope_constraints() -> None:
    suffix = uuid.uuid4().hex[:8]
    entity_a = str(uuid.uuid4())
    entity_b = str(uuid.uuid4())
    portfolio_a = str(uuid.uuid4())
    shared_id = f"SHARED-{suffix}"
    priv_a = f"PRIV-A-{suffix}"
    priv_b = f"PRIV-B-{suffix}"
    conn = psycopg.connect(database_url_from_env())
    try:
        conn.execute("SELECT 1")
        conn.execute(
            "INSERT INTO entities (id, name) VALUES (%s, %s), (%s, %s)",
            (entity_a, f"Inst A {suffix}", entity_b, f"Inst B {suffix}"),
        )
        conn.execute(
            """
            INSERT INTO portfolios
              (id, entity_id, name, base_currency, var_horizons,
               confidence, horizon_method, var_limit)
            VALUES (%s, %s, 'Inst P-A', 'EUR', '[1]'::jsonb, 0.99, 'sqrt_h', NULL)
            """,
            (portfolio_a, entity_a),
        )
        conn.execute(
            """
            INSERT INTO instruments (instrument_id, entity_id, type, currency)
            VALUES (%s, NULL, 'EQUITY', 'USD'),
                   (%s, %s, 'EQUITY', 'USD'),
                   (%s, %s, 'EQUITY', 'USD')
            """,
            (shared_id, priv_a, entity_a, priv_b, entity_b),
        )

        def insert_position(instrument_id: str) -> str:
            position_id = str(uuid.uuid4())
            conn.execute(
                """
                INSERT INTO portfolio_positions
                  (id, entity_id, portfolio_id, as_of, instrument_id,
                   quantity, market_value_local, currency)
                VALUES (%s, %s, %s, DATE '2026-09-22', %s, 1, 1, 'USD')
                """,
                (position_id, entity_a, portfolio_a, instrument_id),
            )
            return position_id

        # Shared and own private instruments are visible; unknown and other
        # entity's private instruments are rejected.
        insert_position(shared_id)
        insert_position(priv_a)
        for bad_instrument in (f"NO-SUCH-{suffix}", priv_b):
            with pytest.raises(psycopg.errors.ForeignKeyViolation):
                with conn.transaction():
                    insert_position(bad_instrument)

        # Deleting, re-owning or renaming a referenced instrument must not
        # orphan positions that can no longer see it.
        bad_mutations = [
            (
                "DELETE FROM instruments WHERE instrument_id = %s AND entity_id IS NULL",
                (shared_id,),
            ),
            (
                "UPDATE instruments SET entity_id = %s "
                "WHERE instrument_id = %s AND entity_id IS NULL",
                (entity_b, shared_id),
            ),
            (
                "UPDATE instruments SET instrument_id = %s "
                "WHERE instrument_id = %s AND entity_id IS NULL",
                (f"{shared_id}-RENAMED", shared_id),
            ),
            (
                "DELETE FROM instruments WHERE instrument_id = %s AND entity_id = %s",
                (priv_a, entity_a),
            ),
            (
                "UPDATE instruments SET entity_id = %s "
                "WHERE instrument_id = %s AND entity_id = %s",
                (entity_b, priv_a, entity_a),
            ),
            (
                "UPDATE instruments SET instrument_id = %s "
                "WHERE instrument_id = %s AND entity_id = %s",
                (f"{priv_a}-RENAMED", priv_a, entity_a),
            ),
        ]
        for sql, params in bad_mutations:
            with pytest.raises(psycopg.errors.ForeignKeyViolation):
                with conn.transaction():
                    conn.execute(sql, params)

        # A same-entity private row keeps the reference visible if the shared
        # row with the same instrument_id is removed.
        conn.execute(
            """
            INSERT INTO instruments (instrument_id, entity_id, type, currency)
            VALUES (%s, %s, 'EQUITY', 'USD')
            """,
            (shared_id, entity_a),
        )
        conn.execute(
            "DELETE FROM instruments WHERE instrument_id = %s AND entity_id IS NULL",
            (shared_id,),
        )
        remaining = conn.execute(
            "SELECT entity_id FROM instruments WHERE instrument_id = %s",
            (shared_id,),
        ).fetchall()
        assert remaining == [(entity_a,)]
    finally:
        conn.rollback()
        conn.close()


@requires_db
def test_position_instrument_locking_prevents_concurrent_races() -> None:
    suffix = uuid.uuid4().hex[:8]
    entity_a = str(uuid.uuid4())
    entity_b = str(uuid.uuid4())
    portfolio_a = str(uuid.uuid4())
    shared_delete = f"LOCK-DEL-{suffix}"
    shared_move = f"LOCK-MOVE-{suffix}"
    insert_del = f"LOCK-INS-DEL-{suffix}"
    insert_move = f"LOCK-INS-MOVE-{suffix}"
    instrument_ids = [shared_delete, shared_move, insert_del, insert_move]

    setup = psycopg.connect(database_url_from_env())
    try:
        with setup.transaction():
            setup.execute(
                "INSERT INTO entities (id, name) VALUES (%s, %s), (%s, %s)",
                (entity_a, f"Lock A {suffix}", entity_b, f"Lock B {suffix}"),
            )
            setup.execute(
                """
                INSERT INTO portfolios
                  (id, entity_id, name, base_currency, var_horizons,
                   confidence, horizon_method, var_limit)
                VALUES (%s, %s, 'Lock P-A', 'USD', '[1]'::jsonb, 0.99,
                        'sqrt_h', NULL)
                """,
                (portfolio_a, entity_a),
            )
            for instrument_id in instrument_ids:
                setup.execute(
                    """
                    INSERT INTO instruments (instrument_id, entity_id, type, currency)
                    VALUES (%s, NULL, 'EQUITY', 'USD')
                    """,
                    (instrument_id,),
                )
    finally:
        setup.close()

    def insert_position(conn: psycopg.Connection, instrument_id: str) -> None:
        conn.execute(
            """
            INSERT INTO portfolio_positions
              (id, entity_id, portfolio_id, as_of, instrument_id,
               quantity, market_value_local, currency)
            VALUES (%s, %s, %s, DATE '2026-09-22', %s, 1, 1, 'USD')
            """,
            (str(uuid.uuid4()), entity_a, portfolio_a, instrument_id),
        )

    conn1 = psycopg.connect(database_url_from_env())
    conn2 = psycopg.connect(database_url_from_env())
    try:
        # Position insert holds FOR SHARE; concurrent delete/move must wait.
        conn1.execute("SET lock_timeout = '5s'")
        insert_position(conn1, shared_delete)
        conn2.execute("SET lock_timeout = '250ms'")
        with pytest.raises(psycopg.errors.LockNotAvailable):
            conn2.execute(
                "DELETE FROM instruments WHERE instrument_id = %s "
                "AND entity_id IS NULL",
                (shared_delete,),
            )
        conn2.rollback()
        conn1.commit()
        conn2.execute("SET lock_timeout = '2s'")
        with pytest.raises(psycopg.errors.ForeignKeyViolation):
            conn2.execute(
                "DELETE FROM instruments WHERE instrument_id = %s "
                "AND entity_id IS NULL",
                (shared_delete,),
            )
        conn2.rollback()

        insert_position(conn1, shared_move)
        conn2.execute("SET lock_timeout = '250ms'")
        with pytest.raises(psycopg.errors.LockNotAvailable):
            conn2.execute(
                "UPDATE instruments SET entity_id = %s WHERE instrument_id = %s "
                "AND entity_id IS NULL",
                (entity_b, shared_move),
            )
        conn2.rollback()
        conn1.commit()
        conn2.execute("SET lock_timeout = '2s'")
        with pytest.raises(psycopg.errors.ForeignKeyViolation):
            conn2.execute(
                "UPDATE instruments SET entity_id = %s WHERE instrument_id = %s "
                "AND entity_id IS NULL",
                (entity_b, shared_move),
            )
        conn2.rollback()

        # Instrument delete/move holds the row lock; concurrent insert waits.
        conn1.execute(
            "DELETE FROM instruments WHERE instrument_id = %s AND entity_id IS NULL",
            (insert_del,),
        )
        conn2.execute("SET lock_timeout = '250ms'")
        with pytest.raises(psycopg.errors.LockNotAvailable):
            insert_position(conn2, insert_del)
        conn2.rollback()
        conn1.commit()
        conn2.execute("SET lock_timeout = '2s'")
        with pytest.raises(psycopg.errors.ForeignKeyViolation):
            insert_position(conn2, insert_del)
        conn2.rollback()

        conn1.execute(
            "UPDATE instruments SET entity_id = %s WHERE instrument_id = %s "
            "AND entity_id IS NULL",
            (entity_b, insert_move),
        )
        conn2.execute("SET lock_timeout = '250ms'")
        with pytest.raises(psycopg.errors.LockNotAvailable):
            insert_position(conn2, insert_move)
        conn2.rollback()
        conn1.commit()
        conn2.execute("SET lock_timeout = '2s'")
        with pytest.raises(psycopg.errors.ForeignKeyViolation):
            insert_position(conn2, insert_move)
        conn2.rollback()
    finally:
        try:
            conn1.rollback()
        finally:
            conn1.close()
        try:
            conn2.rollback()
        finally:
            conn2.close()
        with psycopg.connect(database_url_from_env()) as cleanup:
            cleanup.execute(
                "DELETE FROM portfolio_positions WHERE portfolio_id = %s",
                (portfolio_a,),
            )
            cleanup.execute(
                "DELETE FROM instruments WHERE instrument_id = ANY(%s)",
                (instrument_ids,),
            )
            cleanup.execute("DELETE FROM portfolios WHERE id = %s", (portfolio_a,))
            cleanup.execute(
                "DELETE FROM entities WHERE id IN (%s, %s)", (entity_a, entity_b)
            )
            cleanup.commit()


@requires_db
def test_concurrent_fallback_instrument_deletes_cannot_orphan_position() -> None:
    suffix = uuid.uuid4().hex[:8]
    entity_a = str(uuid.uuid4())
    portfolio_a = str(uuid.uuid4())
    instrument_id = f"LOCK-FALLBACK-{suffix}"

    setup = psycopg.connect(database_url_from_env())
    try:
        with setup.transaction():
            setup.execute(
                "INSERT INTO entities (id, name) VALUES (%s, %s)",
                (entity_a, f"Fallback {suffix}"),
            )
            setup.execute(
                """
                INSERT INTO portfolios
                  (id, entity_id, name, base_currency, var_horizons,
                   confidence, horizon_method, var_limit)
                VALUES (%s, %s, 'Fallback P-A', 'USD', '[1]'::jsonb, 0.99,
                        'sqrt_h', NULL)
                """,
                (portfolio_a, entity_a),
            )
            setup.execute(
                """
                INSERT INTO instruments (instrument_id, entity_id, type, currency)
                VALUES (%s, NULL, 'EQUITY', 'USD'),
                       (%s, %s, 'EQUITY', 'USD')
                """,
                (instrument_id, instrument_id, entity_a),
            )
            setup.execute(
                """
                INSERT INTO portfolio_positions
                  (id, entity_id, portfolio_id, as_of, instrument_id,
                   quantity, market_value_local, currency)
                VALUES (%s, %s, %s, DATE '2026-09-22', %s, 1, 1, 'USD')
                """,
                (str(uuid.uuid4()), entity_a, portfolio_a, instrument_id),
            )
    finally:
        setup.close()

    conn1 = psycopg.connect(database_url_from_env())
    conn2 = psycopg.connect(database_url_from_env())
    try:
        conn1.execute("SET lock_timeout = '5s'")
        conn1.execute(
            "DELETE FROM instruments WHERE instrument_id = %s AND entity_id IS NULL",
            (instrument_id,),
        )
        conn2.execute("SET lock_timeout = '250ms'")
        with pytest.raises(psycopg.errors.LockNotAvailable):
            conn2.execute(
                "DELETE FROM instruments WHERE instrument_id = %s AND entity_id = %s",
                (instrument_id, entity_a),
            )
        conn2.rollback()
        conn1.commit()
        conn2.execute("SET lock_timeout = '2s'")
        with pytest.raises(psycopg.errors.ForeignKeyViolation):
            conn2.execute(
                "DELETE FROM instruments WHERE instrument_id = %s AND entity_id = %s",
                (instrument_id, entity_a),
            )
        conn2.rollback()
    finally:
        try:
            conn1.rollback()
        finally:
            conn1.close()
        try:
            conn2.rollback()
        finally:
            conn2.close()
        with psycopg.connect(database_url_from_env()) as cleanup:
            cleanup.execute(
                "DELETE FROM portfolio_positions WHERE portfolio_id = %s",
                (portfolio_a,),
            )
            cleanup.execute(
                "DELETE FROM instruments WHERE instrument_id = %s", (instrument_id,)
            )
            cleanup.execute("DELETE FROM portfolios WHERE id = %s", (portfolio_a,))
            cleanup.execute("DELETE FROM entities WHERE id = %s", (entity_a,))
            cleanup.commit()
