"""End-to-end Bronze fixture → Dagster dbt build against TimescaleDB."""

from __future__ import annotations

import os
from decimal import Decimal

import psycopg
import pytest

from riskai_data.defs import defs
from riskai_data.resources import database_url_from_env

Q14 = (
    "1M",
    "3M",
    "6M",
    "1Y",
    "2Y",
    "3Y",
    "5Y",
    "7Y",
    "10Y",
    "15Y",
    "20Y",
    "30Y",
)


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


@requires_db
def test_dagster_dbt_build_publishes_gold_contract() -> None:
    if not _db_available():
        pytest.fail("RISKAI_REQUIRE_DB=1 but TimescaleDB is not reachable")

    with psycopg.connect(database_url_from_env()) as conn:
        with conn.cursor() as cur:
            cur.execute(
                """
                INSERT INTO market_vols (instrument_id, atm_vol_30d)
                VALUES ('SENTINEL', 0.33)
                ON CONFLICT (instrument_id) DO UPDATE SET atm_vol_30d = EXCLUDED.atm_vol_30d
                """
            )
            cur.execute(
                """
                INSERT INTO market_spreads (instrument_id, spread)
                VALUES ('SENTINEL', 0.01)
                ON CONFLICT (instrument_id) DO UPDATE SET spread = EXCLUDED.spread
                """
            )
            cur.execute(
                """
                INSERT INTO market_dividends (instrument_id, dividend_yield)
                VALUES ('SENTINEL', 0.02)
                ON CONFLICT (instrument_id) DO UPDATE
                SET dividend_yield = EXCLUDED.dividend_yield
                """
            )
        conn.commit()

    result = defs.resolve_job_def("bronze_gold_fixture_job").execute_in_process()
    assert result.success

    with psycopg.connect(database_url_from_env()) as conn:
        with conn.cursor() as cur:
            cur.execute(
                "SELECT data_type FROM information_schema.columns "
                "WHERE table_schema = 'public' AND table_name = 'market_prices' "
                "AND column_name = 'close'"
            )
            assert cur.fetchone() == ("numeric",)
            cur.execute(
                "SELECT data_type FROM information_schema.columns "
                "WHERE table_schema = 'public' AND table_name = 'market_fx' "
                "AND column_name = 'rate_to_eur'"
            )
            assert cur.fetchone() == ("numeric",)

            cur.execute(
                "SELECT close FROM v_prices "
                "WHERE instrument_id = 'SPY' ORDER BY date DESC LIMIT 1"
            )
            close_text = cur.fetchone()
            assert close_text is not None
            assert Decimal(close_text[0]) == Decimal("512.340000")

            cur.execute(
                "SELECT rate_to_eur FROM v_fx WHERE currency = 'USD' "
                "ORDER BY date DESC LIMIT 1"
            )
            usd = cur.fetchone()
            assert usd is not None
            # Latest vintage wins over the stale prior quote of 1.0; Postgres
            # NUMERIC division scale can differ from Python Decimal.
            assert Decimal(usd[0]) != Decimal("1")
            assert float(usd[0]) == pytest.approx(1 / 1.0876543210)

            cur.execute(
                "SELECT rate_to_eur FROM market_fx WHERE currency = 'EUR' "
                "ORDER BY date DESC LIMIT 1"
            )
            eur = cur.fetchone()
            assert eur is not None
            assert Decimal(str(eur[0])) == Decimal("1")

            cur.execute(
                """
                SELECT curve_id, array_agg(tenor ORDER BY tenor_years)
                FROM market_curves
                WHERE date = DATE '2026-12-22'
                GROUP BY curve_id
                ORDER BY curve_id
                """
            )
            grids = cur.fetchall()
            assert {row[0] for row in grids} >= {
                "GOV:US:USD",
                "GOV:EA_AAA:EUR",
                "GOV:EA:EUR",
            }
            assert "SWAP:EUR" not in {row[0] for row in grids}
            assert "GOV:DE:EUR" not in {row[0] for row in grids}
            for curve_id, tenors in grids:
                assert tuple(tenors) == Q14, curve_id

            cur.execute(
                "SELECT tenor, zero_rate FROM market_curves "
                "WHERE date = DATE '2026-12-22' AND curve_id = 'GOV:EA:EUR' "
                "AND tenor IN ('10Y', '15Y', '30Y') ORDER BY tenor_years"
            )
            knots = {tenor: rate for tenor, rate in cur.fetchall()}
            expected_15y = knots["10Y"] + (knots["30Y"] - knots["10Y"]) * (15.0 - 10.0) / (
                30.0 - 10.0
            )
            assert knots["15Y"] == pytest.approx(expected_15y)

            cur.execute(
                "SELECT tenor, zero_rate FROM market_curves "
                "WHERE date = DATE '2026-12-22' AND curve_id = 'GOV:US:USD' "
                "AND tenor IN ('1M', '6M', '10Y', '30Y')"
            )
            us_zeros = {tenor: rate for tenor, rate in cur.fetchall()}
            assert us_zeros["1M"] == pytest.approx(0.03705461, abs=1e-4)
            assert us_zeros["6M"] == pytest.approx(0.03803601, abs=1e-4)
            assert us_zeros["10Y"] == pytest.approx(0.04274844, abs=1e-4)
            assert us_zeros["30Y"] == pytest.approx(0.04670527, abs=1e-4)
            cur.execute(
                "SELECT value FROM raw.fred_observations "
                "WHERE series_id = 'DGS10' AND obs_date = DATE '2026-12-22' "
                "AND data_vintage = 'fixture-gold-v1'"
            )
            dgs10_par = float(cur.fetchone()[0]) / 100.0
            assert us_zeros["10Y"] != pytest.approx(dgs10_par)

            cur.execute("SELECT atm_vol_30d FROM market_vols WHERE instrument_id = 'SENTINEL'")
            assert cur.fetchone() == (0.33,)
            cur.execute("SELECT spread FROM market_spreads WHERE instrument_id = 'SENTINEL'")
            assert cur.fetchone() == (0.01,)
            cur.execute(
                "SELECT dividend_yield FROM market_dividends WHERE instrument_id = 'SENTINEL'"
            )
            assert cur.fetchone() == (0.02,)

            cur.execute(
                "SELECT hypertable_name FROM timescaledb_information.hypertables "
                "WHERE hypertable_schema = 'public' "
                "AND hypertable_name IN ('market_prices', 'market_curves') "
                "ORDER BY hypertable_name"
            )
            assert [row[0] for row in cur.fetchall()] == ["market_curves", "market_prices"]
