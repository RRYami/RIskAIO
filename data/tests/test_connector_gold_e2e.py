"""End-to-end extractor -> append-only Bronze -> dbt Gold verification."""

from __future__ import annotations

import json
import os
from datetime import UTC, date, datetime
from decimal import Decimal

import psycopg
import pytest
from dagster_dbt import DbtCliResource

from riskai_data.bronze import load_bronze_records
from riskai_data.curves import treasury_zero_from_dgs
from riskai_data.dbt_project import DBT_PROFILES_DIR, DBT_PROJECT_DIR
from riskai_data.extractors import EcbExtractor, FredExtractor
from riskai_data.fixtures import (
    ECB_FX,
    ECB_GOV_PCT,
    FRED_CURVE_PCT,
    FRED_DEXUSEU,
)
from riskai_data.registry import load_sources_registry
from riskai_data.resources import database_url_from_env

TEST_DATE = date(2026, 12, 23)
NEW_VINTAGE = "2026-12-23"
OLD_VINTAGE = "2026-12-20"
FRED_MACRO = {
    "VIXCLS": Decimal("16.40"),
    "DCOILWTICO": Decimal("70.00"),
    "BAMLC0A0CM": Decimal("1.05"),
    "BAMLH0A0HYM2": Decimal("3.50"),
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


def _fred_value(series_id: str, *, stale: bool = False) -> str:
    if stale and series_id == "DGS10":
        return "5.50"
    if series_id in FRED_CURVE_PCT:
        return str(FRED_CURVE_PCT[series_id])
    if series_id == "DEXUSEU":
        return str(FRED_DEXUSEU)
    return str(FRED_MACRO[series_id])


def _ecb_value(series_key: str, *, stale: bool = False) -> str:
    if stale and series_key.endswith(".SR_10Y"):
        if ".G_N_A." in series_key:
            return "9.99"
        return "9.99"
    if series_key in ECB_GOV_PCT:
        return str(ECB_GOV_PCT[series_key])
    return str(ECB_FX[series_key])


def _fred_fetcher(*, stale: bool = False):
    def fetcher(url: str, params: dict[str, str]) -> str:
        series_id = params["series_id"]
        realtime = params.get("realtime_start", TEST_DATE.isoformat())
        value = _fred_value(series_id, stale=stale)
        return json.dumps(
            {
                "realtime_start": realtime,
                "realtime_end": params.get("realtime_end", realtime),
                "series_id": series_id,
                "observations": [
                    {
                        "realtime_start": realtime,
                        "realtime_end": params.get("realtime_end", realtime),
                        "date": TEST_DATE.isoformat(),
                        "value": value,
                    }
                ],
            }
        )

    return fetcher


def _ecb_fetcher(*, stale: bool = False):
    def fetcher(url: str, params: dict[str, str]) -> str:
        flow_and_key = url.split("/service/data/", 1)[1]
        flow, key = flow_and_key.split("/", 1)
        series_key = f"{flow}.{key}"
        value = _ecb_value(series_key, stale=stale)
        return (
            "KEY,FREQ,TIME_PERIOD,OBS_VALUE,OBS_STATUS\n"
            f"{key},D,{TEST_DATE.isoformat()},{value},A\n"
        )

    return fetcher


@requires_db
def test_extractors_load_and_publish_gold_with_latest_vintage() -> None:
    if not _db_available():
        pytest.fail("RISKAI_REQUIRE_DB=1 but TimescaleDB is not reachable")

    registry = load_sources_registry()
    fred_specs = registry.series_for("fred")
    ecb_specs = registry.series_for("ecb")
    newer_clock = lambda: datetime(2026, 12, 23, 8, 0, tzinfo=UTC)  # noqa: E731
    older_clock = lambda: datetime(2026, 12, 24, 8, 0, tzinfo=UTC)  # noqa: E731

    fred_records = FredExtractor(
        api_key="test-key",
        fetcher=_fred_fetcher(),
        clock=newer_clock,
    ).fetch(fred_specs, TEST_DATE, TEST_DATE, NEW_VINTAGE)
    ecb_records = EcbExtractor(
        fetcher=_ecb_fetcher(),
        clock=newer_clock,
    ).fetch(ecb_specs, TEST_DATE, TEST_DATE, NEW_VINTAGE)

    with psycopg.connect(database_url_from_env()) as conn:
        load_bronze_records(
            conn,
            fred_records,
            source="FRED",
            data_vintage=NEW_VINTAGE,
        )
        load_bronze_records(
            conn,
            ecb_records,
            source="ECB",
            data_vintage=NEW_VINTAGE,
        )

        # Backfill a stale older vintage ingested later; Gold must keep NEW_VINTAGE.
        stale_fred = [
            record
            for record in FredExtractor(
                api_key="test-key",
                fetcher=_fred_fetcher(stale=True),
                clock=older_clock,
            ).fetch(
                [spec for spec in fred_specs if spec.vendor_id == "DGS10"],
                TEST_DATE,
                TEST_DATE,
                OLD_VINTAGE,
            )
        ]
        stale_ecb = [
            record
            for record in EcbExtractor(
                fetcher=_ecb_fetcher(stale=True),
                clock=older_clock,
            ).fetch(
                [
                    spec
                    for spec in ecb_specs
                    if spec.vendor_id.endswith(".SR_10Y")
                ],
                TEST_DATE,
                TEST_DATE,
                OLD_VINTAGE,
            )
        ]
        load_bronze_records(
            conn,
            stale_fred,
            source="FRED",
            data_vintage=OLD_VINTAGE,
        )
        load_bronze_records(
            conn,
            stale_ecb,
            source="ECB",
            data_vintage=OLD_VINTAGE,
        )

    dbt = DbtCliResource(
        project_dir=str(DBT_PROJECT_DIR),
        profiles_dir=str(DBT_PROFILES_DIR),
    )
    dbt.cli(["build"]).wait()

    with psycopg.connect(database_url_from_env()) as conn:
        with conn.cursor() as cur:
            cur.execute(
                """
                SELECT value FROM raw.fred_observations
                WHERE series_id = 'DGS10' AND obs_date = %s
                  AND data_vintage = %s
                """,
                (TEST_DATE, OLD_VINTAGE),
            )
            assert cur.fetchone() is not None
            cur.execute(
                """
                SELECT data_vintage, value_numeric
                FROM staging.stg_fred_observations
                WHERE series_id = 'DGS10' AND obs_date = %s
                """,
                (TEST_DATE,),
            )
            fred_row = cur.fetchone()
            assert fred_row is not None
            assert fred_row[0] == NEW_VINTAGE
            assert Decimal(fred_row[1]) == FRED_CURVE_PCT["DGS10"]

            ecb_series = "YC.B.U2.EUR.4F.G_N_A.SV_C_YM.SR_10Y"
            cur.execute(
                """
                SELECT data_vintage, value_numeric
                FROM staging.stg_ecb_observations
                WHERE series_key = %s AND obs_date = %s
                """,
                (ecb_series, TEST_DATE),
            )
            ecb_row = cur.fetchone()
            assert ecb_row is not None
            assert ecb_row[0] == NEW_VINTAGE
            assert Decimal(ecb_row[1]) == ECB_GOV_PCT[ecb_series]

            cur.execute(
                """
                SELECT curve_id, array_agg(tenor ORDER BY tenor_years)
                FROM market_curves
                WHERE date = %s
                GROUP BY curve_id
                ORDER BY curve_id
                """,
                (TEST_DATE,),
            )
            grids = cur.fetchall()
            assert {row[0] for row in grids} >= {
                "GOV:US:USD",
                "GOV:EA_AAA:EUR",
                "GOV:EA:EUR",
            }
            for _curve_id, tenors in grids:
                assert len(tenors) == 12

            cur.execute(
                """
                SELECT zero_rate FROM market_curves
                WHERE date = %s AND curve_id = 'GOV:US:USD' AND tenor = '10Y'
                """,
                (TEST_DATE,),
            )
            us_10y = float(cur.fetchone()[0])
            expected_us_10y = treasury_zero_from_dgs(
                {key: float(value) for key, value in FRED_CURVE_PCT.items()},
                "10Y",
            )
            assert us_10y == pytest.approx(expected_us_10y, abs=1e-6)
            assert us_10y != pytest.approx(float(FRED_CURVE_PCT["DGS10"]) / 100.0)

            cur.execute(
                """
                SELECT curve_id, zero_rate FROM market_curves
                WHERE date = %s AND tenor = '10Y'
                  AND curve_id IN ('GOV:EA:EUR', 'GOV:EA_AAA:EUR')
                """,
                (TEST_DATE,),
            )
            ecb_zeros = {curve_id: rate for curve_id, rate in cur.fetchall()}
            assert ecb_zeros["GOV:EA:EUR"] == pytest.approx(
                float(
                    ECB_GOV_PCT["YC.B.U2.EUR.4F.G_N_A.SV_C_YM.SR_10Y"]
                )
                / 100.0
            )
            assert ecb_zeros["GOV:EA_AAA:EUR"] == pytest.approx(
                float(
                    ECB_GOV_PCT["YC.B.U2.EUR.4F.G_N_C.SV_C_YM.SR_10Y"]
                )
                / 100.0
            )

            cur.execute(
                """
                SELECT rate_to_eur FROM v_fx
                WHERE date::text = %s::text AND currency = 'USD'
                """,
                (TEST_DATE,),
            )
            usd = cur.fetchone()
            assert usd is not None
            assert float(usd[0]) == pytest.approx(1 / float(FRED_DEXUSEU))
