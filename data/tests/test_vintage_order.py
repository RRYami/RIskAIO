"""Newer data_vintage wins even when an older vintage is ingested later."""

from __future__ import annotations

import os
from decimal import Decimal

import psycopg
import pytest
from dagster_dbt import DbtCliResource

from riskai_data.dbt_project import DBT_PROFILES_DIR, DBT_PROJECT_DIR
from riskai_data.fixtures import (
    BACKFILL_NEW_VINTAGE,
    load_bronze_fixtures,
)
from riskai_data.resources import database_url_from_env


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
def test_out_of_order_vintage_backfill_keeps_newer_vintage() -> None:
    if not _db_available():
        pytest.fail("RISKAI_REQUIRE_DB=1 but TimescaleDB is not reachable")

    with psycopg.connect(database_url_from_env()) as conn:
        load_bronze_fixtures(conn)

    dbt = DbtCliResource(
        project_dir=str(DBT_PROJECT_DIR),
        profiles_dir=str(DBT_PROFILES_DIR),
    )
    dbt.cli(
        [
            "run",
            "--select",
            "stg_fred_observations stg_ecb_observations stg_databento_ohlcv",
        ]
    ).wait()

    with psycopg.connect(database_url_from_env()) as conn:
        with conn.cursor() as cur:
            cur.execute(
                """
                SELECT data_vintage, value_numeric
                FROM staging.stg_fred_observations
                WHERE series_id = 'BACKFILL_TEST'
                """
            )
            fred = cur.fetchone()
            assert fred is not None
            assert fred[0] == BACKFILL_NEW_VINTAGE
            assert Decimal(fred[1]) == Decimal("4.250000")

            cur.execute(
                """
                SELECT data_vintage, value_numeric
                FROM staging.stg_ecb_observations
                WHERE series_key = 'BACKFILL.TEST'
                """
            )
            ecb = cur.fetchone()
            assert ecb is not None
            assert ecb[0] == BACKFILL_NEW_VINTAGE
            assert Decimal(ecb[1]) == Decimal("2.600000")

            cur.execute(
                """
                SELECT data_vintage, close
                FROM staging.stg_databento_ohlcv
                WHERE symbol = 'BACKFILL'
                """
            )
            px = cur.fetchone()
            assert px is not None
            assert px[0] == BACKFILL_NEW_VINTAGE
            assert Decimal(px[1]) == Decimal("101.230000")
