"""Deterministic Bronze fixture rows for local Gold / dbt verification.

Live FRED, ECB, and Databento extractors land in follow-on issues. These
rows exercise the Bronze → Gold path: latest-vintage selection, NUMERIC
closes, FX inversion, and Q14 interpolation for missing curve tenors.
"""

from __future__ import annotations

from datetime import UTC, date, datetime, timedelta
from decimal import Decimal
from typing import Any

from psycopg import Connection
from psycopg.types.json import Jsonb

from riskai_data.registry import load_sources_registry

FIXTURE_VINTAGE = "fixture-gold-v1"
PRIOR_VINTAGE = "fixture-gold-v0"
FIXTURE_DATES = (
    date(2026, 12, 16),
    date(2026, 12, 17),
    date(2026, 12, 18),
    date(2026, 12, 21),
    date(2026, 12, 22),
)

# Vendor curve quotes in percent. GOV:US:USD omits 15Y so Gold must interpolate.
FRED_CURVE_PCT = {
    "DGS1MO": Decimal("3.70"),
    "DGS3MO": Decimal("3.75"),
    "DGS6MO": Decimal("3.80"),
    "DGS1": Decimal("3.85"),
    "DGS2": Decimal("3.90"),
    "DGS3": Decimal("3.95"),
    "DGS5": Decimal("4.05"),
    "DGS7": Decimal("4.15"),
    "DGS10": Decimal("4.25"),
    "DGS20": Decimal("4.45"),
    "DGS30": Decimal("4.55"),
}
ECB_GOV_PCT = {
    "YC.B.U2.EUR.4F.G_N_C.SV_C_YM.SR_3M": Decimal("2.10"),
    "YC.B.U2.EUR.4F.G_N_C.SV_C_YM.SR_6M": Decimal("2.15"),
    "YC.B.U2.EUR.4F.G_N_C.SV_C_YM.SR_1Y": Decimal("2.20"),
    "YC.B.U2.EUR.4F.G_N_C.SV_C_YM.SR_2Y": Decimal("2.30"),
    "YC.B.U2.EUR.4F.G_N_C.SV_C_YM.SR_5Y": Decimal("2.45"),
    "YC.B.U2.EUR.4F.G_N_C.SV_C_YM.SR_10Y": Decimal("2.60"),
    "YC.B.U2.EUR.4F.G_N_C.SV_C_YM.SR_30Y": Decimal("2.90"),
    "YC.B.U2.EUR.4F.G_N_A.SV_C_YM.SR_3M": Decimal("2.40"),
    "YC.B.U2.EUR.4F.G_N_A.SV_C_YM.SR_6M": Decimal("2.45"),
    "YC.B.U2.EUR.4F.G_N_A.SV_C_YM.SR_1Y": Decimal("2.50"),
    "YC.B.U2.EUR.4F.G_N_A.SV_C_YM.SR_2Y": Decimal("2.60"),
    "YC.B.U2.EUR.4F.G_N_A.SV_C_YM.SR_5Y": Decimal("2.75"),
    "YC.B.U2.EUR.4F.G_N_A.SV_C_YM.SR_10Y": Decimal("2.90"),
    "YC.B.U2.EUR.4F.G_N_A.SV_C_YM.SR_30Y": Decimal("3.20"),
}
# Foreign units per 1 EUR. Gold inverts to rate_to_eur.
ECB_FX = {
    "EXR.D.USD.EUR.SP00.A": Decimal("1.0876543210"),
    "EXR.D.GBP.EUR.SP00.A": Decimal("0.8547000000"),
    "EXR.D.JPY.EUR.SP00.A": Decimal("162.35000000"),
}
FRED_DEXUSEU = Decimal("1.0876543210")

PRICE_CLOSES = {
    "SPY": Decimal("512.340000"),
    "SOXX": Decimal("248.125000"),
    "AAPL": Decimal("198.760000"),
    "MSFT": Decimal("415.090000"),
}
# Out-of-order backfill vintages: older vintage arrives later than the newer one.
BACKFILL_OLD_VINTAGE = "fixture-backfill-v0"
BACKFILL_NEW_VINTAGE = "fixture-backfill-v1"


def load_bronze_fixtures(conn: Connection[Any]) -> dict[str, int]:
    """Replace fixture-vintage Bronze rows and return insert counts."""
    registry = load_sources_registry()
    ingested_prior = datetime(2026, 12, 23, 8, 0, tzinfo=UTC)
    ingested_latest = datetime(2026, 12, 22, 8, 0, tzinfo=UTC)

    with conn.cursor() as cur:
        cur.execute(
            "DELETE FROM raw.fred_observations WHERE data_vintage IN (%s, %s, %s, %s)",
            (FIXTURE_VINTAGE, PRIOR_VINTAGE, BACKFILL_OLD_VINTAGE, BACKFILL_NEW_VINTAGE),
        )
        cur.execute(
            "DELETE FROM raw.ecb_observations WHERE data_vintage IN (%s, %s, %s, %s)",
            (FIXTURE_VINTAGE, PRIOR_VINTAGE, BACKFILL_OLD_VINTAGE, BACKFILL_NEW_VINTAGE),
        )
        cur.execute(
            "DELETE FROM raw.databento_ohlcv WHERE data_vintage IN (%s, %s, %s, %s)",
            (FIXTURE_VINTAGE, PRIOR_VINTAGE, BACKFILL_OLD_VINTAGE, BACKFILL_NEW_VINTAGE),
        )
        cur.execute(
            "DELETE FROM raw.ingestion_runs WHERE data_vintage IN (%s, %s, %s, %s)",
            (FIXTURE_VINTAGE, PRIOR_VINTAGE, BACKFILL_OLD_VINTAGE, BACKFILL_NEW_VINTAGE),
        )

        fred_rows = 0
        for obs_date in FIXTURE_DATES:
            day_shift = Decimal(FIXTURE_DATES.index(obs_date)) * Decimal("0.01")
            for vendor_id, pct in FRED_CURVE_PCT.items():
                _insert_fred(
                    cur,
                    vendor_id,
                    obs_date,
                    str(pct + day_shift),
                    PRIOR_VINTAGE,
                    ingested_prior,
                )
                _insert_fred(
                    cur,
                    vendor_id,
                    obs_date,
                    str(pct + day_shift),
                    FIXTURE_VINTAGE,
                    ingested_latest,
                )
                fred_rows += 2
            # Newer vintage ingested first; older vintage backfilled later.
            # Gold must keep the newer data_vintage, not the later ingested_at.
            _insert_fred(
                cur,
                "DEXUSEU",
                obs_date,
                str(FRED_DEXUSEU),
                FIXTURE_VINTAGE,
                ingested_latest,
            )
            _insert_fred(
                cur, "DEXUSEU", obs_date, "1.0000000000", PRIOR_VINTAGE, ingested_prior
            )
            _insert_fred(cur, "VIXCLS", obs_date, "16.40", FIXTURE_VINTAGE, ingested_latest)
            fred_rows += 3

        ecb_rows = 0
        for obs_date in FIXTURE_DATES:
            day_shift = Decimal(FIXTURE_DATES.index(obs_date)) * Decimal("0.01")
            for series_key, pct in ECB_GOV_PCT.items():
                _insert_ecb(
                    cur,
                    series_key,
                    obs_date,
                    str(pct + day_shift),
                    FIXTURE_VINTAGE,
                    ingested_latest,
                )
                ecb_rows += 1
            for series_key, quote in ECB_FX.items():
                _insert_ecb(
                    cur,
                    series_key,
                    obs_date,
                    str(quote),
                    FIXTURE_VINTAGE,
                    ingested_latest,
                )
                ecb_rows += 1

        price_rows = 0
        databento = {m.vendor_id: m for m in registry.series_for("databento")}
        for obs_date in FIXTURE_DATES:
            for symbol, close in PRICE_CLOSES.items():
                mapping = databento[symbol]
                payload = {"canonical_id": mapping.canonical_id}
                _insert_databento(
                    cur,
                    symbol=symbol,
                    dataset=mapping.dataset or "EQUS.SUMMARY",
                    obs_date=obs_date,
                    close=close,
                    currency=mapping.currency or "USD",
                    vintage=FIXTURE_VINTAGE,
                    ingested_at=ingested_latest,
                    payload=payload,
                )
                price_rows += 1

        # Dedicated out-of-order backfill rows for staging vintage tests.
        backfill_date = FIXTURE_DATES[-1]
        newer_ingest = datetime(2026, 12, 21, 8, 0, tzinfo=UTC)
        older_ingest_later = datetime(2026, 12, 24, 8, 0, tzinfo=UTC)
        _insert_fred(
            cur,
            "BACKFILL_TEST",
            backfill_date,
            "4.250000",
            BACKFILL_NEW_VINTAGE,
            newer_ingest,
        )
        _insert_fred(
            cur,
            "BACKFILL_TEST",
            backfill_date,
            "9.990000",
            BACKFILL_OLD_VINTAGE,
            older_ingest_later,
        )
        _insert_ecb(
            cur,
            "BACKFILL.TEST",
            backfill_date,
            "2.600000",
            BACKFILL_NEW_VINTAGE,
            newer_ingest,
        )
        _insert_ecb(
            cur,
            "BACKFILL.TEST",
            backfill_date,
            "8.880000",
            BACKFILL_OLD_VINTAGE,
            older_ingest_later,
        )
        _insert_databento(
            cur,
            symbol="BACKFILL",
            dataset="EQUS.SUMMARY",
            obs_date=backfill_date,
            close=Decimal("101.230000"),
            currency="USD",
            vintage=BACKFILL_NEW_VINTAGE,
            ingested_at=newer_ingest,
            payload={"fixture": True},
        )
        _insert_databento(
            cur,
            symbol="BACKFILL",
            dataset="EQUS.SUMMARY",
            obs_date=backfill_date,
            close=Decimal("999.990000"),
            currency="USD",
            vintage=BACKFILL_OLD_VINTAGE,
            ingested_at=older_ingest_later,
            payload={"fixture": True},
        )
        fred_rows += 2
        ecb_rows += 2
        price_rows += 2

        for source, row_count in (
            ("FRED", fred_rows),
            ("ECB", ecb_rows),
            ("DATABENTO", price_rows),
        ):
            cur.execute(
                """
                INSERT INTO raw.ingestion_runs
                    (run_id, source, data_vintage, started_at, finished_at, status, row_count)
                VALUES (%s, %s, %s, %s, %s, %s, %s)
                """,
                (
                    f"fixture-{source.lower()}-{FIXTURE_VINTAGE}",
                    source,
                    FIXTURE_VINTAGE,
                    ingested_latest,
                    ingested_latest + timedelta(minutes=1),
                    "succeeded",
                    row_count,
                ),
            )
    conn.commit()
    return {"fred": fred_rows, "ecb": ecb_rows, "databento": price_rows}


def _insert_fred(
    cur: Any,
    series_id: str,
    obs_date: date,
    value: str,
    vintage: str,
    ingested_at: datetime,
) -> None:
    cur.execute(
        """
        INSERT INTO raw.fred_observations
            (series_id, obs_date, value, source, data_vintage, ingested_at, payload)
        VALUES (%s, %s, %s, 'FRED', %s, %s, %s)
        """,
        (series_id, obs_date, value, vintage, ingested_at, Jsonb({"fixture": True})),
    )


def _insert_ecb(
    cur: Any,
    series_key: str,
    obs_date: date,
    value: str,
    vintage: str,
    ingested_at: datetime,
) -> None:
    cur.execute(
        """
        INSERT INTO raw.ecb_observations
            (series_key, obs_date, value, source, data_vintage, ingested_at, payload)
        VALUES (%s, %s, %s, 'ECB', %s, %s, %s)
        """,
        (series_key, obs_date, value, vintage, ingested_at, Jsonb({"fixture": True})),
    )


def _insert_databento(
    cur: Any,
    *,
    symbol: str,
    dataset: str,
    obs_date: date,
    close: Decimal,
    currency: str,
    vintage: str,
    ingested_at: datetime,
    payload: dict[str, Any],
) -> None:
    cur.execute(
        """
        INSERT INTO raw.databento_ohlcv
            (symbol, dataset, obs_date, open, high, low, close, volume, currency,
             source, data_vintage, ingested_at, payload)
        VALUES (%s, %s, %s, %s, %s, %s, %s, %s, %s, 'DATABENTO', %s, %s, %s)
        """,
        (
            symbol,
            dataset,
            obs_date,
            close,
            close,
            close,
            close,
            1_000_000,
            currency,
            vintage,
            ingested_at,
            Jsonb(payload),
        ),
    )
