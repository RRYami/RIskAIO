-- Bronze raw schema (RiskAI data platform).
--
-- Append-only, source-shaped vendor extracts. Every observation row is
-- stamped with source, data_vintage, and ingested_at so FRED/ECB revisions
-- and backfills land as new rows and never overwrite history.
--
-- Time-series tables include obs_date in the PRIMARY KEY so they can become
-- TimescaleDB hypertables (see db/timescale.sql). Surrogate id keeps loads
-- append-only even when the same vintage is ingested twice.
--
-- Idempotent: CREATE SCHEMA/TABLE/INDEX IF NOT EXISTS.

CREATE SCHEMA IF NOT EXISTS raw;

CREATE TABLE IF NOT EXISTS raw.ingestion_runs (
  run_id       TEXT PRIMARY KEY,
  source       TEXT NOT NULL,
  data_vintage TEXT NOT NULL,
  started_at   TIMESTAMPTZ NOT NULL DEFAULT now(),
  finished_at  TIMESTAMPTZ,
  status       TEXT NOT NULL,
  row_count    BIGINT,
  metadata     JSONB NOT NULL DEFAULT '{}'
);

CREATE INDEX IF NOT EXISTS ingestion_runs_source_vintage_idx
  ON raw.ingestion_runs (source, data_vintage, started_at DESC);

-- FRED / ALFRED observations. value stays TEXT so vendor missing markers
-- ('.') survive the Bronze load; Gold casts to NUMERIC.
CREATE TABLE IF NOT EXISTS raw.fred_observations (
  id             BIGINT GENERATED ALWAYS AS IDENTITY,
  series_id      TEXT NOT NULL,
  obs_date       DATE NOT NULL,
  value          TEXT,
  realtime_start DATE,
  realtime_end   DATE,
  source         TEXT NOT NULL DEFAULT 'FRED',
  data_vintage   TEXT NOT NULL,
  ingested_at    TIMESTAMPTZ NOT NULL DEFAULT now(),
  payload        JSONB NOT NULL DEFAULT '{}',
  PRIMARY KEY (id, obs_date)
);

CREATE INDEX IF NOT EXISTS fred_observations_series_date_idx
  ON raw.fred_observations (series_id, obs_date, data_vintage);

-- ECB Data Portal observations, keyed by the vendor series key.
CREATE TABLE IF NOT EXISTS raw.ecb_observations (
  id           BIGINT GENERATED ALWAYS AS IDENTITY,
  series_key   TEXT NOT NULL,
  obs_date     DATE NOT NULL,
  value        TEXT,
  source       TEXT NOT NULL DEFAULT 'ECB',
  data_vintage TEXT NOT NULL,
  ingested_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
  payload      JSONB NOT NULL DEFAULT '{}',
  PRIMARY KEY (id, obs_date)
);

CREATE INDEX IF NOT EXISTS ecb_observations_series_date_idx
  ON raw.ecb_observations (series_key, obs_date, data_vintage);

-- Databento daily OHLCV. Prices stay NUMERIC so Gold can publish exact
-- close text on v_prices without a float round-trip.
CREATE TABLE IF NOT EXISTS raw.databento_ohlcv (
  id           BIGINT GENERATED ALWAYS AS IDENTITY,
  symbol       TEXT NOT NULL,
  dataset      TEXT NOT NULL,
  obs_date     DATE NOT NULL,
  open         NUMERIC,
  high         NUMERIC,
  low          NUMERIC,
  close        NUMERIC,
  volume       BIGINT,
  currency     TEXT,
  source       TEXT NOT NULL DEFAULT 'DATABENTO',
  data_vintage TEXT NOT NULL,
  ingested_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
  payload      JSONB NOT NULL DEFAULT '{}',
  PRIMARY KEY (id, obs_date)
);

CREATE INDEX IF NOT EXISTS databento_ohlcv_symbol_date_idx
  ON raw.databento_ohlcv (symbol, dataset, obs_date, data_vintage);
