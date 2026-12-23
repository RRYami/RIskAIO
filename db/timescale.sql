-- TimescaleDB hypertables + compression for Bronze and Gold time series.
--
-- Apply after schema.sql, runs.sql, stress.sql, and bronze.sql.
-- Existing db/schema.sql, db/runs.sql, and db/stress.sql stay unchanged;
-- converting a table to a hypertable does not alter the v_* view contracts.
--
-- Hypertables: raw.fred_observations, raw.ecb_observations,
-- raw.databento_ohlcv, market_prices, market_curves, factor_observations.
-- Daily FX and snapshot tables (market_fx, market_vols, market_spreads,
-- market_dividends) stay ordinary Postgres tables.
--
-- Idempotent: CREATE EXTENSION IF NOT EXISTS, create_hypertable(...,
-- if_not_exists => TRUE), compression enable guarded by catalog lookup,
-- add_compression_policy(..., if_not_exists => TRUE).

CREATE EXTENSION IF NOT EXISTS timescaledb;

-- Daily bars / curves / factors: one-year chunks keep chunk counts modest
-- while still pruning multi-year vintage scans. migrate_data covers a
-- re-apply after rows already exist.
SELECT create_hypertable(
  'raw.fred_observations',
  'obs_date',
  chunk_time_interval => INTERVAL '365 days',
  if_not_exists => TRUE,
  migrate_data => TRUE
);
SELECT create_hypertable(
  'raw.ecb_observations',
  'obs_date',
  chunk_time_interval => INTERVAL '365 days',
  if_not_exists => TRUE,
  migrate_data => TRUE
);
SELECT create_hypertable(
  'raw.databento_ohlcv',
  'obs_date',
  chunk_time_interval => INTERVAL '365 days',
  if_not_exists => TRUE,
  migrate_data => TRUE
);
SELECT create_hypertable(
  'market_prices',
  'date',
  chunk_time_interval => INTERVAL '365 days',
  if_not_exists => TRUE,
  migrate_data => TRUE
);
SELECT create_hypertable(
  'market_curves',
  'date',
  chunk_time_interval => INTERVAL '365 days',
  if_not_exists => TRUE,
  migrate_data => TRUE
);
SELECT create_hypertable(
  'factor_observations',
  'date',
  chunk_time_interval => INTERVAL '365 days',
  if_not_exists => TRUE,
  migrate_data => TRUE
);

-- Enable compression once. Re-running ALTER TABLE ... SET compress on an
-- already-compressed hypertable is not reliably idempotent.
DO $$
DECLARE
  rec RECORD;
BEGIN
  FOR rec IN
    SELECT *
    FROM (
      VALUES
        ('raw', 'fred_observations', 'series_id', 'obs_date DESC, ingested_at DESC'),
        ('raw', 'ecb_observations', 'series_key', 'obs_date DESC, ingested_at DESC'),
        ('raw', 'databento_ohlcv', 'symbol, dataset', 'obs_date DESC, ingested_at DESC'),
        ('public', 'market_prices', 'instrument_id', 'date DESC'),
        ('public', 'market_curves', 'curve_id', 'date DESC'),
        ('public', 'factor_observations', 'factor_id, spec_version, data_vintage', 'date DESC')
    ) AS t(schema_name, table_name, segmentby, orderby)
  LOOP
    IF NOT EXISTS (
      SELECT 1
      FROM timescaledb_information.hypertables
      WHERE hypertable_schema = rec.schema_name
        AND hypertable_name = rec.table_name
        AND compression_enabled
    ) THEN
      EXECUTE format(
        'ALTER TABLE %I.%I SET (timescaledb.compress, timescaledb.compress_segmentby = %L, timescaledb.compress_orderby = %L)',
        rec.schema_name,
        rec.table_name,
        rec.segmentby,
        rec.orderby
      );
    END IF;
  END LOOP;
END $$;

-- Compress chunks whose time range is older than 90 days. Recent data
-- stays uncompressed for Gold publishes and engine reads.
SELECT add_compression_policy('raw.fred_observations', INTERVAL '90 days', if_not_exists => TRUE);
SELECT add_compression_policy('raw.ecb_observations', INTERVAL '90 days', if_not_exists => TRUE);
SELECT add_compression_policy('raw.databento_ohlcv', INTERVAL '90 days', if_not_exists => TRUE);
SELECT add_compression_policy('market_prices', INTERVAL '90 days', if_not_exists => TRUE);
SELECT add_compression_policy('market_curves', INTERVAL '90 days', if_not_exists => TRUE);
SELECT add_compression_policy('factor_observations', INTERVAL '90 days', if_not_exists => TRUE);
