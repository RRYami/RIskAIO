-- P7d run persistence (Postgres).
--
-- One row per run; the result document (config + rows + pnl + diagnostics,
-- see Risk_api.Job.payload_to_yojson) is stored as JSONB so the API can serve
-- results without re-running the engine. Inputs are snapshotted by the caller
-- (bundle_version); the worker holds live inputs in-process.

CREATE TABLE IF NOT EXISTS risk_runs (
  id           TEXT PRIMARY KEY,
  status       TEXT NOT NULL,
  updated      DOUBLE PRECISION NOT NULL,
  payload      JSONB NOT NULL,
  -- Added by RIS-23; nullable for legacy rows, linked by db/portfolios.sql.
  entity_id    TEXT,
  portfolio_id TEXT
);

-- Keep existing databases consistent with the fresh CREATE TABLE above.
ALTER TABLE risk_runs ADD COLUMN IF NOT EXISTS entity_id TEXT;
ALTER TABLE risk_runs ADD COLUMN IF NOT EXISTS portfolio_id TEXT;

-- The composite FK to portfolios lives in db/portfolios.sql; the both-or-neither
-- invariant and link/history indexes belong to the startup schema too.
DO $$
BEGIN
  IF NOT EXISTS (
    SELECT 1
    FROM pg_constraint
    WHERE conrelid = 'risk_runs'::regclass
      AND conname = 'risk_runs_entity_portfolio_pair_chk'
  ) THEN
    ALTER TABLE risk_runs
      ADD CONSTRAINT risk_runs_entity_portfolio_pair_chk
      CHECK ((entity_id IS NULL) = (portfolio_id IS NULL));
  END IF;
END $$;

CREATE INDEX IF NOT EXISTS risk_runs_updated_idx ON risk_runs (updated DESC);
CREATE INDEX IF NOT EXISTS risk_runs_entity_idx ON risk_runs (entity_id);
CREATE INDEX IF NOT EXISTS risk_runs_portfolio_idx
  ON risk_runs (portfolio_id);
CREATE INDEX IF NOT EXISTS risk_runs_entity_portfolio_updated_idx
  ON risk_runs (entity_id, portfolio_id, updated DESC);
