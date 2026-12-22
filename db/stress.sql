-- Stress-testing registry + model artifacts (RiskAI, agreed plan D7).
--
-- Division of storage: raw/normalized market series live in the separate
-- database service (DuckDB/Parquet); RiskAI Postgres holds only derived
-- artifacts — factor registry, hierarchy versions, scenario library, model
-- runs, betas, diagnostics. Run *results* stay as JSONB in risk_runs
-- (db/runs.sql) and link back via model_run_id / scenario version.
-- All tables are insert-only versioned records: never UPDATE a published
-- hierarchy/scenario/spec row; a change is a new version row (governance §8
-- of the agreed plan). The OCaml engine never talks to Postgres directly
-- (ADR-007 purity); the API layer persists engine outputs here.

CREATE TABLE IF NOT EXISTS factor_definition (
  factor_id    TEXT NOT NULL,
  spec_version TEXT NOT NULL,
  family       TEXT NOT NULL,          -- equity | rates | credit | fx | vol | commodity
  spec         JSONB NOT NULL,         -- canonical construct spec (see plan D2)
  spec_hash    TEXT NOT NULL,
  PRIMARY KEY (factor_id, spec_version)
);

-- Effective-dated constituents/weights of a factor spec.
CREATE TABLE IF NOT EXISTS factor_membership (
  factor_id    TEXT NOT NULL,
  spec_version TEXT NOT NULL,
  series_id    TEXT NOT NULL,
  weight       DOUBLE PRECISION NOT NULL,
  valid_from   DATE NOT NULL,
  valid_to     DATE,                   -- NULL = open-ended
  PRIMARY KEY (factor_id, spec_version, series_id, valid_from),
  FOREIGN KEY (factor_id, spec_version)
    REFERENCES factor_definition (factor_id, spec_version)
);

-- Layer C cache: built factor levels/returns, keyed by spec + data vintage.
-- Recomputable from the database service panel; never a source of truth.
CREATE TABLE IF NOT EXISTS factor_observations (
  factor_id    TEXT NOT NULL,
  spec_version TEXT NOT NULL,
  data_vintage TEXT NOT NULL,
  date         DATE NOT NULL,
  level        DOUBLE PRECISION,
  ret          DOUBLE PRECISION,       -- return/diff per spec return_type
  PRIMARY KEY (factor_id, spec_version, data_vintage, date),
  FOREIGN KEY (factor_id, spec_version)
    REFERENCES factor_definition (factor_id, spec_version)
);

-- Frozen, versioned orthogonalization hierarchy (plan D1). factors is the
-- ordered JSONB array of factor_ids; estimation/attribution follow it exactly.
CREATE TABLE IF NOT EXISTS hierarchy_version (
  version_id     TEXT PRIMARY KEY,     -- 'H1', 'H2', ...
  factors        JSONB NOT NULL CHECK (jsonb_typeof(factors) = 'array'),
  effective_from DATE NOT NULL,
  change_log     TEXT NOT NULL DEFAULT ''
);

CREATE TABLE IF NOT EXISTS stress_scenario_def (
  scenario_id   TEXT NOT NULL,
  version       INT  NOT NULL,
  label         TEXT NOT NULL,
  narrative     TEXT NOT NULL DEFAULT '',
  kind          TEXT NOT NULL,         -- hypothetical | historical | reverse
  horizon_days  INT  NOT NULL DEFAULT 1 CHECK (horizon_days >= 1),
  status        TEXT NOT NULL DEFAULT 'draft',  -- draft | approved
  PRIMARY KEY (scenario_id, version)
);

CREATE TABLE IF NOT EXISTS stress_scenario_shock (
  scenario_id       TEXT NOT NULL,
  version           INT  NOT NULL,
  factor_id         TEXT NOT NULL,
  factor_spec_version TEXT NOT NULL,
  shock_value       DOUBLE PRECISION NOT NULL,
  unit              TEXT NOT NULL,     -- log_return | bp_diff | vol_pts | ...
  PRIMARY KEY (scenario_id, version, factor_id),
  FOREIGN KEY (scenario_id, version)
    REFERENCES stress_scenario_def (scenario_id, version),
  FOREIGN KEY (factor_id, factor_spec_version)
    REFERENCES factor_definition (factor_id, spec_version)
);

-- One estimation event. r_matrix is the (upper-triangular) Gram-Schmidt
-- factorisation for this hierarchy/window — Z is reconstructible from it,
-- so daily Z rows are never stored.
CREATE TABLE IF NOT EXISTS factor_model_run (
  run_id            TEXT PRIMARY KEY,  -- matches risk_runs.id convention (TEXT)
  hierarchy_version TEXT NOT NULL REFERENCES hierarchy_version (version_id),
  window_start      DATE NOT NULL,
  window_end        DATE NOT NULL,
  data_vintage      TEXT NOT NULL,
  lambda            DOUBLE PRECISION NOT NULL,
  alpha             DOUBLE PRECISION,  -- elastic-net mixing; NULL = ridge
  cv_scheme         TEXT NOT NULL,     -- e.g. 'expanding:monthly-step'
  r_matrix          JSONB NOT NULL,
  diagnostics       JSONB NOT NULL DEFAULT '{}',
  created_at        TIMESTAMPTZ NOT NULL DEFAULT now()
);

-- Shrunk original-scale betas per target (plan D4). beta_orig is a
-- ridge-shrunk, hierarchy-order-dependent estimate — never OLS.
CREATE TABLE IF NOT EXISTS factor_beta (
  run_id       TEXT NOT NULL REFERENCES factor_model_run (run_id),
  target_kind  TEXT NOT NULL,          -- instrument | curve_tenor | fx | credit_curve | portfolio
  target_id    TEXT NOT NULL,
  factor_id    TEXT NOT NULL,
  spec_version TEXT NOT NULL,
  beta_orig    DOUBLE PRECISION NOT NULL,
  std_error    DOUBLE PRECISION NOT NULL,
  v_j          DOUBLE PRECISION NOT NULL,  -- Var(Z_j)/Var(X_j) at estimation
  delta_r2     DOUBLE PRECISION,           -- approx incremental R^2 given hierarchy
  flag         TEXT NOT NULL DEFAULT '',
  PRIMARY KEY (run_id, target_kind, target_id, factor_id),
  FOREIGN KEY (factor_id, spec_version)
    REFERENCES factor_definition (factor_id, spec_version)
);
CREATE INDEX IF NOT EXISTS factor_beta_target_idx
  ON factor_beta (target_kind, target_id);
CREATE INDEX IF NOT EXISTS factor_beta_factor_idx
  ON factor_beta (factor_id, run_id);

CREATE TABLE IF NOT EXISTS factor_diagnostics (
  run_id       TEXT NOT NULL REFERENCES factor_model_run (run_id),
  factor_id    TEXT NOT NULL,
  spec_version TEXT NOT NULL,
  v_j          DOUBLE PRECISION NOT NULL,
  flag         TEXT NOT NULL DEFAULT '',   -- e.g. 'mostly_explained' when v_j < 0.10
  details      JSONB NOT NULL DEFAULT '{}',
  PRIMARY KEY (run_id, factor_id),
  FOREIGN KEY (factor_id, spec_version)
    REFERENCES factor_definition (factor_id, spec_version)
);

-- Contract view for the worker's panel read (mirrors the CSV boundary in
-- docs/stress-panel-contract.md): built factors, long format.
CREATE OR REPLACE VIEW v_factor_observations AS
  SELECT factor_id, spec_version, data_vintage, date, level, ret
  FROM factor_observations;
