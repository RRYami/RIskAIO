-- Portfolio / entity / reference-data schema (RIS-23, additive + idempotent).
--
-- Client data lives under an Entity -> Portfolio -> Share class hierarchy.
-- Every child row carries entity_id and uses a composite foreign key
-- (entity_id, portfolio_id) so a portfolio, its share classes, its position
-- snapshots and its risk runs can never cross entities. Shared reference
-- instruments have entity_id IS NULL; entity-private instruments carry the
-- owning entity_id.
--
-- Money stays NUMERIC (quantity, market_value_local, price) and readers must
-- select those columns as ::text, matching db/schema.sql's exact-decimal
-- boundary. Model settings (confidence, distribution flags) stay plain SQL.
--
-- Idempotent: CREATE ... IF NOT EXISTS, ADD COLUMN IF NOT EXISTS, and guarded
-- constraint additions on risk_runs. Apply after db/runs.sql (it alters
-- risk_runs) and before db/timescale.sql is fine.

-- ---------------------------------------------------------------------------
-- Validation helpers (small, immutable, reused by table CHECK constraints).
-- ---------------------------------------------------------------------------

-- ISO 4217 active currency codes, mirroring lib/core/currencies.ml. Unknown or
-- obviously malformed currency codes are rejected at the database boundary.
CREATE OR REPLACE FUNCTION riskai_valid_currency(c text)
RETURNS boolean
LANGUAGE sql
IMMUTABLE
AS $$
  SELECT c = ANY (ARRAY[
    'AED', 'AFN', 'ALL', 'AMD', 'ANG', 'AOA', 'ARS', 'AUD', 'AWG', 'AZN',
    'BAM', 'BBD', 'BDT', 'BGN', 'BHD', 'BIF', 'BMD', 'BND', 'BOB', 'BRL',
    'BSD', 'BTN', 'BWP', 'BYN', 'BZD', 'CAD', 'CDF', 'CHF', 'CLP', 'CNY',
    'COP', 'CRC', 'CUP', 'CVE', 'CZK', 'DJF', 'DKK', 'DOP', 'DZD', 'EGP',
    'ERN', 'ETB', 'EUR', 'FJD', 'FKP', 'GBP', 'GEL', 'GHS', 'GIP', 'GMD',
    'GNF', 'GTQ', 'GYD', 'HKD', 'HNL', 'HTG', 'HUF', 'IDR', 'ILS', 'INR',
    'IQD', 'IRR', 'ISK', 'JMD', 'JOD', 'JPY', 'KES', 'KGS', 'KHR', 'KMF',
    'KPW', 'KRW', 'KWD', 'KYD', 'KZT', 'LAK', 'LBP', 'LKR', 'LRD', 'LSL',
    'LYD', 'MAD', 'MDL', 'MGA', 'MKD', 'MMK', 'MNT', 'MOP', 'MRU', 'MUR',
    'MVR', 'MWK', 'MXN', 'MYR', 'MZN', 'NAD', 'NGN', 'NIO', 'NOK', 'NPR',
    'NZD', 'OMR', 'PAB', 'PEN', 'PGK', 'PHP', 'PKR', 'PLN', 'PYG', 'QAR',
    'RON', 'RSD', 'RUB', 'RWF', 'SAR', 'SBD', 'SCR', 'SDG', 'SEK', 'SGD',
    'SHP', 'SLE', 'SOS', 'SRD', 'SSP', 'STN', 'SVC', 'SYP', 'SZL', 'THB',
    'TJS', 'TMT', 'TND', 'TOP', 'TRY', 'TTD', 'TWD', 'TZS', 'UAH', 'UGX',
    'USD', 'UYU', 'UZS', 'VES', 'VND', 'VUV', 'WST', 'XAF', 'XCD', 'XCG',
    'XOF', 'XPF', 'YER', 'ZAR', 'ZMW', 'ZWG'
  ]::text[]);
$$;

-- var_horizons: non-empty JSON array of unique positive integer day horizons.
-- Each element's text must be plain digits: `[1.0]` is rejected while jsonb
-- canonicalises `[1e2]` to `[100]` before storage, so `[1e2]` is accepted as 100.
-- The RIS-27 adapter only requires horizons >= 1; the DB adds a 3650-day
-- (ten calendar year) ceiling so values stay within integer range.
CREATE OR REPLACE FUNCTION riskai_valid_var_horizons(h jsonb)
RETURNS boolean
LANGUAGE sql
IMMUTABLE
AS $$
  SELECT CASE
    WHEN h IS NULL OR jsonb_typeof(h) <> 'array' THEN false
    WHEN jsonb_array_length(h) = 0 THEN false
    ELSE COALESCE(
      (
        SELECT count(*)
        FROM jsonb_array_elements(h) AS e
        WHERE CASE
          WHEN jsonb_typeof(e) <> 'number' THEN false
          WHEN (e #>> '{}') !~ '^[0-9]+$' THEN false
          ELSE
            (e #>> '{}')::numeric >= 1
            AND (e #>> '{}')::numeric <= 3650
            AND (e #>> '{}')::numeric = trunc((e #>> '{}')::numeric)
        END
      ) = jsonb_array_length(h)
      AND (
        SELECT count(DISTINCT (e #>> '{}'))
        FROM jsonb_array_elements(h) AS e
        WHERE jsonb_typeof(e) = 'number'
          AND (e #>> '{}') ~ '^[0-9]+$'
      ) = jsonb_array_length(h),
      false
    )
  END;
$$;

-- var_limit: NULL or {type: amount|pct_nav, value >= 0.000001 and finite,
-- horizon_days in 1..3650, confidence in (0.5, 1)}. Separate from
-- config.ucits_limit. Missing keys and non-finite/huge values always yield
-- false (the CHECK must never see NULL). The RIS-27 adapter only requires
-- value > 0 and horizon_days >= 1; the DB adds a 1e-6 floor (still usable for
-- small amounts but rejects zero, tiny, underflowing and denormal values)
-- and a 3650-day (ten calendar year) ceiling.
CREATE OR REPLACE FUNCTION riskai_valid_var_limit(j jsonb)
RETURNS boolean
LANGUAGE sql
IMMUTABLE
AS $$
  SELECT CASE
    WHEN j IS NULL THEN true
    WHEN jsonb_typeof(j) <> 'object' THEN false
    ELSE COALESCE(
      j ? 'type'
      AND j ? 'value'
      AND j ? 'horizon_days'
      AND j ? 'confidence'
      AND jsonb_typeof(j -> 'type') = 'string'
      AND (j ->> 'type') IN ('amount', 'pct_nav')
      AND CASE jsonb_typeof(j -> 'value')
        WHEN 'number' THEN
          (j ->> 'value')::numeric >= 0.000001
          AND (j ->> 'value')::numeric <= 1.7976931348623157e308
        WHEN 'string' THEN
          CASE
            WHEN (j ->> 'value') ~
              '^[+-]?([0-9]+(\.[0-9]*)?|\.[0-9]+)([eE][+-]?[0-9]+)?$'
              THEN (j ->> 'value')::numeric >= 0.000001
               AND (j ->> 'value')::numeric <= 1.7976931348623157e308
            ELSE false
          END
        ELSE false
      END
      AND CASE
        WHEN jsonb_typeof(j -> 'horizon_days') = 'number'
          AND (j ->> 'horizon_days') ~ '^[0-9]+$'
          THEN (j ->> 'horizon_days')::numeric >= 1
           AND (j ->> 'horizon_days')::numeric <= 3650
        ELSE false
      END
      AND CASE
        WHEN jsonb_typeof(j -> 'confidence') = 'number'
          THEN (j ->> 'confidence')::numeric > 0.5
           AND (j ->> 'confidence')::numeric < 1
        ELSE false
      END,
      false
    )
  END;
$$;

-- Cross-column portfolio settings rule: a var_limit must select a horizon in
-- var_horizons and match the portfolio confidence (same strict < 1e-12
-- tolerance as Config.validate_var_limit). Always returns true/false, never NULL.
CREATE OR REPLACE FUNCTION riskai_var_limit_matches_settings(
  j jsonb,
  horizons jsonb,
  conf double precision
)
RETURNS boolean
LANGUAGE sql
IMMUTABLE
AS $$
  SELECT CASE
    WHEN j IS NULL THEN true
    WHEN NOT COALESCE(riskai_valid_var_limit(j), false) THEN false
    WHEN horizons IS NULL OR jsonb_typeof(horizons) <> 'array' THEN false
    WHEN conf IS NULL THEN false
    ELSE COALESCE(
      EXISTS (
        SELECT 1
        FROM jsonb_array_elements(horizons) AS e
        WHERE CASE
          WHEN jsonb_typeof(e) <> 'number' THEN false
          WHEN (e #>> '{}') !~ '^[0-9]+$' THEN false
          ELSE (e #>> '{}')::numeric = (j ->> 'horizon_days')::numeric
        END
      )
      AND abs((j ->> 'confidence')::double precision - conf) < 1e-12,
      false
    )
  END;
$$;

-- ---------------------------------------------------------------------------
-- Client hierarchy
-- ---------------------------------------------------------------------------

CREATE TABLE IF NOT EXISTS entities (
  id         TEXT PRIMARY KEY DEFAULT gen_random_uuid()::text,
  name       TEXT NOT NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE TABLE IF NOT EXISTS portfolios (
  id              TEXT PRIMARY KEY DEFAULT gen_random_uuid()::text,
  entity_id       TEXT NOT NULL REFERENCES entities (id) ON DELETE CASCADE,
  name            TEXT NOT NULL,
  strategy        TEXT NOT NULL DEFAULT '',
  base_currency   TEXT NOT NULL CHECK (riskai_valid_currency(base_currency)),
  domicile        TEXT NOT NULL DEFAULT '',
  var_horizons    JSONB NOT NULL DEFAULT '[1, 20]'::jsonb
                  CHECK (riskai_valid_var_horizons(var_horizons)),
  confidence      DOUBLE PRECISION NOT NULL
                  CHECK (confidence > 0.5 AND confidence < 1.0),
  -- horizon_method stores the Config wire tokens for Sqrt_h | Overlapping
  -- ("sqrt_h" | "overlapping"), as parsed by RIS-27 portfolio_settings.
  horizon_method  TEXT NOT NULL DEFAULT 'sqrt_h'
                  CHECK (horizon_method IN ('sqrt_h', 'overlapping')),
  var_limit       JSONB
                  CHECK (riskai_valid_var_limit(var_limit)),
  run_config      JSONB NOT NULL DEFAULT '{}'::jsonb
                  CHECK (jsonb_typeof(run_config) = 'object'),
  version         INT NOT NULL DEFAULT 1 CHECK (version >= 1),
  created_at      TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at      TIMESTAMPTZ NOT NULL DEFAULT now(),
  archived_at     TIMESTAMPTZ,
  CONSTRAINT portfolios_var_limit_settings_chk
    CHECK (riskai_var_limit_matches_settings(
      var_limit, var_horizons, confidence)),
  -- Composite key so children can reference (entity_id, portfolio_id).
  CONSTRAINT portfolios_entity_id_id_key UNIQUE (entity_id, id)
);

DO $$
BEGIN
  IF NOT EXISTS (
    SELECT 1
    FROM pg_constraint
    WHERE conrelid = 'portfolios'::regclass
      AND conname = 'portfolios_var_limit_settings_chk'
  ) THEN
    ALTER TABLE portfolios
      ADD CONSTRAINT portfolios_var_limit_settings_chk
      CHECK (riskai_var_limit_matches_settings(
        var_limit, var_horizons, confidence));
  END IF;
END $$;

CREATE INDEX IF NOT EXISTS portfolios_entity_idx
  ON portfolios (entity_id);

CREATE TABLE IF NOT EXISTS share_classes (
  id                  TEXT PRIMARY KEY DEFAULT gen_random_uuid()::text,
  entity_id           TEXT NOT NULL REFERENCES entities (id) ON DELETE CASCADE,
  portfolio_id        TEXT NOT NULL,
  code                TEXT NOT NULL,
  name                TEXT NOT NULL,
  currency            TEXT NOT NULL CHECK (riskai_valid_currency(currency)),
  distribution_policy TEXT NOT NULL
                      CHECK (distribution_policy IN ('accumulating', 'distributing')),
  hedged              BOOLEAN NOT NULL DEFAULT false,
  created_at          TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at          TIMESTAMPTZ NOT NULL DEFAULT now(),
  CONSTRAINT share_classes_portfolio_fk
    FOREIGN KEY (entity_id, portfolio_id)
    REFERENCES portfolios (entity_id, id) ON DELETE CASCADE,
  CONSTRAINT share_classes_portfolio_code_key UNIQUE (portfolio_id, code),
  -- Composite key so positions can reference (entity_id, portfolio_id, share_class_id).
  CONSTRAINT share_classes_entity_portfolio_id_key
    UNIQUE (entity_id, portfolio_id, id)
);

CREATE INDEX IF NOT EXISTS share_classes_entity_portfolio_idx
  ON share_classes (entity_id, portfolio_id);

-- ---------------------------------------------------------------------------
-- Reference data (instruments)
-- ---------------------------------------------------------------------------

CREATE TABLE IF NOT EXISTS instruments (
  instrument_id      TEXT NOT NULL,
  -- NULL = shared/global reference instrument; non-NULL = entity-private.
  entity_id          TEXT REFERENCES entities (id) ON DELETE CASCADE,
  type               TEXT NOT NULL
                     CHECK (type IN (
                       'EQUITY', 'ETF', 'FUND', 'FUTURE', 'LISTED_OPTION',
                       'GOV_BOND', 'CORP_BOND', 'CASH', 'FX_FORWARD'
                     )),
  currency           TEXT NOT NULL CHECK (riskai_valid_currency(currency)),
  terms              JSONB NOT NULL DEFAULT '{}'::jsonb
                     CHECK (jsonb_typeof(terms) = 'object'),
  overlay            BOOLEAN NOT NULL DEFAULT false,
  base_instrument_id TEXT,
  identifiers        JSONB NOT NULL DEFAULT '[]'::jsonb
                     CHECK (jsonb_typeof(identifiers) = 'array'),
  created_at         TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at         TIMESTAMPTZ NOT NULL DEFAULT now()
);

-- Nullable entity_id uniqueness: one global row per instrument_id; one private
-- row per (entity_id, instrument_id). Partial indexes work on every PG version.
CREATE UNIQUE INDEX IF NOT EXISTS instruments_global_instrument_uidx
  ON instruments (instrument_id)
  WHERE entity_id IS NULL;

CREATE UNIQUE INDEX IF NOT EXISTS instruments_entity_instrument_uidx
  ON instruments (entity_id, instrument_id)
  WHERE entity_id IS NOT NULL;

CREATE INDEX IF NOT EXISTS instruments_type_idx ON instruments (type);

-- ---------------------------------------------------------------------------
-- Dated position snapshots
-- ---------------------------------------------------------------------------

CREATE TABLE IF NOT EXISTS portfolio_positions (
  id                  TEXT PRIMARY KEY DEFAULT gen_random_uuid()::text,
  entity_id           TEXT NOT NULL REFERENCES entities (id) ON DELETE CASCADE,
  portfolio_id        TEXT NOT NULL,
  share_class_id      TEXT,
  as_of               DATE NOT NULL,
  instrument_id       TEXT NOT NULL,
  quantity            NUMERIC NOT NULL,
  market_value_local  NUMERIC NOT NULL,
  currency            TEXT NOT NULL CHECK (riskai_valid_currency(currency)),
  price               NUMERIC,
  raw_identifier      TEXT NOT NULL DEFAULT '',
  raw_identifier_type TEXT NOT NULL DEFAULT '',
  created_at          TIMESTAMPTZ NOT NULL DEFAULT now(),
  CONSTRAINT portfolio_positions_portfolio_fk
    FOREIGN KEY (entity_id, portfolio_id)
    REFERENCES portfolios (entity_id, id) ON DELETE CASCADE,
  CONSTRAINT portfolio_positions_share_class_fk
    FOREIGN KEY (entity_id, portfolio_id, share_class_id)
    REFERENCES share_classes (entity_id, portfolio_id, id)
    ON DELETE CASCADE,
  -- One row per instrument (and optional share class) per dated snapshot.
  CONSTRAINT portfolio_positions_snapshot_key
    UNIQUE NULLS NOT DISTINCT (portfolio_id, as_of, instrument_id, share_class_id)
);

CREATE INDEX IF NOT EXISTS portfolio_positions_entity_portfolio_asof_idx
  ON portfolio_positions (entity_id, portfolio_id, as_of);

CREATE INDEX IF NOT EXISTS portfolio_positions_instrument_idx
  ON portfolio_positions (instrument_id);

-- Scoped instrument reference: a position may reference only a shared
-- (entity_id IS NULL) instrument or one private to the position's own entity.
CREATE OR REPLACE FUNCTION riskai_check_position_instrument()
RETURNS trigger
LANGUAGE plpgsql
AS $$
BEGIN
  -- Lock the referenced instrument row(s) FOR SHARE, not FOR KEY SHARE:
  -- FOR KEY SHARE does not conflict with FOR NO KEY UPDATE, which a
  -- non-key UPDATE (such as changing entity_id) can take. FOR SHARE
  -- conflicts with FOR NO KEY UPDATE and FOR UPDATE, which UPDATE and
  -- DELETE take, so a concurrent delete/move waits for this transaction.
  PERFORM 1
  FROM instruments i
  WHERE i.instrument_id = NEW.instrument_id
    AND (i.entity_id IS NULL OR i.entity_id = NEW.entity_id)
  FOR SHARE;
  IF NOT FOUND THEN
    RAISE EXCEPTION
      'portfolio_positions: instrument % is not visible to entity %',
      NEW.instrument_id, NEW.entity_id
      USING ERRCODE = 'foreign_key_violation';
  END IF;
  RETURN NEW;
END;
$$;

-- Reverse reference guard: deleting an instrument or changing its identity or
-- owner must not orphan positions that relied on its visibility. A shared row
-- or a same-entity private row with the same instrument_id still satisfies them.
CREATE OR REPLACE FUNCTION riskai_check_instrument_references()
RETURNS trigger
LANGUAGE plpgsql
AS $$
DECLARE
  pos_entity text;
BEGIN
  FOR pos_entity IN
    SELECT DISTINCT p.entity_id
    FROM portfolio_positions p
    WHERE p.instrument_id = OLD.instrument_id
      AND (OLD.entity_id IS NULL OR p.entity_id = OLD.entity_id)
  LOOP
    -- The changed row is already locked by this UPDATE/DELETE. Lock any
    -- remaining shared or same-entity private fallback row FOR SHARE too:
    -- otherwise two concurrent deletions of the two rows could each see the
    -- other under MVCC and both commit, leaving dangling positions. FOR SHARE
    -- conflicts with the FOR NO KEY UPDATE lock taken by UPDATE of other
    -- columns such as entity_id.
    PERFORM 1
    FROM instruments i
    WHERE i.instrument_id = OLD.instrument_id
      AND (i.entity_id IS NULL OR i.entity_id = pos_entity)
    FOR SHARE;
    IF NOT FOUND THEN
      RAISE EXCEPTION
        'instruments: instrument % is still referenced by entity %',
        OLD.instrument_id, pos_entity
        USING ERRCODE = 'foreign_key_violation';
    END IF;
  END LOOP;
  RETURN NULL;
END;
$$;

DROP TRIGGER IF EXISTS portfolio_positions_instrument_visibility_trg
  ON portfolio_positions;
CREATE TRIGGER portfolio_positions_instrument_visibility_trg
  BEFORE INSERT OR UPDATE OF instrument_id, entity_id
  ON portfolio_positions
  FOR EACH ROW
  EXECUTE FUNCTION riskai_check_position_instrument();

DROP TRIGGER IF EXISTS instruments_reference_guard_trg ON instruments;
CREATE TRIGGER instruments_reference_guard_trg
  AFTER UPDATE OF entity_id, instrument_id OR DELETE
  ON instruments
  FOR EACH ROW
  EXECUTE FUNCTION riskai_check_instrument_references();

-- ---------------------------------------------------------------------------
-- Link risk runs back to the owning entity/portfolio.
-- Legacy rows keep NULL for both links; the CHECK rejects half-links.
-- ---------------------------------------------------------------------------

ALTER TABLE risk_runs ADD COLUMN IF NOT EXISTS entity_id TEXT;
ALTER TABLE risk_runs ADD COLUMN IF NOT EXISTS portfolio_id TEXT;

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

  IF NOT EXISTS (
    SELECT 1
    FROM pg_constraint
    WHERE conrelid = 'risk_runs'::regclass
      AND conname = 'risk_runs_entity_portfolio_fk'
  ) THEN
    ALTER TABLE risk_runs
      ADD CONSTRAINT risk_runs_entity_portfolio_fk
      FOREIGN KEY (entity_id, portfolio_id)
      REFERENCES portfolios (entity_id, id)
      ON DELETE SET NULL;
  END IF;
END $$;

CREATE INDEX IF NOT EXISTS risk_runs_entity_idx
  ON risk_runs (entity_id);

CREATE INDEX IF NOT EXISTS risk_runs_portfolio_idx
  ON risk_runs (portfolio_id);

CREATE INDEX IF NOT EXISTS risk_runs_entity_portfolio_updated_idx
  ON risk_runs (entity_id, portfolio_id, updated DESC);

COMMENT ON TABLE entities IS 'Client/tenant hierarchy root (RIS-23).';
COMMENT ON TABLE portfolios IS 'Entity-scoped portfolios; var_limit is separate from config.ucits_limit.';
COMMENT ON TABLE share_classes IS 'Portfolio share classes; composite FK keeps them inside one entity.';
COMMENT ON TABLE instruments IS 'Reference instruments; global rows have entity_id NULL, private rows carry entity_id.';
COMMENT ON TABLE portfolio_positions IS 'Dated position snapshots; money columns are NUMERIC and read via ::text.';
COMMENT ON COLUMN risk_runs.entity_id IS 'Nullable for legacy rows; new v1 portfolio runs set both entity_id and portfolio_id.';
COMMENT ON COLUMN risk_runs.portfolio_id IS 'Nullable for legacy rows; composite FK with entity_id prevents cross-entity runs.';
