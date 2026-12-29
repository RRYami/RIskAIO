# RIskAIO

RIskAIO is a portfolio risk engine with an HTTP API and a market-data platform:

- **OCaml 5.3 + dune** risk engine: valuation, exposures, historical/Monte Carlo VaR and ES, component risk, backtesting, constrained SSVI volatility surfaces, European Black and Bjerksund–Stensland 2002 American options, bonds with curves/YTM/duration/convexity, and macro stress testing.
- **HTTP API** (`risk-ai-api`): JSON over the same engine, with an in-memory store by default or Postgres persistence, partial run configs, CORS, macro stress, multi-horizon VaR, and limit utilisation.
- **Postgres + TimescaleDB + Dagster/dbt data platform**: append-only Bronze ingestion, dbt Bronze → Gold publishing behind the `v_*` read views, and the entity/portfolio reference-data schema.

The OCaml engine is pure: `lib/core` and `lib/engine` never talk to Postgres. The API worker currently reads only `v_factor_observations` from Postgres for macro stress and writes run and stress-model artifacts; market data is supplied inline in run requests until stored-portfolio market loading lands with RIS-28. The `data/` package owns vendor ingestion and Gold publishing.

## Architecture overview

```text
 vendors (FRED, ECB, Databento, ...)
              │
              ▼
   data/ Python package (Dagster + dbt Core)
   extractors → Bronze raw.* → dbt → Gold market_* tables / v_* views
              │
              ▼
   Postgres + TimescaleDB (db/*.sql)
              │  SELECT v_* views           ▲ INSERT risk_runs / stress artifacts
              ▼                             │
   OCaml API worker (lib/api, bin/api) ─────┘
              │
              ▼
   lib/engine + lib/core (pure OCaml risk math)
```

| Component | Location | Responsibility |
|---|---|---|
| Core contracts | `lib/core/` | Calendar (TARGET2), exact `Money.t`, currencies, reference data, market data, holdings, CSV, stress panel loader, day count |
| Risk engine | `lib/engine/` | Config, stats, options, market state, pricing, run engine, backtest, SSVI/optimization, PCA vol shocks, factors, orthogonalization, stress model, scenarios, macro fit/validation, portfolio settings |
| DB read bridge | `lib/db/` | Maps `v_*` view tuples into `Marketdata.bundle` (no database driver) |
| HTTP API | `lib/api/`, `bin/api.ml` | Job service, memory/Postgres stores, CORS, route dispatch, macro panel loader, Postgres readers |
| Database DDL | `db/` | Market contract, run archive, stress registry, portfolios/entities, Bronze `raw.*`, Timescale hypertables, idempotent migrations |
| Data platform | `data/` | `uv` package: Dagster definitions/assets/jobs, extractors, `sources.yaml`, dbt models/tests |
| Fixture generators | `python/` | Stdlib-only deterministic synthetic fixture and macro stress panel generators |
| Binaries | `bin/` | `risk-ai` (check/parity), `risk-ai-api`, `risk-ai-db-smoke`, `surface`, `dev` playground, `perf` |
| Tests | `test/` | Alcotest suites for engine, pricing, oracle/fixture checks, API, stress, portfolio schema seed |

### Repository layout

```text
lib/core/     risk_core   money, calendar, currencies, refdata, marketdata,
                          holdings, csv, stress_panel, day_count
lib/engine/   risk_engine config, stats, options, market, pricing, run, backtest,
                          ssvi, surface_constraints, quotes, optim,
                          ssvi_calibration, pca_latent, factors, orthogonalize,
                          stress_model, stress, macro_fit, stress_validation,
                          curve_policy, portfolio_settings
lib/db/       risk_db     v_* tuple → Marketdata.bundle (no DB driver)
lib/api/      risk_api    jobs, stores, service, HTTP routes, CORS,
                          macro_loader, Market_pg, Stress_pg, Pg
db/           schema.sql, runs.sql, stress.sql, portfolios.sql, bronze.sql,
              timescale.sql, migrate.sh, docker-init.sh
bin/          main.ml (risk-ai check|parity), api.ml (REST worker), db_smoke.ml,
              dev.ml (playground), surface.ml, perf.ml,
              price_ai_tech_hedged.ml (fixture pricer)
data/         uv Python package: Dagster definitions, extractors, sources.yaml,
              dbt Core project
python/       export_fixtures.py, gen_stress_panel.py (stdlib only)
scripts/      seed_demo.py, fetch_ai_tech_hedged.py, seed_ai_tech_hedged.py,
              e2e_smoke.sh
test/         alcotest suites
docs/         stress-panel-contract.md, stress-testing.md, data-architecture.md
Plan/         design notes for stress testing, factors, PCA IV shocks
fixtures/     generated, gitignored except committed fixtures/ai-tech-hedged-2026-12-15/
```

## Build and run the engine

System dependencies for the OCaml build are BLAS/LAPACK (`lacaml`), GMP (`zarith`), and libpq (`caqti-driver-postgresql`). Put opam on `PATH` and create the OCaml 5.3.0 switch once:

```bash
export PATH="$HOME/.local/bin:$PATH"
make switch    # opam switch create 5.3.0 ocaml-base-compiler.5.3.0
make deps      # dune, alcotest, yojson, ocamlformat, lacaml, zarith, lwt,
               # cohttp-lwt-unix, caqti, caqti-lwt, caqti-driver-postgresql
make build
make test      # opam exec --switch=5.3.0 -- dune runtest
make fmt       # dune fmt
```

Makefile dune targets use `opam exec --switch=5.3.0 -- dune`. The main Make targets are:

| Target | What it runs |
|---|---|
| `make fixtures` | `python3 python/export_fixtures.py --out fixtures/mini-v1 --seed 42` |
| `make fixtures-gold` | `python3 python/export_fixtures.py --out fixtures/gold-v1 --seed 42 --curve-profile gold` |
| `make stress-panel` | `python3 python/gen_stress_panel.py --out fixtures/stress-synthetic-v1 --seed 42 --days 750` |
| `make parity` | `make build`, `make fixtures`, fixture-backed `dune runtest --force`, then `risk-ai parity --fixture fixtures/mini-v1` |
| `make api` | `dune exec bin/api.exe -- --port 8080` (memory store) |
| `make perf` / `make perf-big` | scaled engine probes (see `PERF.md`) |
| `make db-up` / `db-migrate` / `db-seed-demo` / `db-seed-ai-tech-hedged` / `db-reset` / `db-down` | local TimescaleDB lifecycle |
| `make data-sync` / `data-test` / `dagster-dev` | data platform setup, checks, UI |
| `make e2e-smoke` | live DB pipeline + OCaml `db_smoke` check |

Useful binaries after `make build`:

```bash
dune exec bin/main.exe -- check
dune exec bin/main.exe -- parity --fixture fixtures/mini-v1
dune exec bin/api.exe -- --port 8080
dune exec bin/db_smoke.exe -- --db-url postgresql://riskai:riskai@127.0.0.1:5432/riskai
dune exec bin/dev.exe -- book --fixture fixtures/mini-v1 --base EUR
dune exec bin/dev.exe -- stress-fit --fixture fixtures/mini-v1 --panel fixtures/stress-synthetic-v1
dune exec bin/surface.exe -- calibrate --quotes quotes.csv --out fits.json
dune exec bin/surface.exe -- recanon --fits fits.json --out canon.json
dune exec bin/surface.exe -- run --fixture fixtures/mini-v1 --fits canon.json --out results.json --vol bootstrap
```

`bin/dev.exe` is a non-production playground: `book`, `price`, `option`, `bench-run`, `stress-fit`, and `stress-validate`. `surface.exe` supports `calibrate`, `recanon`, and `run` (`--vol` accepts `frozen`, `bootstrap`, or `gaussian`; `--vol-pcs` sets retained PCs; `--asof` overrides the fixture date).

## Running the API locally

The API binary is `bin/api.exe` (installed alias `risk-ai-api`):

```bash
dune exec bin/api.exe -- --port 8080
# memory store (no Postgres)
```

Flags (parsed by `bin/api.ml`, defaults shown):

| Flag | Meaning |
|---|---|
| `--port N` | listen port, default `8080` |
| `--db-url URL` | Postgres connection string; empty (default) uses the in-memory store |
| `--cors-origin ORIGIN` | allowed browser origin; repeatable; overrides `CORS_ALLOWED_ORIGINS` |

When `--db-url` is non-empty, the worker connects with Caqti and runs `Pg.migrate` at startup (creates/updates `risk_runs` and the embedded stress-table subset). It also installs the Postgres-backed macro panel loader, so `config.stress_macro` can read persisted factor observations. With the memory store, a request containing `stress_macro` fails with a `Macro_error` whose message is `config.stress_macro: no macro panel source is configured on this server`.

For a full schema, migrate first with `make db-migrate` (see below). For Postgres + browser CORS:

```bash
export CORS_ALLOWED_ORIGINS="http://localhost:5173,https://app.example.com"
dune exec bin/api.exe -- --port 8080 \
  --db-url postgresql://riskai:riskai@127.0.0.1:5432/riskai
# or override the env var with repeated flags:
dune exec bin/api.exe -- --port 8080 --cors-origin http://localhost:5173
```

Startup prints `risk-ai-api listening on :PORT (store=memory|postgres)`. Invalid CORS configuration exits with status `2` and an error on stderr.

### CORS (`CORS_ALLOWED_ORIGINS` / `--cors-origin`)

- If any `--cors-origin` flag is passed, those flag values are used and `CORS_ALLOWED_ORIGINS` is ignored entirely. Otherwise `CORS_ALLOWED_ORIGINS` is read as a comma-separated list. Unset/empty/whitespace disables cross-origin access.
- Origins must be exact `http(s)://host[:port]` strings with lowercase scheme/host, no path/query/fragment/userinfo, port `1..65535`, and no `*` wildcard or whitespace inside an origin.
- When enabled, an allowed request `Origin` is echoed in `Access-Control-Allow-Origin` and responses carry `Vary: Origin`. Disallowed origins receive no `Access-Control-Allow-Origin`. No `Access-Control-Allow-Credentials` header is emitted.
- `OPTIONS` preflight is handled globally before routing for every path (including `/health`, `/api`, `/v1`, and arbitrary unknown paths) and returns `204` with `Access-Control-Allow-Methods: GET, POST, PUT, PATCH, DELETE, OPTIONS`, `Access-Control-Allow-Headers: Content-Type, Authorization, Idempotency-Key`, and `Access-Control-Max-Age: 600`.
- CORS headers are also applied to error responses.

### Database URL env vars: precedence as implemented

There is no single global env precedence; each component reads what is listed below:

- **API worker (`bin/api.exe`)**: reads neither `RISK_AI_PG_URL` nor `DATABASE_URL`. Only `--db-url` selects Postgres; the default is memory. If you want to reuse an env var, pass it explicitly, for example `--db-url "$DATABASE_URL"` or `--db-url "$RISK_AI_PG_URL"`.
- **`bin/db_smoke.exe`**: `--db-url` wins; if omitted it falls back to `DATABASE_URL`; if both are missing it fails.
- **`scripts/e2e_smoke.sh`**: loads `.env` if present, defaults `DATABASE_URL` to `postgresql://riskai:riskai@127.0.0.1:5432/riskai`, then passes it to `db_smoke.exe --db-url`.
- **`db/migrate.sh`**: loads `.env`; `RISKAI_MIGRATE_VIA=docker` forces docker compose; otherwise a non-empty `DATABASE_URL` uses `psql -d "$DATABASE_URL"`; otherwise, when `psql` is available, it uses `PGHOST`/`PGPORT`/`PGUSER`/`PGPASSWORD`/`PGDATABASE`, with any unset `PG*` variable falling back to `POSTGRES_HOST`/`POSTGRES_PORT`/`POSTGRES_USER`/`POSTGRES_PASSWORD`/`POSTGRES_DB` (defaults `riskai`/`riskai`/`127.0.0.1`/`5432`/`riskai`), so explicit `PG*` variables take precedence over `POSTGRES_*`; it falls back to docker compose if `psql` is unavailable or cannot connect.
- **`scripts/seed_demo.py`**: loads `.env` without overriding already-set environment variables; uses `DATABASE_URL` when set, otherwise `PG*` / `POSTGRES_*` defaults matching the values above.
- **Data platform (`data/src/riskai_data/resources.py`, `dbt_project.py`)**: `DATABASE_URL` if set, else builds a URL from `POSTGRES_USER`, `POSTGRES_PASSWORD`, `POSTGRES_HOST`, `POSTGRES_PORT`, `POSTGRES_DB`.
- **DB-gated OCaml tests**: `test/test_ris_26.ml` uses `RISK_AI_PG_URL` only; `test/test_ris23_portfolio_seed.ml` uses `DATABASE_URL` only. Neither reads the other variable.

## Database migrations and Demo seed

`.env.example` contains local defaults (`POSTGRES_USER=riskai`, `POSTGRES_PASSWORD=riskai`, `POSTGRES_DB=riskai`, `POSTGRES_PORT=5432`) and optional commented `DATABASE_URL` and `CORS_ALLOWED_ORIGINS` examples. Copy it to `.env` to override defaults; `.env` is gitignored.

```bash
cp .env.example .env          # optional; compose defaults match it
make db-up                    # docker compose up -d --wait; first boot applies db/*.sql
make db-migrate               # re-apply migrations (idempotent)
make db-seed-demo             # idempotent Demo entity/portfolio + fixture market/factor seed
make db-seed-ai-tech-hedged   # idempotent AI Tech Hedged seed from the committed real snapshot
make db-reset                 # drop the named volume and recreate a fresh migrated DB
make db-down                  # stop the container; keep the volume
```

`db/migrate.sh` applies SQL in this order:

1. `db/schema.sql` — Gold market tables and `v_prices`, `v_fx`, `v_curves`, `v_vols`, `v_spreads`, `v_dividends`
2. `db/runs.sql` — `risk_runs` JSONB run archive (with nullable `entity_id`/`portfolio_id` links)
3. `db/stress.sql` — factor/model registry, `factor_observations`, `v_factor_observations`
4. `db/portfolios.sql` — `entities`, `portfolios`, `share_classes`, `instruments`, `portfolio_positions`, and `risk_runs` entity/portfolio constraints
5. `db/bronze.sql` — append-only `raw.*` vendor tables
6. `db/timescale.sql` — TimescaleDB hypertables and compression policies

The SQL is written to be safe to re-run. `make db-seed-demo` runs `scripts/seed_demo.py` (needs `psql`). It regenerates `fixtures/demo-v1` with the Gold curve profile and `fixtures/stress-synthetic-v1`, then inserts with deterministic UUIDs and `ON CONFLICT DO NOTHING`:

- the **Demo** entity, **Demo** portfolio (`strategy: Multi-asset`, `base_currency: EUR`, `domicile: LU`, `var_horizons: [1,20]`, `confidence: 0.99`, `horizon_method: sqrt_h`, `var_limit: {type:"pct_nav", value:"0.05", horizon_days:20, confidence:0.99}`, `run_config` containing one `risk_off` macro scenario);
- one EUR share class (`DEMO-EUR`, accumulating);
- 16 fixture positions and their 16 shared (`entity_id IS NULL`) instruments;
- all six market-data sets (`market_prices`, `market_fx`, `market_curves`, `market_vols`, `market_spreads`, `market_dividends`), including true Gold curve ids `GOV:EA:EUR` and `GOV:EA_AAA:EUR`;
- H1 hierarchy plus `factor_definition`/`factor_observations` rows (spec version `v2`, synthetic vintage) for macro stress.

Re-running never duplicates rows or overwrites edited/conflicting data; conflicts are reported as warnings on stderr. The script prints a summary line with row counts.

### AI Tech Hedged seed

`make db-seed-ai-tech-hedged` runs `scripts/seed_ai_tech_hedged.py` (stdlib Python + `psql`). It reads only the committed real-market snapshot `fixtures/ai-tech-hedged-2026-12-15/`, never fetches network data, and verifies `manifest.as_of == "2026-12-15"` plus every file's sha256/byte count before building SQL. It seeds the shared **Demo** entity, the **AI Tech Hedged** EUR portfolio (14 positions at 2026-12-15), 15 shared instruments, and the six market-data sets. The committed snapshot covers 2025-07-22..2026-12-15 on TARGET2 (360 days), a superset of Demo's 300 days; its ECB 1M point is the 3M value flat-extrapolated and the NDX 85% put leg uses the 500-point listed grid (documented in the manifest).

To keep mixed-vintage history clean, the AI seed upserts its real `GOV:EA_AAA:EUR` / `GOV:US:USD` curves and EUR/USD FX rows with `ON CONFLICT DO UPDATE`, while `scripts/seed_demo.py` keeps `ON CONFLICT DO NOTHING` on those shared tables. Real data therefore wins in either seed order: **Demo runs on the real curves and FX where the dates overlap**, and Demo's synthetic instrument prices (keyed by Demo's own instruments) are unaffected. Re-running the AI seed is idempotent with zero conflicts.

`FXFWD01` is an at-market six-month EURUSD forward settling 2027-06-15: buy €10,000,000 / sell $10,828,036.80 at 1.08280368, set by covered interest parity `F = S × exp((r_USD − r_EUR) × T)` on the committed snapshot (`S = 1.074322`, `r_USD = 4.5273%`, `r_EUR = 2.9502%`, `T = 182/365 = 0.498630` ACT/365; no quoted 6M forward/swap points dated `<= 2026-12-15` were available, and `manifest.fx_forward` records the sources tried and all inputs). Engine pricing gives FX-forward MTM `-€3.42`, net option premium `-€60,250.99`, cash `+€60,250.99`, and NAV `€9,999,550.01`; 1-day / 20-day 99% VaR are `€394,234.00` / `€1,552,611.24` (`3.9425%` / `15.5268%` of NAV).

`test/test_ai_tech_hedged.ml` includes an offline fixture-invariant test (sizing, strikes, contract counts, at-market FX forward formula/rate/MTM near zero, premium/cash identity, curve ids, date ceiling) that runs under `make test`/`dune runtest` without Postgres, plus DB-gated tests for the AI seed/HTTP run and both Demo/AI seed orders in isolated schemas.

## Data model

Client data is scoped by entity. The schema is in `db/portfolios.sql`; all child tables carry `entity_id` and use composite foreign keys `(entity_id, portfolio_id)` so data cannot cross entities.

```text
entities
  └── portfolios (settings: var_horizons, horizon_method, confidence, var_limit, ...)
        ├── share_classes
        └── portfolio_positions (dated snapshots, optional share_class_id)
risk_runs.entity_id / risk_runs.portfolio_id ── links to owning entity/portfolio
instruments: entity_id IS NULL = shared; non-NULL = entity-private
```

- **`entities`**: `id TEXT PK`, `name`, `created_at`, `updated_at`.
- **`portfolios`**: `id`, `entity_id`, `name`, `strategy`, `base_currency`, `domicile`, `var_horizons` (JSON array, default `[1,20]`, unique positive integers `1..3650`), `confidence` (`0.5 < confidence < 1`, required), `horizon_method` (`sqrt_h` default or `overlapping`), `var_limit` (nullable JSON object `{type: "amount"|"pct_nav", value, horizon_days, confidence}`; the DB check requires `value >= 1e-6` and within double range, `horizon_days` in `1..3650`, and `confidence` as a JSON number in `(0.5, 1)`, while API config validation requires `value > 0`; cross-column checks require the horizon to be in `var_horizons` and the confidence to match `confidence`), `run_config` (JSON object, default `{}`), `version` (`>= 1`), `archived_at`, timestamps. `var_limit` is separate from `config.ucits_limit`.
- **`share_classes`**: `id`, `entity_id`, `portfolio_id`, `code`, `name`, `currency`, `distribution_policy` (`accumulating` or `distributing`), `hedged` (default false), timestamps; unique `(portfolio_id, code)`. Composite FK keeps classes inside one entity.
- **`instruments`**: `instrument_id`, nullable `entity_id`, `type` (`EQUITY`, `ETF`, `FUND`, `FUTURE`, `LISTED_OPTION`, `GOV_BOND`, `CORP_BOND`, `CASH`, `FX_FORWARD`), `currency`, `terms` JSON, `overlay`, `base_instrument_id`, `identifiers` JSON. Unique per global `instrument_id` when `entity_id IS NULL`, and per `(entity_id, instrument_id)` for private rows.
- **`portfolio_positions`**: dated snapshots keyed by `(portfolio_id, as_of, instrument_id, share_class_id)` (nulls not distinct), with `entity_id`, `quantity NUMERIC`, `market_value_local NUMERIC`, `currency`, nullable `price NUMERIC`, `raw_identifier`, `raw_identifier_type`. Money columns stay `NUMERIC` and are selected as `::text` for exact decimal parsing. Triggers enforce that a position may reference only a shared instrument or one owned by its own entity, and guard instrument deletes/ownership changes against orphaning positions.
- **`risk_runs`**: `id`, `status`, `updated`, `payload JSONB`, nullable `entity_id`, nullable `portfolio_id`. A check enforces both-or-neither links; the composite FK references `portfolios(entity_id, id)`. Legacy rows with both links NULL remain readable. The current `/runs` endpoint accepts inline holdings and writes run rows without entity/portfolio links; stored-portfolio runs are RIS-28.

**Entity scoping and auth:** the MVP has **no authentication**. Auth is deferred to RIS-49 (post-MVP, unplanned). Entity scoping is enforced in the database schema and is the intended scoping boundary for all client data; the `/v1` discovery, stored-portfolio run, result-read, history, and cancellation routes check the optional `entity_id` query parameter and return `404` on a mismatch. The legacy inline-holdings `/api/runs` endpoints remain unscoped.

### Market/read contract and storage

The engine consumes market data through `lib/db` / `lib/api` views:

| View | Backing table | Notes |
|---|---|---|
| `v_prices` | `market_prices` | `close` numeric as text |
| `v_fx` | `market_fx` | `rate_to_eur` numeric as text (EUR per 1 unit of currency) |
| `v_curves` | `market_curves` | Full Q14 tenor grid per `(date, curve_id)` |
| `v_vols` | `market_vols` | `atm_vol_30d` |
| `v_spreads` | `market_spreads` | `spread` |
| `v_dividends` | `market_dividends` | `dividend_yield` |
| `v_factor_observations` | `factor_observations` | Built factors, long format, keyed by `data_vintage` |

Curve ids use `GOV:<country>:<ccy>`, `ISSUER:<issuer>:<ccy>`, `RATING:<rating>:<ccy>`, and `SWAP:<ccy>` (derivatives/risk-free discounting). Gold publishes true ids such as `GOV:EA:EUR`, `GOV:EA_AAA:EUR`, `GOV:US:USD`; par yields are never written into `zero_rate`. Q14 tenors are `1M 3M 6M 1Y 2Y 3Y 5Y 7Y 10Y 15Y 20Y 30Y`.

TimescaleDB converts `raw.fred_observations`, `raw.ecb_observations`, `raw.databento_ohlcv`, `market_prices`, `market_curves`, and `factor_observations` to hypertables with compression after 90 days. Daily FX and snapshot tables (`market_fx`, `market_vols`, `market_spreads`, `market_dividends`) stay ordinary Postgres tables.

## HTTP API reference

The server exposes legacy `/api/runs*` and the `/v1` API. The `/v1` dispatcher in `lib/api/routes_v1.ml` strips the leading `v1` segment and dispatches across the registered v1 route modules; it shares the run-request parser and legacy run submission/listing endpoints with `/api/runs*`, while discovery, persisted result reads, history, and v1 cancellation are `/v1`-only. There is no authentication.

| Method and path | Behavior |
|---|---|
| `GET /health` | liveness: `{"status":"ok","service":"risk-ai-api"}` |
| `POST /api/runs` or `POST /v1/runs` | validate request/config, enqueue run, return `202` with job summary (no `rows`) |
| `GET /api/runs` or `GET /v1/runs` | list job summaries (no `rows`); memory store sorts newest-created first, Postgres returns up to 200 ordered by `updated DESC` |
| `GET /api/runs/:id` | full legacy job JSON including `rows`, `portfolio_settings`, snapshots, `pnl_horizons`, diagnostics, and `var_limit` when present |
| `GET /v1/runs/:id?entity_id=...` | structured persisted run summary (`id`, `entity_id`, `portfolio_id`, `status`, `as_of`, `base_currency`, `created`, `finished`, `error`, `config`, `diagnostics`, `pnl_horizons`); returned with `200` in every state; no generic `rows` |
| `GET /v1/runs/:id/var?entity_id=...` | persisted NAV, VaR/ES per confidence and horizon (with `var_pct_nav`/`es_pct_nav`), `horizon_method`, `var_limit`, and optional `ucits` from the stored run; `nav` and `base_currency` are top-level |
| `GET /v1/runs/:id/component-var?entity_id=...&dimension=position&horizon=20` | persisted component VaR/ES items (with `var_pct_nav`/`es_pct_nav`) for one dimension and horizon (`next_cursor: null`) |
| `GET /v1/runs/:id/exposures?entity_id=...&instrument_id=...` | persisted exposure items grouped by dimension/key with `measures` and per-curve/tenor `key_rates` (`[{curve,tenor,value}]`); optional instrument filter (`next_cursor: null`) |
| `GET /api/runs/:id/pnl?h=h1` | legacy flat `{"horizon":"h1","pnl":[...]}` for the requested horizon key (`h` + days, e.g. `h1`, `h10`, `h20`) |
| `GET /v1/runs/:id/pnl?entity_id=...&h=h20` | persisted P&L metadata and `series` (`horizon_days`, `n_scenarios`, `pnl`, VaR/ES `markers`); omit `h` for all persisted horizons; unknown/empty `h` returns `400` validation; P&L series contain no scenario labels because none are persisted |
| `GET /v1/runs/:id/stress?entity_id=...` | persisted hypothetical, historical, worst-window and macro stress items grouped by scenario (`id`, `kind`, `label`, `horizon_days`, `start`, `end`, `pnl`, `pnl_pct_nav`, `macro`), `base_currency`, plus `stress_model` diagnostics or `null` |
| `GET /v1/portfolios/:id/runs?entity_id=...` | portfolio run history ordered by `created` descending (`items` with `id`, `status`, `as_of`, `created`, `finished`, nullable `error`, `pnl_horizons`; `next_cursor: null`); uses indexed portfolio/entity columns and excludes heavy result rows/diagnostics; `503` in memory mode |
| `POST /v1/runs/:id/cancel?entity_id=...` | entity-scoped cooperative cancellation: active run returns `202 {id,status,cancel_requested:true}`; terminal run returns `200` unchanged with `cancel_requested:false` |
| `DELETE /api/runs/:id` or `DELETE /v1/runs/:id` | request cooperative cancellation and return current job summary (no `rows`); no-op flag for terminal jobs |
| `GET /v1/entities` | discover entities: `{"items":[{"id","name"}]}` |
| `GET /v1/entities/:entity_id/portfolios` | list an entity's active portfolios: `{"items":[{"id","entity_id","name","strategy","base_currency","positions_count"}]}` |
| `GET /v1/portfolios/:id?entity_id=...` | portfolio settings, share classes, and latest position snapshot; `entity_id` is optional and derived from the portfolio, mismatch returns `404` |
| `POST /v1/portfolios/:id/runs?entity_id=...` | run a stored portfolio as of a date with server-side portfolio/market data; body `{"as_of":"YYYY-MM-DD","config":{...}}`; `202` job summary (Postgres mode; `503` in memory mode) |

Job status values are `queued`, `running`, `done`, `cancelled`, and `failed`. A job summary has `id`, `status`, `as_of`, `base_currency`, `created`, `finished`, `error`, `diagnostics`, `pnl_horizons`, and optional `var_limit`; the full job adds `rows`. Asynchronous engine failures after submission appear as `status: "failed"` with `error` set, not as an HTTP error response.

The `/v1/runs/:id*` result routes read only the persisted run payload and never rerun the engine. The run summary (`GET /v1/runs/:id`) returns `200` in every state (`queued`, `running`, `failed`, `cancelled`, `done`). Derived result reads (`/var`, `/component-var`, `/exposures`, `/stress`, `/pnl`) return `200` only for `done` runs; non-`done` runs return `409` with `error.code = "run_<status>"` (`run_queued`, `run_running`, `run_failed`, `run_cancelled`). Unknown runs and reads under another entity return `404`; invalid filters (unknown `dimension`, non-positive/not-computed `horizon`, unknown/empty P&L `h`, empty `instrument_id`, explicitly empty `entity_id=`) return `400` validation errors. The `entity_id` query parameter is optional on run routes and defaults to the run's stored entity; a mismatch returns `404`. Exposure `measures` aggregate additive measures across share-class duplicates of the same instrument, while per-instrument analytics (`ytm`, durations, `convexity`) keep the instrument-level value once. Key-rate DV01 rows are returned separately as `key_rates` items `{curve, tenor, value}` instead of being collapsed into one `krd01` number.

### Numeric conventions

Input money remains exact decimal strings: holding and position fields such as `quantity`, `market_value_local`, and `price` are JSON strings at request/response boundaries (and SQL `NUMERIC` is selected `::text`). Result analytics served by `/v1/runs/:id/var`, `/v1/runs/:id/component-var`, and `/v1/runs/:id/exposures` are JSON numbers, with explicit currency (`base_currency` on the summary, `value_currency` / `currency` on items) so consumers never infer a unit from formatting. `var_pct_nav` and `es_pct_nav` are fractions of NAV, not percentages: `0.0123` means `1.23%`. They are computed only from the persisted `var`/`es` values divided by the persisted `nav` (never recomputed); when `nav` is missing or `0`, both fields are `null`. `var_limit.value` in portfolio settings is returned as stored.

### Request body and partial config

`POST /runs` requires:

- `as_of` — ISO date string `YYYY-MM-DD`
- `base_currency` — string
- `holdings` — array of holding rows with `instrument_id`, `quantity`, `market_value_local`, `currency`, `price`, `raw_identifier`, `raw_identifier_type` (money fields are decimal strings; `price` may be string or `null`)
- `instruments` — array in the reference-data JSON shape (`instrument_id`, `type`, `currency`, `terms`, optional `overlay`, optional `base_instrument_id`)
- `marketdata` — object with `prices`, `fx`, `curves`, `vols`, `spreads`, `dividends`
- optional `config` — partial run config merged over the defaults
- optional `surf_fits` — object mapping underlying id to SSVI fit data; omitted or `null` means no surface fits

The fixture files in `fixtures/mini-v1/` (`holdings.json`, `instruments.json`, `marketdata.json`) use these same shapes; `manifest.json` provides `as_of`.

`config` is optional and partial:

- Omitted, `null`, or `{}` all produce `Config.default`: historical method, confidences `[0.95,0.975,0.99]`, horizons `[1,10,20]`, `horizon_method: "sqrt_h"`, `history_days: 500`, starter `stress` library, and empty `stress_macro`.
- Supplied fields merge over the default. Arrays replace the default array (`stress: []` clears the starter scenarios). Explicit `null` on a top-level field resets it to its default; `backtest: null` and `var_limit: null` clear to `null`/none. Nested nullable fields (`backtest`, `config.stress` shock `target`/`scope`, macro `window`) treat `null` as absent/none. Nested `horizon_days: null` defaults to `1` only for stress scenarios (`config.stress[]` and `config.stress_macro[]`) and `historical_windows[]`; `config.var_limit.horizon_days: null` is rejected as a type error.
- Unknown fields, wrong types, invalid enum values, and validation failures return `400` with the structured error envelope. Field paths use dotted/indexed notation, for example `config.history_days`, `config.confidences[1]`, `config.stress[0].horizon_days`, `config.var_limit.value`, `holdings[0].quantity`. Unknown top-level request fields use the field name itself (`"surprise"`); malformed JSON uses field `"body"`.

### Error envelope

All HTTP errors have the same shape:

```json
{"error":{"code":"validation","message":"...","field":"config.history_days"}}
```

`code` is `validation` (`400`), `not_found` (`404`), `run_<status>` (`409` for `/var`, `/component-var`, `/exposures`, `/stress`, and `/pnl` reads of non-done runs), `unavailable` (`503` for Postgres-only routes in memory mode), or `internal` (`500`). `field` is always present and is `""` when not tied to a field (for example an unknown route or internal error). Example invalid request:

```bash
curl -sS -X POST http://localhost:8080/v1/runs \
  -H 'content-type: application/json' \
  -d '{"as_of":"2024-08-22","base_currency":"EUR","holdings":[],"instruments":[],"marketdata":{"prices":[],"fx":[],"curves":[],"vols":[],"spreads":[],"dividends":[]},"config":{"history_days":200}}'
# 400 {"error":{"code":"validation","message":"history_days must be >= 250 (Q12)","field":"config.history_days"}}
```

### curl examples

Health, submit with a partial config, poll, fetch P&L, cancel:

```bash
curl -sS http://localhost:8080/health

# A partial config merged over defaults (horizons, confidence, horizon method,
# and a pct_nav limit). Fixtures provide holdings/instruments/marketdata.
curl -sS -X POST http://localhost:8080/v1/runs \
  -H 'content-type: application/json' \
  -d '{
    "as_of": "2024-08-22",
    "base_currency": "EUR",
    "holdings": [],
    "instruments": [],
    "marketdata": {
      "prices": [], "fx": [], "curves": [],
      "vols": [], "spreads": [], "dividends": []
    },
    "config": {
      "confidences": [0.99],
      "horizons": [1, 5, 20],
      "horizon_method": "sqrt_h",
      "var_limit": {
        "type": "pct_nav",
        "value": "0.05",
        "horizon_days": 20,
        "confidence": 0.99
      }
    }
  }'
# 202 {"id":"run-...","status":"running",...}
# (With the empty marketdata above, this job then fails asynchronously;
# use the fixture-backed request below to obtain P&L vectors.)

curl -sS http://localhost:8080/v1/runs/RUN_ID
curl -sS 'http://localhost:8080/v1/runs/RUN_ID/pnl?h=h1'
curl -sS http://localhost:8080/api/runs
curl -sS -X DELETE http://localhost:8080/v1/runs/RUN_ID
# RIS-30 endpoints: stress tables, all/one P&L horizons, history, cancellation.
# Replace ENTITY_ID / PORTFOLIO_ID / RUN_ID with values from discovery/run.
curl -sS 'http://localhost:8080/v1/runs/RUN_ID/stress?entity_id=ENTITY_ID'
curl -sS 'http://localhost:8080/v1/runs/RUN_ID/pnl?entity_id=ENTITY_ID'
curl -sS 'http://localhost:8080/v1/runs/RUN_ID/pnl?entity_id=ENTITY_ID&h=h20'
curl -sS 'http://localhost:8080/v1/portfolios/PORTFOLIO_ID/runs?entity_id=ENTITY_ID'
curl -sS -X POST 'http://localhost:8080/v1/runs/RUN_ID/cancel?entity_id=ENTITY_ID'

# CORS preflight example (when the origin is allowed)
curl -sS -X OPTIONS http://localhost:8080/v1/runs \
  -H 'Origin: http://localhost:5173' \
  -H 'Access-Control-Request-Method: POST'
# 204 with Access-Control-Allow-Origin: http://localhost:5173
```

Full Demo flow: migrate → seed → discover Demo → start run → read results.

```bash
# 1. Migrate the schema and seed the Demo entity/portfolio, 16 positions,
#    market data, and macro factor observations (needs psql + Postgres).
export DATABASE_URL=postgresql://riskai:riskai@127.0.0.1:5432/riskai
make db-migrate
make db-seed-demo
AS_OF=$(python3 -c 'import json; print(json.load(open("fixtures/demo-v1/manifest.json"))["as_of"])')

# 2. Start the API against the seeded database (separate terminal; the worker
#    reads --db-url, not DATABASE_URL).
opam exec -- dune exec bin/api.exe -- --port 8080 --db-url "$DATABASE_URL"

# 3. Discover the Demo entity and portfolio.
curl -sS http://localhost:8080/v1/entities
ENTITY_ID=$(curl -sS http://localhost:8080/v1/entities \
  | python3 -c 'import json,sys; print(next(x["id"] for x in json.load(sys.stdin)["items"] if x["name"]=="Demo"))')
curl -sS "http://localhost:8080/v1/entities/$ENTITY_ID/portfolios"
PORTFOLIO_ID=$(curl -sS "http://localhost:8080/v1/entities/$ENTITY_ID/portfolios" \
  | python3 -c 'import json,sys; print(next(x["id"] for x in json.load(sys.stdin)["items"] if x["name"]=="Demo"))')
curl -sS "http://localhost:8080/v1/portfolios/$PORTFOLIO_ID?entity_id=$ENTITY_ID"

# 4. Start a stored-portfolio run as of the seeded snapshot date (server-side
#    holdings + market data; entity_id is optional and derived from the
#    portfolio). Poll the v1 run summary until status is done; stop if the run
#    ends failed or cancelled (GET /v1/runs/:id is 200 in every state).
RUN_ID=$(curl -sS -X POST \
  "http://localhost:8080/v1/portfolios/$PORTFOLIO_ID/runs?entity_id=$ENTITY_ID" \
  -H 'content-type: application/json' -d "{\"as_of\":\"$AS_OF\"}" \
  | python3 -c 'import json,sys; print(json.load(sys.stdin)["id"])')
# 202 {"id":"run-...","status":"queued",...}
while :; do
  STATUS=$(curl -sS "http://localhost:8080/v1/runs/$RUN_ID?entity_id=$ENTITY_ID" \
    | python3 -c 'import json,sys; print(json.load(sys.stdin)["status"])')
  case "$STATUS" in
    done) break ;;
    failed|cancelled)
      echo "run $RUN_ID ended $STATUS" >&2
      exit 1 ;;
  esac
  sleep 1
done

# 5. Read persisted results. The run summary is 200 in every state; while
#    queued/running (or if failed/cancelled) the derived /v1 result routes
#    (/var, /component-var, /exposures, /stress, /pnl) return 409
#    {"error":{"code":"run_running",...}}.
curl -sS "http://localhost:8080/v1/runs/$RUN_ID?entity_id=$ENTITY_ID"
curl -sS "http://localhost:8080/v1/runs/$RUN_ID/var?entity_id=$ENTITY_ID"
curl -sS "http://localhost:8080/v1/runs/$RUN_ID/component-var?entity_id=$ENTITY_ID&dimension=position&horizon=20"
curl -sS "http://localhost:8080/v1/runs/$RUN_ID/exposures?entity_id=$ENTITY_ID"
curl -sS "http://localhost:8080/v1/runs/$RUN_ID/stress?entity_id=$ENTITY_ID"
curl -sS "http://localhost:8080/v1/runs/$RUN_ID/pnl?entity_id=$ENTITY_ID"
curl -sS "http://localhost:8080/v1/runs/$RUN_ID/pnl?entity_id=$ENTITY_ID&h=h20"
curl -sS "http://localhost:8080/v1/portfolios/$PORTFOLIO_ID/runs?entity_id=$ENTITY_ID"
# Terminal run: 200 unchanged with cancel_requested=false.
curl -sS -X POST "http://localhost:8080/v1/runs/$RUN_ID/cancel?entity_id=$ENTITY_ID"
```

The `stress` response includes `base_currency` and groups persisted `view: "stress"` rows by scenario: standard hypothetical, named historical-window and worst-window rows plus macro scenarios (`kind` names start with `macro_`, `macro: true`, with the persisted label), and returns `diagnostics.stress_model` as `stress_model` (or `null`). The `/v1/runs/:id/pnl` response includes `run_id`, `as_of`, `base_currency`, `method`, `horizon_method`, and `series` keyed by persisted horizon (`horizon_days`, `n_scenarios`, the persisted `pnl` vector, and VaR/ES `markers`); unknown or empty `h` is `400` validation. P&L series contain no scenario labels because scenario labels are not persisted in the run payload. The portfolio history endpoint filters directly on indexed `entity_id`/`portfolio_id` columns (not the global `LIMIT 200` listing), orders by creation time descending, exposes a nullable `error` per item, and omits heavy `rows`/`diagnostics` by default. `POST /v1/runs/:id/cancel` is scoped by entity; active runs return `202 {id,status,cancel_requested:true}` and terminal runs return `200` unchanged with `cancel_requested:false`.

To drive a real run from the generated fixture files, assemble the request body from `fixtures/mini-v1/` (the inline empty-book body above is for illustrating the request shape). The generated fixture has 299 daily returns (`history_days: 299`), while `Config.default.history_days` is 500, so pass it explicitly:

```bash
python3 - <<'PY'
import json, pathlib
d = pathlib.Path("fixtures/mini-v1")
manifest = json.loads((d / "manifest.json").read_text())
body = {
    "as_of": manifest["as_of"],
    "base_currency": "EUR",
    "holdings": json.loads((d / "holdings.json").read_text()),
    "instruments": json.loads((d / "instruments.json").read_text()),
    "marketdata": json.loads((d / "marketdata.json").read_text()),
    "config": {
        "history_days": 299,
        "confidences": [0.99],
        "horizons": [1, 5, 20],
        "var_limit": {
            "type": "pct_nav", "value": "0.05",
            "horizon_days": 20, "confidence": 0.99,
        },
    },
}
pathlib.Path("run.json").write_text(json.dumps(body))
PY
curl -sS -X POST http://localhost:8080/v1/runs \
  -H 'content-type: application/json' --data-binary @run.json
```

### Macro stress (`config.stress_macro`)

`config.stress_macro` is a list of macro scenarios. Each scenario has:

```json
{
  "id": "risk_off",
  "label": "Risk-off",
  "kind": "hypothetical",
  "horizon_days": 1,
  "shocks": [
    {"factor_id": "EQ_WORLD", "value": -0.10, "unit": "decimal"},
    {"factor_id": "RATE_EUR_LEVEL", "value": -0.005, "unit": "diff"},
    {"factor_id": "CRED_IG", "value": 0.0015, "unit": "diff"},
    {"factor_id": "VOL_EQ_VIX", "value": 10.0, "unit": "vol_pts"}
  ],
  "window": null
}
```

`kind` is `hypothetical` (S1 completion) or `historical` (S2; `window` is `[start, end]` date strings and is inclusive). Accepted shock units and conversions are documented in `docs/stress-testing.md`; unknown units or mismatched factor families fail loudly. Scenario ids must be unique and `horizon_days >= 1`.

When `stress_macro` is non-empty, the API worker:

1. loads persisted rows from `v_factor_observations` in Postgres (requires a Postgres `--db-url` and seeded/persisted factor data, for example via `make db-seed-demo`);
2. selects a vintage available at the run's `as_of` and only rows dated on or before `as_of`;
3. builds and validates a contract-v1 stress panel, fits the macro model server-side, and emits `view: "stress"` rows with `measure: "pnl"` and `measure: "pnl_pct_nav"` keyed by scenario id; an optional portfolio target adds `beta_pnl`;
4. writes `diagnostics.stress_model` (lambda, hierarchy version, data vintage, CV scheme, hierarchy, window, `v`, `r_matrix`, fits, specs) plus `credit_tenor_counts`, and persists normalized stress-model rows best-effort when using Postgres.

Runs with `stress_macro: []` are unchanged. Missing panel data, fit failures, and an unavailable panel source fail the run with an error naming `config.stress_macro`. Scenario application errors, such as an unknown factor or a future-dated/absent historical window, fail loudly without that prefix; a missing historical date reports `stress: historical date <date> not in factor panel`. A macro request against the default memory store fails with a `Macro_error` whose message is `config.stress_macro: no macro panel source is configured on this server`.

Example (using `run.json` above plus a `stress_macro` scenario, against a Postgres-backed API):

```bash
python3 - <<'PY'
import json, pathlib
body = json.loads(pathlib.Path("run.json").read_text())
body["config"]["stress_macro"] = [{
    "id": "risk_off",
    "label": "Risk-off",
    "kind": "hypothetical",
    "horizon_days": 1,
    "shocks": [
        {"factor_id": "EQ_WORLD", "value": -0.10, "unit": "decimal"},
    ],
    "window": None,
}]
pathlib.Path("run-macro.json").write_text(json.dumps(body))
PY
curl -sS -X POST http://localhost:8080/v1/runs \
  -H 'content-type: application/json' --data-binary @run-macro.json
```

### Multi-horizon VaR and limit utilisation

`config.horizons` is a non-empty list of unique positive integers (default `[1, 10, 20]`). One run computes VaR, ES, component VaR/ES, and a P&L vector per horizon. `config.horizon_method` is `sqrt_h` (default) or `overlapping`; `overlapping` uses summed consecutive historical 1-day returns and fails loudly when history is shorter than the requested horizon.

- `job.rows` contains `view: "summary"` rows for `measure: "nav"` (empty slice), `measure: "var"`, and `measure: "es"` (slice fields `method`, `confidence`, and `horizon_days`). A UCITS summary row `ucits_var_pct_nav` is emitted when confidence `0.99` and horizon `20` are in the computed set.
- `job.pnl_horizons` lists the stored horizon keys, e.g. `["h1","h10","h20"]`. Fetch each vector with `GET /v1/runs/:id/pnl?h=h1` (the vector is under `series.h1.pnl`; the legacy `/api/runs/:id/pnl?h=h1` returns the flat `{"horizon":"h1","pnl":[...]}` shape).
- With `config.var_limit` set, results include a top-level `var_limit` object with `type`, `value`, `limit_amount`, `currency`, `horizon_days`, `confidence`, `var`, `utilisation`, `remaining`, and `breach`. A summary row with `measure: "var_limit_utilisation"` is also emitted; its `value` is utilisation and its slice carries `type`, `value`, `limit_amount`, `currency`, `var`, `remaining`, and `breach` plus the summary fields.

`config.var_limit` shape:

```json
{
  "type": "pct_nav",
  "value": "0.05",
  "horizon_days": 20,
  "confidence": 0.99
}
```

- `type` is `amount` (base-currency amount) or `pct_nav` (fraction of NAV). `value` and `confidence` accept JSON numbers or decimal strings. Validation requires `value > 0` and finite, `horizon_days >= 1`, `confidence` in `(0.5, 1)`, `horizon_days` included in `config.horizons`, and `confidence` included in `config.confidences`.
- `var` is positive-loss VaR at the configured horizon and confidence; `limit_amount` is `value` for `amount` or `value * NAV` for `pct_nav` (positive NAV is required for `pct_nav`); `utilisation = var / limit_amount`; `remaining = limit_amount - var` (negative on breach); `breach = var > limit_amount` (strict; equality is not a breach).
- With no `config.var_limit`, neither the `var_limit` field nor the `var_limit_utilisation` row is present.

## Data platform (Dagster + dbt)

`data/` is a `uv` Python package (`riskai-data`) behind the Postgres contract:

```bash
make data-sync     # cd data && uv sync --group dev
make data-test     # ruff, sqlfluff, dbt parse, pytest, dagster definitions validate
make dagster-dev   # Dagster UI at http://127.0.0.1:3000
```

- **Registry**: `data/sources.yaml` maps FRED, ECB, and Databento vendor ids onto canonical curve/FX/macro/price ids. `load_sources_registry()` validates vendors, canonical ids, Q14 tenors, and duplicates.
- **Extractors**: FRED, ECB, and Databento extractors load append-only Bronze rows into `raw.fred_observations`, `raw.ecb_observations`, and `raw.databento_ohlcv` with `source`, `data_vintage`, and `ingested_at`. `FRED_API_KEY` is needed only when a FRED fetch runs; `DATABENTO_API_KEY` is needed only for a live Databento fetch; ECB needs no key.
- **Dagster assets/jobs**: `sources_registry_health`, `postgres_contract_ping`, `raw_fred_observations`, `raw_ecb_observations`, `databento_ohlcv_bronze`, and the dbt asset group `riskai_dbt_assets`; jobs `bronze_gold_fixture_job` (test/dev only: loads deterministic Bronze fixtures then runs `dbt build`), `fred_bronze_job`, `ecb_bronze_job`, `macro_bronze_job`, and `databento_daily_ohlcv_job`.
- **dbt Core** (`data/dbt/`): staging/intermediate/mart models publish Bronze → Gold `market_prices`, `market_fx`, and `market_curves` (preserving `NUMERIC` money/FX precision and zero-rate curve conventions), with tests for Q14 grid completeness, non-null FX, primary keys, numeric types, curve identity, and Gold table contracts. Snapshot tables `market_vols`, `market_spreads`, and `market_dividends` remain unpublished by dbt until real sources exist; `make db-seed-demo` writes fixture values for them.

See `data/README.md`, `data/dbt/README.md`, and `docs/data-architecture.md` for details.

## Testing

### OCaml test suites

```bash
# Full unit suite (fixture- and oracle-gated cases skip when data is absent)
make test        # opam exec --switch=5.3.0 -- dune runtest

# Fixture-backed suite (recommended before claiming fixture/stress coverage)
make fixtures && make stress-panel && \
  RISK_AI_FIXTURES=$PWD/fixtures/mini-v1 opam exec -- dune runtest --force

# Full parity run: build + fixtures + fixture-backed tests + CLI check
make parity
```

Suites in `test/dune`: `test_all`, `test_p3`, `test_p4`, `test_p5`, the `test_ris_*` suites, plus `test_ris13_pca_sign` and `test_ris23_portfolio_seed` (including RIS-24 partial config/errors/`/v1`, RIS-25 CORS, RIS-26 macro stress, RIS-27 multi-horizon/limits, and RIS-23 portfolio seed). Gating:

- Fixture tests use `RISK_AI_FIXTURES` (set it to `$PWD/fixtures/mini-v1`) and skip when unset. Stress smoke tests need `fixtures/stress-synthetic-v1` (from `make stress-panel`). Some optional external oracle golden files are absent from this repo; those cases skip. The SSVI reference check also skips when its reference JSON is missing.
- Thrust-domain determinism compares `RISK_AI_DOMAINS=1` vs `8` output in `test_p4`; `RISK_AI_DOMAINS` also controls chunk parallelism in the engine (default: machine domain count).
- **DB-gated OCaml tests**:
  - `test/test_ris_26.ml` Postgres round-trip test is gated on **`RISK_AI_PG_URL`** and also needs fixture + stress-panel data. It creates a scratch schema, round-trips a macro-stress run, and reloads it.
  - `test/test_ris23_portfolio_seed.ml` live seeded-DB checks are gated on **`DATABASE_URL`** (run `make db-seed-demo` and `make stress-panel` first; the raw macro check reads the synthetic panel and expects the seeded rows).
  - `test/test_ris28_portfolio_runs.ml`, `test/test_ris29_results_read.ml`, and `test/test_ris30_stress_pnl.ml` accept either `RISK_AI_PG_URL` or `DATABASE_URL`; each creates a unique scratch schema, migrates it, seeds the Demo data with `scripts/seed_demo.py --schema <name>`, and drops the schema on exit (including the RIS-30 full Demo flow, stress/P&L/history/cancellation coverage, and >200-run history isolation).
  - `test/test_ai_tech_hedged.ml` runs its offline fixture-invariant case without Postgres; its AI seed/HTTP-run and mixed-vintage (Demo→AI and AI→Demo) cases are gated on `RISK_AI_PG_URL` or `DATABASE_URL` and run in isolated schemas.

Run both DB-gated suites after a migrated/seeded database:

```bash
DATABASE_URL=postgresql://riskai:riskai@127.0.0.1:5432/riskai \
RISK_AI_PG_URL=postgresql://riskai:riskai@127.0.0.1:5432/riskai \
RISK_AI_FIXTURES=$PWD/fixtures/mini-v1 \
opam exec -- dune runtest --force
```

In GitHub Actions, the `Build and test` CI job also runs the DB-gated tests against a Postgres service (added in PR #40).

### Data tests (Python / dbt)

```bash
make data-sync
make data-test
```

`make data-test` runs `ruff check`, `sqlfluff lint dbt/models dbt/tests`, `dbt parse`, `pytest`, and `dagster definitions validate`. Database integration tests (Gold/connector e2e, portfolio schema, vintage ordering, Databento DB, and `Pg.migrate` startup-order checks) connect using `DATABASE_URL` or `POSTGRES_*` via `database_url_from_env()`. They skip when TimescaleDB is unreachable unless **`RISKAI_REQUIRE_DB=1`** is set, in which case unreachable DB fails the test run. Apply migrations first (`make db-up && make db-migrate`) for DB tests.

### End-to-end smoke

```bash
make db-up && make db-migrate
make e2e-smoke
# equivalent with an explicit dune command:
DUNE_CMD="opam exec -- dune" bash scripts/e2e_smoke.sh
```

`scripts/e2e_smoke.sh` loads `.env`, defaults `DATABASE_URL` to `postgresql://riskai:riskai@127.0.0.1:5432/riskai`, applies `db/migrate.sh`, runs `dbt parse`, executes `dagster job execute -m riskai_data.definitions -j bronze_gold_fixture_job` (Bronze fixture load + dbt build), builds `bin/db_smoke.exe`, and runs it against the live views via `--db-url`. The smoke verifies the Q14 curve grid, true curve identities, exact money precision on `v_prices`/`v_fx`, engine revaluation, and stress-scenario round trip. It expects a clean/fixture database (for example after `make db-reset`) so live rows dated after the fixture `as_of` do not shift the default valuation date. `DUNE_CMD` overrides the dune invocation. Requires Docker/TimescaleDB, `uv` + `data/` dependencies, the OCaml toolchain, and host `psql` unless `RISKAI_MIGRATE_VIA=docker` is set (the script exports a non-empty `DATABASE_URL`, so `db/migrate.sh` takes its `psql` branch).

## Engine conventions (summary)

- **Money is exact at the boundary and float64 in the core.** `Money.t` carries an exact rational plus a float image; JSON/CSV/SQL money is decimal text and SQL `NUMERIC` columns are selected `::text`. Quantization is exact half-up.
- **Determinism:** fixed-order loops and `RISK_AI_DOMAINS` chunk parallelism produce bit-identical results. Monte Carlo uses SplitMix64 with plain-int seeds.
- **Options:** European Black; American production pricing uses Bjerksund–Stensland 2002 with Brent implied-vol inversion. BAW remains a tested challenger.
- **Time basis:** one Act/365 calendar-time `t` per instrument path, with horizon ageing in TARGET2 business days; bonds retain Act/365 cashflow times and FX forwards retain Act/365 to settlement.
- **Bonds:** curves keyed by `curve_id` with Q14 grid interpolation (linear on zeros, flat outside); exposures include `ytm`, `mac_duration`, `mod_duration_ytm`, `convexity`, `convexity_eff`, `dv01`, `mod_duration`, plus `clean_value` and `accrued` alongside dirty model value.
- **Equity/ETF/fund carry:** treated as excess returns (`S0 × exp(log_shock)`, no risk-free/dividend carry over the horizon); option/future carries use rates and dividends.
- **Macro stress:** panel contract v1 → factor specs → modified Gram–Schmidt in frozen H1 hierarchy order → ridge betas with expanding-window CV → S1 hypothetical completion / S2 historical windows → engine shocks; credit-curve targets route through `spread_shift`, and `VOL_EQ_VIX` maps to a uniform sigma shift.
- **Volatility surfaces:** constrained SSVI with latent PCA implied-vol shocks (`frozen`, `bootstrap`, `gaussian`), with residuals/explained variance reported in diagnostics.

## Roadmap

Wave A of the **RIskAIO API v1 plan** is implemented: RIS-23 (entity/portfolio/share-class/position schema + Demo seed), RIS-24 (partial run configs + field-level errors + `/v1` dispatch), RIS-25 (CORS), RIS-26 (macro stress execution in API runs), RIS-27 (multi-horizon VaR + limit utilisation), RIS-28 (stored-portfolio runs with server-side market data), RIS-29 (discovery and persisted VaR/components/exposures), and RIS-30 (stress tables, P&L vectors, portfolio run history, and scoped cancellation).

Next are **Wave B** (entity/portfolio/share-class CRUD, CSV/JSON holdings import, default run configuration/schema/currencies, market curves, close history, OHLCV, factor catalog/time series, instrument search/details, scenario library/named scenarios) and **Wave C** (standardised errors, pagination/filtering, response formatting, FX/vol/credit/dividend data, reproducible reruns/cancellation responses, factor exposures/attribution, queueing/idempotency/progress, readiness/logging/compression, OpenAPI/docs). Auth (RIS-49) is post-MVP and unplanned. See the API v1 plan for issue keys, dependencies, and merge order.
