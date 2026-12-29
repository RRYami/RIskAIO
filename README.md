# RiskAI

OCaml 5.3 + dune portfolio risk engine: valuation, exposures, backtesting,
Monte Carlo, constrained SSVI volatility surfaces, BS-2002 American options,
bond curves/YTM/convexity, macro stress testing, a REST API worker, and
Postgres persistence. Calibration, simulation, and pricing are pure OCaml.
Data ingestion is a separate service; see [`docs/data-architecture.md`](docs/data-architecture.md).

## Capabilities

- Portfolio valuation, exposures, component P&L, and historical / Monte Carlo risk
- Backtesting
- Constrained SSVI volatility surfaces with latent PCA implied-vol shocks
- European Black and Bjerksund–Stensland 2002 American option pricing, with Brent IV inversion
- Bond curves (`curve_id`), YTM, duration, and convexity
- Macro stress testing: panel ingest, factor construction, orthogonalization, ridge betas, S1/S2 scenarios, and validation
- REST API worker with in-memory or Postgres persistence
- GitHub Actions CI on `main` and pull requests (OCaml 5.3 build and unit tests)

## Quickstart (no sudo needed)

```bash
export PATH="$HOME/.local/bin:$PATH"   # opam lives here
make switch   # one-time: opam switch create 5.3.0 (compiles OCaml, ~10 min)
make deps     # dune, alcotest, yojson, ocamlformat, lacaml
make build
make test     # full unit suite
make parity   # fixtures + full suite with fixture-gated tests + engine check
make perf-big # scaled probe: ~2000 positions (see PERF.md)
```

## Layout

```text
lib/core/     money, calendar, currencies, refdata, marketdata, holdings, csv,
              stress_panel (macro panel CSV contract loader)
lib/engine/   config, stats, options, market, pricing, run, backtest,
              ssvi, surface_constraints, quotes, optim, ssvi_calibration,
              pca_latent, factors, orthogonalize, stress_model, stress,
              macro_fit, stress_validation
lib/db/       Postgres read contract: v_* views → Marketdata.bundle (no DB driver)
lib/api/      REST worker: jobs, memory/Postgres stores, service, HTTP routes
db/           schema.sql (market contract), runs.sql (run archive),
              stress.sql (factor/model registry), portfolios.sql (entities,
              portfolios, share classes, positions, instruments), bronze.sql,
              timescale.sql
data/         uv Python package: Dagster, sources.yaml, extractor protocol
docs/         stress-panel-contract.md, stress-testing.md,
              data-architecture.md
bin/          risk-ai (check | parity), perf, surface (calibrate|recanon|run),
              dev (book | price | option | bench-run | stress-fit |
              stress-validate — playground, non-production),
              api (REST worker — production path),
              db_smoke (live v_* views end-to-end smoke)
scripts/      e2e_smoke.sh (migrate → Dagster fixture ingest + dbt → OCaml DB smoke);
              seed_demo.py (idempotent Demo entity/portfolio + fixture market/factor seed)
test/         alcotest suites: unit goldens, scipy cross-check, validator
              injections, CRR-vs-BAW-vs-BS2002 shootout, end-to-end bootstrap
python/       export_fixtures.py — synthetic fixture generator (stdlib);
              gen_stress_panel.py — synthetic macro stress panel
fixtures/     generated (gitignored); soxx-v1 is the real-data demo book
Plan/         design specs (stress testing, factors, PCA IV shocks)
.github/workflows/  GitHub Actions CI (path-filtered OCaml + data jobs)
```

## Data platform (local)

```bash
make data-sync     # uv sync in data/
make data-test     # ruff, sqlfluff, dbt parse, pytest, Dagster validate
make dagster-dev   # http://127.0.0.1:3000
make db-seed-demo  # idempotent Demo entity/portfolio + Gold-fixture market/factor seed
make e2e-smoke     # live DB: migrate → Dagster fixture ingest + dbt → OCaml v_* smoke
```

`make db-seed-demo` (`scripts/seed_demo.py`) writes the Demo entity, portfolio,
EUR share class, 16 fixture positions and shared instruments through the same
tables a client import uses, along with the six `market_*` sets (Gold curve
identities, no SWAP aliases) and persisted `factor_definition` /
`factor_observations` rows for macro stress. Re-running never duplicates rows
or overwrites edited/conflicting data; conflicts are reported as warnings.

`make e2e-smoke` (or `bash scripts/e2e_smoke.sh`) needs TimescaleDB running
(`make db-up`) plus the `data/` and OCaml dependencies. It applies
`db/migrate.sh`, runs `bronze_gold_fixture_job` (Bronze fixture load +
`dbt build`), then runs `bin/db_smoke.exe` against `DATABASE_URL` to check the
curve identities, exact money precision, and engine revaluation on the live
`v_*` views. Set `DUNE_CMD` to override the dune invocation. Note:
`make e2e-smoke` expects a clean/fixture database (e.g. `make db-reset`), so
live vendor rows dated after 2026-12-22 do not shift the default `as_of`.

See [`data/README.md`](data/README.md) and [`docs/data-architecture.md`](docs/data-architecture.md).

## API worker (production path)

`dune exec bin/api.exe -- --port 8080 [--db-url postgresql://...]` — REST +
JSON over the same engine (memory store by default, Postgres via `db/runs.sql`
migration when `--db-url` is given):

```bash
curl -s http://localhost:8080/health
curl -s -X POST http://localhost:8080/api/runs \
  -H 'content-type: application/json' -d @run.json   # 202 {id, status}
curl -s http://localhost:8080/api/runs/RUN_ID        # status + rows + diagnostics
curl -s 'http://localhost:8080/api/runs/RUN_ID/pnl?h=h1'
curl -s -X DELETE http://localhost:8080/api/runs/RUN_ID   # cooperative cancel
```

`run.json` carries `{as_of, base_currency, holdings, instruments, marketdata,
config, surf_fits?}` — the file-fixture shapes, so any parity fixture doubles
as a request body. Results (rows, per-horizon P&L, diagnostics) persist as one
JSONB document per run; market inputs are snapshotted by the caller.

When `config.stress_macro` is non-empty, the worker loads the macro panel from
Postgres `v_factor_observations` (selecting a vintage available at the run's
`as_of`), fits the macro stress model server-side, emits `view:"stress"` rows
for each requested scenario, and persists `diagnostics.stress_model` plus the
normalized stress-model tables. Missing macro data, fit failures, unknown
factors, or future-dated scenarios fail the run with an error naming
`config.stress_macro`. Runs with empty `stress_macro` are unchanged.

`config.horizons` is a non-empty list of unique positive horizons; one run
emits VaR, ES, component VaR/ES and a P&L vector (`pnl_horizons`) for each
under the configured `horizon_method` (`sqrt_h` default, or `overlapping`,
which fails loudly if history is too short). An optional `config.var_limit`
uses the RIS-23 portfolio shape `{type:"amount"|"pct_nav", value, horizon_days,
confidence}`; its horizon/confidence must be in the computed set. When set,
results include `var_limit` and a summary `var_limit_utilisation` row with
positive-loss VaR, `limit_amount`, `utilisation = var / limit_amount`,
`remaining = limit_amount - var`, and `breach = var > limit_amount` (equality
is not a breach). `pct_nav` requires positive NAV and fails otherwise. With no
limit, limit utilisation is absent. `Portfolio_settings.to_config` is the pure
adapter from RIS-23 portfolio fields (`var_horizons`, `confidence`,
`horizon_method`, `var_limit`) to engine config.

`config` is optional and partial: supplied fields merge over the JSON form of
`Config.default` (`config: {}` and an omitted config both mean the default).
Explicit values are preserved; arrays replace the default array (so `stress:
[]` clears the starter scenarios). An explicit `null` on a top-level config
field resets it to the default; nullable nested fields (`backtest`, scenario
shock `target`, macro-scenario `window`) treat `null` as absent/none. Unknown
fields, wrong types, invalid enum values and validation failures return `400`
(or `422`) with `{"error":{"code":"validation","message":"...","field":
"config.history_days"}}`; field paths use dotted/indexed notation such as
`config.confidences[1]` or `config.stress[0].horizon_days`.

`/v1/runs*` mirrors the legacy `/api/runs*` routes through the `/v1` route
dispatch (registered in `lib/api/routes_v1.ml`); both prefixes remain available
and share the same request parser and partial-config merge.

CORS is disabled by default. Configure exact browser origins with
`CORS_ALLOWED_ORIGINS` (comma-separated) or repeat `--cors-origin ORIGIN`
(overrides the environment variable); invalid origins or wildcards fail at
startup. Allowed origins are echoed in `Access-Control-Allow-Origin` with
`Vary: Origin`. `OPTIONS` preflight is handled on all legacy and `/v1` routes
(`204` with allowed methods `GET, POST, PUT, PATCH, DELETE, OPTIONS`, headers
`Content-Type, Authorization, Idempotency-Key`, and max-age), and CORS headers
are applied to error responses too. No credentialed cookies are enabled.

## Dev playground (non-production diagnostics)

`dune exec bin/dev.exe -- ...` — inspect calculations and benchmark the engine:

```bash
dev.exe book --fixture fixtures/soxx-v1 --base USD        # positions, factors, NAV
dev.exe price --fixture fixtures/soxx-v1 --base USD --id OPT1 --spot-bump -0.05
dev.exe bench-run --fixture fixtures/soxx-v1 --base USD --mc 2000   # stage times + Gc deltas + peak RSS
dev.exe option --style european --right call --spot 100 --strike 100 \
  --years 1 --rate 0.05 --div 0.02 --vol 0.25            # price + bump Greeks
dev.exe option --style american --right put --spot 100 --strike 110 \
  --years 0.25 --rate 0.05 --div 0.01 --price 4.32      # invert to implied vol
```

`bench-run` prints per-stage wall time plus minor/major allocation, live heap
and peak RSS, so repricing cost and allocation churn are visible per change.

Option-pricing microbench (100k evals, `perf --amer 20 5000`; see PERF.md):
European Black 1.37 µs/eval, American BS-2002 ~108 µs/eval single-domain
(~34 µs/eval across 8 domains, checksum-identical).

## Bonds: issuer curves + YTM family

* Curves live in one table keyed by `curve_id`: `SWAP:<ccy>` (legacy
  risk-free/derivatives), `GOV:<country>:<ccy>`, `ISSUER:<issuer>:<ccy>`,
  `RATING:<rating>:<ccy>`. Resolution follows curve policy CP1: gov bonds try
  `GOV:<country>:<ccy>` then `GOV:EA:EUR`/`GOV:US:USD`; derivatives try
  `SWAP:<ccy>` → bare `<ccy>` → `GOV:EA_AAA:EUR`/`GOV:EA:EUR` (EUR) or
  `GOV:US:USD` (USD). Gold bundles use true ids (`GOV:EA:EUR`, `GOV:EA_AAA:EUR`,
  `GOV:US:USD`, `GOV:GB:GBP`); never alias ECB `G_N_A` as `SWAP:EUR` or
  `GOV:DE:EUR`, and never write par yields as zero rates.
  Gov → `GOV`, corp → `ISSUER` else `RATING:<bond_rating>:<ccy>`; missing grid
  fails the build. `face = quantity × par_value` (`notional` accepted as alias).
  Required bond terms: `maturity,coupon_rate,coupon_frequency,country,issuer,`
  `issuer_rating,bond_rating,par_value,issue_date`.
* Interpolation is linear on zeros inside the Q14 grid, flat outside
  (`Market.interp_weights`); same weights on shocked curves.
* Exposures add `ytm` (periodic `m=freq`, Brent `1e-12`), `mac_duration`,
  `mod_duration_ytm`, `convexity` (periodic), `convexity_eff` (`±1bp` double
  bump), alongside existing `dv01`/`mod_duration` (effective).
* Bond model value stays the **dirty** price (PV of remaining cashflows,
  including the next coupon in full). Exposures add per-position `clean_value`
  and `accrued` in base currency, with `clean = dirty - accrued`:
  `AI_per_unit = c_period × days_since_prev / period_days` where
  `c_period = coupon_rate / coupon_frequency` and days are calendar-day ordinal
  differences; `AI = 0` on a coupon date and for zero-coupon bonds. Position
  accrued scales with face (`qty × par_value`) and FX, so shorts carry negative
  accrued. Exposure rows emit both measures for bonds even when accrued is 0.
* The YTM family defaults to `Act_365` (legacy formula unchanged). An optional
  `Act_act_icma` convention (registry aliases via `ytm_convention_of_string`)
  discounts with `(1 + y/m)^(w + k_i)`, where `w` is the fraction of the
  current coupon period remaining from `as_of` and `k_i = i` for the `i`-th
  remaining coupon; on a coupon date `w = 1`. `exposures.ytm`/duration/
  convexity keep using `Act_365`; `exposures.ytm_act_act_icma` is available
  separately.
* Out of scope for v1: odd coupon stubs (short/long first or last periods) and
  settlement lag (valuation at trade date; reference data has no settlement
  date).

## Time-basis convention (D8)

One Act/365 calendar-time `t` per instrument path, with horizon ageing in
TARGET2 business days (`as_of` moves `h` business days forward):

* **Listed options and futures**: `t = max 0 (ordinal(expiry) -
  ordinal(as_of + h business days)) / 365`, used consistently for variance
  (Black-Scholes / SSVI surface lookup), discounting and carry/forward. The
  aged valuation date is `as_of + h TARGET2 business days`; previously time
  to expiry was business days / 252.
* **Bonds** retain Act/365 cashflow times; **FX forwards** retain Act/365 to
  settlement; the **bond roll** ages cashflows by Act/365 calendar days
  elapsed.
* `Day_count` (`lib/core/day_count.ml`) is the day-count seam: default
  `Act_365`, with registry-based string parsing (`ACT/365`, `Act/365`,
  `act_365`, `actual/365` → canonical `ACT/365`). Future conventions
  (`Act_360`, `Act_Act`, `Thirty_360`, `Bus_252`) are added as constructors,
  registry rows, and match branches without changing callers.

## Equity carry convention (D11)

Equity, ETF and fund positions are treated as **excess returns**: their value
is `S0 × exp(log_shock)` with no risk-free or dividend carry over the horizon
(`r` and dividend yield enter option/future carries only). The convention is
pinned by `test/test_ris_21b.ml` and documented in the `lib/engine/pricing.ml`
header.

## Design notes

* **Money is exact at the boundary, float64 in the core.** `Money.t` holds an
  exact rational plus its float image. JSON/CSV/SQL I/O is decimal text;
  quantization is exact half-up.
* **LACAML (BLAS/LAPACK)** for large contractions; the engine core stays
  `float array array` with fixed-order loops so results are deterministic and
  independent of chunk size (see PERF.md).
* **Monte Carlo draws use SplitMix64** (Box–Muller normals, Marsaglia–Tsang
  gamma). Seeds are plain ints.
* **Zero covariance** repairs to ~zero and reports `repaired=true`.
* **American options use Bjerksund–Stensland 2002**, validated at ≤1.7% vs
  1000-step CRR across the envelope (q to 25%, r to 0%, T to 3y). BAW stays
  in the codebase as the tested challenger.
* **IV inversion uses Brent's method.** European Black for OTM quotes,
  BS-2002 for ITM.

## SSVI volatility surfaces (PCA-based IV shocks)

Pure-OCaml constrained-SSVI pipeline (`lib/engine/ssvi.ml`,
`surface_constraints.ml`, `quotes.ml`, `optim.ml`, `ssvi_calibration.ml`,
`pca_latent.ml`; CLI: `bin/surface.exe`):

```bash
# 1. daily fits from the CSV data contract (outside-repo conversion first)
dune exec bin/surface.exe -- calibrate --quotes quotes.csv --out fits.json --underlying SOXX
# 2. refit onto the fixed expiry×moneyness grid latent PCA needs
#    (listed expiries roll daily, so raw fits have incompatible latent dims)
dune exec bin/surface.exe -- recanon --fits fits.json --out canon.json
# 3. full run; results.json is the frontend contract (rows, pnl, diagnostics)
dune exec bin/surface.exe -- run --fixture fixtures/soxx-v1 --fits canon.json \
  --out results.json --vol bootstrap --vol-pcs 0
```

`--vol frozen` reproduces the status quo ante exactly (per-option ATM sigma);
`bootstrap` replays same-date latent diffs (exact equity/vol dependence;
requires historical method); `gaussian` draws jointly with market factors
(Monte Carlo only). `vol_pcs 0` keeps full rank; truncation drops residuals
loudly (`residual_share` in diagnostics).

Reference run (SOXX, 491 sessions 2024-08 → 2026-08, 5 options incl. short
calls/puts; 99%/1d VaR): frozen 4165 → bootstrap-full-rank 4788 (+15%) →
bootstrap-2PCs 4635 → gaussian-MC-3PCs 5029.

Assumptions (documented, all revisit-able): flat 4% USD curve (no rate
history in the store), 0.5% dividend, OTM-European/ITM-BS2002 inversion,
forward-filled TARGET2 holidays, mid quotes as observations. Known limits:
γ pins at the 0.5 conservative bound on ~2/3 of days (fit RMSE mean 1.4%,
concentrated short-end wings) — widening needs re-derived no-arbitrage
conditions, deliberately not done here.
