# AGENTS.md

Practical notes for coding agents. Commands, paths, and names below match the current tree, `Makefile`, `dune-project`, and tests.

RiskAI is an OCaml 5.3 + dune port of the RiskStartUp risk engine (engine-first). Calibration, simulation, and pricing are pure OCaml. Fixture generation is stdlib Python. Cross-language oracle goldens live outside this repo. Market-data ingestion is the `data/` Python package (Dagster + `sources.yaml`); see `docs/data-architecture.md`.

Read `README.md` for product status and agreed divergences from Python. Read `PERF.md` before changing BLAS, allocation, or domain parallelism. Design specs live in `Plan/` (`StressTest_plan.md`, `Factors_design_plan.md`, `PCA-IVol-Shock_riskEngine.txt`). The stress-panel wire format is `docs/stress-panel-contract.md`.

`README.md` Layout is behind the stress modules. Trust this file and the tree.

## Layout

```text
lib/core/     risk_core   money, calendar, currencies, refdata, marketdata,
                          holdings, csv, stress_panel
lib/engine/   risk_engine config, stats, options, market, pricing, run, backtest,
                          ssvi, surface_constraints, quotes, optim,
                          ssvi_calibration, pca_latent,
                          factors, orthogonalize, stress_model, stress, macro_fit
lib/db/       risk_db     Postgres v_* tuples → Marketdata.bundle (no DB driver)
lib/api/      risk_api    jobs, memory/Postgres stores, service, HTTP routes
db/           schema.sql (market contract), runs.sql (run archive),
              stress.sql (factor/model registry), bronze.sql (raw.*),
              timescale.sql (hypertables), migrate.sh
bin/          main.ml (risk-ai check|parity), perf.ml, surface.ml,
              dev.ml (playground), api.ml (REST worker),
              price_ai_tech_hedged.ml (AI Tech Hedged fixture pricer)
test/         alcotest: test_all.ml, test_p3.ml, test_p4.ml, test_p5.ml,
              test_ai_tech_hedged.ml (offline invariants + gated DB tests)
python/       export_fixtures.py, gen_stress_panel.py (stdlib only)
scripts/      seed_demo.py, fetch_ai_tech_hedged.py, seed_ai_tech_hedged.py,
              e2e_smoke.sh
data/         uv package: Dagster definitions, Extractor protocol,
              sources.yaml registry (`src/riskai_data/`), dbt Core (`dbt/`)
fixtures/     generated, gitignored except the committed real-market snapshot
              `fixtures/ai-tech-hedged-2026-12-15/` (see Code conventions)
docs/         stress-panel-contract.md, data-architecture.md
```

Dune wraps each `lib/*` directory. Callers use `Risk_core.Money`, `Risk_engine.Run`, `Risk_db.Db`, `Risk_api.Server`. There are no `.mli` files; module comments are the public contract.

New `.ml` files under a `lib/*` directory are picked up automatically. Edit `lib/*/dune` only when library dependencies change.

### Stress-testing modules

Pipeline, in order:

1. `lib/core/stress_panel.ml` — load/validate a contract-v1 vintage (`series_panel.csv`, `series_meta.csv`, `manifest.json`). Structural violations raise `Panel_error`. Calendar alignment is per factor spec (`Intersection` or `Union_ffill`).
2. `lib/engine/factors.ml` — declarative specs → dated `(T × p)` factor-change panel. MVP set is `Factors.mvp_specs` (22 factors on the synthetic panel). Frozen hierarchy is `Factors.h1_hierarchy` (version H1). Specs missing from the hierarchy are rejected; hierarchy ids with no spec are skipped.
3. `lib/engine/orthogonalize.ml` — modified Gram–Schmidt in hierarchy order. Keep that order fixed within a hierarchy version.
4. `lib/engine/stress_model.ml` — closed-form ridge on scaled orthogonal `Z`, expanding-window CV for λ. Report `beta_orig` as shrunk, order-dependent stress betas.
5. `lib/engine/stress.ml` — S1 hypothetical completion and S2 historical windows; translate to engine shocks. Credit-curve targets become `spread_shift`. `VOL_EQ_VIX` maps to a uniform sigma shift at the call site.
6. `lib/engine/macro_fit.ml` — auto-build instrument / FX / curve / credit targets from a market bundle and run the fit. Portfolio targets are caller-supplied in v1.
7. `lib/engine/run.ml` — `run_engine ?macro_stress` emits extra `view=stress` rows when `config.stress_macro` is non-empty. Default `stress_macro = []` keeps legacy behaviour.
8. Persistence: `db/stress.sql` is the canonical DDL. `lib/api/pg.ml` keeps a subset in `stress_ddl` (keep them in sync). Normalized Postgres writes are best-effort.

Playground CLI: `dune exec bin/dev.exe -- stress-fit --fixture DIR --panel DIR`.

## Libraries

Declared in `dune-project` (`generate_opam_files true`). Edit dependencies there so dune can regenerate `risk-ai.opam`.

| Package | Used by | Role |
|---|---|---|
| `yojson` | core, engine, api, bins, tests | JSON fixtures, config, API payloads |
| `zarith` | core | exact rational money at the boundary |
| `lacaml` | engine | BLAS/LAPACK (`dgemm` / `dsyrk` / `dsyevd` / `dpotrf`); scalar loops below 50k FLOP |
| `lwt`, `cohttp-lwt-unix` | api, `bin/api` | REST worker |
| `caqti`, `caqti-lwt`, `caqti-driver-postgresql` | api | Postgres run + stress persistence |
| `alcotest` | test | unit/oracle suites (`with-test`) |
| `ocamlformat` | fmt | `.ocamlformat` is `profile = conventional` (`with-dev-setup`) |

Engine matrices stay `float array array`. Fixtures stay JSON/CSV. `lib/core` and `lib/engine` stay free of Lwt/Caqti. `lib/db` has no database driver. The engine never talks to Postgres.

## Setup, build, test, format

**Docs-only PRs:** If `git diff` touches only Markdown/documentation files (`README.md`, `AGENTS.md`, `PERF.md`, files under `docs/` or `Plan/`), skip local OCaml setup. Do not install or create an opam/OCaml switch (`make switch`, `make deps`) and do not run `make fmt`, `make build`, or `make test`. Verify the diff contains only documentation files, commit, push, and let GitHub Actions CI run on the PR.

**Data-platform PRs:** If `git diff` touches `data/` (and optionally docs, `Makefile` data targets, or `.github/workflows/ci.yml`) and does not touch OCaml sources (`lib/`, `bin/`, `test/`, dune/opam files), skip local opam/dune builds. Run `make data-test` instead. Any OCaml or mixed change uses the setup below.

Put opam on `PATH` (`$HOME/.local/bin` in the documented setup). Makefile dune invocations go through `opam exec --switch=5.3.0`.

```bash
export PATH="$HOME/.local/bin:$PATH"
make switch    # one-time: opam switch create 5.3.0 ocaml-base-compiler.5.3.0
make deps      # dune alcotest yojson ocamlformat lacaml zarith lwt
               # cohttp-lwt-unix caqti caqti-lwt caqti-driver-postgresql
make build
make test      # alias of make test-unit → dune runtest
make fmt       # dune fmt
make clean     # dune clean, then rm -rf fixtures/mini-v1
```

`make deps` uses `--assume-depexts`. LACAML still needs a system BLAS/LAPACK.

| Target | What it does |
|---|---|
| `make fixtures` | `python3 python/export_fixtures.py --out fixtures/mini-v1 --seed 42` |
| `make stress-panel` | `python3 python/gen_stress_panel.py --out fixtures/stress-synthetic-v1 --seed 42 --days 750` |
| `make parity` | `build` + `fixtures`, then `RISK_AI_FIXTURES=… dune runtest --force` and `risk-ai parity --fixture fixtures/mini-v1` |
| `make api` | `dune exec bin/api.exe -- --port 8080` (memory store) |
| `make db-seed-demo` | `python3 scripts/seed_demo.py` (regenerates Demo fixtures, then seeds) |
| `make db-seed-ai-tech-hedged` | `python3 scripts/seed_ai_tech_hedged.py` (reads only the committed snapshot) |
| `make perf` / `make perf-big` | scaled probes; see `PERF.md` |
| `make data-sync` | `uv sync` in `data/` |
| `make data-test` | `data/`: ruff, sqlfluff, `dbt parse`, pytest, `dagster definitions validate` |
| `make dagster-dev` | Dagster UI for the `data/` location |

Useful binaries after `make build`:

```bash
dune exec bin/main.exe -- check
dune exec bin/main.exe -- parity --fixture fixtures/mini-v1
dune exec bin/api.exe -- --port 8080 [--db-url postgresql://…]
dune exec bin/dev.exe -- book --fixture fixtures/mini-v1 --base EUR
dune exec bin/dev.exe -- stress-fit --fixture fixtures/mini-v1 \
  --panel fixtures/stress-synthetic-v1
dune exec bin/price_ai_tech_hedged.exe -- \
  --fixture fixtures/ai-tech-hedged-2026-12-15 [--write]
dune exec bin/surface.exe -- calibrate --quotes quotes.csv --out fits.json
dune exec bin/surface.exe -- recanon --fits fits.json --out canon.json
dune exec bin/surface.exe -- run --fixture DIR --fits canon.json \
  --out results.json --vol bootstrap
```

`bin/dev.exe` is a non-production playground (`book`, `price`, `option`, `bench-run`, `stress-fit`). The production path is `bin/api.exe`. `surface.exe run --vol` accepts `frozen`, `bootstrap`, or `gaussian`.

Environment variables:

- `RISK_AI_FIXTURES` — generated universe directory; gates fixture-loading tests and locates oracle goldens
- `RISK_AI_DOMAINS` — chunk parallelism (`1` = sequential; default = machine domain count)

## Testing and parity conventions

Suites in `test/dune`: `test_all` (core/engine units, SSVI, API, stress), `test_p3` (market/pricing + oracle), `test_p4` (`run_engine` + oracle + MC/domain determinism), `test_p5` (backtest + oracle), `test_ai_tech_hedged` (offline committed-snapshot invariants plus Postgres-gated seed/run/mixed-vintage tests).

`make test` needs no Python. Gated cases:

- Fixture load tests skip when `RISK_AI_FIXTURES` is unset.
- Oracle tests (`oracle_p3.json` / `oracle_p4.json` / `oracle_p5.json`) skip when the golden is absent. Goldens were generated outside this repo on `universe-v1`. Current `export_fixtures.py` writes `terms_schema: universe-v2`; oracle tests skip on v2.
- Stress unit tests use in-memory CSV. Smoke tests (`synthetic-smoke`, `mvp-smoke`, `fit-mini-smoke`) run only when `fixtures/stress-synthetic-v1` exists (and, for the last, `fixtures/mini-v1`). Otherwise they return without asserting. Generate those dirs before claiming stress coverage.
- `optim/ssvi-vs-scipy` looks for `fixtures/ssvi-cal-v1/scipy_reference.json` (also via `RISK_AI_FIXTURES/../ssvi-cal-v1/`) and fails if the file is missing. That golden is produced outside this repo.
- `test_ai_tech_hedged` offline case (`ai-tech-hedged-fixture-invariants`) always runs with no Postgres and checks sizing identities, strikes/contract counts, net premium = -cash, curve ids, the 2026-12-15 market-date ceiling, and manifest documentation. Its `db` cases are gated on `RISK_AI_PG_URL` or `DATABASE_URL`, create isolated schemas, and cover the AI seed/HTTP run plus both Demo→AI and AI→Demo seed orders (asserting real curves/FX win and both portfolios run).

`scripts/fetch_ai_tech_hedged.py` is the only network-touching helper for the committed AI snapshot; `scripts/seed_ai_tech_hedged.py` and CI/tests read only `fixtures/ai-tech-hedged-2026-12-15/` (seed verifies manifest `as_of` and every file sha256/byte count). When regenerating the snapshot, run `fetch_ai_tech_hedged.py` then `dune exec bin/price_ai_tech_hedged.exe -- --fixture fixtures/ai-tech-hedged-2026-12-15 --write`; keep manifest hashes valid. The AI seed upserts real curves/FX with `ON CONFLICT DO UPDATE` while `seed_demo.py` keeps `DO NOTHING`, so Demo runs on the real curves and FX where the dates overlap in either seed order.

Oracle comparisons use mixed relative/absolute tolerances (`assert_close ~rel ~abs_`), because summation/BLAS order differs from Python. MC draws match in distribution (SplitMix64), with seeds as plain ints. Domain parallelism must stay bit-identical: `test_p4` `par-determinism` compares `RISK_AI_DOMAINS=1` vs `8` canonical rows.

When changing numerics:

- Prefer independent goldens (hand-computed values, published constants, the CRR shootout) in `test_all.ml`.
- Keep loud failures: missing market data, invalid terms, bad panels, unbracketed IV, failed SSVI fits. Positions, quotes, and scenarios stay in the result or raise.
- Keep money as decimal text / `Money.t` at JSON/CSV/SQL boundaries; float64 in the pricing core.
- Treat hierarchy H1 as frozen. Adding a factor is a spec row plus a hierarchy entry.
- Route credit shocks through `Pricing` `spread_shift`. Issuer/rating spreads stay on that channel.

`make parity` is the fixture-gated full suite plus the CLI engine check. Run it when touching market, pricing, run, backtest, or fixture contracts. Run `make fixtures` and `make stress-panel` when touching stress modules.

## Code conventions

- Format with `make fmt` before opening a PR. Docs-only PRs skip `make fmt`; see Setup, build, test, format.
- Keep fixture/panel Python helpers (`python/`) stdlib-only and deterministic for a given `--seed`. The `data/` package uses `uv`, Dagster, and third-party libraries.
- `fixtures/` is gitignored, with one deliberate committed-fixture exception: `fixtures/ai-tech-hedged-2026-12-15/` is checked in (`.gitignore` negates it) so the AI Tech Hedged seed and offline/CI tests read only that committed snapshot and never depend on network fetches or regeneration. Do not delete it or regenerate it in CI; see `.gitignore` and the fixture manifest. Generated universes and panels stay out of git.
- Config that changes results belongs in `lib/engine/config.ml` and must round-trip through `to_yojson` / `of_yojson`.
- API request bodies reuse the fixture JSON shapes (`holdings`, `instruments`, `marketdata`, `config`, optional `surf_fits`).
- Postgres money columns are selected as `::text` and parsed with `Money.decimal_of_string`.
- American production pricing is BS-2002 (`Options`); BAW remains the tested challenger.

## Pull requests

- Branch from `main`. Open the PR against `main`.
- Keep the change focused. A numeric or contract change stays separate from unrelated refactors.
- Docs-only PRs skip local opam setup and `make` targets; see Setup, build, test, format. Data-platform PRs that do not touch OCaml sources run `make data-test` and skip opam/dune. For all other PRs, run `make fmt` and `make test` at minimum. Run `make parity` for engine/fixture changes. Generate `make fixtures` and `make stress-panel` when those paths are in scope.
- If `dune-project` deps change, rebuild so `risk-ai.opam` stays generated and consistent, and update the `make deps` package list when a new opam package is required.
- If `db/stress.sql` changes, update `Risk_api.Pg.stress_ddl` to match.
- In the PR, name the make targets you ran and whether fixtures/oracles were present. Docs-only PRs should say that local `make` was skipped and CI will run on the PR. Data-platform PRs should name `make data-test` and whether TimescaleDB was running.
