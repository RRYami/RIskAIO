# RiskAI data platform

Python 3.12+ package (`uv`) for vendor extract, the declarative
`sources.yaml` registry, Dagster orchestration, and dbt Core Bronze → Gold
transforms. Bronze tables live in Postgres/TimescaleDB (`db/bronze.sql`);
Gold publishes into the existing `market_*` tables behind the OCaml `v_*`
read contract.

FRED and ECB extractors live in `riskai_data.extractors` and write Bronze
through the append-only loader in `riskai_data.bronze`. Their Dagster assets
(`raw_fred_observations`, `raw_ecb_observations`; keys `bronze/fred_observations`
and `bronze/ecb_observations`) are daily-partitioned. A single-day partition
fetches `start_date=end_date=partition_date` and defaults `data_vintage` to the
partition date; multi-day backfill windows fetch the inclusive range. Override
with asset config `data_vintage` (ISO date or `"today"`), `use_today_vintage`,
or explicit `start_date`/`end_date`. `fred_extractor` reads `FRED_API_KEY` lazily
only when a run fetches; ECB needs no key. The test/dev-only
`bronze_gold_fixture_job` remains isolated and loads deterministic Bronze
fixtures before `dbt build`; production Gold assets do not depend on it.

## Setup

```bash
# from the repo root
make data-sync          # uv sync in data/
make data-test          # ruff, sqlfluff, dbt parse, pytest, Dagster validate
make dagster-dev        # Dagster UI on http://127.0.0.1:3000
```

Equivalent commands from `data/`:

```bash
uv sync
uv run ruff check
uv run sqlfluff lint dbt/models dbt/tests
DBT_PROFILES_DIR=dbt uv run dbt parse --project-dir dbt --profiles-dir dbt
uv run pytest
uv run dagster definitions validate
uv run dagster dev
```

## Local TimescaleDB

Copy `.env.example` to `.env` if you want to override defaults, then:

```bash
make db-up
```

The Postgres resource reads `DATABASE_URL` when set, otherwise
`POSTGRES_USER`, `POSTGRES_PASSWORD`, `POSTGRES_HOST`, `POSTGRES_PORT`, and
`POSTGRES_DB` (defaults match `.env.example`:
`postgresql://riskai:riskai@127.0.0.1:5432/riskai`).

`sources_registry_health` only needs `sources.yaml`. Materialize
`postgres_contract_ping` after the database is up. The
`bronze_gold_fixture_job` is test/dev-only: it loads fixture Bronze rows
and runs `dbt build` (Gold models + contract tests).

## End-to-end smoke (Dagster → dbt → OCaml engine)

With TimescaleDB running (`make db-up` from the repo root), run the complete
live pipeline and verify the `v_*` read contract through the OCaml engine:

```bash
# from the repo root
make e2e-smoke
# equivalent, with an optional DUNE_CMD override
DUNE_CMD="opam exec -- dune" bash scripts/e2e_smoke.sh
```

`scripts/e2e_smoke.sh` defaults `DATABASE_URL` to
`postgresql://riskai:riskai@127.0.0.1:5432/riskai`, applies `db/migrate.sh`
(no manual SQL patching), runs `uv run dagster job execute -m
riskai_data.definitions -j bronze_gold_fixture_job` to load fixture Bronze
rows and build Gold with dbt, then builds and runs `bin/db_smoke.exe` against
the live views. The OCaml smoke verifies the Q14 curve grid, true curve
identities (`GOV:US:USD`, `GOV:EA:EUR`, `GOV:EA_AAA:EUR`, never `SWAP:EUR` or
`GOV:DE:EUR`), exact `Money.t` precision on `v_prices`/`v_fx`, and full
valuation plus historical/stress revaluation of a multi-asset book. Note:
`make e2e-smoke` expects a clean/fixture database (e.g. `make db-reset`), so
live vendor rows dated after 2026-12-22 do not shift the default `as_of`.

## Registry

`sources.yaml` maps vendor ids onto canonical ids (`GOV:US:USD` + tenor,
`GOV:EA:EUR`, `GOV:EA_AAA:EUR`, `FX:USD`, instrument tickers, macro
`series_id`s). FRED `DGS*` par yields are bootstrapped to zeros before Gold
publish.
`load_sources_registry()` rejects unknown vendors, malformed canonical ids,
non-Q14 curve tenors, and duplicate keys.

See [`docs/data-architecture.md`](../docs/data-architecture.md) and
[`dbt/README.md`](dbt/README.md).
