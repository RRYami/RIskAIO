# Data architecture

Agreed target for market-data ingestion and storage in the `RIskAIO` monorepo.
The OCaml engine already consumes a frozen Postgres read contract
(`db/schema.sql`, `db/stress.sql`). This document places a Python data
platform behind that contract.

It supersedes the earlier D7 note that raw/normalized series live in a
separate DuckDB/Parquet store. Daily granularity — OHLCV bars, curves, FX,
and macro series — fits in one Postgres + TimescaleDB instance. The
file-level stress-panel vintage format in `docs/stress-panel-contract.md`
remains the CSV export/test boundary; production reads go through the
`v_*` views.

## 1. Two services, one database

Python data platform (`data/`) and OCaml risk engine/API (`lib/`, `bin/`)
run as separate processes, decoupled through the shared Postgres contract.

```text
 vendors (FRED, ECB, Databento, …)
              │
              ▼
     Python data platform          OCaml engine / API worker
     data/  (Dagster + dbt)        lib/, bin/api.exe
              │                              │
              │  writes Bronze/Gold          │  SELECT v_*  (read-only)
              │                              │  INSERT run/model artifacts
              ▼                              ▼
              └──────── Postgres + TimescaleDB ────────┘
```

| Process | Owns |
|---|---|
| Data platform | Vendor extract, Bronze `raw.*`, Gold tables, `v_*` views, `factor_observations` |
| OCaml engine | Valuation, risk, stress math; in-memory bundles only (ADR-007 purity) |
| API worker (`lib/api`, `lib/db`) | `SELECT` on contract views; writes `risk_runs`, `factor_model_run`, `factor_beta`, `factor_diagnostics` |

ADR-007: `lib/core` and `lib/engine` stay free of a database driver.
`lib/db` maps view tuples to `Marketdata.bundle` and has no driver of its
own. The worker `SELECT`s the views and passes rows in.

### Read contract (unchanged)

The worker reads these views. Column names and types mirror the JSON
fixture bridge (`fixtures/mini-v1/marketdata.json`).

| View | Backing table | Notes |
|---|---|---|
| `v_prices` | `market_prices` | `close` is `NUMERIC`, selected `::text` |
| `v_fx` | `market_fx` | `rate_to_eur` is `NUMERIC`, selected `::text`; EUR per 1 unit of currency |
| `v_curves` | `market_curves` | Full Q14 grid per `(date, curve_id)`; `Risk_db.check_curve_grid` enforces it |
| `v_vols` | `market_vols` | `atm_vol_30d` `DOUBLE PRECISION` |
| `v_spreads` | `market_spreads` | `spread` `DOUBLE PRECISION` |
| `v_dividends` | `market_dividends` | As-of snapshot; `dividend_yield` `DOUBLE PRECISION` |
| `v_factor_observations` | `factor_observations` | Built factors, long format; keyed by `data_vintage` |

Money stays exact at the SQL boundary: `NUMERIC` columns are selected as
`::text` and parsed with `Money.decimal_of_string`. Zero rates, vols,
spreads, and dividend yields stay `DOUBLE PRECISION`, matching the
engine's float64 core.

Curve ids (single table): `GOV:<COUNTRY>:<CCY>` (including Gold EA proxies
`GOV:EA:EUR`, `GOV:EA_AAA:EUR`), `ISSUER:<issuer>:<CCY>`,
`RATING:<rating>:<CCY>`, and legacy `SWAP:<CCY>`. Curve resolution policy CP1:
gov bonds fall back to `GOV:EA:EUR`/`GOV:US:USD`; derivatives try
`SWAP:<ccy>` → bare `<ccy>` → `GOV:EA_AAA:EUR`/`GOV:EA:EUR` (EUR) or
`GOV:US:USD` (USD). Never alias `G_N_A` as `SWAP:EUR`/`GOV:DE:EUR`, and never
write par yields as zero rates. Q14 tenors:
`1M 3M 6M 1Y 2Y 3Y 5Y 7Y 10Y 15Y 20Y 30Y`.

### Write ownership

| Writer | Tables |
|---|---|
| Data platform | `raw.*`, Gold market tables, `factor_observations` |
| API worker | `risk_runs` (`db/runs.sql`); stress artifacts in `db/stress.sql` (`factor_model_run`, `factor_beta`, `factor_diagnostics`, and insert-only registry rows) |

Published hierarchy, scenario, and factor-spec rows are insert-only: a
change is a new version, never an `UPDATE`.

## 2. Storage: Postgres + TimescaleDB

One instance holds Bronze history, Gold contract tables, factor cache,
registries, and run artifacts.

| Kind | Objects | Storage |
|---|---|---|
| Time series | `raw.*`, `market_prices`, `market_curves`, `factor_observations` | TimescaleDB hypertables + compression |
| Daily FX and snapshots | `market_fx`, `market_vols`, `market_spreads`, `market_dividends` | Standard Postgres tables (FX is daily and may move to a hypertable later) |
| Registries and run artifacts | factor/scenario registries, `risk_runs` (JSONB payload), `factor_model_run` | Standard Postgres tables |

Daily bars, curves, FX, and FRED/ECB macro series live in this one
instance. Compression on hypertables keeps multi-year vintages cheap;
registries and JSONB run documents stay ordinary Postgres.

## 3. ELT: Bronze → Gold, vintage-safe

### Bronze (`raw.*`)

Append-only, source-shaped tables. Every row is stamped with:

- `ingested_at` — wall-clock load time
- `source` — vendor / dataset id
- `data_vintage` — the vintage label used downstream

Loads append. FRED and ECB revisions land as new rows under a new
`data_vintage`, preserving the panel a prior stress fit used.
`data_vintage` is the same key already used on `factor_observations`
and `factor_model_run` in `db/stress.sql`.

### Gold (`public` / `gold.*`)

Canonical normalized tables that back the `v_*` views:

- Preserve exact `NUMERIC` precision on money and FX (`close`,
  `rate_to_eur`).
- Emit the full Q14 curve grid for every `(date, curve_id)` the engine
  will see. A missing tenor fails `check_curve_grid`; Gold publishes
  complete grids only.
- Map vendor identifiers onto internal ids (`GOV:US:USD`, instrument
  ids, `series_id` matching `^[A-Z0-9:_-]+$`).

Layer mapping (from the factor design notes):

| Layer | Store | Role |
|---|---|---|
| A | Bronze `raw.*` | As-fetched, vintage-stamped |
| B | Gold market tables + `v_*` | Normalized panel the engine reads |
| C | `factor_observations` | Recomputable factor cache keyed by spec + `data_vintage` |

## 4. Orchestration and transformation

**Dagster** owns asset-centric orchestration: daily partitions, backfills,
and freshness monitoring. A vendor extract, a Bronze load, and a Gold
publish are assets with explicit dependencies.

**dbt Core** owns Bronze → Gold SQL and data-quality tests, including:

- Q14 curve-grid completeness per `(date, curve_id)`
- Non-null FX (`rate_to_eur`) on every published `(date, currency)`
- Duplicate keys and freshness against the expected session calendar

A failed dbt test blocks Gold publish. The engine still fails loudly
on a bad grid or missing market data; the platform keeps that data
off the views.

## 5. Source connector pattern

Each vendor is a thin Python extractor plus declarative mapping:

```text
data/
  sources.yaml          # vendor ticker / series id → canonical id
  extractors/
    fred.py
    ecb.py
    databento.py        # daily OHLCV
```

`sources.yaml` maps, for example, FRED `DGS10` → curve `GOV:US:USD`,
tenor `10Y`. Extractors write Bronze only. dbt staging models rename,
cast, and join onto Gold.

Adding a source requires:

1. A small extractor module
2. Registry entries in `sources.yaml`
3. A dbt staging model

Gold tables, `v_*` views, and the OCaml read path stay unchanged.

## 6. Monorepo layout and CI

Target layout (engine tree unchanged):

```text
data/                 uv Python package: Dagster definitions, extractors,
                      sources.yaml
data/dbt/             dbt Core models and tests (Bronze → Gold)
db/                   shared Postgres/TimescaleDB migrations
                      (schema.sql, runs.sql, stress.sql, bronze.sql,
                      timescale.sql)
docker-compose.yml    local TimescaleDB stack
lib/, bin/            OCaml engine and API worker
```

`db/` remains the shared migration home. The data platform applies
Bronze/Gold DDL; the API worker continues to apply `runs.sql` /
`stress.sql` (canonical text; `Risk_api.Pg.stress_ddl` stays in sync).

GitHub Actions is path-filtered so the two pipelines run independently:

| Paths | Job |
|---|---|
| `lib/`, `bin/`, `test/`, `db/`, OCaml CI files | Existing OCaml 5.3 build + unit tests |
| `data/`, `data/dbt/`, `db/`, `docker-compose.yml` | Python / dbt checks |

Pushes to `main` run both jobs. Docs-only pull requests skip both language
jobs; a final `CI` gate reports success so required checks do not stick
pending. Docs-only changes under `docs/` skip local language toolchains.

## 7. Local database quickstart

Copy optional credentials, start TimescaleDB, and apply migrations:

```bash
cp .env.example .env          # optional; compose defaults match this file
docker compose up -d          # first boot applies db/*.sql
make db-migrate               # re-apply; every statement is idempotent
```

Default URL: `postgresql://riskai:riskai@127.0.0.1:5432/riskai`.
`make db-reset` drops the named volume and migrates a fresh instance.
Migration order is `schema.sql`, `runs.sql`, `stress.sql`, `portfolios.sql`,
`bronze.sql`, `timescale.sql` (`db/migrate.sh`). `make db-seed-demo` seeds the
Demo entity/portfolio, fixture market data and persisted factor inputs.
Details: [`db/README.md`](../db/README.md).

## 8. Local data-platform commands

```bash
make data-sync       # uv sync in data/
make data-test       # ruff, sqlfluff, dbt parse, pytest, dagster definitions validate
make dagster-dev     # Dagster UI at http://127.0.0.1:3000
```

`data/sources.yaml` maps vendor series onto canonical ids. The loader
(`riskai_data.registry.load_sources_registry`) checks curve-id shape, Q14
tenors, vendor names, and duplicate keys. Extractors implement the thin
`Extractor.fetch(...)` protocol and stamp Bronze `source`, `data_vintage`,
and `ingested_at`. dbt Core in `data/dbt/` publishes Gold tables and runs
contract tests. Details: [`data/README.md`](../data/README.md) and
[`data/dbt/README.md`](../data/dbt/README.md).

## Out of scope for this document

- Live vendor extractors (follow-on PRs)
- Changing `v_*` column contracts or Q14 tenors
- Tick / intraday storage
- Replacing the JSON fixture bridge used by tests and `make parity`
