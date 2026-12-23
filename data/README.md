# RiskAI data platform

Python 3.12+ package (`uv`) for vendor extract, the declarative
`sources.yaml` registry, and Dagster orchestration. Bronze tables live in
Postgres/TimescaleDB (`db/bronze.sql`); this package does not change the
OCaml `v_*` read contract.

Vendor extractors for FRED, ECB, and Databento land in follow-on work. This
scaffold provides the thin `Extractor` protocol, registry validation, and a
Dagster location that loads without a running database.

## Setup

```bash
# from the repo root
make data-sync          # uv sync in data/
make data-test          # ruff check + pytest
make dagster-dev        # Dagster UI on http://127.0.0.1:3000
```

Equivalent commands from `data/`:

```bash
uv sync
uv run ruff check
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
`postgres_contract_ping` after the database is up.

## Registry

`sources.yaml` maps vendor ids onto canonical ids (`GOV:US:USD` + tenor,
`SWAP:EUR`, `FX:USD`, instrument tickers, macro `series_id`s).
`load_sources_registry()` rejects unknown vendors, malformed canonical ids,
non-Q14 curve tenors, and duplicate keys.

See [`docs/data-architecture.md`](../docs/data-architecture.md).
