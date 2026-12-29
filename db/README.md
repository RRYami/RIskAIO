# Database migrations

Shared Postgres + TimescaleDB DDL for the RiskAI engine contract and the
Bronze data platform.

| File | Role |
|---|---|
| `schema.sql` | Gold market tables and `v_prices` / `v_fx` / `v_curves` / `v_vols` / `v_spreads` / `v_dividends` |
| `runs.sql` | `risk_runs` JSONB archive |
| `stress.sql` | Factor/model registry, `factor_observations`, `v_factor_observations` |
| `portfolios.sql` | Entities, portfolios, share classes, positions, instruments; links `risk_runs` to entity/portfolio |
| `bronze.sql` | Append-only `raw.*` vendor tables |
| `timescale.sql` | Hypertables + compression for Bronze and Gold time series |
| `migrate.sh` | Applies the files above in that order; safe to re-run |

`schema.sql`, `runs.sql`, and `stress.sql` are the frozen read/write
contract. Do not edit them to add Timescale options; `timescale.sql`
converts the time-series tables after they exist. `portfolios.sql` is additive
and idempotent, and runs after `runs.sql` because it adds composite
constraints and indexes to `risk_runs`.

## Local quickstart

```bash
cp .env.example .env          # optional; compose has the same defaults
docker compose up -d          # TimescaleDB; first boot runs migrate.sh
make db-migrate               # re-apply migrations (idempotent)
make db-seed-demo             # idempotent Demo entity/portfolio + fixture market/factor data
```

Connect with
`postgresql://riskai:riskai@127.0.0.1:5432/riskai` (override via `.env`).

```bash
make db-reset                 # wipe the volume and migrate from scratch
make db-down                  # stop the container, keep the volume
```

See [`docs/data-architecture.md`](../docs/data-architecture.md) for the
Bronze → Gold layout and the `v_*` read contract.
