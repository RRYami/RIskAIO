# RiskAI dbt project

Bronze (`raw.*`) → Gold transforms and contract tests for the Postgres /
TimescaleDB market-data store. Gold publishes into the existing
`market_*` tables from `db/schema.sql`; the `v_*` views stay the OCaml
read contract.

## Layout

| Path | Role |
|---|---|
| `models/staging/` | Latest-vintage Bronze casts and the `sources.yaml` map |
| `models/intermediate/` | Canonical curve knots, FX quotes, and prices |
| `models/marts/` | Gold `market_prices`, `market_fx`, `market_curves`. Snapshot tables `market_vols`, `market_spreads`, and `market_dividends` stay unpublished until real sources exist. |
| `macros/gold_contract.sql` | Truncate+insert into migrated contract tables (no DROP) |
| `tests/` | Q14 grid, non-null FX, primary keys, NUMERIC types |
| `seeds/` | `sources_map.csv` (from `data/sources.yaml`) and Q14 tenors |

ECB `YC.*.SR_*` quotes are spot/zero rates in percent; Gold stores decimal
zeros under the true curve ids `GOV:EA_AAA:EUR` (`G_N_C`) and `GOV:EA:EUR`
(`G_N_A`). FRED `DGS*` quotes are semi-annual bond-equivalent Treasury par
yields. Gold converts short bills with `z = 2 ln(1 + y/2)`, bootstraps
coupon maturities on a semi-annual grid, and stores continuously compounded
zeros `z = -ln(DF)/t` so the engine can discount with `exp(-z t)`. Par
values are never written through as `zero_rate`. Vendor FX quotes are
foreign units per 1 EUR; Gold stores `rate_to_eur` (EUR per 1 unit) with
NUMERIC arithmetic. Missing Q14 tenors are filled by linear interpolation
on zeros, flat outside the observed knots.

## Commands

From `data/` after `uv sync`:

```bash
export DBT_PROFILES_DIR=dbt
uv run dbt parse --project-dir dbt
uv run dbt build --project-dir dbt
```

Dagster materializes the same project through `dagster-dbt`. Apply
`make db-migrate` first so the Gold tables and `v_*` views exist.
Fixture Bronze loads are confined to the test/dev `bronze_gold_fixture_job`.
