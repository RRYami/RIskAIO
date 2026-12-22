# Stress panel contract v1 (RiskAI ⇄ database service)

Status: **stub frozen locally 2026-12-22, synthetic-first** (agreed plan D3 in
`~/.opencode/plan/riskai-stress-testing-plan.md`). Real series are supplied later by the
separate `database` service (DuckDB ELT, `~/Desktop/Database`); until then the RiskAI
synthetic generator (`python/gen_stress_panel.py`) emits exactly this format and all
development targets it. A real vintage swaps in behind the same loader unchanged.

## Export layout

Immutable vintage directories, never overwritten; a new vintage is a new directory:

```
panel-v1/<vintage>/
  series_panel.csv    date,series_id,value,currency,unit
  series_meta.csv     series_id,name,family,currency,unit,freq,adjustment,source,quote_convention
  manifest.json       contract_version, vintage, date_range, counts, per-file sha256+rows
```

## Rules

- `date` ISO `YYYY-MM-DD`; `value` dot-decimal, finite; one row per `(date, series_id)`,
  no duplicates; rows sorted by date then series_id. An absent row means "no observation"
  (no `NaN` strings). Calendar policy (union+ffill vs intersection) is per factor spec,
  applied by the loader — the export itself carries each series' own trading dates only.
- `series_id` matches `^[A-Z0-9:_-]+$`. Curve tenors are ordinary series
  (`YLD:USD:2Y`); nothing else is structural.
- `unit` examples: `index_level`, `price`, `yield` (decimal), `spread` (decimal),
  `vol_pct` (points), `fx_rate`.
- FX convention matches the existing RiskAI bundle: **value = EUR per 1 unit of currency**
  (`rate_to_eur`), recorded in `quote_convention`.
- `adjustment ∈ {total_return, split_adjusted, unadjusted, synthetic}`. Return-based
  factors require the first two; `unadjusted` equity series must be flagged as such
  (split/dividend jumps poison returns — the current Databento `ohlcv_1d` is unadjusted).
- `manifest.json` hashes are producer-side integrity (checked by the generator/exporter,
  cf. `python/export_fixtures.py` verify); the OCaml loader validates
  `contract_version = 1` and the structural rules above.

## MVP series requested from the database service

Index levels (US, Europe, Japan + world constituents) · FX spot (USD, GBP, JPY vs EUR) ·
yield curves USD/EUR/GBP/JPY at ~5 tenors each · IG/HY spread anchors (USD, EUR) ·
VIX (+VIX3M later) · oil futures. History as deep as available (≥500 trading days target).

Later phases: FX forwards/PPP, swaption & FX vol, further commodity futures,
fundamentals + market cap + classifications (style factors, cap weights).

## Open questions for the database agent

1. Adjusted closes: adjusted dataset or computed adjustment factors?
2. Non-US coverage beyond `EQUS.SUMMARY` (Databento other datasets / other vendors); index levels?
3. Free public sources acceptable for rates/spreads/vol (FRED: `VIXCLS`, ICE BofA OAS,
   Treasury yields, oil; ECB euro curves)?
4. Index market caps for cap-weighted composites, or equal-weight to start?
5. DuckDB `COPY … TO csv` per vintage acceptable as the export mechanism?
