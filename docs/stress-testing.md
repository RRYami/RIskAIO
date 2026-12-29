# Macro stress testing — operations & governance (P7)

Companion to the agreed plan (D1–D8) and the panel contract
(`docs/stress-panel-contract.md`). Implemented phases ST1–ST6; this page is the
runbook for hierarchy changes, flags, and known limitations.

## Hierarchy changes (governed, versioned)

1. Insert a new `hierarchy_version` row (`H2`, `H3`, …) with the ordered
   factor list — never update a published version.
2. If the change adds factors, add `factor_definition`/`factor_membership`
   rows first (spec version `v2`+ for changed specs; hash in `spec_hash`).
3. Refit on the full history under the new hierarchy and **restate betas**:
   beta series are only comparable within one hierarchy version.
4. Annotate the change point in `factor_model_run.diagnostics`
   (`change_log` on the hierarchy row). Target cadence: quarterly at most,
   event-driven preferred. Portfolio composition never reorders the
   hierarchy — it enters only through targets/exposures.

## Reading the diagnostics

- **`v_j < 0.10`** (`mostly_explained`): the factor's residual after
  higher-priority factors carries <10% of its variance; its beta is noisy
  and heavily shrunk. Treat stress contributions attributed to it with care.
- **Beta churn** (`Stress_validation.beta_churn`): `|beta_new - beta_old| / SE`.
  Ratios ≫ 1 (say > 3) mean the estimate moved more than sampling noise —
  investigate regime change before trusting either fit.
- **Lambda trajectory**: rising CV-selected λ over successive monthly fits
  signals a deteriorating/noisier factor set (early warning, not an error).
- **Window backtest** (`dev stress-validate`): walk-forward 20d cumulative
  prediction errors per target. Large RMSE vs the target's own 20d move
  scale means the beta model is not carrying signal for that target.
- **Factor benchmarks**: LEVEL factors should correlate strongly (>0.9) with
  the tenor-mean diff; SLOPE/CURV are contrasts and are *expected* to
  correlate weakly with it — that row is a construction smoke check, not a
  pass/fail for slope/curvature. Single-constituent factors correlate 1.0
  by construction.

## Statistical caveats

- Per-window refits in `window_backtest` use only data before each origin, so
  the beta map itself is leak-free. `lambda` still comes from full-sample CV,
  and `Curve_pc` PCA loadings are fitted on the full history in
  `Factors.build_panel`. Read the window errors as a walk-forward check of
  that beta map.
- `window_backtest` drops the intercept: `predict_pnl` is `β · dx` without
  `mean_y * window_days`, matching stress P&L. Target drift therefore shows
  up in `bias`.
- `beta_churn` scales `|Δβ|` by an OLS-style `se_orig` that ignores ridge
  shrinkage. `dev stress-validate` compares nested half vs full samples, so
  a ratio `> 3` is a rule of thumb for investigation, not a formal
  hypothesis test.
- For any `Curve_pc` row, RMS deviation compares a PCA score with the
  tenor-mean diff. Those series live on different scales, so only the
  correlation is meaningful.

## Scenario semantics worth remembering

- S1 shocks are in **original factor units** (decimal returns/diffs, vol in
  points), or may be supplied in an explicit wire unit and normalised to
  decimal before completion (see the unit table below). Unspecified factors
  get conditional-mean completion through the hierarchy — a scenario that
  shocks only `EQ_WORLD` implicitly moves rates, credit, vol, etc. by their
  historical regressions. To override, shock the factor explicitly (its
  specified value then reproduces exactly).
- Equity, ETF and fund positions are treated as **excess returns**
  (`S = S0 × exp(log_shock)`, no risk-free/dividend carry over the horizon);
  `EQ_*`, `FX_*_BASKET` and `CMD_OIL` panel factors use log returns, so a
  −20% level move is `ln(0.8) = −0.22314` and a macro shock is a log shock
  directly.
- All stress repricing uses a **1-day horizon by default** (`horizon_days = 1`
  for hypothetical scenarios and historical windows, and
  `worst_window_horizon_days = 1` for worst-window stress; macro scenarios also
  default to `horizon_days = 1`). Set the corresponding field to a larger value
  for multi-day ageing, or to `0` for instantaneous repricing where config
  validation allows it (the horizons must be `>= 0`; macro scenario horizons
  remain `>= 1`). Aged valuation is passed straight to `Pricing.values`, the
  same ADR-014 path used by VaR.
- S2 historical windows are **inclusive at both ends** of the factor panel's
  return dates (`start <= return_date <= end`), summing daily changes over the
  window (linear aggregation, consistent with the beta model). A window whose
  `start` equals a return date includes that day's return.
- Worst-window labels use return end dates: `wp = worst_window_days` returns
  are labelled ending at `dates.(worst + wp - 1)`. The reported start is
  `dates.(worst - 1)` with `start_basis = "previous_observation"` when
  `worst > 0`; when `worst = 0` there is no earlier observation in the panel,
  so the start is `dates.(0)` with
  `start_basis = "first_return_end_date"`.
- Repriced P&L is authoritative; `beta_pnl` is the linear cross-check. A
  large gap between them indicates nonlinearity (options, convexity) or
  residual/idiosyncratic moves the beta model cannot see.

## Shock unit registry

Macro hypothetical shocks accept the following unit aliases; output is
normalised to decimal factor units (`unit = "decimal"`). Unknown units are a
loud `Stress_error` naming the unit and listing accepted units.

| Unit family | Accepted aliases | Conversion | Factor family |
|---|---|---|---|
| Native | `decimal`, `log_return`, `diff`, `factor_units` | unchanged | any (including unknown prefix) |
| Simple return | `simple_return` | unchanged for Simple/diff factors; `log1p(value)` for `Log_return` factors | any |
| Basis points (diff) | `bp_diff`, `bp` | value / 10,000 | `Diff_factor` only |
| Percent (return) | `pct`, `pct_change` | value / 100 for Simple factors; `log1p(value / 100)` for `Log_return` factors | `Return_factor` only |
| Vol points | `vol_pts`, `points` | unchanged (points) | `Vol_factor` only |

Factor family and return convention come from the supplied
`Factors.factor_spec` when present, falling back to `Factors.mvp_specs` by
factor id otherwise (`family = "vol"` → vol; `ret_type = Diff` or family
`rates`/`credit` → diff; otherwise return). If no spec matches, the family
falls back to the factor id prefix (`VOL_` → vol, `RATE_`/`CRED_` → diff,
`EQ_`/`FX_`/`CMD_` → return). A non-native unit on an unknown prefix or
mismatched family is rejected with `Stress_error`. `log_return` is always
passed through unchanged, and `pct`/`pct_change`/`simple_return` on
`Log_return` factors (notably `EQ_*`, `FX_*_BASKET`, `CMD_OIL`) are converted
with `log1p` so `-20 pct` becomes `ln(0.8) = -0.22314`.

## Known limitations (v1)

- **Synthetic-first data (D3):** all validation so far uses the synthetic
  panel + mini fixture with unrelated generators; beta magnitudes on that
  smoke are noise fits. Real-data sign-off waits for the database service
  vintages (adjusted series, global indices, curves, spreads, vol, futures).
- **No auto portfolio target** in `macro_fit` (needs per-day repricing);
  `beta_pnl` rows appear only when a caller appends a Portfolio target.
- **Uniform vol shift:** `VOL_EQ_VIX` points apply equally to every option
  underlying (points/100). Per-underlying vol betas are future work.
- **Credit uses two legs, curve-level only** (D8): corporate bonds discount
  on their own `ISSUER:`/`RATING:` curve, so macro stress splits the move into
  (1) a rates leg — the benchmark curve's tenor changes (resolved via
  `Curve_policy.Corp_credit_benchmark`: configured ICE BofA `BAMLC...` curve
  when present, else the risk-free proxy) mapped onto `IR:<credit_curve>:<tenor>`
  — and (2) a residual spread leg — `Δ(z_credit − z_benchmark)` sent to
  `spread_shift` on the credit curve. Together they move the curve by
  `Δz_credit` with no double counting. Benchmark tenor targets not in the
  book's curves feed only the credit curve's IR factors and are not emitted
  as `IR:<benchmark>:*`; a benchmark that is a book curve keeps its own IR
  shocks. There are no per-bond residual shocks, no CDS/single-name event
  channel, and no commodity curve instruments (commodity futures stress
  through their priced underlying).
- **PG persistence is best-effort and untested against a live server** in
  this environment; tables are created by `db/stress.sql` (canonical) or the
  embedded subset in `lib/api/pg.ml`. The JSONB payload remains the source
  of truth for reads.
- **Elastic net deferred** (D6 optional P3b); reverse stress (S3) deferred.

## Validation commands

```bash
make stress-panel   # regenerate synthetic panel (seed 42)
dev.exe stress-fit --fixture fixtures/mini-v1 --panel fixtures/stress-synthetic-v1
dev.exe stress-validate --fixture fixtures/mini-v1 --panel fixtures/stress-synthetic-v1
make test           # suites: stress-panel/factors/orthogonalize/stress-model/stress-scenarios
```
