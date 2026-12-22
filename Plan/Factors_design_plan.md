# Risk Factor Library — Candidate Factor Set (~58 factors)

> Purpose: candidate factor catalog for a stress-testing library.
> This is a **menu of candidates**, not a shock vector. Raw factors are collinear;
> the shock hierarchy (§2) and orthogonalization (§4) define the effective shockable set.

---

## 0. Design Principles

1. **One engine, many configs.** Every factor is built by the same primitive
   (weighted return aggregation) driven by a declarative spec. Adding a factor = config edit, not code.
2. **Observable vs. derived.** Observable factors are weighted baskets of market series.
   Derived factors are extracted (PCA / Kalman / long-short scoring) because the true driver is not directly fetchable.
3. **Decompose along dimensions where correlation changes** (region, tenor, rating, style), not by data availability.
4. **Shock the orthogonal residuals, not the raw returns.** See §2 and §4.
5. **Every factor needs a stated transmission mechanism to the portfolio.** No mechanism → it is a data series, not a risk factor.

---

## 1. Core Engine: Weighted Return Aggregation

For constituent prices `P_i,t` (converted to a common currency) and weights `w_i,t` (Σw = 1):

```
r_i,t        = P_i,t / P_i,t-1 - 1              (simple return; or log return)
r_comp,t     = Σ_i w_i,t * r_i,t
I_t          = I_0 * Π_s (1 + r_comp,s)         (base 100 level)
```

Optional standardized (risk-factor) output:

```
z_i,t        = (r_i,t - μ_i) / σ_i
F_t          = Σ_i w_i * z_i,t                  (dimensionless factor)
```

Conventions to fix per factor: return type (simple/log/diff), weight scheme
(static / market-cap / equal / custom), rebalance frequency, currency, calendar policy
(union+ffill vs intersection), z-score on/off, publication lag.

---

## 2. Shock Hierarchy (Priority Order)

Order is a **modeling choice** informed by scenario narrative + portfolio exposure,
implemented mathematically via **stepwise orthogonalization**. Mathematics tells you how
to orthogonalize given an order; judgment tells you who comes first.

| Position | Layer | Shock treatment | Rationale |
|---|---|---|---|
| 1 (primary) | World market / broad market factor | Direct shock value | Widest transmission; defines scenario |
| 2 (primary) | FX (base-currency relevant) | Direct or joint with world | Translation effect on cross-border exposure |
| 3 (secondary) | Regional market | Conditional on primary (β + residual) | Regional contagion / differentiation |
| 4 (secondary) | Local market | Conditional on regional | Country-specific risk |
| 5 (secondary) | Rates level / slope / curvature | Conditional or direct if scenario is rate-driven | Valuation transmission |
| 6 (secondary) | Credit spreads | Conditional on rates + market | Credit risk premium transmission |
| 7 (residual) | Style / sector | Residual or beta-mapped | Idiosyncratic within-portfolio risk |

**Elevation rule:** promote a layer to primary if (a) the scenario narrative is centered on it,
(b) it is the portfolio's largest risk contributor, or (c) its correlation with other factors is
unstable under stress. Document the chosen order — it determines attribution.

---

## 3. Factor Catalog

Columns: **Factor ID** | **Construction logic** | **Data needed** | **Freq** | **Notes / source basis**

### 3.1 Equity — 23 factors

#### Market hierarchy (9)

| Factor ID | Construction | Data needed | Freq | Notes |
|---|---|---|---|---|
| EQ_WORLD | Cap-weighted composite of country markets | Constituent prices, free-float mkt cap, country classification, FX | Daily | World market factor; orthogonalize regions against it |
| EQ_EUROPE | Regional cap-weighted composite | Same + region mapping | Daily | Regional residual after world |
| EQ_ASIA_EX_JP | Regional composite | Same + region mapping | Daily | Regional residual after world |
| EQ_LATAM | Regional composite | Same + region mapping | Daily | Regional residual after world |
| EQ_MEA | Regional composite | Same + region mapping | Daily | Regional residual after world |
| EQ_US | Local market | Index level or constituents | Daily | Local residual |
| EQ_JP | Local market | Index level or constituents | Daily | Local residual |
| EQ_UK | Local market | Index level or constituents | Daily | Local residual |
| EQ_CN_HK | Local market (China/HK) | Index level or constituents | Daily | Local residual |

#### Style (6)

| Factor ID | Construction | Data needed | Freq | Notes |
|---|---|---|---|---|
| EQ_STYLE_VALUE | Long high B/P, E/P vs low | Stock fundamentals (B/P, E/P), prices | Daily/Monthly | Cross-sectional scoring + weighting |
| EQ_STYLE_MOM | Long winners, short losers (12-1M) | Trailing price history | Daily | Momentum |
| EQ_STYLE_SIZE | Small-cap minus large-cap | Market cap | Daily | Size |
| EQ_STYLE_QUALITY | Composite quality score | ROE, accruals, earnings stability, low leverage | Daily/Monthly | Quality/profitability |
| EQ_STYLE_LOWVOL | Low-vol minus high-vol | Trailing return volatility | Daily | Low volatility |
| EQ_STYLE_LEVERAGE | High-debt minus low-debt | Balance-sheet leverage | Daily/Monthly | Leverage |

> Style factors require a **stock-level panel**, not index levels. This is the
> heaviest data burden in the equity block.

#### Sector (8)

| Factor ID | Construction | Data needed | Freq | Notes |
|---|---|---|---|---|
| EQ_SEC_FIN | Sector cap-weighted composite | GICS/sector classification, prices, mkt cap | Daily | Financials |
| EQ_SEC_ENERGY | Sector composite | Same | Daily | Energy |
| EQ_SEC_TECH | Sector composite | Same | Daily | Technology |
| EQ_SEC_HEALTH | Sector composite | Same | Daily | Healthcare |
| EQ_SEC_INDUSTRIALS | Sector composite | Same | Daily | Industrials |
| EQ_SEC_MATERIALS | Sector composite | Same | Daily | Materials |
| EQ_SEC_CONSUMER | Sector composite | Same | Daily | Consumer (discretionary + staples) |
| EQ_SEC_UTIL_RE | Sector composite | Same | Daily | Utilities + Real Estate |

> 8–10 sector aggregates is the stress-testing sweet spot; finer granularity
> (24+ sub-sectors, 60 industries) adds estimation noise without improving transmission.

### 3.2 Rates — 12 factors (3 factors × 4 currency blocs)

| Factor ID | Construction | Data needed | Freq | Notes |
|---|---|---|---|---|
| RATE_USD_LEVEL | 1st PC of USD curve tenors | Multi-maturity yields (0.25y–15y+) | Daily | Level |
| RATE_USD_SLOPE | Long minus short tenor (e.g. 10Y–2Y) | Same | Daily | Steepness |
| RATE_USD_CURV | Butterfly (2×mid − short − long) | Same | Daily | Curvature |
| RATE_EUR_LEVEL | 1st PC of EUR curve | EUR yields (ECB Svensson params or tenors) | Daily | Level |
| RATE_EUR_SLOPE | Long minus short tenor | Same | Daily | Steepness |
| RATE_EUR_CURV | Butterfly | Same | Daily | Curvature |
| RATE_JPY_LEVEL | 1st PC of JPY curve | JPY yields | Daily | Level |
| RATE_JPY_SLOPE | Long minus short tenor | Same | Daily | Steepness |
| RATE_JPY_CURV | Butterfly | Same | Daily | Curvature |
| RATE_GBP_LEVEL | 1st PC of GBP curve | GBP yields | Daily | Level |
| RATE_GBP_SLOPE | Long minus short tenor | Same | Daily | Steepness |
| RATE_GBP_CURV | Butterfly | Same | Daily | Curvature |

> Source examples: ECB yield curves (daily Svensson params), Fed H.15, national central banks.
> First three PCs typically explain ~96% of curve variation.

### 3.3 Credit — 8 factors

| Factor ID | Construction | Data needed | Freq | Notes |
|---|---|---|---|---|
| CRED_IG | BBB corporate spread (anchor) | Corporate yields by rating, Treasury benchmark | Daily | IG anchor |
| CRED_HY | HY OAS (anchor) | HY yields/spreads | Daily | HY anchor |
| CRED_AAA | IG anchor × β_AAA | Rating-bucketed corporate spreads | Daily | Beta-mapped |
| CRED_AA | IG anchor × β_AA | Same | Daily | Beta-mapped |
| CRED_A | IG anchor × β_A | Same | Daily | Beta-mapped |
| CRED_BB | HY anchor × β_BB | Same | Daily | Beta-mapped |
| CRED_B | HY anchor × β_B | Same | Daily | Beta-mapped |
| CRED_CCC | HY anchor × β_CCC | Same | Daily | Beta-mapped |

> Minimum structure: **2 anchors (IG, HY) + rating betas**. Do not shock all buckets
> independently — they are ~0.85–0.95 correlated (same credit cycle).
> Optional extension: CRED_SOV (EM sovereign spread).

### 3.4 FX — 7 factors

| Factor ID | Construction | Data needed | Freq | Notes |
|---|---|---|---|---|
| FX_CARRY | Long high-yield, short low-yield currencies | Spot + 1M forwards + 2Y yields | Daily | Carry style factor |
| FX_VALUE | Long undervalued (PPP), short overvalued | Spot + PPP rates | Daily/Monthly | Value style factor |
| FX_TS_MOM | Long positive trailing-return currencies | Trailing spot returns | Daily | Time-series momentum |
| FX_CS_MOM | Long relative winners, short losers | Cross-sectional spot returns | Daily | Cross-section momentum |
| FX_USD_BASKET | Broad USD index | USD vs major crosses | Daily | Currency factor layer |
| FX_EUR_BASKET | EUR vs major crosses | EUR crosses | Daily | Currency factor layer |
| FX_EM_BASKET | EM currencies vs USD | EM spot + USD | Daily | Currency factor layer |

> Source examples: WM/Reuters (4pm London), Bloomberg FX, OECD PPP.
> Four style factors typically explain ~28–36% of cross-sectional variance (more dynamically).

### 3.5 Volatility — 4 factors

| Factor ID | Construction | Data needed | Freq | Notes |
|---|---|---|---|---|
| VOL_EQ_VIX | VIX level | VIX index | Daily | Equity implied vol |
| VOL_EQ_TERM | VIX vs VIX3M ratio | VIX, VIX3M (or VIX futures curve) | Daily | Term structure; >1 backwardation = stress |
| VOL_RATES | Swaption implied vol | Swaption vol surface | Daily | Rates implied vol |
| VOL_FX | Major-pair implied vol | FX option implied vol | Daily | FX implied vol |

> Optional: VOL_RISK_PREM = implied vol − realized vol (requires HF realized vol data).

### 3.6 Commodities — 4 factors

| Factor ID | Construction | Data needed | Freq | Notes |
|---|---|---|---|---|
| CMD_OIL | Crude futures curve level | Brent/WTI futures | Daily | Energy |
| CMD_GAS | Natural gas futures curve | NG futures | Daily | Energy |
| CMD_METALS | Industrial + precious composite | Metal futures | Daily | Metals |
| CMD_AGRI | Agricultural composite | Ag futures | Daily | Agriculture |

> Optional enhancement: term structure (contango/backwardation) per commodity.

---

## 4. Collinearity Management

Collinearity is **structural**, not accidental. It lives in:
- Equity hierarchy: world–region–local correlated ~0.80–0.95 (by construction)
- Credit rating buckets: ~0.85–0.95 (same credit cycle)
- Vol factors: ~0.70–0.90 (same vol state)
- Equity styles vs sectors: Value↔Financials, Momentum↔Tech

**Resolution:**
1. Keep the ~58 raw set as a **candidate menu**; never shock it independently.
2. Apply stepwise orthogonalization in the §2 order: each layer = residual after regressing on all higher layers.
3. Check within-layer residual correlation; if > 0.8 (e.g. sectors), collapse via PCA or equal-weight composite before shocking.
4. Shrink the residual covariance matrix (Ledoit-Wolf) — tail covariance is what matters and stress periods are short.
5. Compute VIFs on the raw set to diagnose where to orthogonalize aggressively (credit buckets, equity hierarchy) vs. leave raw (commodities ~ independent).
6. Document the orthogonalization order as a modeling choice — it determines attribution.

**Effective independent shock count is small (typically 3–8 primary shocks); the rest ride on betas and residuals.**

---

## 5. Data Summary

| Factor block | Core data | Frequency | Example sources |
|---|---|---|---|
| Equity market | Constituent prices + free-float mkt cap + classification | Daily | MSCI, FTSE, Bloomberg |
| Equity style | Stock fundamentals + price history | Daily/Monthly | Barra, FactSet |
| Rates | Multi-maturity yields | Daily | ECB, Fed H.15, central banks |
| Credit | Bond quotes + ratings + sector | Daily | ICE BofA, S&P, Bloomberg |
| FX | Spot + forward + yields + PPP | Daily/Monthly | WM/Reuters, OECD |
| Volatility | VIX + VIX3M + swaption/FX vol | Daily | CBOE, Bloomberg |
| Commodities | Futures curves | Daily | World Bank, Bloomberg |

**Data burden concentrates on equity style and credit** (stock-level panels, bond-level quotes + ratings).
Equity market, rates, FX, commodities are driven by index/curve-level data (lower dimensionality).

Data architecture:
- **Layer A** — raw immutable vintage store (as-fetched, with `as_of`/`vintage`).
- **Layer B** — normalized panel (`date × series_id`, wide in memory / long in warehouse).
- **Layer C** — factor cache keyed by `(factor_name, spec_hash, data_vintage)`.
- Membership modeled as an effective-dated table: `factor_id | series_id | weight | valid_from | valid_to`.

---

## 6. Factor Config Schema

```yaml
- name: EQ_WORLD
  family: equity
  constituents: [SPX, SXXP, FTSE, TOPIX, KOSPI, HSI]
  weights: market_cap          # or: equal | custom
  return_type: simple          # simple | log | diff
  rebalance: quarterly         # static | monthly | quarterly
  currency: USD
  calendar: union_ffill        # union_ffill | intersection
  zscore: false
  lag: 0
  shock_layer: 1               # 1 = primary, 2..7 = secondary/residual

- name: RATE_USD_LEVEL
  family: rates
  constituents: [USD_3M, USD_2Y, USD_5Y, USD_10Y, USD_30Y]
  weights: custom
  return_type: diff            # yield change, not return
  rebalance: static
  currency: USD
  calendar: union_ffill
  zscore: true
  lag: 0
  shock_layer: 5
```

---

## 7. Notes for Downstream Use

- Validation per family: equity vs published benchmark (e.g. MSCI ACWI), FX vs DXY,
  rates vs published yield index. Track the deviation before trusting a factor in stress tests.
- 20+ factors are **not orthogonal** — that is expected. Do not conflate
  "composite index" with "orthogonal risk factor". The hierarchy resolves the difference.
- Every factor output should carry lineage: `(spec_hash, data_vintage, constituent_list, weight_snapshot)`.