"""US Treasury par-to-zero bootstrap used by tests and fixture checks.

FRED DGS* quotes are constant-maturity par yields. Gold stores zeros, so the
par curve is interpolated onto annual nodes and bootstrapped with annual
coupon payments. Short DGS tenors below 1Y are treated as zeros.
"""

from __future__ import annotations


def interpolate_par(tenor_years: float, knots: list[tuple[float, float]]) -> float:
    """Linear interpolation on par yields; flat outside the observed knots."""
    ordered = sorted(knots)
    if tenor_years <= ordered[0][0]:
        return ordered[0][1]
    if tenor_years >= ordered[-1][0]:
        return ordered[-1][1]
    for (t0, y0), (t1, y1) in zip(ordered, ordered[1:], strict=False):
        if t0 <= tenor_years <= t1:
            if t1 == t0:
                return y0
            weight = (tenor_years - t0) / (t1 - t0)
            return y0 + (y1 - y0) * weight
    raise ValueError(f"tenor {tenor_years} is outside the par curve")


def bootstrap_annual_zeros(par_by_year: dict[int, float]) -> dict[int, float]:
    """Bootstrap annually compounded zeros from annual par yields."""
    zeros: dict[int, float] = {}
    dfs: dict[int, float] = {}
    running_df = 0.0
    for year in range(1, 31):
        par = par_by_year[year]
        if year == 1:
            df = 1.0 / (1.0 + par)
        else:
            df = (1.0 - par * running_df) / (1.0 + par)
        if df <= 0:
            raise ValueError(f"non-positive discount factor at {year}Y")
        dfs[year] = df
        running_df += df
        zeros[year] = df ** (-1.0 / year) - 1.0
    return zeros


def treasury_zero_from_dgs(par_pct: dict[str, float], tenor: str) -> float:
    """Return the decimal zero for a Q14 tenor from DGS par quotes in percent."""
    tenor_years = {
        "1M": 1.0 / 12.0,
        "3M": 0.25,
        "6M": 0.5,
        "1Y": 1.0,
        "2Y": 2.0,
        "3Y": 3.0,
        "5Y": 5.0,
        "7Y": 7.0,
        "10Y": 10.0,
        "15Y": 15.0,
        "20Y": 20.0,
        "30Y": 30.0,
    }[tenor]
    knots = []
    mapping = {
        "DGS1MO": 1.0 / 12.0,
        "DGS3MO": 0.25,
        "DGS6MO": 0.5,
        "DGS1": 1.0,
        "DGS2": 2.0,
        "DGS3": 3.0,
        "DGS5": 5.0,
        "DGS7": 7.0,
        "DGS10": 10.0,
        "DGS20": 20.0,
        "DGS30": 30.0,
    }
    for series_id, years in mapping.items():
        if series_id in par_pct:
            knots.append((years, par_pct[series_id] / 100.0))
    if tenor_years < 1.0:
        return interpolate_par(tenor_years, knots)
    annual_par = {year: interpolate_par(float(year), knots) for year in range(1, 31)}
    zeros = bootstrap_annual_zeros(annual_par)
    if tenor_years == int(tenor_years):
        return zeros[int(tenor_years)]
    lo = int(tenor_years)
    hi = lo + 1
    weight = tenor_years - lo
    return zeros[lo] + (zeros[hi] - zeros[lo]) * weight
