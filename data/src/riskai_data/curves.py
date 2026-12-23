"""US Treasury par-to-zero bootstrap used by tests and fixture checks.

FRED DGS* quotes are semi-annual bond-equivalent par yields. The OCaml engine
discounts with ``exp(-z * t)``, so Gold stores continuously compounded zeros,
matching ECB ``SR_*`` spot rates.

Short bills (1M, 3M, 6M) convert from bond-equivalent yield ``y`` with
``z = 2 * ln(1 + y/2)``. Coupon maturities from 1Y to 30Y are bootstrapped on
a semi-annual grid with coupon ``y/2``, then ``z = -ln(DF) / t``.
"""

from __future__ import annotations

import math

TENOR_YEARS = {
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
}
DGS_TENOR_YEARS = {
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


def bond_equivalent_to_continuous(par_rate: float) -> float:
    """Convert a semi-annual bond-equivalent yield to a continuous zero rate."""
    return 2.0 * math.log(1.0 + par_rate / 2.0)


def bootstrap_semiannual_zeros(
    par_by_period: dict[int, float], df_half_year: float
) -> dict[int, float]:
    """Bootstrap continuous zeros on a semi-annual grid.

    ``par_by_period[k]`` is the decimal par yield at maturity ``k * 0.5`` years.
    Period 1 (6M) uses the bill discount factor. Later periods solve the
    semi-annual par-bond equation and convert ``z = -ln(DF) / t``.
    """
    if df_half_year <= 0:
        raise ValueError("non-positive discount factor at 0.5Y")
    zeros: dict[int, float] = {1: -math.log(df_half_year) / 0.5}
    running_df = df_half_year
    for period in range(2, 61):
        tenor = period * 0.5
        coupon = par_by_period[period] / 2.0
        df = (1.0 - coupon * running_df) / (1.0 + coupon)
        if df <= 0:
            raise ValueError(f"non-positive discount factor at {tenor}Y")
        running_df += df
        zeros[period] = -math.log(df) / tenor
    return zeros


def treasury_zero_from_dgs(par_pct: dict[str, float], tenor: str) -> float:
    """Return the continuous decimal zero for a Q14 tenor from DGS par quotes."""
    knots = [
        (years, par_pct[series_id] / 100.0)
        for series_id, years in DGS_TENOR_YEARS.items()
        if series_id in par_pct
    ]
    tenor_years = TENOR_YEARS[tenor]
    if tenor_years <= 0.5:
        return bond_equivalent_to_continuous(interpolate_par(tenor_years, knots))
    par_6m = interpolate_par(0.5, knots)
    df_half = 1.0 / (1.0 + par_6m / 2.0)
    par_by_period = {
        period: interpolate_par(period * 0.5, knots) for period in range(1, 61)
    }
    zeros = bootstrap_semiannual_zeros(par_by_period, df_half)
    period = int(round(tenor_years / 0.5))
    return zeros[period]
