from riskai_data.curves import bootstrap_annual_zeros, treasury_zero_from_dgs


def test_bootstrap_zero_differs_from_par_on_upward_curve() -> None:
    par = {year: 0.03 + 0.001 * year for year in range(1, 31)}
    zeros = bootstrap_annual_zeros(par)
    assert zeros[10] != par[10]
    assert zeros[10] > par[10]


def test_treasury_zero_from_dgs_differs_from_par_10y() -> None:
    par_pct = {
        "DGS1MO": 3.70,
        "DGS3MO": 3.75,
        "DGS6MO": 3.80,
        "DGS1": 3.85,
        "DGS2": 3.90,
        "DGS3": 3.95,
        "DGS5": 4.05,
        "DGS7": 4.15,
        "DGS10": 4.25,
        "DGS20": 4.45,
        "DGS30": 4.55,
    }
    zero_10y = treasury_zero_from_dgs(par_pct, "10Y")
    assert zero_10y != par_pct["DGS10"] / 100.0
    assert treasury_zero_from_dgs(par_pct, "1M") == par_pct["DGS1MO"] / 100.0
