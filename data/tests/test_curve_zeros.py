import math

import pytest

from riskai_data.curves import (
    bond_equivalent_to_continuous,
    bootstrap_semiannual_zeros,
    treasury_zero_from_dgs,
)

# Fixture DGS par quotes on 2026-12-22 include a +0.04 percent day shift.
FIXTURE_DGS_PCT = {
    "DGS1MO": 3.74,
    "DGS3MO": 3.79,
    "DGS6MO": 3.84,
    "DGS1": 3.89,
    "DGS2": 3.94,
    "DGS3": 3.99,
    "DGS5": 4.09,
    "DGS7": 4.19,
    "DGS10": 4.29,
    "DGS20": 4.49,
    "DGS30": 4.59,
}


def test_short_bill_converts_bond_equivalent_to_continuous() -> None:
    par = FIXTURE_DGS_PCT["DGS1MO"] / 100.0
    expected = 2.0 * math.log(1.0 + par / 2.0)
    assert treasury_zero_from_dgs(FIXTURE_DGS_PCT, "1M") == pytest.approx(expected)
    assert treasury_zero_from_dgs(FIXTURE_DGS_PCT, "1M") != pytest.approx(par)


def test_fixture_continuous_zeros_match_pinned_values() -> None:
    # Continuously compounded zeros bootstrapped from the 2026-12-22 fixture.
    assert treasury_zero_from_dgs(FIXTURE_DGS_PCT, "1M") == pytest.approx(0.03705461, abs=1e-4)
    assert treasury_zero_from_dgs(FIXTURE_DGS_PCT, "6M") == pytest.approx(0.03803601, abs=1e-4)
    assert treasury_zero_from_dgs(FIXTURE_DGS_PCT, "10Y") == pytest.approx(0.04274844, abs=1e-4)
    assert treasury_zero_from_dgs(FIXTURE_DGS_PCT, "30Y") == pytest.approx(0.04670527, abs=1e-4)


def test_bootstrap_rejects_non_positive_discount_factor() -> None:
    par = {period: 0.04 for period in range(1, 61)}
    with pytest.raises(ValueError, match="non-positive discount factor"):
        bootstrap_semiannual_zeros(par, df_half_year=0.0)


def test_continuous_zero_differs_from_par_on_upward_curve() -> None:
    zero_10y = treasury_zero_from_dgs(FIXTURE_DGS_PCT, "10Y")
    assert zero_10y != pytest.approx(FIXTURE_DGS_PCT["DGS10"] / 100.0)
    assert bond_equivalent_to_continuous(0.04) < 0.04
