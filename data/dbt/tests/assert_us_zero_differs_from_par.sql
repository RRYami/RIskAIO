-- Fixture 2026-12-22 GOV:US:USD zeros are continuously compounded and must
-- match the pinned bootstrap values. A pass-through of DGS par yields would
-- miss these levels (fixture 10Y continuous zero is 0.042748, not the 0.0429
-- DGS10 par quote).
select
    z.tenor,
    z.zero_rate,
    expected.zero_rate as expected_zero_rate
from {{ ref('market_curves') }} as z
inner join (
    values
        ('1M', 0.03705461),
        ('6M', 0.03803601),
        ('10Y', 0.04274844),
        ('30Y', 0.04670527)
) as expected (tenor, zero_rate)
    on z.tenor = expected.tenor
where
    z.curve_id = 'GOV:US:USD'
    and z.date = date '2026-12-22'
    and abs(z.zero_rate - expected.zero_rate) > 1e-4
