-- On a non-flat DGS par curve, the bootstrapped 10Y zero must not equal the
-- 10Y par yield. Equality would mean par was written through as zero_rate.
select
    z.date,
    z.zero_rate,
    (f.value_numeric / 100.0)::double precision as par_rate
from {{ ref('market_curves') }} as z
inner join {{ ref('stg_fred_observations') }} as f
    on
        z.date = f.obs_date
        and f.series_id = 'DGS10'
where
    z.curve_id = 'GOV:US:USD'
    and z.tenor = '10Y'
    and abs(z.zero_rate - (f.value_numeric / 100.0)::double precision) < 1e-8
