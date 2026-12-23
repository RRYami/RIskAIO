-- Mapped curve knots. ECB SR_* quotes are continuously compounded spot/zero
-- rates. FRED DGS* par yields are bootstrapped in int_us_treasury_zeros to
-- the same continuous convention and never written through as zeros.
with us_zeros as (
    select
        date,
        curve_id,
        tenor,
        tenor_years,
        zero_rate
    from {{ ref('int_us_treasury_zeros') }}
),

ecb as (
    select
        e.obs_date as date,
        m.canonical_id as curve_id,
        m.tenor,
        t.tenor_years,
        (e.value_numeric / {{ var('curve_percent_scale') }})::double precision as zero_rate,
        e.data_vintage,
        e.ingested_at
    from {{ ref('stg_ecb_observations') }} as e
    inner join {{ ref('stg_sources_map') }} as m
        on
            m.source = 'ECB'
            and m.kind = 'curve'
            and e.series_key = m.vendor_id
            and m.vendor_id like '%.SR_%'
            and m.vendor_id not like '%.PY_%'
    inner join {{ ref('q14_tenors') }} as t
        on m.tenor = t.tenor
),

ecb_ranked as (
    select
        date,
        curve_id,
        tenor,
        tenor_years,
        zero_rate,
        row_number() over (
            partition by date, curve_id, tenor
            order by data_vintage desc, ingested_at desc
        ) as source_rank
    from ecb
)

select
    date,
    curve_id,
    tenor,
    tenor_years,
    zero_rate
from us_zeros

union all

select
    date,
    curve_id,
    tenor,
    tenor_years,
    zero_rate
from ecb_ranked
where source_rank = 1
