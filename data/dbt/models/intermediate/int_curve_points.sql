-- Mapped curve knots from FRED and ECB. Vendor quotes are percent; Gold zeros are decimal.
with fred as (
    select
        f.obs_date as date,
        m.canonical_id as curve_id,
        m.tenor,
        t.tenor_years,
        (f.value_numeric / {{ var('curve_percent_scale') }})::double precision as zero_rate,
        f.ingested_at
    from {{ ref('stg_fred_observations') }} as f
    inner join {{ ref('stg_sources_map') }} as m
        on
            m.source = 'FRED'
            and m.kind = 'curve'
            and f.series_id = m.vendor_id
    inner join {{ ref('q14_tenors') }} as t
        on m.tenor = t.tenor
),

ecb as (
    select
        e.obs_date as date,
        m.canonical_id as curve_id,
        m.tenor,
        t.tenor_years,
        (e.value_numeric / {{ var('curve_percent_scale') }})::double precision as zero_rate,
        e.ingested_at
    from {{ ref('stg_ecb_observations') }} as e
    inner join {{ ref('stg_sources_map') }} as m
        on
            m.source = 'ECB'
            and m.kind = 'curve'
            and e.series_key = m.vendor_id
    inner join {{ ref('q14_tenors') }} as t
        on m.tenor = t.tenor
),

unioned as (
    select * from fred
    union all
    select * from ecb
),

ranked as (
    select
        date,
        curve_id,
        tenor,
        tenor_years,
        zero_rate,
        row_number() over (
            partition by date, curve_id, tenor
            order by ingested_at desc
        ) as source_rank
    from unioned
)

select
    date,
    curve_id,
    tenor,
    tenor_years,
    zero_rate
from ranked
where source_rank = 1
