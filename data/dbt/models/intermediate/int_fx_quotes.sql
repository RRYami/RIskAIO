-- Vendor FX quotes are foreign-currency units per 1 EUR. Gold stores EUR per 1 unit
-- of currency (`rate_to_eur`), inverted with NUMERIC arithmetic.
with fred as (
    select
        f.obs_date as date,
        m.currency,
        f.value_numeric as vendor_quote,
        f.data_vintage,
        f.ingested_at
    from {{ ref('stg_fred_observations') }} as f
    inner join {{ ref('stg_sources_map') }} as m
        on
            m.source = 'FRED'
            and m.kind = 'fx'
            and f.series_id = m.vendor_id
),

ecb as (
    select
        e.obs_date as date,
        m.currency,
        e.value_numeric as vendor_quote,
        e.data_vintage,
        e.ingested_at
    from {{ ref('stg_ecb_observations') }} as e
    inner join {{ ref('stg_sources_map') }} as m
        on
            m.source = 'ECB'
            and m.kind = 'fx'
            and e.series_key = m.vendor_id
),

unioned as (
    select * from fred
    union all
    select * from ecb
),

ranked as (
    select
        date,
        currency,
        vendor_quote,
        row_number() over (
            partition by date, currency
            order by data_vintage desc, ingested_at desc
        ) as source_rank
    from unioned
    where
        vendor_quote is not null
        and vendor_quote <> 0
)

select
    date,
    currency,
    (1::numeric / vendor_quote) as rate_to_eur
from ranked
where source_rank = 1
