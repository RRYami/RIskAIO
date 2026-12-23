-- Canonical daily closes. `close` stays NUMERIC so v_prices can emit exact decimal text.
select
    m.canonical_id as instrument_id,
    d.obs_date as date,
    d.close::numeric as close,
    d.payload,
    d.obs_date as snapshot_date,
    coalesce(d.currency, m.currency) as currency
from {{ ref('stg_databento_ohlcv') }} as d
inner join {{ ref('stg_sources_map') }} as m
    on
        m.source = 'DATABENTO'
        and m.kind = 'price'
        and d.symbol = m.vendor_id
        and (m.dataset is null or d.dataset = m.dataset)
where
    d.close is not null
    and coalesce(d.currency, m.currency) is not null
