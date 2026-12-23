-- Latest Bronze row per (symbol, dataset, obs_date). `close` stays NUMERIC.
with ranked as (
    select
        symbol,
        dataset,
        obs_date,
        open,
        high,
        low,
        close,
        volume,
        currency,
        source,
        data_vintage,
        ingested_at,
        payload,
        row_number() over (
            partition by symbol, dataset, obs_date
            order by data_vintage desc, ingested_at desc, id desc
        ) as vintage_rank
    from {{ source('bronze', 'databento_ohlcv') }}
)

select
    symbol,
    dataset,
    obs_date,
    open::numeric as open,
    high::numeric as high,
    low::numeric as low,
    close::numeric as close,
    volume,
    currency,
    source,
    data_vintage,
    ingested_at,
    payload
from ranked
where
    vintage_rank = 1
    and close is not null
