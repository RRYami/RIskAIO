-- As-of dividend-yield snapshot from the latest Databento payload per instrument.
with ranked as (
    select
        instrument_id,
        (payload ->> 'dividend_yield')::double precision as dividend_yield,
        row_number() over (
            partition by instrument_id
            order by date desc
        ) as snapshot_rank
    from {{ ref('int_prices') }}
    where
        payload ? 'dividend_yield'
        and nullif(payload ->> 'dividend_yield', '') is not null
)

select
    instrument_id,
    dividend_yield
from ranked
where snapshot_rank = 1
