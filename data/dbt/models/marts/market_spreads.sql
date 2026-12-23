-- Residual instrument spreads from the latest Databento payload. Credit curves
-- stay on market_curves; this table is the engine's per-instrument spread.
with ranked as (
    select
        instrument_id,
        (payload ->> 'spread')::double precision as spread,
        row_number() over (
            partition by instrument_id
            order by date desc
        ) as snapshot_rank
    from {{ ref('int_prices') }}
    where
        payload ? 'spread'
        and nullif(payload ->> 'spread', '') is not null
)

select
    instrument_id,
    spread
from ranked
where snapshot_rank = 1
