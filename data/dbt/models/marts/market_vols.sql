-- As-of ATM 30d vol snapshot from the latest Databento payload per instrument.
with ranked as (
    select
        instrument_id,
        (payload ->> 'atm_vol_30d')::double precision as atm_vol_30d,
        row_number() over (
            partition by instrument_id
            order by date desc
        ) as snapshot_rank
    from {{ ref('int_prices') }}
    where
        payload ? 'atm_vol_30d'
        and nullif(payload ->> 'atm_vol_30d', '') is not null
)

select
    instrument_id,
    atm_vol_30d
from ranked
where snapshot_rank = 1
