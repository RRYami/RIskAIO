-- Daily FX plus EUR = 1 on every published FX or price date.
with dates as (
    select distinct date from {{ ref('int_fx_quotes') }}
    union
    select distinct date from {{ ref('int_prices') }}
),

eur as (
    select
        date,
        'EUR'::text as currency,
        1::numeric as rate_to_eur
    from dates
)

select
    date,
    currency,
    rate_to_eur::numeric as rate_to_eur
from {{ ref('int_fx_quotes') }}

union all

select
    date,
    currency,
    rate_to_eur
from eur
