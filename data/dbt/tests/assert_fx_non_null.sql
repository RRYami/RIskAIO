-- Non-null FX on every published (date, currency): Gold FX rows, price
-- currencies, and EUR = 1 on each published date.
select
    null::date as date,
    null::text as currency,
    null::numeric as rate_to_eur,
    'market_fx_empty' as failure
where not exists (select 1 from {{ ref('market_fx') }})

union all

select
    date,
    currency,
    rate_to_eur,
    'null_rate_to_eur' as failure
from {{ ref('market_fx') }}
where rate_to_eur is null

union all

select
    p.date,
    p.currency,
    f.rate_to_eur,
    'missing_fx_for_price_currency' as failure
from (select distinct
    date,
    currency
from {{ ref('market_prices') }}) as p
left join {{ ref('market_fx') }} as f
    on
        p.date = f.date
        and p.currency = f.currency
where f.rate_to_eur is null

union all

select
    d.date,
    'EUR' as currency,
    f.rate_to_eur,
    'missing_eur_identity' as failure
from (
    select distinct date from {{ ref('market_fx') }}
    union
    select distinct date from {{ ref('market_prices') }}
) as d
left join {{ ref('market_fx') }} as f
    on
        d.date = f.date
        and f.currency = 'EUR'
where
    f.rate_to_eur is null
    or f.rate_to_eur <> 1::numeric
