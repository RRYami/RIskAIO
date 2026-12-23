-- Uniqueness / primary-key constraints matching db/schema.sql.
select
    'market_prices' as table_name,
    instrument_id || '|' || date::text as pk,
    count(*) as n
from {{ ref('market_prices') }}
group by instrument_id, date
having count(*) > 1

union all

select
    'market_fx' as table_name,
    date::text || '|' || currency as pk,
    count(*) as n
from {{ ref('market_fx') }}
group by date, currency
having count(*) > 1

union all

select
    'market_curves' as table_name,
    date::text || '|' || curve_id || '|' || tenor as pk,
    count(*) as n
from {{ ref('market_curves') }}
group by date, curve_id, tenor
having count(*) > 1

union all

select
    'market_vols' as table_name,
    instrument_id as pk,
    count(*) as n
from {{ ref('market_vols') }}
group by instrument_id
having count(*) > 1

union all

select
    'market_spreads' as table_name,
    instrument_id as pk,
    count(*) as n
from {{ ref('market_spreads') }}
group by instrument_id
having count(*) > 1

union all

select
    'market_dividends' as table_name,
    instrument_id as pk,
    count(*) as n
from {{ ref('market_dividends') }}
group by instrument_id
having count(*) > 1
