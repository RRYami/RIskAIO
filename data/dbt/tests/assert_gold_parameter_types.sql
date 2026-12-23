-- Model parameters stay DOUBLE PRECISION, matching db/schema.sql and the engine core.
select
    table_name,
    column_name,
    data_type,
    'expected_double_precision' as failure
from information_schema.columns
where
    table_schema = 'public'
    and (
        (table_name = 'market_curves' and column_name in ('tenor_years', 'zero_rate'))
        or (table_name = 'market_vols' and column_name = 'atm_vol_30d')
        or (table_name = 'market_spreads' and column_name = 'spread')
        or (table_name = 'market_dividends' and column_name = 'dividend_yield')
    )
    and data_type <> 'double precision'
