-- Contract enforcement: money and FX columns stay exact NUMERIC, never float.
select
    table_schema,
    table_name,
    column_name,
    data_type,
    'expected_numeric' as failure
from information_schema.columns
where
    table_schema = 'public'
    and (
        (table_name = 'market_prices' and column_name = 'close')
        or (table_name = 'market_fx' and column_name = 'rate_to_eur')
    )
    and data_type <> 'numeric'

union all

select
    'public' as table_schema,
    expected.table_name,
    expected.column_name,
    null as data_type,
    'missing_numeric_column' as failure
from (
    values
        ('market_prices', 'close'),
        ('market_fx', 'rate_to_eur')
) as expected (table_name, column_name)
where not exists (
    select 1
    from information_schema.columns as c
    where
        c.table_schema = 'public'
        and c.table_name = expected.table_name
        and c.column_name = expected.column_name
        and c.data_type = 'numeric'
)
