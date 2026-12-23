-- Gold publish must not recreate market_prices / market_curves as plain tables.
select hypertable_name as missing_hypertable
from (
    values
        ('market_prices'),
        ('market_curves')
) as expected (hypertable_name)
where not exists (
    select 1
    from timescaledb_information.hypertables as h
    where
        h.hypertable_schema = 'public'
        and h.hypertable_name = expected.hypertable_name
)
