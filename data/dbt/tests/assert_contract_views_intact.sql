-- The OCaml read contract views must still exist after Gold publish.
select view_name as missing_view
from (
    values
        ('v_prices'),
        ('v_fx'),
        ('v_curves'),
        ('v_vols'),
        ('v_spreads'),
        ('v_dividends')
) as expected (view_name)
where not exists (
    select 1
    from information_schema.views as v
    where
        v.table_schema = 'public'
        and v.table_name = expected.view_name
)
