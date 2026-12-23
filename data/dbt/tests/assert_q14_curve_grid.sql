-- Every published (date, curve_id) must carry the full Q14 tenor set.
-- An empty Gold curve table is also a failure: the engine cannot price rates.
with expected as (
    select tenor
    from {{ ref('q14_tenors') }}
),

published as (
    select
        date,
        curve_id,
        count(*) as n_rows,
        count(distinct tenor) as n_tenors
    from {{ ref('market_curves') }}
    group by date, curve_id
),

missing as (
    select
        c.date,
        c.curve_id,
        e.tenor
    from (
        select distinct
            date,
            curve_id
        from {{ ref('market_curves') }}
    ) as c
    cross join expected as e
    left join {{ ref('market_curves') }} as m
        on
            c.date = m.date
            and c.curve_id = m.curve_id
            and e.tenor = m.tenor
    where m.tenor is null
)

select
    null::date as date,
    null::text as curve_id,
    0 as n_rows,
    0 as n_tenors,
    'market_curves_empty' as failure
where not exists (select 1 from {{ ref('market_curves') }})

union all

select
    p.date,
    p.curve_id,
    p.n_rows,
    p.n_tenors,
    'incomplete_q14_grid' as failure
from published as p
where
    p.n_rows <> 12
    or p.n_tenors <> 12

union all

select
    date,
    curve_id,
    null as n_rows,
    null as n_tenors,
    'missing_tenor_' || tenor as failure
from missing
