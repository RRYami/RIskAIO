-- Full Q14 grid per (date, curve_id). Linear interpolation on zeros inside the
-- observed knots; flat extrapolation outside, matching Marketdata.tenors.
with observed as (
    select
        date,
        curve_id,
        tenor,
        tenor_years,
        zero_rate
    from {{ ref('int_curve_points') }}
),

keys as (
    select distinct
        date,
        curve_id
    from observed
),

grid as (
    select
        k.date,
        k.curve_id,
        t.tenor,
        t.tenor_years
    from keys as k
    cross join {{ ref('q14_tenors') }} as t
),

bounds as (
    select
        g.date,
        g.curve_id,
        g.tenor,
        g.tenor_years,
        (
            select o.tenor_years
            from observed as o
            where
                o.date = g.date
                and o.curve_id = g.curve_id
                and o.tenor_years <= g.tenor_years
            order by o.tenor_years desc
            limit 1
        ) as lo_years,
        (
            select o.tenor_years
            from observed as o
            where
                o.date = g.date
                and o.curve_id = g.curve_id
                and o.tenor_years >= g.tenor_years
            order by o.tenor_years asc
            limit 1
        ) as hi_years
    from grid as g
)

select
    b.date,
    b.curve_id,
    b.tenor,
    b.tenor_years,
    case
        when b.lo_years is null then hi.zero_rate
        when b.hi_years is null then lo.zero_rate
        when b.lo_years = b.hi_years then lo.zero_rate
        else
            lo.zero_rate
            + (hi.zero_rate - lo.zero_rate)
            * (b.tenor_years - b.lo_years)
            / (b.hi_years - b.lo_years)
    end as zero_rate
from bounds as b
left join observed as lo
    on
        b.date = lo.date
        and b.curve_id = lo.curve_id
        and b.lo_years = lo.tenor_years
left join observed as hi
    on
        b.date = hi.date
        and b.curve_id = hi.curve_id
        and b.hi_years = hi.tenor_years
