-- Bootstrap GOV:US:USD zeros from FRED DGS* par yields. Par quotes are never
-- written through as zero_rate.
with par_knots as (
    select
        f.obs_date as date,
        t.tenor,
        t.tenor_years,
        (f.value_numeric / {{ var('curve_percent_scale') }})::double precision as par_rate
    from {{ ref('stg_fred_observations') }} as f
    inner join {{ ref('stg_sources_map') }} as m
        on
            m.source = 'FRED'
            and m.kind = 'curve'
            and f.series_id = m.vendor_id
            and m.canonical_id = 'GOV:US:USD'
            and f.series_id like 'DGS%'
    inner join {{ ref('q14_tenors') }} as t
        on m.tenor = t.tenor
),

short_zeros as (
    select
        date,
        'GOV:US:USD'::text as curve_id,
        tenor,
        tenor_years,
        par_rate as zero_rate
    from par_knots
    where tenor_years < 1.0
),

years as (
    select generate_series(1, 30) as year
),

annual_par as (
    select
        d.date,
        y.year,
        (
            select
                case
                    when y.year <= min(p.tenor_years)
                        then (
                            select p2.par_rate
                            from par_knots as p2
                            where p2.date = d.date
                            order by p2.tenor_years
                            limit 1
                        )
                    when y.year >= max(p.tenor_years)
                        then (
                            select p2.par_rate
                            from par_knots as p2
                            where p2.date = d.date
                            order by p2.tenor_years desc
                            limit 1
                        )
                    else (
                        select
                            case
                                when hi.tenor_years = lo.tenor_years then lo.par_rate
                                else
                                    lo.par_rate
                                    + (hi.par_rate - lo.par_rate)
                                    * (y.year - lo.tenor_years)
                                    / (hi.tenor_years - lo.tenor_years)
                            end
                        from par_knots as lo
                        inner join par_knots as hi
                            on
                                lo.date = hi.date
                                and hi.tenor_years = (
                                    select min(p3.tenor_years)
                                    from par_knots as p3
                                    where
                                        p3.date = d.date
                                        and p3.tenor_years >= y.year
                                )
                        where
                            lo.date = d.date
                            and lo.tenor_years = (
                                select max(p4.tenor_years)
                                from par_knots as p4
                                where
                                    p4.date = d.date
                                    and p4.tenor_years <= y.year
                            )
                    )
                end
            from par_knots as p
            where p.date = d.date
        ) as par_rate
    from (select distinct date from par_knots) as d
    cross join years as y
),

boot as (
    with recursive step as (
        select
            date,
            1 as year,
            par_rate,
            1.0 / (1.0 + par_rate) as df,
            1.0 / (1.0 + par_rate) as df_sum,
            (1.0 / (1.0 + par_rate)) ^ (-1.0) - 1.0 as zero_rate
        from annual_par
        where year = 1

        union all

        select
            a.date,
            a.year,
            a.par_rate,
            (1.0 - a.par_rate * s.df_sum) / (1.0 + a.par_rate) as df,
            s.df_sum + (1.0 - a.par_rate * s.df_sum) / (1.0 + a.par_rate) as df_sum,
            ((1.0 - a.par_rate * s.df_sum) / (1.0 + a.par_rate))
            ^ (-1.0 / a.year)
            - 1.0 as zero_rate
        from step as s
        inner join annual_par as a
            on
                s.date = a.date
                and a.year = s.year + 1
    )

    select
        date,
        year,
        zero_rate
    from step
),

long_zeros as (
    select
        b.date,
        'GOV:US:USD'::text as curve_id,
        t.tenor,
        t.tenor_years,
        b.zero_rate
    from boot as b
    inner join {{ ref('q14_tenors') }} as t
        on b.year = t.tenor_years
)

select * from short_zeros
union all
select * from long_zeros
