-- Bootstrap GOV:US:USD continuously compounded zeros from FRED DGS* par yields.
-- DGS quotes are semi-annual bond-equivalent yields. The engine discounts with
-- exp(-z * t), matching ECB SR_* spot rates. Par values are never written
-- through as zero_rate.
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
        2.0 * ln(1.0 + par_rate / 2.0) as zero_rate
    from par_knots
    where tenor_years <= 0.5
),

periods as (
    select generate_series(1, 60) as period
),

semi_par as (
    select
        d.date,
        p.period,
        (p.period * 0.5)::double precision as tenor_years,
        (
            select
                case
                    when (p.period * 0.5) <= min(k.tenor_years)
                        then (
                            select k2.par_rate
                            from par_knots as k2
                            where k2.date = d.date
                            order by k2.tenor_years
                            limit 1
                        )
                    when (p.period * 0.5) >= max(k.tenor_years)
                        then (
                            select k2.par_rate
                            from par_knots as k2
                            where k2.date = d.date
                            order by k2.tenor_years desc
                            limit 1
                        )
                    else (
                        select
                            case
                                when hi.tenor_years = lo.tenor_years then lo.par_rate
                                else
                                    lo.par_rate
                                    + (hi.par_rate - lo.par_rate)
                                    * ((p.period * 0.5) - lo.tenor_years)
                                    / (hi.tenor_years - lo.tenor_years)
                            end
                        from par_knots as lo
                        inner join par_knots as hi
                            on
                                lo.date = hi.date
                                and hi.tenor_years = (
                                    select min(k3.tenor_years)
                                    from par_knots as k3
                                    where
                                        k3.date = d.date
                                        and k3.tenor_years >= (p.period * 0.5)
                                )
                        where
                            lo.date = d.date
                            and lo.tenor_years = (
                                select max(k4.tenor_years)
                                from par_knots as k4
                                where
                                    k4.date = d.date
                                    and k4.tenor_years <= (p.period * 0.5)
                            )
                    )
                end
            from par_knots as k
            where k.date = d.date
        ) as par_rate
    from (select distinct date from par_knots) as d
    cross join periods as p
),

boot as (
    with recursive step as (
        select
            date,
            1 as period,
            0.5::double precision as tenor_years,
            par_rate,
            1.0 / (1.0 + par_rate / 2.0) as df,
            1.0 / (1.0 + par_rate / 2.0) as df_sum,
            case
                when 1.0 / (1.0 + par_rate / 2.0) <= 0
                    then (
                        (1.0 / (1.0 + par_rate / 2.0))::text
                        || ' non-positive discount factor at 0.5Y'
                    )::double precision
                else -ln(1.0 / (1.0 + par_rate / 2.0)) / 0.5
            end as zero_rate
        from semi_par
        where period = 1

        union all

        select
            a.date,
            a.period,
            a.tenor_years,
            a.par_rate,
            (1.0 - (a.par_rate / 2.0) * s.df_sum) / (1.0 + a.par_rate / 2.0) as df,
            s.df_sum
            + (1.0 - (a.par_rate / 2.0) * s.df_sum)
            / (1.0 + a.par_rate / 2.0) as df_sum,
            case
                when (1.0 - (a.par_rate / 2.0) * s.df_sum) / (1.0 + a.par_rate / 2.0) <= 0
                    then (
                        ((1.0 - (a.par_rate / 2.0) * s.df_sum) / (1.0 + a.par_rate / 2.0))::text
                        || ' non-positive discount factor at '
                        || a.tenor_years::text
                        || 'Y'
                    )::double precision
                else
                    -ln(
                        (1.0 - (a.par_rate / 2.0) * s.df_sum) / (1.0 + a.par_rate / 2.0)
                    ) / a.tenor_years
            end as zero_rate
        from step as s
        inner join semi_par as a
            on
                s.date = a.date
                and a.period = s.period + 1
    )

    select
        date,
        period,
        tenor_years,
        df,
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
        on b.tenor_years = t.tenor_years
    where t.tenor_years >= 1.0
)

select * from short_zeros
union all
select * from long_zeros
