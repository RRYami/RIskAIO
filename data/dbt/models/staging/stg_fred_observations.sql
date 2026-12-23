-- Latest Bronze row per (series_id, obs_date). Missing FRED markers ('.') drop out.
with ranked as (
    select
        series_id,
        obs_date,
        value as value_text,
        source,
        data_vintage,
        ingested_at,
        payload,
        row_number() over (
            partition by series_id, obs_date
            order by data_vintage desc, ingested_at desc, id desc
        ) as vintage_rank
    from {{ source('bronze', 'fred_observations') }}
)

select
    series_id,
    obs_date,
    value_text,
    source,
    data_vintage,
    ingested_at,
    payload,
    case
        when value_text is null then null
        when lower(btrim(value_text)) in ('', '.', 'nan', 'na', 'n/a') then null
        else value_text::numeric
    end as value_numeric
from ranked
where
    vintage_rank = 1
    and value_text is not null
    and lower(btrim(value_text)) not in ('', '.', 'nan', 'na', 'n/a')
