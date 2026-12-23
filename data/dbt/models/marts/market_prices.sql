select
    instrument_id,
    date,
    close::numeric as close,
    currency
from {{ ref('int_prices') }}
