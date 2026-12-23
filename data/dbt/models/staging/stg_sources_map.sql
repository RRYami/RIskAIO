select
    vendor,
    source,
    vendor_id,
    kind,
    canonical_id,
    nullif(tenor, '') as tenor,
    nullif(currency, '') as currency,
    nullif(dataset, '') as dataset
from {{ ref('sources_map') }}
