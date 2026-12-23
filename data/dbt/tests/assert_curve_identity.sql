-- Curve ids must keep their true financial identity.
select
    vendor_id,
    canonical_id,
    'misleading_curve_id' as failure
from {{ ref('stg_sources_map') }}
where
    kind = 'curve'
    and (
        (vendor_id like '%G_N_A%' and canonical_id <> 'GOV:EA:EUR')
        or (vendor_id like '%G_N_C%' and canonical_id <> 'GOV:EA_AAA:EUR')
        or (vendor_id like 'YC.%' and vendor_id not like '%.SR_%')
        or vendor_id like '%.PY_%'
        or canonical_id in ('SWAP:EUR', 'GOV:DE:EUR')
    )
