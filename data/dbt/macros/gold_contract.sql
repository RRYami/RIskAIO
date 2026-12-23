{#
  Publish into a pre-existing Gold contract table from db/schema.sql.

  dbt's default table/incremental materializations CREATE or DROP relations.
  That would break the v_* views and Timescale hypertables on market_prices
  and market_curves. This materialization truncates the migrated table and
  inserts the model SELECT, leaving DDL ownership with db/.
#}
{% materialization gold_contract, adapter='postgres' %}
  {%- set target_relation = this -%}
  {%- set existing = adapter.get_relation(
        database=target_relation.database,
        schema=target_relation.schema,
        identifier=target_relation.identifier
      ) -%}

  {%- if existing is none -%}
    {{ exceptions.raise_compiler_error(
        "Gold contract table " ~ target_relation ~ " is missing. Apply db/schema.sql (make db-migrate) before dbt build."
    ) }}
  {%- endif -%}

  {{ run_hooks(pre_hooks, inside_transaction=False) }}
  {{ run_hooks(pre_hooks, inside_transaction=True) }}

  {% call statement('main') -%}
    truncate table {{ target_relation }};
    insert into {{ target_relation }}
    {{ sql }};
  {%- endcall %}

  {{ run_hooks(post_hooks, inside_transaction=True) }}
  {{ adapter.commit() }}
  {{ run_hooks(post_hooks, inside_transaction=False) }}

  {{ return({'relations': [target_relation]}) }}
{% endmaterialization %}
