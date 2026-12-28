#!/usr/bin/env bash
# End-to-end smoke: migrate TimescaleDB, publish Gold via Dagster fixture job
# (loads Bronze fixtures, runs dbt build), then verify the live v_* views with
# the OCaml engine smoke executable. Parses dbt first (dbt parse) to produce
# the manifest Dagster needs on a fresh checkout.
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT"

if [[ -f "$ROOT/.env" ]]; then
  set -a
  # shellcheck disable=SC1091
  source "$ROOT/.env"
  set +a
fi

export DATABASE_URL="${DATABASE_URL:-postgresql://riskai:riskai@127.0.0.1:5432/riskai}"
export POSTGRES_USER="${POSTGRES_USER:-riskai}"
export POSTGRES_PASSWORD="${POSTGRES_PASSWORD:-riskai}"
export POSTGRES_DB="${POSTGRES_DB:-riskai}"
export POSTGRES_HOST="${POSTGRES_HOST:-127.0.0.1}"
export POSTGRES_PORT="${POSTGRES_PORT:-5432}"
export DBT_PROFILES_DIR="${DBT_PROFILES_DIR:-dbt}"

echo "==> Applying database migrations"
bash db/migrate.sh

echo "==> Parsing dbt project (manifest for Dagster)"
( cd "$ROOT/data" && DBT_PROFILES_DIR=dbt uv run dbt parse --project-dir dbt --profiles-dir dbt )

echo "==> Running Dagster fixture ingest + dbt build"
(
  cd "$ROOT/data"
  uv run dagster job execute -m riskai_data.definitions -j bronze_gold_fixture_job
)

if [[ -n "${DUNE_CMD:-}" ]]; then
  dune_cmd="$DUNE_CMD"
elif command -v dune >/dev/null 2>&1; then
  dune_cmd="dune"
elif command -v opam >/dev/null 2>&1; then
  dune_cmd="opam exec -- dune"
else
  echo "e2e_smoke.sh: neither DUNE_CMD, dune, nor opam is available" >&2
  exit 1
fi

echo "==> Building OCaml DB smoke executable"
# shellcheck disable=SC2086
$dune_cmd build bin/db_smoke.exe

echo "==> Running OCaml engine against live TimescaleDB (market data + stress scenario round trip)"
# shellcheck disable=SC2086
exec $dune_cmd exec bin/db_smoke.exe -- --db-url "$DATABASE_URL"
