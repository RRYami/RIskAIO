#!/usr/bin/env bash
# Apply RiskAI Postgres/TimescaleDB migrations in deterministic order.
# Safe to re-run: every SQL file is written to be idempotent.
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
DB_DIR="${RISKAI_DB_DIR:-$ROOT/db}"

if [[ -f "$ROOT/.env" ]]; then
  set -a
  # shellcheck disable=SC1091
  source "$ROOT/.env"
  set +a
fi

POSTGRES_USER="${POSTGRES_USER:-riskai}"
POSTGRES_PASSWORD="${POSTGRES_PASSWORD:-riskai}"
POSTGRES_DB="${POSTGRES_DB:-riskai}"
POSTGRES_PORT="${POSTGRES_PORT:-5432}"
POSTGRES_HOST="${POSTGRES_HOST:-127.0.0.1}"

SQL_FILES=(
  schema.sql
  runs.sql
  stress.sql
  portfolios.sql
  bronze.sql
  timescale.sql
)

apply_with_psql() {
  local file="$1"
  echo "Applying db/${file}"
  psql -v ON_ERROR_STOP=1 -f "$DB_DIR/$file"
}

apply_with_docker() {
  local file="$1"
  echo "Applying db/${file}"
  docker compose -f "$ROOT/docker-compose.yml" exec -T timescaledb \
    psql -U "$POSTGRES_USER" -d "$POSTGRES_DB" -v ON_ERROR_STOP=1 \
    -f "/opt/riskai/db/${file}"
}

use_docker=0
if [[ "${RISKAI_MIGRATE_VIA:-}" == "docker" ]]; then
  use_docker=1
elif [[ -n "${DATABASE_URL:-}" ]]; then
  export DATABASE_URL
  # psql accepts a conninfo URI as the dbname argument via -d.
  apply_with_psql() {
    local file="$1"
    echo "Applying db/${file}"
    psql -v ON_ERROR_STOP=1 -d "$DATABASE_URL" -f "$DB_DIR/$file"
  }
elif command -v psql >/dev/null 2>&1; then
  export PGHOST="${PGHOST:-$POSTGRES_HOST}"
  export PGPORT="${PGPORT:-$POSTGRES_PORT}"
  export PGUSER="${PGUSER:-$POSTGRES_USER}"
  export PGPASSWORD="${PGPASSWORD:-$POSTGRES_PASSWORD}"
  export PGDATABASE="${PGDATABASE:-$POSTGRES_DB}"
  if ! psql -v ON_ERROR_STOP=1 -c 'SELECT 1' >/dev/null 2>&1; then
    use_docker=1
  fi
else
  use_docker=1
fi

if [[ "$use_docker" -eq 1 ]]; then
  if ! command -v docker >/dev/null 2>&1; then
    echo "db/migrate.sh: need psql (with DATABASE_URL or PG* vars) or docker compose" >&2
    exit 1
  fi
fi

for file in "${SQL_FILES[@]}"; do
  if [[ ! -f "$DB_DIR/$file" ]]; then
    echo "db/migrate.sh: missing $DB_DIR/$file" >&2
    exit 1
  fi
  if [[ "$use_docker" -eq 1 ]]; then
    apply_with_docker "$file"
  else
    apply_with_psql "$file"
  fi
done

echo "Migrations applied."
