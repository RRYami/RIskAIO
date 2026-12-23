#!/usr/bin/env bash
# First-boot hook for the official TimescaleDB image.
# Runs only when the named volume is empty; later starts keep existing data.
set -euo pipefail

export RISKAI_DB_DIR=/opt/riskai/db
export PGHOST=/var/run/postgresql
export PGUSER="${POSTGRES_USER}"
export PGDATABASE="${POSTGRES_DB}"
# migrate.sh prefers a local psql connection when one works.
bash /opt/riskai/db/migrate.sh
