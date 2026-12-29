SWITCH ?= 5.3.0
DUNE := opam exec --switch=$(SWITCH) -- dune

.PHONY: switch deps build test test-unit fixtures fixtures-gold parity api fmt clean stress-panel \
	db-up db-migrate db-seed-demo db-seed-ai-tech-hedged db-reset db-down data-sync data-test dagster-dev e2e-smoke

switch: # one-time: create the OCaml 5.3.0 opam switch
	opam switch create $(SWITCH) ocaml-base-compiler.5.3.0

deps: # install build + test deps into the switch (no sudo needed)
	opam install --switch=$(SWITCH) --assume-depexts dune alcotest yojson ocamlformat lacaml zarith lwt cohttp-lwt-unix caqti caqti-lwt caqti-driver-postgresql

build:
	$(DUNE) build

test-unit test:
	$(DUNE) runtest

fixtures: # regenerate the deterministic mini universe (stdlib-only python)
	python3 python/export_fixtures.py --out fixtures/mini-v1 --seed 42

fixtures-gold: # regenerate the deterministic Gold curve-profile universe (stdlib-only python)
	python3 python/export_fixtures.py --out fixtures/gold-v1 --seed 42 --curve-profile gold

stress-panel: # synthetic macro panel (contract v1) for stress testing P1+
	python3 python/gen_stress_panel.py --out fixtures/stress-synthetic-v1 --seed 42 --days 750

# NOTE: the cross-language oracle goldens (fixtures/mini-v1/oracle_p*.json)
# were generated outside this repo by running RiskStartUp's engine on the
# fixtures; the generation scripts no longer live here. Existing goldens
# keep working; the oracle-gated tests skip when they are absent.

parity: build fixtures
	RISK_AI_FIXTURES=$(CURDIR)/fixtures/mini-v1 $(DUNE) runtest --force
	$(DUNE) exec bin/main.exe -- parity --fixture fixtures/mini-v1

api: build # REST worker (memory store; --db-url postgresql://... for Postgres)
	$(DUNE) exec bin/api.exe -- --port 8080

perf: build # scaled probe: 190-instrument fixture + timings (see PERF.md)
	python3 python/export_fixtures.py --out fixtures/perf-v1 --seed 7 --equities 60 --days 550
	$(DUNE) exec bin/perf.exe -- --fixture fixtures/perf-v1 --mc 10000 --amer 20 5000

perf-big: build # full-scale probe: ~2000 positions (see PERF.md)
	python3 python/export_fixtures.py --out fixtures/perf-big --seed 11 --equities 660 --days 260
	$(DUNE) exec bin/perf.exe -- --fixture fixtures/perf-big --mc 10000 --amer 20 5000

fmt:
	$(DUNE) fmt

clean:
	$(DUNE) clean
	rm -rf fixtures/mini-v1

# Local TimescaleDB (no OCaml toolchain required).
db-up: # start Postgres + TimescaleDB; first boot applies db/*.sql
	docker compose up -d --wait

db-migrate: # idempotent apply of schema/runs/stress/portfolios/bronze/timescale SQL
	bash db/migrate.sh

db-seed-demo: # idempotently seed Demo entity/portfolio, fixture market data and factor inputs
	python3 scripts/seed_demo.py

db-seed-ai-tech-hedged: # idempotently seed AI Tech Hedged portfolio from the committed real-market snapshot
	python3 scripts/seed_ai_tech_hedged.py

db-reset: # drop the named volume and recreate a fresh migrated database
	docker compose down -v
	docker compose up -d --wait
	bash db/migrate.sh

db-down:
	docker compose down

# Python data platform (no OCaml toolchain required).
data-sync: # install data/ package + dev tools via uv
	cd data && uv sync --group dev

data-test: data-sync # ruff + sqlfluff + dbt parse + pytest + Dagster definition load
	cd data && uv run ruff check
	cd data && uv run sqlfluff lint dbt/models dbt/tests
	cd data && DBT_PROFILES_DIR=dbt uv run dbt parse --project-dir dbt --profiles-dir dbt
	cd data && uv run pytest
	cd data && uv run dagster definitions validate

dagster-dev: data-sync # Dagster UI (http://127.0.0.1:3000)
	cd data && uv run dagster dev

e2e-smoke: # live DB end-to-end: migrate, Dagster fixture ingest + dbt build, OCaml reads v_* views
	DUNE_CMD="$(DUNE)" bash scripts/e2e_smoke.sh
