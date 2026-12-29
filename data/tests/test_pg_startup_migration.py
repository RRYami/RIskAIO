"""Pg.migrate startup-order regression tests.

The OCaml "Build and test" CI job has no database and the "Data tests" CI job
does not install OCaml. This module reads lib/api/pg.ml directly, extracts the
SQL statements in the exact order Pg.migrate executes them, and runs that
sequence in fresh scratch schemas on the live database.
"""

from __future__ import annotations

import os
import re
import uuid
from collections.abc import Iterator
from contextlib import contextmanager
from pathlib import Path

import psycopg
import pytest
from psycopg import sql

from riskai_data.resources import database_url_from_env

ROOT = Path(__file__).resolve().parents[2]
PG_ML = ROOT / "lib" / "api" / "pg.ml"


def _db_available() -> bool:
    try:
        with psycopg.connect(database_url_from_env(), connect_timeout=3) as conn:
            with conn.cursor() as cur:
                cur.execute("SELECT 1")
                cur.fetchone()
        return True
    except Exception:
        return False


requires_db = pytest.mark.skipif(
    not _db_available() and os.environ.get("RISKAI_REQUIRE_DB") != "1",
    reason="TimescaleDB is not reachable",
)


def _parse_ocaml_string(src: str, start: int) -> tuple[str, int]:
    assert src[start] == '"'
    out: list[str] = []
    i = start + 1
    while i < len(src):
        ch = src[i]
        if ch == '"':
            return "".join(out), i + 1
        if ch != "\\":
            out.append(ch)
            i += 1
            continue
        i += 1
        if i >= len(src):
            raise AssertionError("unterminated OCaml string escape")
        esc = src[i]
        if esc in "\r\n":
            # OCaml string line continuation: backslash + newline + blanks.
            if esc == "\r" and i + 1 < len(src) and src[i + 1] == "\n":
                i += 1
            i += 1
            while i < len(src) and src[i] in " \t\r\n":
                i += 1
            continue
        escapes = {
            "n": "\n",
            "t": "\t",
            "r": "\r",
            "b": "\b",
            "\\": "\\",
            '"': '"',
            "'": "'",
        }
        out.append(escapes.get(esc, esc))
        i += 1
    raise AssertionError("unterminated OCaml string literal")


def _skip_ocaml_comment(src: str, start: int) -> int:
    assert src.startswith("(*", start)
    depth = 1
    i = start + 2
    while i < len(src) and depth:
        if src.startswith("(*", i):
            depth += 1
            i += 2
        elif src.startswith("*)", i):
            depth -= 1
            i += 2
        else:
            i += 1
    assert depth == 0, "unterminated OCaml comment"
    return i


def _binding_expr(src: str, name: str) -> str:
    match = re.search(rf"(?m)^let\s+{re.escape(name)}\b", src)
    if match is None:
        raise AssertionError(f"binding {name} not found in {PG_ML}")
    eq = src.index("=", match.end())
    start = eq + 1
    next_let = re.search(r"(?m)^let\s", src[start:])
    end = start + next_let.start() if next_let else len(src)
    return src[start:end]


def _ocaml_strings(expr: str) -> list[str]:
    strings: list[str] = []
    i = 0
    while i < len(expr):
        if expr.startswith("(*", i):
            i = _skip_ocaml_comment(expr, i)
        elif expr[i] == '"':
            value, i = _parse_ocaml_string(expr, i)
            strings.append(value)
        else:
            i += 1
    return strings


def extract_migrate_statements() -> list[str]:
    """Return SQL statements in Pg.migrate execution order, parsed from pg.ml."""
    src = PG_ML.read_text()
    bindings: dict[str, list[str]] = {}
    for name in ("migrate_sql", "migrate_column_sql", "migrate_index_sql", "stress_ddl"):
        strings = _ocaml_strings(_binding_expr(src, name))
        if not strings:
            raise AssertionError(f"no SQL string literals found in {name}")
        bindings[name] = strings
    if len(bindings["migrate_sql"]) != 1:
        raise AssertionError("migrate_sql must contain exactly one SQL statement")

    req_expr = _binding_expr(src, "migrate_req")
    req_refs = [name for name in bindings if re.search(rf"\b{name}\b", req_expr)]
    if len(req_refs) != 1:
        raise AssertionError(f"expected migrate_req to reference one SQL binding: {req_refs}")

    migrate_expr = _binding_expr(src, "migrate")
    req_pos = migrate_expr.find("migrate_req")
    iter_pos = migrate_expr.find("Lwt_list.iter_s")
    if req_pos == -1 or iter_pos == -1 or req_pos > iter_pos:
        raise AssertionError("unexpected Pg.migrate execution order/shape")

    concat = re.search(
        r"([A-Za-z_][A-Za-z0-9_]*(?:\s*@\s*[A-Za-z_][A-Za-z0-9_]*)+)",
        migrate_expr,
    )
    if concat is None:
        raise AssertionError("Pg.migrate has no @-concatenated SQL statement list")
    concat_names = [part.strip() for part in concat.group(1).split("@")]
    for name in concat_names:
        if name not in bindings:
            raise AssertionError(f"Pg.migrate references unknown SQL binding {name}")

    statements = list(bindings[req_refs[0]])
    for name in concat_names:
        statements.extend(bindings[name])
    return statements


EXPECTED_INDEXES = {
    "risk_runs_updated_idx",
    "risk_runs_entity_idx",
    "risk_runs_portfolio_idx",
    "risk_runs_entity_portfolio_updated_idx",
}


@contextmanager
def _scratch_schema() -> Iterator[psycopg.Connection]:
    schema = f"riskai_pg_migrate_test_{uuid.uuid4().hex[:12]}"
    with psycopg.connect(database_url_from_env(), autocommit=True) as conn:
        conn.execute(sql.SQL("CREATE SCHEMA {}").format(sql.Identifier(schema)))
        try:
            conn.execute(sql.SQL("SET search_path TO {}").format(sql.Identifier(schema)))
            yield conn
        finally:
            conn.execute(sql.SQL("DROP SCHEMA IF EXISTS {} CASCADE").format(sql.Identifier(schema)))


@requires_db
def test_startup_migration_upgrades_legacy_risk_runs() -> None:
    statements = extract_migrate_statements()
    with _scratch_schema() as conn:
        conn.execute(
            "CREATE TABLE risk_runs ("
            "id TEXT PRIMARY KEY, status TEXT NOT NULL, "
            "updated DOUBLE PRECISION NOT NULL, payload JSONB NOT NULL)"
        )
        conn.execute(
            "INSERT INTO risk_runs (id, status, updated, payload) "
            "VALUES ('legacy-row', 'done', 123.5, '{\"legacy\": true}'::jsonb)"
        )
        before = conn.execute(
            "SELECT id, status, updated, payload FROM risk_runs WHERE id = 'legacy-row'"
        ).fetchone()

        for statement in statements:
            conn.execute(statement)
        # Re-running startup migration must be idempotent.
        for statement in statements:
            conn.execute(statement)

        after = conn.execute(
            "SELECT id, status, updated, payload, entity_id, portfolio_id "
            "FROM risk_runs WHERE id = 'legacy-row'"
        ).fetchone()
        assert after is not None
        assert after[:4] == before
        assert after[4:] == (None, None)

        columns = conn.execute(
            "SELECT column_name, data_type, is_nullable "
            "FROM information_schema.columns "
            "WHERE table_schema = current_schema() AND table_name = 'risk_runs' "
            "AND column_name IN ('entity_id', 'portfolio_id') "
            "ORDER BY column_name"
        ).fetchall()
        assert columns == [
            ("entity_id", "text", "YES"),
            ("portfolio_id", "text", "YES"),
        ]

        constraints = conn.execute(
            "SELECT conname FROM pg_constraint "
            "WHERE conrelid = 'risk_runs'::regclass "
            "AND contype = 'c' AND conname = 'risk_runs_entity_portfolio_pair_chk'"
        ).fetchall()
        assert constraints == [("risk_runs_entity_portfolio_pair_chk",)]
        with pytest.raises(psycopg.errors.CheckViolation):
            conn.execute(
                "INSERT INTO risk_runs (id, status, updated, payload, entity_id, portfolio_id) "
                "VALUES ('half-link', 'done', 1.0, '{}'::jsonb, 'e', NULL)"
            )

        indexes = {
            row[0]
            for row in conn.execute(
                "SELECT indexname FROM pg_indexes "
                "WHERE schemaname = current_schema() AND tablename = 'risk_runs'"
            ).fetchall()
        }
        assert EXPECTED_INDEXES <= indexes


@requires_db
def test_startup_migration_fresh_schema() -> None:
    statements = extract_migrate_statements()
    with _scratch_schema() as conn:
        for statement in statements:
            conn.execute(statement)
        for statement in statements:
            conn.execute(statement)

        columns = conn.execute(
            "SELECT column_name FROM information_schema.columns "
            "WHERE table_schema = current_schema() AND table_name = 'risk_runs' "
            "ORDER BY ordinal_position"
        ).fetchall()
        assert [row[0] for row in columns] == [
            "id",
            "status",
            "updated",
            "payload",
            "entity_id",
            "portfolio_id",
        ]
        indexes = {
            row[0]
            for row in conn.execute(
                "SELECT indexname FROM pg_indexes "
                "WHERE schemaname = current_schema() AND tablename = 'risk_runs'"
            ).fetchall()
        }
        assert EXPECTED_INDEXES <= indexes
        stress_tables = {
            row[0]
            for row in conn.execute(
                "SELECT table_name FROM information_schema.tables "
                "WHERE table_schema = current_schema() "
                "AND table_name IN ('factor_definition', 'hierarchy_version', "
                "'factor_model_run', 'factor_beta', 'factor_diagnostics')"
            ).fetchall()
        }
        assert stress_tables == {
            "factor_definition",
            "hierarchy_version",
            "factor_model_run",
            "factor_beta",
            "factor_diagnostics",
        }
