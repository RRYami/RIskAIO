---
name: diagnosing-bugs
description: Diagnosis loop for hard bugs and performance regressions. Use when debugging or investigating something broken, throwing, failing, or slow.
---

# Diagnosing Bugs

A discipline for hard bugs and performance regressions. Redact every secret (`<REDACTED>`) in commands, outputs, and artifacts.

1. **Phase 1 — Build a feedback loop**: Create one fast, deterministic, red-capable command that reproduces the exact user symptom before hypothesising.
2. **Phase 2 — Reproduce + minimise**: Watch it go red on the exact symptom, then shrink the repro until every remaining element is load-bearing.
3. **Phase 3 — Hypothesise**: Generate 3–5 ranked, falsifiable hypotheses ("If X, then changing Y makes the bug disappear").
4. **Phase 4 — Instrument**: Change one variable at a time; prefer debugger/REPL or targeted boundary logs tagged `[DEBUG-xxxx]`. For perf regressions, establish a baseline measurement first, then bisect.
5. **Phase 5 — Fix + regression test**: Write a failing regression test at a real seam before applying the fix, watch it pass, and re-run the un-minimised Phase 1 loop.
6. **Phase 6 — Cleanup**: Remove all `[DEBUG-...]` logs and throwaway scripts, and state the root cause in the commit/PR message.
