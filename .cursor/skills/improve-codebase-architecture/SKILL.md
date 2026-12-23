---
name: improve-codebase-architecture
description: Scan a codebase for deepening opportunities (turning shallow modules into deep ones), present ranked candidates, and grill through the chosen refactor.
---

# Improve Codebase Architecture

Surface architectural friction and propose **deepening opportunities**: refactors that turn shallow modules into deep ones for testability and AI-navigability.

Use the vocabulary from `codebase-design` (**module**, **interface**, **depth**, **seam**, **adapter**, **leverage**, **locality**) and respect `GLOSSARY.md` and ADRs in `docs/adr/`.

## Process
1. **Explore (YAGNI-scoped)**: Focus on the named subsystem or recent hot spots from `git log --oneline`. Identify shallow modules, pass-throughs (deletion test), leaky seams, and hard-to-test code.
2. **Present candidates**: For each candidate, show Files, Problem, Solution, Benefits (locality, leverage, testability), Before/After diagram, and Recommendation strength (`Strong`, `Worth exploring`, `Speculative`), ending with a Top recommendation.
3. **Grilling loop**: Once a candidate is picked, sharpen constraints, seam placement, and glossary/ADR updates before writing code.
