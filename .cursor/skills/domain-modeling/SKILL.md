---
name: domain-modeling
description: Build and sharpen a project's domain model. Use when discussing codebase terminology, writing or editing a GLOSSARY.md, or recording or editing an ADR.
---

# Domain Modeling

Actively build and sharpen the project's domain model as you design: challenging terms, inventing edge-case scenarios, and writing the glossary and decisions down the moment they crystallise.

## File structure
- Single context: `GLOSSARY.md` at repo root and `docs/adr/NNNN-slug.md`.
- Create files lazily only when you have something concrete to write.

## Rules
- **Challenge against the glossary**: call out terms that conflict with `GLOSSARY.md`.
- **Sharpen fuzzy language**: propose precise canonical terms for overloaded words.
- **Cross-reference with code**: surface contradictions between stated rules and actual code.
- **Keep `GLOSSARY.md` free of implementation details.**
- **Offer ADRs sparingly**: only when a decision is (1) hard to reverse, (2) surprising without context, and (3) the result of a real trade-off.
