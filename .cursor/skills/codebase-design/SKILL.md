---
name: codebase-design
description: Shared vocabulary and principles for designing deep modules, clean seams, and testable interfaces. Use when designing or improving module architecture.
---

# Codebase Design

Design **deep modules**: a lot of behaviour behind a small interface, placed at a clean seam, testable through that interface.

## Glossary
- **Module**: anything with an interface and an implementation (function, class, package, or slice).
- **Interface**: everything a caller must know (types, invariants, ordering, error modes, config, performance).
- **Depth**: leverage at the interface — much behaviour behind a small surface area.
- **Seam**: the location where a module's interface lives so behaviour can vary without editing callers.
- **Adapter**: a concrete implementation satisfying an interface at a seam.
- **Leverage**: caller capability per unit of interface learned.
- **Locality**: change, bugs, knowledge, and verification concentrated in one place.

## Principles
- **Depth is a property of the interface**, not the implementation.
- **The deletion test**: if deleting a module makes complexity vanish, it was a pass-through; if complexity spreads across N callers, it earns its keep.
- **The interface is the test surface**: callers and tests cross the same seam.
- **One adapter = hypothetical seam; two adapters = real seam.**
- **Designing for testability**: accept dependencies instead of creating them; return results instead of hiding side effects; keep surface area small.
