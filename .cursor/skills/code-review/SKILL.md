---
name: code-review
description: "Review changes since a fixed point (commit, branch, tag, or merge-base) along two axes: Standards and Spec. Use when reviewing a branch, PR, or work-in-progress changes."
---

Two-axis review of the diff between `HEAD` and a fixed point:

- **Standards**: does the code conform to this repo's documented coding standards (`AGENTS.md`, `CONTRIBUTING.md`, etc.) and avoid Fowler code smells?
- **Spec**: does the code faithfully implement the originating issue / spec?

## Process
1. **Pin the fixed point**: capture `git diff <fixed-point>...HEAD` and `git log <fixed-point>..HEAD --oneline`.
2. **Identify the spec source**: issue references in commits, user-supplied path, or `docs/` spec matching the branch.
3. **Identify standards sources**: `AGENTS.md` and any repo standards docs, plus Fowler's smell baseline (Mysterious Name, Duplicated Code, Feature Envy, Data Clumps, Primitive Obsession, Repeated Switches, Shotgun Surgery, Divergent Change, Speculative Generality, Message Chains, Middle Man, Refused Bequest). Repo standards always override baseline smells; skip anything tooling enforces.
4. **Report under separate `## Standards` and `## Spec` headings** without merging or reranking across axes. End with a one-line summary of total findings per axis and the worst issue within each axis.
