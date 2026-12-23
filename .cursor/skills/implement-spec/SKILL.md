---
name: implement-spec
description: Implement a spec and its dependency-linked ticket graph on an integration branch by working the unblocked frontier.
---

# Implement Spec

Execute a spec and its ticket dependency graph cleanly:
1. Read the spec and tickets to map the blocking edges and unblocked frontier.
2. Work each unblocked frontier ticket on a clean branch/worktree based on the integration branch, verifying with tests before merging back.
3. As tickets merge, advance the frontier and kick off newly unblocked tickets in parallel.
4. Once all tickets are complete, run a two-axis `code-review` (Standards + Spec) on the integration branch and fix any issues before marking the PR ready for review.
