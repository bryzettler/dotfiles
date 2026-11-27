# Review: fix re-review

The check that `review` and `address-review` both run on a fixer's diff.

Run the fix, then read it.

1. **Run** — the "Revert check" in `review-rules.md` in this folder, on the fixer's diff: every guard and call site the fix adds or changes. A fix that touches a migration, a lock, a transaction boundary, or a cursor also runs against a disposable instance of the real backend, started with the backend command, with rows in the table or accounts on the chain, on the concurrent or failing path the finding named. When the backend command is "none" or the instance does not start in five minutes, mark the item `unproven` with the backend named. Every report and reply about that item says so.
2. **Read** — the fixer's diff against the six lenses a fix most often trips: **Safe side**, **Failure mode**, **Neighbours**, **Pinned**, **Legit path**, **Fix chain**. Fix chain asks whether this fix patches a hazard an earlier fix on the branch made; when it does, the finding is the earlier design choice, and the resolution is **Redesign**.
3. **Claims** — every text that names a symbol, flag, or behaviour the fix touches: `grep -rn '<symbol>'` across `.changeset/`, doc comments, READMEs, and the PR body. Read each hit sentence against the new code. A sentence the fix made false is a **claim** item for the follow-up `fixer` run (the PR body goes to `<scratchpad>/pr-body.md`).
4. **Remainder** — per finding, compare the fix with the finding's whole scenario, not only its anchor line. Name each part the fix does not close (an export left in place, a sibling left unguarded, a test left unwired). That part goes to the follow-up `fixer` run, or the item is a partial fix and its reply names the part that remains.

Done when every fixer edit is red under its mutants in a test a workflow runs, is proven against the backend or marked `unproven`, passes the six lenses, has its claims swept and its remainder named, or one follow-up `fixer` run has landed the corrections.
