# CI: Defects

## Defects lenses

- **Step outputs** — every `steps.<id>.outputs.<name>` and `needs.<job>.outputs.<name>` read. → The id and the name exist and the step writes them on the path that reaches the read. A wrong id reads as an empty string, and an empty string in an `if:` is false.
- **Cancel path** — every cleanup step: a buffer close, a lock release, a temp-account teardown. → Its condition covers cancel as well as failure (`always()` or `cancelled() || failure()`, not `failure()` alone), and every job that holds state has `timeout-minutes`. A job killed at the 6-hour default leaves the state behind.
- **Cache** — every `actions/cache` or setup-action cache. → The key changes whenever the cached content should, and `restore-keys` is either absent or matches a key some job writes. A restore key that no job writes is dead config; one that restores a stale tree into a build that trusts it is a defect.
- **Loose match** — every regex, glob, or `startsWith` that selects tags, branches, or paths. → Anchor it and name a string it wrongly admits (`v1.2.3-rc` against `^v\d+\.\d+\.\d+`, `programs/foo-bar` against `programs/foo*`).
- **Change detection** — every script that decides which packages, programs, or crates to build or deploy. → Walk the full transitive dependency set, not one hop, and confirm a change to a shared crate or lockfile selects every dependent. Re-derive the output on a fixture where A depends on B depends on C and only C changed.

## Pinned additions

A change-detection script: a transitive fixture, and a change to a shared file. A tag or path matcher: the near-miss string it must reject. A cleanup step: a test or a documented dry run of the cancel path.
