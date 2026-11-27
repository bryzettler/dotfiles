# CI: Value

## Entry map

The **secret-scope map**: every job that can read a secret, a signing key, a deploy token, or a `GITHUB_TOKEN` with write permission, and under each job every step that runs code: each `run:` script and the files it calls, each `uses:` action with its ref, and each package install with its lockfile. Every line of code on that map runs with the secret in reach. Then the **trigger map**: every trigger, and for each one which fields of the event the author of a PR, issue, or comment controls.

## Value lenses

- **Secret scope** — every job on the secret-scope map. → The secret is exposed only to the steps that use it (`env:` on the step, not the job), and no step before or beside it runs third-party code: a package install, `npx`, a post-install script, an unpinned action. A build that needs `pnpm install` runs in a job without the key and hands its artifact to the signing job.
- **Pinning** — every `uses:` and every downloaded tool. → Third-party actions are pinned to a full commit sha, not a tag or branch. Downloaded binaries are pinned by version and checked against a hash kept in the repo; a hash fetched from the same host as the binary proves nothing. One tool pinned in three places is three places to drift: name the single source.
- **Author-controlled input** — every `${{ github.event.* }}`, `github.head_ref`, or branch name used in a `run:` script, an `if:`, or a skip condition. → The PR author chooses it. Inline in `run:` it is shell injection; pass it through `env:` and quote it. As a skip or gate condition it lets the author choose the gate. `pull_request_target` and `workflow_run` run with secrets on the author's code only when the job checks it out: name the checkout ref.
- **Permissions** — every workflow and job. → `permissions:` is set at the narrowest scope the job needs. A missing block inherits the repository default, which may be write-all.
- **Silent skip** — every verification step: a hash check, a signature check, a verify-build step. → When it cannot run it fails the job or prints a warning the run summary shows. A check that skips quietly on a missing tool passes the deploy it was guarding.
