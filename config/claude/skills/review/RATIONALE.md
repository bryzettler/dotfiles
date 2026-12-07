# review: rationale

Why the skill is shaped this way. No step reads this file. Read it before you change a step.

## Agents and models

- `REVIEW.md` is the code owners' file for the reviewer (the convention in the same write-up): what matters, what to skip, which paths to ignore. It joins the standards sources, so the Standards axis reads it.
- Standards and Spec are the two axes of `mattpocock-skills:code-review`, carried in-house so the plugin text and its aggregation stay out of the main loop. They are separate agents so that neither budget crowds the other, and so that a bug can be found twice.
- Defects and Value run as `tracer` (high): their job is to trace a change to its second- and third-order consequences. Value runs on fable, because a loss of funds lives between layers. Since 2026-10-18 Defects runs on opus: it proves each hit by a run, and opus returns a tool call about 1.5 times faster. Judge that change against `~/.claude/review-misses.md`: a Defects-class miss that a fable round would have seen sends it back. Since 2026-11-09 Defects runs on fable again, as an experiment: Fable 5.2 beats Opus on coding benchmarks, and its latency is not measured. `tools/defects-timing.py --since 2026-11-09` compares it against the baseline from subagent transcripts up to that date: Opus 5.5 at 4.2 s median and 19.4 s p90 per model turn, 6.4 minutes per run (163 runs); Fable 5.1 at 7.7 s, 47.3 s, and 8.3 minutes (48 runs). After about five fable runs, keep fable if its median turn is within about 1.3 times Opus and `review-misses.md` gains no new Defects-class miss. Otherwise restore `model: "opus"` on the Defects dispatch. A Value verifier and an audit recheck run as `verifier` (opus, medium): the packet or the rejected line narrows the read, and across two `address-review` runs Opus returned a tool call in 7 to 12 seconds against 9 to 18 for Fable at medium and 11 to 22 at high. Spec, the revert-check verifier, and `fixer` run on `opus`: their job is execution against a fixed procedure. Standards runs on sonnet at medium since 2026-10-18: it checks a rubric, and its findings must clear the +EV bar anyway. The scout runs as `scout` (sonnet, medium): `tools/pin.py` does the mechanical half, the scout is serial on the critical path, and the models page rates Sonnet faster than Opus at half the price. `fixer` and the revert check stay on Opus until a run shows the Sonnet scout is clean: a bad fix costs a round. Routing lives in `~/.claude/MODEL_ROUTING.md`.
- A Defects hit gets no verifier: the tracer proved it by a run or a quoted `file:line`, and a second read of the same lines adds cost, not evidence.
- Splitting Defects and Value above about 1500 lines keeps any one agent from skimming. Defects splits by directory because its lenses read one function at a time. Value splits by flow because a loss of funds lives between layers: on #1345 the hook and the API quoted one cron job two ways, and directory slices handed each side to a different agent, so no Value agent saw both.

- The "leans on" rule for older code sits in `verdicts.md` and again in `brief-defects.md` and `brief-value.md`, on purpose: the tracers do not read `verdicts.md`, and without it they file a moved helper's bug as a pre-existing suspicion.

## Cost budget

One scout (none in a `since` round that names a manifest), four axes (more when split by size, fewer in a delta round or when an axis is skipped), at most two Value verifiers per wave over two waves, one audit verifier per 25 rejected lines, one revert-check verifier at triage and one at the fix re-review, one `fixer`, at most one follow-up `fixer`. A delta round reviews the change since the last round, not the PR.

## Execution

- A clean diff is not yet a proven one: reading is not running. The axes run only narrow proofs, never the test suite, so the gate needs execution evidence.
- The main loop starts the test runs in the same message as the axes, so the run overlaps the review instead of delaying it. That run is the only test run the review pays for: the fixer proves its own edits with narrower commands.
- The revert check exists because reading a test is not running it.
- A fix that flips a default, adds a guard, or adds a test is where a second round with a human reviewer usually starts, so the fix re-review runs the fix, not only reads it.
- An audit on an unchanged dependency tree repeats the base's result, and a workspace audit can take minutes: hence audits only on a manifest or lockfile change.
- The scout's tooling is deterministic and near free. Hence `tools/pin.py`: the fixed point, the checkout, the domains, the greps, and the checks are a script's work (5 seconds on wallet-app #1055), and the scout keeps only the judgement.
- Triage waited for every axis before any verifier started, so the Value verifier (4.2 minutes on wallet-app #1055) began after the slowest tracer (9.4 minutes on #1345). Hence the first verifier wave at the Value return. It now waits for the Defects return too and folds first: on #1340 every Value hit also stood in a Defects return with a quoted `file:line`, so a wave at the Value return verified hits that need no verifier. The wait is the gap between the two tracers, 2 to 4 minutes on that trial.
- Tracers and verifiers do not query live state. On #1340 all eight trial tracers probed mainnet `getProgramAccounts`, every probe returned nothing, and one tracer took the empty result as proof and dropped the main bug to a suspicion. Triage carries a live-state question as open anyway.
- The main loop does not call the advisor. In the week after the Oct 7 change, 31 main-loop sessions still made 82 advisor calls, about 100k uncached tokens each, while the subagents made 15.
- On #1345 single commands ran 44 to 126 seconds: searches from `~/.cargo/registry`, sibling checkouts, and `find` from a parent directory. Hence dependency sources in the manifest, and the bounded-search rule in `tracer` and `verifier`.
- Branch mode reviewed "HEAD plus uncommitted changes", a state with no sha. `ts-signatures.mjs` reads both sides with `git show`, so it saw none of the uncommitted work: on the Delta review of an `address-review` fix diff it compared HEAD with HEAD. Hence `tools/snapshot.py`: the scout names the working tree as a commit, and the revert check builds its worktree from one in place of applying a diff by hand.

## Convergence

The Claude Code team's review write-up (Addy Osmani, 2026-10-26) logged one PR that cycled more than fifty times overnight between an agent author and an agent reviewer, and found by `git blame` that about 59% of re-flagged lines had been there since the first pass. Hence the Round cap in `pr-mode.md`: from round 4, only defects, designs, and Value findings, and a **Blocking: approach** question in place of more nits. `pin.py` counts rounds from GitHub (marked reviews, or `fix: address review` commits on an own PR), not from the state file, so a lost state file cannot reset the count. Every posted body carries the marker for the same reason: a comment review with no inline comment must count.

## Spec

The PR body is the strongest spec a PR has: every sentence in it is a claim the Spec and Contract lenses can test.

## Value

Work the entry map and the input constraints before any arithmetic: a math error costs a share, a forwarded authority costs the vault. A medium or low Value hit stands on its quoted `file:line` because Defects runs the failures that lose nothing.

## PR mode

Authors apply fences and skim prose: a finding that leaves Draft without its own code block comes back next round as a new finding, at full price.

## Lenses

Lens edits start from `~/.claude/review-misses.md`, which `address-review` appends to when a human finds what a round missed. Group its entries by `Seen:` first: a miss seen as cleared or unverified is fixed in the brief rule or triage step that let it through. Group the rest by lens; a lens with repeat misses needs sharper wording, and "no lens" entries that share a class need a new lens. The briefs repeat the "leans on" rule from `verdicts.md` on purpose (see Agents and models).

## Clearing, not wording

A blind second round on #1345 ran after the lenses were patched from the human review of the first, and seven of the eleven logged classes recurred with their lens in place. None was a wording miss:

- Agents cleared the item with a reason the briefs forbid in spirit: "rename only", "unchanged from base", "the changeset documents it". Hence the clear-reason rule in both tracer briefs.
- The line reached the axis without the lens: Defects quoted a float round trip, but Arithmetic lived in the Value brief; Value quoted a truthy probe, but Falsy branch lived in the Defects brief. Hence `lenses-shared.md`.
- A slice owned every send path and built no parity table. Hence the parity table in the return.
- One worked example covered one arm of a funding expression; the double count lived on the other. Hence one example per arm.
- Triage step 5 sent hits but no suspicions to the verifiers, so four items sat unread in suspicion lists. Hence suspicions to verifiers.
- The Contract lens said "major", which is wrong under `0.x`; the real miss was a needless break.

The misses log could not show any of this: it named the lens that should have fired, and the returns that showed the lens firing and being cleared were not kept. Hence the kept returns and the `Seen:` field in `address-review`.

## Audited clearances

A third blind round on #1345 (head `1d50617e8`) ran with every rule above in place, and the human reviewer still found eleven classes the round did not. Every one sat in a "checked, nothing" line, cleared with a reason the briefs already forbid ("same as develop", "README documents it") or with a restatement of the code ("per-call > env > node ∩ signer" is the reorder, written as its own clearance). The rule existed; nothing read the lines against it. Triage read coverage lists only "when a verdict needs that context", which is never.

- A rule an agent applies to its own work is a request. A check the main loop runs on the output is a gate. Hence the coverage audit in `triage.md`, run by `tools/audit-coverage.py`, not by reading.
- The audit can only check what the line states. Hence the typed fields in `return-rule.md`: `sig:`, `arms:`/`examples:`, `probe:`, `order:`, `parity:`, `lenses:`. A field forces the check, and a field that shows the hit makes the clearance self-refuting.
- Some classes need no judgement at all. A sync-to-async export and an async body with no await are syntax: `tools/ts-signatures.mjs` finds them in the scout, and triage confirms them as tooling hits.
- A verifier dismissed a traced wrong outcome because the README documented it, which `verdicts.md` already forbids. Hence the dismissal check in triage step 6.
- A parity table had the differing cell ("kit throws at compile" beside fallbacks) and called it clean, because the rule named only empty and doubled cells. Hence differing outcomes in Neighbours.
- The Quote lens named the lifecycle steps, but nothing made the return show each step, so `close` was never walked and an account `create` charges for and `close` never refunds went unseen. Hence one coverage line per lifecycle step in `brief-value.md`.
- The round approved nothing and posted nothing, so Persist never ran and `address-review` would have logged "returns not kept". The main loop also condensed returns after a compaction. Hence persist on every gate path, and each axis writes its own return file.
- CI tails were sampled (3 of 23 failing lanes). Hence one tail per failing check in the scout.

## Fix rounds

- PR #1345, round 5979983: 7 of the reviewer's 10 findings sat on lines our own `fix: address review` commit wrote. The Fix re-review mutated guards and call sites only, so a narrowed predicate (`&& k.isSigner`), a sync-to-async export, and a test no workflow ran all passed. Hence revert-check targets for predicate terms, changed signatures, and cited tests, and "a test no workflow runs is green".
- The same round left a changeset sentence false and replied "fixed" to a partial fix. Hence the Claims and Remainder steps in the Fix re-review, and the Contract rule that a changeset sentence holds at the head, not at the commit that wrote it.
- The audit rejected 160 of 288 lines and the main loop then skipped the audit tracers; a real reject (a cache-lag amount line) went with them. Many rejects were noise: a `.changeset/` path matched the forbidden word "changeset", and agents put free text in `sig:` on changesets and workflows. Hence the audit reads only the reason, a non-code item's `sig:` and a `probe:` with no `admits` are WARN, and "no step is skipped for volume". On that round the audit now gives 128 REJECT and 31 WARN. A missing `lenses:` stays REJECT: the field is the check.
- The Delta review of an `address-review` run took 16.7 of 26.5 minutes on wallet-app #1055 and about 13 of 30.5 on #1345. `review <sha>` resolved to a full branch review with that base: a scout, and four axes when the scopes ran. Hence the `since` argument: the caller's manifest replaces the scout, and the delta round runs Defects and Value only.
- One `implement-tickets` run on a 30-line change (helium-program-library, 2026-10-09) spent 55 of 62 minutes in review, and the delta round took 34.5. Its revert check ran 20 targets in one worktree, 35 seconds each, 12 minutes; round 1 ran 15 across several worktrees in 2.4. About 9 of the 20 repeated guards round 1 had recorded red. Hence parallel worktrees, one mutant per guard, and no repeat of a prior round's red target.
- On the same run the delta round ran Value on a diff the round 1 scout had cleared, because `pin.py` tags any file that imports `@solana/web3.js` as `solana`. It cost a tracer, three verifiers, and about 5 minutes, for one spec question answered `keep`. Hence the delta round takes the manifest's Value decision.
- Round 1 mutated each row of a new lookup table one way, and round 2 found two rows green under another. Hence table rows as a target, mutated both ways.
- A delta round on a 334-line test-only delta (helium-program-library #1353, 2026-10-12) took 19.5 minutes and found nothing. The audit rejected 16 of 41 lines, all on test items: `AMOUNT` matched helper names (`balance`, `rent`, `fund`) and `it` titles, and a test item had no legal `sig:`. The Defects verifier for them ran 7.4 minutes on the critical path. Hence no `sig:` and no amount rule on a test-file item, `(1) (2)` examples, and a field line counts only as a list item. A follow-up cleared in prose with no `lenses:` stays REJECT. Value ran 4 minutes on a delta with no handler in it; hence the test-tree rule in the PR delta round. The Defects tracer spent 9 of 29 calls on a check that was green on the head; hence one line for a green check with a failed attempt. Each return was written twice, file then final message, about 40 seconds per agent; hence the coverage list in the file only. `prior_round` saw only reviews with marked inline comments, so an approval never moved `<last>`, and `pin.py` dropped `--since` in PR mode.
- The test file waited on a 2-second poller in real time: 26 seconds a run, about 50 runs over the two rounds. Hence the real-time wait as a Pinned hit.

## Domains

- CI: a release or deploy workflow is where a key, a token, or an upgrade authority meets code the public can influence, so it gets the same scrutiny as the program it ships.
- Solana lens sources: the sealevel-attacks catalogue, the Neodyme pitfalls, and the Cashio, Wormhole, Jet, Solend, Candy Machine, and SPL lending post-mortems collected at github.com/sannykim/solsec, and the Token-2022 checklist in the solana-foundation/solana-dev-skill security reference.
- Solana additions of 2026-11-27 come from solana-dev-skill 2.8.0 (commit c9da262). They map to no logged miss except the client lenses. Each is one clause on an existing lens or a rare grep term. From `security.md`: transient owner spoofing (Root of trust), the user-supplied-program executor (CPI target), and slot or epoch boundaries (Free option). From `programs/design-patterns.md`: flash-loan introspection (Signature). From `anchor/migrating-v0.32-to-v1.md` and `compatibility-matrix.md`: `resize`, `dup`, `Migration<`, `LazyAccount`, and the `@anchor-lang/core` package in `pin.py`. From `testing.md`: Mollusk, Surfpool, and Trident. Backdoors, upgradeable dependencies, the 10 KiB realloc limit, agent-safety rules, and toolchain errors stayed out: they are policy or lint, not a lens.
- `domain-solana-client.md` holds the client lenses (v1 decoding, fee units, blockhash, token program, log parsing). They come from the same repo's `transactions-v1.md`, `compatibility-matrix.md`, `kit/gotchas.md` (blockhash after estimation), `payments.md` (reconcile before re-signing), and `security.md` (log spoofing), and are its claims, not checked against a validator; the v1-tx misses in `review-misses.md` (`resolveTxVersion`, `toVersionedTx` with lookup tables, the payer truthy probe) are the logged evidence. The split also keeps the 14 KB of program lenses out of a client-only diff: before it, any file that imported `@solana/web3.js` loaded them into both Defects and Value. Rust in a crate that depends on `anchor-lang` or an `spl-*` crate gets both Solana domains when it imports `solana_client`, `anchor_client`, or Yellowstone, because off-chain bots and CLIs take those dependencies to decode accounts. The Rust match leaves out `solana program`, because program comments use those words.
- Each domain is three files since 2026-11-27: `domain-<domain>.md` holds the Tooling the scout and `pin.py` read, `-defects.md` the Defects lenses and Pinned additions, and `-value.md` the entry map and Value lenses. An agent reads a whole file, so a pointer to one section saved nothing: Defects on a program diff loaded 11 KB of Solana Value lenses it never used.
- `fix-rereview.md` split from `review-rules.md` on 2026-11-27. Only the main loop and `address-review` run the Fix re-review, after a fixer. Defects agents and triage name only the Revert check, so they no longer carry the 1.9 KB re-review text.
- Web, CI, and database additions of 2026-10-22 (weakest parallel path, second-order input, open redirect, JWT and OAuth checks, same-host checksum, derived copies, the OPEN deciding fact) come from the Cloudflare security-audit skill. They map to no logged miss; they went in because each is one clause on an existing lens, and the new grep terms are rare enough not to widen Value scope. Its verifier opener ("try to refute it") and its boundary-and-result gate stayed out: every logged miss is an under-report, and both push toward dismissal.
- Superseded (in `lenses-shared.md`) and the Solana lint-config record come from the flint.trade post "Fragile code is bad code", checked against the misses log: an export a fix should have removed stayed public (#1345), and two copies of one shape check disagreed on raw input. The post's syntactic rules (no `as`, `NonZero` divisors, no wildcard arms) are lint rules, so they live in the grep and the lint-config record, not in a lens.
- A second pass on the same post (2026-12-07) added four things. First, the runtime-check follow-up in `triage.md` and address-review step 5: the fixer's minimal edit is a runtime check at one call site, which is the post's fragile shape, so the fix lands and a ticket carries the type. Second, the second-way-in clause on Superseded. Third, the name-derived discriminator on Lifecycle, with its Pinned fixture. Fourth, the Invariants pointer in both implementer agents, because "match the existing style" otherwise copies the runtime checks around the new code. None maps to a logged miss except the follow-up, which is supported by #1345 (two copies of one check disagreed). Each is one clause.
