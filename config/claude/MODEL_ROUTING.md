# Model Routing

Fable reasons better about 3rd-, 4th-, and 5th-order consequences. Since Fable 5.2 (2026-11), Fable also matches or beats Opus on coding at every effort level (FrontierCode 2.0: 49.1 at xhigh against 45.5; at high, the Opus score for half the cost). Opus stays where tool-call speed decides: Opus 5.5 returned a tool call about 1.5 times faster than Fable 5.1, and Fable 5.2 latency is not measured yet.

Never run Fable 5.2 at `max`: it scores below xhigh on FrontierCode (about 45.7 against 49.1) at about 3 times the cost.

## Main loop (Opus, the session default; Fable advises)

- Handle spec planning, debugging, wayfinder, and grilling here.
- Handle trivial, mechanical, and explicit tasks (specific file/line, clear command) here with direct tools.
- Keep tasks that need conversation context or back-and-forth here.
- Call the Fable advisor at decision points. If you launch with `--model fable`, skip it: a second Fable rereading the transcript adds cost, not reasoning.

## Subagents

- Implementation of an approved plan: `implementer` (Opus, effort medium). Use `implementer-deep` (Fable, effort high, no advisor) only for money, authority, on-chain, migration, concurrency, or open-design work: it reasons through the whole run for about the cost of Opus at high plus advisor calls.
- Consequence tracing: `tracer` (Fable, effort high). Value runs on Fable: a loss of funds lives three or four layers from the diff. Defects proves each hit by a run or a quoted `file:line`, so its hits go straight to the report without a verifier. Defects runs on Fable as a trial: `review/tools/defects-timing.py` measures it against the Opus baseline, and `review/RATIONALE.md` holds the start date and the pass bar. If the trial fails, put `model: "opus"` back on the Defects dispatch.
- Verifying Value hits, contradictions, audit rejects, and address-review findings: `verifier` (Opus, effort medium). The packet narrows the read, and Opus returns each tool call about 1.5 times faster.
- Pinning a review or an address-review run: `scout` (Sonnet, effort medium). A script does the mechanical half, and the rest is a fixed procedure. Set the effort on every Sonnet agent: its default is high.
- Rubric and research work: Standards and the implement-tickets explorer run on Sonnet at effort medium.
- Every other subagent runs on Opus, including orchestrating wrappers (the implement-tickets scout, Spec, fixer, the implement-tickets reviewer wrapper).

## Advisor

`advisorModel: fable` is set globally. Opus subagents inherit it and get Fable at their decision points without running Fable throughout.

An advisor call resends the caller's whole context to Fable with no cache, about 100k input tokens per call. Keep it where a decision is made:

- On: the main loop (`/advisor off` for a session that does not need it) and `implementer` after a repeated error.
- Off: `implementer-deep`, since it runs on Fable, `tracer`, since Value already runs on Fable and Defects settles by a run, `verifier`, since its packet already narrows the decision, and `scout`, since its brief is a procedure. Off for `general-purpose` orchestrators too: each skill's prompt to them ends with "Do not call the advisor."

Agent frontmatter cannot remove the advisor: `disallowedTools` and `tools` filter normal tools but not this server tool (tested on 2.1.291). Only a prompt line turns it off for one agent; `implementer` made 1 call in 14 days under such a line.

For a session that needs Fable's reasoning throughout, launch with `claude --model fable` and run `/advisor off`.
