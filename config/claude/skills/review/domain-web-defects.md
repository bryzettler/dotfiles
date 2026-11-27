# Web: Defects

## Defects lenses

- **Effect race** — every fetch or subscription inside an effect. → When the inputs change or the component unmounts, the effect cancels the request or ignores its result (an abort controller, an `ignore` flag, or a query library keyed on the inputs). Two overlapping requests with the slower one landing last is the failure. Where the lint has no `react-hooks` rules, also compare each effect's dependency list against what its body reads.
- **Derived state** — every `useState` seeded from a prop or a query result, and every effect that copies one state into another. → The copy goes stale on the next prop change. The value is computed during render, or the component is keyed so it remounts.
- **Server boundary** (Next.js) — every `"use client"` file, every server action, and every write in a route handler. → A client file imports nothing that reads a secret env var or a database client; a shared module that does either is `server-only`. A write calls `revalidatePath` or `revalidateTag` for every cached page that shows the row, or the page is dynamic.
- **Cache** — every react-query or swr key and every mutation. → The key includes every input the fetcher reads. The mutation invalidates or updates every key it made stale. A `staleTime` or `cache: 'force-cache'` on data the user just changed is the failure.
- **List identity** — every `.map` that renders a list and every `FlatList`. → The key is a stable id when the list can reorder, filter, or hold inputs. An index key on such a list attaches state to the wrong row after a change. A `keyExtractor` whose output can collide is the same defect.
- **Pending** — every form submit and every control that fires a mutation. → The control is disabled or the request is deduplicated while pending, and the error path re-enables it. A double submit that reaches the server twice is a Replay hit for the Value agent.
- **Hydration** — every render that reads `Date.now`, `Math.random`, `window`, locale, or timezone. → It runs client-only (an effect, a `useSyncExternalStore` fallback, `dynamic` with `ssr: false`), or its output is identical on server and client.
- **States and access** — every component that shows async data and every interactive element. → Loading, empty, and error states each render something. Every clickable element is a `button` or a link, or carries a role and a label, and is reachable by keyboard. An icon-only control has an accessible name; a custom pressable in React Native has `accessibilityRole` and `accessibilityLabel`. Severity is low, except a keyboard-unreachable primary action or a missing error state on a money or auth flow, which is medium.

## Pinned additions

Every authorisation check the diff adds has a test with another user's id, and every server action with a session check has a test with no session. Every input validator has a test with a malformed and an oversized input. Every webhook handler has a test with a bad signature and a redelivered event. Every component with an error state has a test that renders it.
