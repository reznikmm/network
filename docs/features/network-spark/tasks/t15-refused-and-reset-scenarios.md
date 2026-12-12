---
id: T15
title: "Add loopback scenarios for a refused connect and a peer reset"
layer: "tests"
deps: ["T6", "T13"]
blocks: ["T18"]
acs: ["AC-03", "AC-07"]
files_hint: ["testsuite/src/test_failures.ads", "testsuite/src/test_failures.adb"]
owner: "Max Reznik"
estimate: "S"
context_budget: "S"
status: "done"
step: "COMMIT"
---

<!-- The governing rule of this file: **inline the slice the task actually needs, name where it came
from, and keep the link as the fallback for when the slice turns out not to be enough.** A task is
self-contained: it carries its own context instead of sending the executing agent off to reconstruct it.

Every inlined chunk ends with a one-line **provenance signature**:
`<file> §<section>, <identifier>, verbatim|abridged` — e.g. `spec.md §5, AC-02, verbatim`,
`data-model.md §Entities, table order, abridged`. Never «see the spec».

**Inline budget.** Exactly what THIS task needs: only its own acceptance criteria, only the
data-model fields and endpoints it touches. Cut a long chunk to the essential, mark it `abridged`,
and link the full text. `context_budget` in the frontmatter carries the measured number, and an `L`
either gets split or gets its `# justified:` reason on that line — the `tasks` skill checks both.

**Divergence risk.** An inline is a snapshot taken at breakdown time; upstream can move after it.
The source always wins — which is exactly why every chunk carries a signature pointing at where the
truth lives.

**To the executing agent:** work from what is inlined here. If a slice is insufficient, ambiguous,
or contradicts the code in front of you, open the named file for the full text and follow that.
Do not invent the missing part. -->

# T15 — Add loopback scenarios for a refused connect and a peer reset

## Place in the sequence

- **Blocked by:** T6 — loopback peer, T13 — Shutdown · **Blocks:** T18 — CI workflow · **Wave:** 9 (parallel with T14, T16, T17).
- **Lane:** own lane.

## Why (user story)

> **As an** Application developer
> **I want** every failure reported as an Error kind with the operating-system error code, and a function that gives a human-readable description of each Error kind
> **So that** I can branch on the kind without exception handlers and still log a readable message
>
> — `spec.md §4, US-04, verbatim` · full text: [spec.md](../spec.md)

This task checks the two failure paths end to end through the public API.

## Inlined context

> a reset scenario using a peer that closes with a zero linger time; a refused-connect scenario that accepts either outcome of spec AC-03
>
> — `sad.md §10, QG-2 How verify, abridged` · full text: [sad.md](../sad.md)

> refused ← `ECONNREFUSED`; […] reset ← `ECONNRESET`, `EPIPE`, `ECONNABORTED`
>
> — `sad.md §8, Operating-system codes to Error kinds, abridged` · full text: [sad.md](../sad.md)

**Fallback:** insufficient or contradicted by the code → read the named file in full
([spec.md](../spec.md) · [sad.md](../sad.md)). Do not guess.

## Data delta

No DB changes.

## API contract

Internal — no API surface (uses the public API).

## Acceptance criteria

### AC-03 — error

> **Given** nothing is listening on a loopback port
> **When** the Application developer calls Connect with that address and lets the Manager process events
> **Then** exactly one of two outcomes happens, depending on when the operating system reports the refusal: either Connect itself returns the Error kind "refused" with the operating-system error code, and the Listener is not handed to the Manager and receives no event; or the Listener receives rejected exactly once with the Error kind "refused" and the operating-system error code, and receives neither connected nor a Stream; rejected is the terminal event of that connection (no closed follows it), and the Manager releases the Listener after the rejected callback returns
>
> — `spec.md §5, AC-03, verbatim` · full text: [spec.md](../spec.md)

### AC-07 — error (peer reset)

> **Given** a connected Stream
> **When** the peer resets the connection
> **Then** the library closes both directions itself, the Listener receives input closed and output closed, each carrying the Error kind "reset" and the operating-system error code, and then closed, once each, and no open descriptor or Manager registration remains for that connection
>
> — `spec.md §5, AC-07, verbatim` · full text: [spec.md](../spec.md)

## Checklist

- [ ] `Test_Failures.Test_Refused`: T6 closed-port helper; accept either outcome; assert `Refused` + non-zero code, no connected, no closed, `Holds_Listeners` false after delivery — `testsuite/src/test_failures.ads/.adb`
- [ ] `Test_Failures.Test_Reset`: T6 *reset* peer; assert input closed and output closed each once with `Reset` + code, then closed once and last; descriptor count back to the value after `Initialize`
- [ ] Register both in `testsuite/src/testsuite.adb`

## Edge cases

| Case | Behaviour |
|---|---|
| refusal reported by `Connect` itself | Listener still owned by the test; freed with `Free`; no event recorded |
| reset found by a write inside can write | same events as a reset found while waiting |

## Definition of Done

- [ ] `Test_Refused` and `Test_Reset` pass in `alr -C testsuite/ run`, 20 consecutive runs locally
- [ ] no `null;` exception handler; `gnatformat` leaves no diff
