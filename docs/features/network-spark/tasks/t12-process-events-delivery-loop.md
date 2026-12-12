---
id: T12
title: "Implement Process_Events: one bounded wait, then deliver pending events one callback at a time"
layer: "app"
deps: ["T10", "T11"]
blocks: ["T13"]
acs: ["AC-01", "AC-11", "AC-16", "AC-17"]
files_hint: ["source/network-generic_managers.ads", "source/network-generic_managers.adb", "testsuite/src/test_managers.ads", "testsuite/src/test_managers.adb"]
owner: "Max Reznik"
estimate: "M"
context_budget: "M"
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

# T12 — Implement Process_Events: one bounded wait, then deliver pending events one callback at a time

## Place in the sequence

- **Blocked by:** T10 — Stream operations, T11 — Manager Initialize and Connect · **Blocks:** T13 — Shutdown · **Wave:** 7.
- **Lane:** shares `source/network-generic_managers.*` and `testsuite/src/test_managers.*` with T11 and T13 — serialized.

## Why (user story)

> **As an** Application developer
> **I want** every callback to receive my Context
> **So that** my Listener code reaches application state without global variables
>
> — `spec.md §4, US-05, verbatim` · full text: [spec.md](../spec.md)

This task delivers the delivery loop: the only place (with Shutdown) where callbacks run, always with the caller's Context.

## Inlined context

> Client->>Managers: process events with the Context and Timeout — alt some slot already has pending events: Managers->>Polls: wait with a zero timeout — else no pending events: Managers->>Polls: wait no longer than Timeout, zero means do not wait. Polls->>Linux: one epoll wait — Managers->>Connections: turn the edges into readiness and pending flags per slot — (EINTR) treated as a wait with no kernel events, the call may return before Timeout. loop while any slot has pending events: Managers->>Listener: next pending event of one slot, with its Stream and the Context; Listener->>Connections: read, write or close; Note: the operation only changes state and sets pending flags, no other callback runs until this one returns; Listener-->>Managers: callback returns, its changes to the Context kept. Postcondition: the Context carries every change made by the callbacks, kernel events that arrived during the callbacks wait for the next call
>
> — `sad.md §6, flow 6, abridged` · full text: [sad.md](../sad.md)

> Can read and can write come at least once per transition to ready and may come with nothing ready, with no upper bound on their number; the delivery loop only clears readiness events, so each call ends
>
> — `sad.md §8, Event processing, abridged` · full text: [sad.md](../sad.md)

> `procedure Process_Events (Self : in out Open_Manager; Context : in out Generic_Managers.Context; Timeout : Duration) with Global => null, Pre => Timeout in 0.0 .. Maximum_Timeout;`
>
> — `contracts/public-api.md §5, Process_Events, abridged (layout condensed)` · full text: [public-api.md](../contracts/public-api.md)

> Managers->>Listener: closed, the last event; Managers->>Managers: free the Listener and the slot — Managers->>Listener: rejected with the Error kind, the code and the Context; Managers->>Managers: free the Listener and the slot
>
> — `sad.md §6, flows 1 and 4, abridged` · full text: [sad.md](../sad.md)

T10 sets pending can read inside `Close_Input` (ADR-0007): events are delivered only after the callback returns, so no call after each callback is needed, and a Listener that does not read after close input cannot make the delivery loop spin. T9 provides `Next_Event` / `Mark_Delivered` (end-event order, closed state changed only between callbacks).

> **Hard rule:** The Context is the only global path […] the library declares no library-level variables
>
> — `sad.md §8, Global state, abridged` · full text: [sad.md](../sad.md)

**Fallback:** insufficient or contradicted by the code → read the named file in full
([sad.md](../sad.md) · [public-api.md §5, §7](../contracts/public-api.md) · [ADR-0004](../adr/0004-deliver-edge-triggered-readiness-through-pending-flags-per-slot.md)). Do not guess.

## Data delta

No DB changes.

## API contract

- `Process_Events` as above; outcomes: events delivered or the timeout expired; a failed wait (`EINTR` or other) is treated as no kernel events and may return before `Timeout`.

— `contracts/public-api.md §8, Process_Events rows, abridged` · full text: [public-api.md](../contracts/public-api.md)

## Acceptance criteria

### AC-01 — happy path

> **Given** an Application developer has a Manager and a Listener, and a peer is listening on a loopback port
> **When** the Application developer calls Connect with the text "127.0.0.1:<that port>" and lets the Manager process events
> **Then** Connect returns at once without an error and without blocking, and the Listener receives connected exactly once together with a Stream it can use
>
> — `spec.md §5, AC-01, verbatim` · full text: [spec.md](../spec.md)

### AC-11 — cross-context (Context)

> **Given** the Application developer's Context holds a counter that Listener callbacks increment
> **When** the Manager processes events and calls the Listener callbacks
> **Then** every callback receives the Context the Application developer passed to that processing call, the changes made by callbacks are visible to the Application developer after the call returns
>
> — `spec.md §5, AC-11, verbatim` · full text: [spec.md](../spec.md)

### AC-16 — domain invariant (no re-entrant events)

> **Given** a Listener callback is running
> **When** new operating-system events arrive for any connection, or the callback itself writes to, reads from or closes its Stream
> **Then** no other callback is called until the running one returns, and the pending events are delivered afterwards, still obeying AC-06
>
> — `spec.md §5, AC-16, verbatim` · full text: [spec.md](../spec.md)

### AC-17 — happy path (event processing)

> **Given** an Application developer has a Manager with open connections
> **When** the Application developer calls the Manager's event processing with a timeout
> **Then** the call waits for operating-system events no longer than the timeout (a zero timeout means it does not wait), delivers every event available, including events caused by operations inside callbacks, and returns; Listener callbacks are called only inside event processing or Shutdown (AC-18), never inside Connect, a read, a write or a close operation
>
> — `spec.md §5, AC-17, verbatim` · full text: [spec.md](../spec.md)

## Checklist

- [ ] Declare and implement `Process_Events`: zero timeout if any slot has pending events; one `Polls.Wait`; `Handle_Edge` per event; loop over slots delivering `Next_Event` through the matching Listener primitive with the slot's `Connection` as `Stream'Class` and the caller's Context; `Take_Event` sets the closed flag before end events; free the Listener (`Free`) and the slot after `Rejected`/`Closed` — `source/network-generic_managers.ads/.adb`
- [ ] Prove termination of the delivery loop (a variant over pending flags; readiness events are cleared, never re-raised by the loop itself)
  - Implementation note (2026-12-12): not provable. A callback receives the connection as `Stream'Class` and, for the proof, may leave it in any state its invariant allows, so no variant over pending flags decreases across a callback. SPARK requires no termination proof for a procedure; the loop ends in practice because only `Handle_Edge` (outside the loop) raises readiness, and `Close_Input` raises can read once per connection (ADR-0007).
- [ ] Tests with a counter Context and a recording Listener against the T6 peer: AC-01 (connected once, then can write), AC-11 (counter equals the number of callbacks after each call), AC-16 (a callback that writes and closes sees no nested callback: a "running" flag in the Context), AC-17 (`Timeout => 0.0` with no events returns at once; `0.2` waits ≥ 0.2 s and not much longer; no callback inside `Connect`) — `testsuite/src/test_managers.adb`

## Edge cases

| Case | Behaviour |
|---|---|
| pending events left from the previous call | wait with zero timeout, then deliver |
| a callback closes its Stream | end events delivered after it returns, in the same call |
| edges arrive during callbacks | wait for the next call (one wait per call) |
| two slots with pending events | one callback at a time, never nested |

## Definition of Done

- [ ] the AC-01, AC-11, AC-16, AC-17 cases of `Test_Managers` pass in `alr -C testsuite/ run`
- [ ] `gnatprove` proves `Network.Generic_Managers` through `Network.Proof_Instantiation` with 0 unproved checks (loop variant included)
- [ ] every Hard Rule inlined above still holds; `alr build` clean; `gnatformat` leaves no diff
