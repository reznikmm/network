---
id: T9
title: "Turn kernel edges into readiness and pending events per connection, in end-event order"
layer: "infra"
deps: ["T7", "T8"]
blocks: ["T10"]
acs: ["AC-03", "AC-06", "AC-07"]
files_hint: ["source/network-connections.ads", "source/network-connections.adb", "testsuite/src/network-connection_tests.ads", "testsuite/src/network-connection_tests.adb"]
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

# T9 — Turn kernel edges into readiness and pending events per connection, in end-event order

## Place in the sequence

- **Blocked by:** T7 — Network.Polls (edge event type), T8 — open and abandon · **Blocks:** T10 — Stream operations on the connection · **Wave:** 5.
- **Lane:** shares `source/network-connections.*` and `testsuite/src/network-connection_tests.*` with T8 and T10 — serialized.

## Why (user story)

> **As an** Application developer
> **I want** a separate end event for each direction of a Stream (input closed, output closed) and one common closed event once both directions are closed, including when the peer ends or resets the connection
> **So that** I can react to a half-closed connection, resources are released, no readiness event arrives for a direction after it is closed, and no event at all arrives after closed
>
> — `spec.md §4, US-03, verbatim` · full text: [spec.md](../spec.md)

This task delivers the per-slot state machine that decides which event is due next; T12 calls the Listener.

## Inlined context

> Operations called inside a callback (write, read, close a direction) only change the slot's state and flags; the Manager delivers pending events after the callback returns, in the order the connection state machine allows (connected or rejected; can read / can write; input closed; output closed; closed). […] The cause of a zero-byte read or write ("try again", end of input, failure) stays in the slot: "try again" clears the readiness flag, the other two set pending end events
>
> — `adr/0004, Decision outcome, abridged` · full text: [ADR-0004](../adr/0004-deliver-edge-triggered-readiness-through-pending-flags-per-slot.md)

> Rule: the closed state a Listener can observe on its Stream (`Is_Input_Closed`, `Is_Output_Closed`) never changes for an external cause while a callback is running; only the Manager changes it, between callbacks, right before delivering the matching end event.
>
> — `sad.md §6, flow 2 rule, abridged` · full text: [sad.md](../sad.md)

> Flow 1: Linux-->>Polls: output ready for the slot; Managers->>Connections: output edge; Connections->>Linux: read the socket error status; Linux-->>Connections: no error; Connections-->>Managers: pending connected and can write
> Flow 4: Linux-->>Polls: error and output ready for the slot; Managers->>Connections: output edge; Connections->>Linux: read the socket error status; Linux-->>Connections: refused, unreachable or timed out with its code; Connections->>Linux: remove from epoll, close the descriptor; Connections-->>Managers: pending rejected with the Error kind and the code
> Flow 2 (reset while waiting): Linux-->>Polls: error and hang-up for the slot; Managers->>Connections: error edge; Connections->>Linux: read the socket error status; Linux-->>Connections: connection reset with its code; Connections->>Linux: remove from epoll, close the descriptor; Connections-->>Managers: pending input closed and output closed with Error kind reset, then closed; Managers->>Connections: mark input closed; […] mark output closed
>
> — `sad.md §6, flows 1, 2, 4, abridged` · full text: [sad.md](../sad.md)

> Once both directions are closed the library discards data already received, removes the descriptor from `epoll` and closes it
>
> — `sad.md §8, Close operations, abridged` · full text: [sad.md](../sad.md)

> **Hard rule:** bounded per-slot flags cannot overflow; no queue
>
> — `adr/0004, Decision outcome, abridged` · full text: [ADR-0004](../adr/0004-deliver-edge-triggered-readiness-through-pending-flags-per-slot.md)

**Fallback:** insufficient or contradicted by the code → read the named file in full
([sad.md](../sad.md) · [public-api.md §7](../contracts/public-api.md) · [ADR-0004](../adr/0004-deliver-edge-triggered-readiness-through-pending-flags-per-slot.md)). Do not guess.

## Data delta

No DB changes.

## API contract

Internal — no API surface. The event order it enforces is the public §7 contract: `Connection ::= Rejected | Connected Stream_Events Closed`; `Stream_Events ::= { Can_Read | Can_Write | Input_Closed | Output_Closed }`.

— `contracts/public-api.md §7, grammar, verbatim` · full text: [public-api.md](../contracts/public-api.md)

## Acceptance criteria

### AC-03 — error

> **Given** nothing is listening on a loopback port
> **When** the Application developer calls Connect with that address and lets the Manager process events
> **Then** exactly one of two outcomes happens, depending on when the operating system reports the refusal: either Connect itself returns the Error kind "refused" with the operating-system error code, and the Listener is not handed to the Manager and receives no event; or the Listener receives rejected exactly once with the Error kind "refused" and the operating-system error code, and receives neither connected nor a Stream; rejected is the terminal event of that connection (no closed follows it), and the Manager releases the Listener after the rejected callback returns
>
> — `spec.md §5, AC-03, verbatim` · full text: [spec.md](../spec.md)

### AC-06 — domain invariant (end events)

> **Given** any Stream
> **When** either direction of the Stream is closed (by the peer, by a reset, or by the Application developer)
> **Then** input closed and output closed each arrive at most once, no can read arrives after input closed, no can write arrives after output closed, and closed arrives exactly once, after both directions are closed, as the last event for that connection, after which the Manager releases the Listener
>
> — `spec.md §5, AC-06, verbatim` · full text: [spec.md](../spec.md)

### AC-07 — error (peer reset)

> **Given** a connected Stream
> **When** the peer resets the connection
> **Then** the library closes both directions itself, the Listener receives input closed and output closed, each carrying the Error kind "reset" and the operating-system error code, and then closed, once each, and no open descriptor or Manager registration remains for that connection
>
> — `spec.md §5, AC-07, verbatim` · full text: [spec.md](../spec.md)

## Checklist

- [ ] Slot state: connect state, input/output readiness flags, input/output closed flags, pending flags (connected, rejected, can read, can write, input closed, output closed, closed), kept failure (kind + code) — `source/network-connections.ads`
- [ ] `Handle_Edge (Connection, Set, Edge)`: while connecting, an output/error edge reads `SO_ERROR` → pending connected + can write, or pending rejected (remove from epoll, close descriptor); while connected, input edge → readiness + pending can read, output edge → readiness + pending can write, error/hang-up → read `SO_ERROR`, keep failure, set both pending end events with it — `source/network-connections.adb`
- [ ] `Next_Event (Connection) return Event_Kind` (or `No_Event`) in the ADR-0004 order, and `Mark_Delivered (Connection, Event)` that sets the closed flag right before an end event, releases the descriptor once both directions are closed, and sets pending closed; prove "at most once" and "closed last" as postconditions/type invariants
- [ ] Tests: refused port → `Next_Event` = rejected with `Refused` and code, then `No_Event`; connected to the T6 peer → connected, can write; T6 reset peer → input closed (reset), output closed (reset), closed, then `No_Event`; descriptor count back to start — `testsuite/src/network-connection_tests.adb`

## Edge cases

| Case | Behaviour |
|---|---|
| error edge while connecting with `ETIMEDOUT`/`EHOSTUNREACH` | pending rejected with `Timed_Out`/`Unreachable` and code |
| input edge after input closed | ignored: no can read after input closed |
| several edges between two deliveries | flags only — one pending can read, no overflow |
| reset after output already closed | only input closed (reset) is still due, then closed |

## Definition of Done

- [ ] the state-machine cases of `Network.Connection_Tests` pass in `alr -C testsuite/ run`, descriptor count unchanged
- [ ] `gnatprove` proves `Network.Connections` with 0 unproved checks; the event-order properties of AC-06 are postconditions, not comments
- [ ] every Hard Rule inlined above still holds; `alr build` clean; `gnatformat` leaves no diff
