---
id: T13
title: "Implement Shutdown: end every connection, free every Listener, close the epoll set"
layer: "app"
deps: ["T12"]
blocks: ["T14", "T15", "T16", "T17"]
acs: ["AC-18"]
files_hint: ["source/network-generic_managers.ads", "source/network-generic_managers.adb", "testsuite/src/test_managers.ads", "testsuite/src/test_managers.adb"]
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

# T13 — Implement Shutdown: end every connection, free every Listener, close the epoll set

## Place in the sequence

- **Blocked by:** T12 — Process_Events · **Blocks:** T14 — example client and AC-15, T15 — refused and reset scenarios, T16 — close scenarios, T17 — descriptor-leak and large-payload scenarios · **Wave:** 8 (the library API is complete after it).
- **Lane:** shares `source/network-generic_managers.*` and `testsuite/src/test_managers.*` with T11 and T12 — serialized.

## Why (user story)

> **As an** Application developer
> **I want** a separate end event for each direction of a Stream (input closed, output closed) and one common closed event once both directions are closed, including when the peer ends or resets the connection
> **So that** I can react to a half-closed connection, resources are released, no readiness event arrives for a direction after it is closed, and no event at all arrives after closed
>
> — `spec.md §4, US-03, verbatim` · full text: [spec.md](../spec.md)

This task delivers the release of everything still held when the application stops.

## Inlined context

> loop for each used slot: alt the connection is still connecting: abandon the connect; remove from epoll, close the descriptor; Managers->>Listener: rejected with Error kind other and code 0 — else the connection is connected: close both directions; discard received data, remove from epoll, close the descriptor; input closed without error, unless already delivered; output closed without error, unless already delivered; closed, the last event. Note: pending readiness events of the slot are not delivered, operations inside these callbacks only set flags. Free the Listener and the slot. Then close the epoll set. Postcondition: every Listener released, no descriptor of this Manager open, including the epoll descriptor
>
> — `sad.md §6, flow 7, abridged` · full text: [sad.md](../sad.md)

> `procedure Shutdown (Self : in out Manager; Context : in out Generic_Managers.Context) with Global => null, Pre => Is_Open (Self), Post => not Is_Open (Self) and not Holds_Listeners (Self);`
>
> — `contracts/public-api.md §5, Shutdown, abridged (layout condensed)` · full text: [public-api.md](../contracts/public-api.md)

> **Hard rule:** Events caused by Shutdown: rejected carries "other" with code 0; end events carry no error
>
> — `sad.md §8, Error handling, abridged` · full text: [sad.md](../sad.md)

**Fallback:** insufficient or contradicted by the code → read the named file in full
([sad.md](../sad.md) · [public-api.md](../contracts/public-api.md) · [ADR-0006](../adr/0006-open-and-shut-down-the-manager-explicitly.md)). Do not guess.

## Data delta

No DB changes.

## API contract

- `Shutdown` → always: closed, no Listener held, all Listeners freed; the Manager may be opened again with `Initialize`.

— `contracts/public-api.md §8, Shutdown row, abridged` · full text: [public-api.md](../contracts/public-api.md)

## Acceptance criteria

### AC-18 — happy path (Manager shutdown)

> **Given** a Manager with open or connecting connections
> **When** the Application developer calls Shutdown on the Manager outside any callback
> **Then** every connecting connection receives rejected and every connected Stream receives its outstanding end events and then closed, all obeying AC-06; every Listener is released, and no open descriptor (including the Manager's own polling descriptor) or Manager registration remains
>
> — `spec.md §5, AC-18, verbatim` · full text: [spec.md](../spec.md)

## Checklist

- [ ] Declare and implement `Shutdown` per flow 7, reusing T9 `Mark_Delivered` and the T12 delivery helpers — `source/network-generic_managers.ads/.adb`
- [ ] Tests: descriptor count before `Initialize` = after `Shutdown`, with one connecting connection (rejected, `Other`, 0) and one connected (input closed, output closed, closed, no error); then `Initialize` again succeeds — `testsuite/src/test_managers.adb`

## Edge cases

| Case | Behaviour |
|---|---|
| input closed already delivered | only output closed, then closed |
| a callback inside Shutdown writes or closes | only sets flags; no extra readiness event delivered |
| Manager with no connections | closes the epoll set, `not Is_Open` |

## Definition of Done

- [ ] the AC-18 case of `Test_Managers` passes in `alr -C testsuite/ run`, descriptor count equal before `Initialize` and after `Shutdown`
- [ ] `gnatprove` proves `Shutdown`'s postcondition through `Network.Proof_Instantiation`, 0 unproved checks
- [ ] `alr build` clean; `gnatformat` leaves no diff
