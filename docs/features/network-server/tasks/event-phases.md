---
id: "T8"
title: "Drain existing events before slot reuse"
layer: "app"
deps: ["T7"]
acs: ["AC-12", "AC-16"]
dod: "Test_Managers checks callback depth and pending work with multiple connections and all client scenarios pass."
files_hint: ["source/network-generic_managers.adb", "testsuite/src/test_managers.adb"]
file: "docs/features/network-server/tasks/event-phases.md"
status: "done"
blocks: ["T9"]
owner: "TBD lead"
estimate: "4h"
context_budget: "M"
step: "COMMIT"
---

# T8 — Drain existing events before slot reuse

## Place in the sequence

- **Blocked by** T7 — Register servers and transfer ownership only on success
- **Blocks** T9 — Dispatch admission and failures through the matching server
- **Wave 7** — after prerequisites. Serialize shared files with T6, T7, T9.

## Why (user story)

> **As a** Application developer
> **I want** to drive incoming and outgoing connections through one Manager
> **So that** I can exchange data in both directions using one event loop.
>
> — [`spec.md §4, US-04, verbatim`](../spec.md)

Separate wait, application of existing readiness and callback draining in Process_Events.

## Inlined context

> One Manager handles both directions. The application supplies a fresh Listener
> for each admitted connection. That Listener receives the same events and Stream
> as an outgoing connection and follows the same close rules.
>
> — [`spec.md §1, approach, abridged`](../spec.md)

> | N1 Silver proof | Zero unproved checks, flow errors or flow warnings in the library and echo server example. No suppressed warnings or proof justifications. | Inspect proof reports for all non-generic units, dedicated proof instantiations of generic units and the example. Review sources and proof settings for suppressions. |
>
> — [`spec.md §6, quality constraints, abridged`](../spec.md)

> | R2 | Slot kind and transport state may diverge during establishment or terminal delivery. | High | Specify and prove the allowed transitions, including Released while a terminal callback is pending. | Library maintainer |
>
> — [`sad.md §11, risk controls, abridged`](../sad.md)

> ├── Network.Generic_Managers   Listen, Server_Listener, slot ownership and dispatch
>
> — [`sad.md §5, responsibilities, abridged`](../sad.md)

> 1. Wait once, using zero timeout when events are already pending.
> 2. Apply the returned events for existing connections before reusing any slot.
> 3. Drain their pending events, including those caused by callbacks. Free completed slots after terminal callbacks return.
> The testsuite acts as the client of the extended library. The maintainer runs `alr -C testsuite/ run` from the repository root and checks the report against the original client expectations (US-06, AC-16).
>
> — [`sad.md §6, runtime, abridged`](../sad.md)

> Wait once, apply all existing connection events, drain their callbacks and release completed slots, process ready listening sockets, then deliver pending events for new connections. Consume each connection event before any slot can be reused. In the acceptance phase inspect only listening slots, whose identities remain stable throughout the call.
>
> — [`adr/0005-process-existing-connections-before-accepting-new-ones.md §Decision outcome, ADR-0005, abridged`](../adr/0005-process-existing-connections-before-accepting-new-ones.md)

If a slice is incomplete or conflicts with code, open the linked source and follow it. Do not guess.

## Data delta

No DB changes.

> | Events | Network.Polls.Poll_Event_Array (1 .. Capacity) | Only entries returned by the current wait describe readiness |
> Each Poll_Event carries a Slot number and Boolean Input, Output, Error and Hang_Up flags. Apply existing connection events, drain callbacks and reclaim completed slots before admission. Inspect only stable listening registrations during admission, then dispatch new connection events. This prevents a previous occupant's readiness from reaching a new Listener (ADR-0005).
>
> — [`data-model.md §Entities, in-memory constraints, abridged`](../data-model.md)

## API contract

> Call `Process_Events (Manager_Instance, State, 0.0)` to poll without waiting. The Manager finishes existing connection callbacks and reclaims completed slots first. It tries one non-blocking accept per ready listening socket per wait, then dispatches events for new connections. All callbacks run serially, including during Shutdown. Each receives the application's Context. A previous slot occupant's readiness never reaches its successor.
>
> — [`contracts/public-api.md §Drive admission and callbacks, Ada contract, abridged`](../contracts/public-api.md)

## Acceptance criteria

### AC-12 (US-04) — domain invariant

> **Given** several events are pending across listening sockets and connections
> **When** the Manager dispatches callbacks during event processing or shutdown
> **Then** each callback returns before the next begins, including factory and failure callbacks.
>
> — [`spec.md §5, AC-12, verbatim`](../spec.md)

### AC-16 (US-06) — cross-context

> **Given** the library includes server support
> **When** the Library maintainer runs all existing client scenarios
> **Then** every scenario passes with its original behavioral expectations.
>
> — [`spec.md §5, AC-16, verbatim`](../spec.md)

## Checklist

- [x] Separate wait, application of existing readiness and callback draining in Process_Events — `source/network-generic_managers.adb`.
- [x] Leave stable listening entries available for the subsequent admission pass and preserve zero timeout for pending work — `source/network-generic_managers.adb`, `testsuite/src/test_managers.adb`.

## Edge cases

| Case | Behaviour |
|---|---|
| Terminal event during drain | Finish all resulting callbacks before freeing the slot |

## Definition of Done

- [x] Test_Managers checks callback depth and pending work with multiple connections and all client scenarios pass.
- [x] Check the constraints above and run `alr build` and `alr -C testsuite/ run` without regressions.
