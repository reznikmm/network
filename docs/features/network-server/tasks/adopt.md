---
id: "T2"
title: "Adopt accepted descriptors into established connections"
layer: "infra"
deps: []
acs: ["AC-07", "AC-10"]
dod: "Network.Connection_Tests verifies first event, open directions and descriptor counts after failed registration."
files_hint: ["source/network-connections.ads", "source/network-connections.adb", "testsuite/src/network-connection_tests.adb"]
file: "docs/features/network-server/tasks/adopt.md"
status: "done"
blocks: ["T9"]
owner: "TBD lead"
estimate: "5h"
context_budget: "M"
step: "COMMIT"
---

# T2 — Adopt accepted descriptors into established connections

## Place in the sequence

- **Blocked by** None
- **Blocks** T9 — Dispatch admission and failures through the matching server
- **Wave 1** — ready to start. Independent files.

## Why (user story)

> **As a** Application developer
> **I want** to create a fresh Listener for each admitted connection
> **So that** I can reuse my existing Stream and event handling code.
>
> — [`spec.md §4, US-02, verbatim`](../spec.md)

Implement Adopt with ownership on entry and the existing edge watch.

## Inlined context

> One Manager handles both directions. The application supplies a fresh Listener
> for each admitted connection. That Listener receives the same events and Stream
> as an outgoing connection and follows the same close rules.
>
> — [`spec.md §1, approach, abridged`](../spec.md)

> | N1 Silver proof | Zero unproved checks, flow errors or flow warnings in the library and echo server example. No suppressed warnings or proof justifications. | Inspect proof reports for all non-generic units, dedicated proof instantiations of generic units and the example. Review sources and proof settings for suppressions. |
>
> — [`spec.md §6, quality constraints, abridged`](../spec.md)

> | R3 | Admission failure may leak or double-close a descriptor. | High | Test each handoff and registration failure, check descriptor counts and verify the cleanup contracts. | Library maintainer |
>
> — [`sad.md §11, risk controls, abridged`](../sad.md)

> ├── Network.Connections        Adopt and established connection lifecycle
>
> — [`sad.md §5, responsibilities, abridged`](../sad.md)

>     Lib->>OS: Accept and register the incoming socket
>     OS-->>Lib: Registration succeeds
>     else Accepted with capacity but registration fails
>         OS-->>Lib: Return accepted descriptor
>         Lib->>OS: Register accepted descriptor
>         OS-->>Lib: Return registration error
>         Lib->>OS: Close descriptor inside Adopt
>         Lib->>Host: Accept_Failed with registration error
>
> — [`sad.md §6, runtime, abridged`](../sad.md)

> After finding capacity, the Manager passes the accepted descriptor and free slot index to Network.Connections.Adopt with the shared poll set. Adopt takes responsibility for the descriptor on entry. If registration fails, Adopt closes it once and leaves the Connection closed. The Manager reports the original error through Accept_Failed without calling the factory or closing the descriptor again.
>
> — [`adr/0003-adopt-accepted-sockets-before-calling-the-factory.md §Decision outcome, ADR-0003, abridged`](../adr/0003-adopt-accepted-sockets-before-calling-the-factory.md)

If a slice is incomplete or conflicts with code, open the linked source and follow it. Do not guess.

## Data delta

No DB changes.

> | Connected | One established Connection and one non-null Listener | Incoming connections enter directly. Connected runs first with both Stream directions open. Ownership continues through Closed. |
>
> — [`data-model.md §Entities, in-memory constraints, abridged`](../data-model.md)

## API contract

Internal — no API surface.

## Acceptance criteria

### AC-07 (US-02) — domain invariant

> **Given** a new Listener supplied by the factory
> **When** the Manager delivers its first event
> **Then** the event is Connected with both directions of the Stream open.
>
> — [`spec.md §5, AC-07, verbatim`](../spec.md)

### AC-10 (US-03) — error

> **Given** an active listening socket
> **When** the operating system reports an actual acceptance failure
> **Then** the corresponding Server_Listener receives Accept_Failed with the Error and its operating system code, and listening remains active.
>
> — [`spec.md §5, AC-10, verbatim`](../spec.md)

## Checklist

- [x] Implement Adopt with ownership on entry and the existing edge watch — `source/network-connections.adb`.
- [x] Initialize both directions and queue Connected without an outgoing handshake — `source/network-connections.ads`, `source/network-connections.adb`, `testsuite/src/network-connection_tests.adb`.

## Edge cases

| Case | Behaviour |
|---|---|
| Watch fails | Close once and return the original error with a closed Connection |

## Definition of Done

- [x] Network.Connection_Tests verifies first event, open directions and descriptor counts after failed registration.
- [x] Check the constraints above and run `alr build` and `alr -C testsuite/ run` without regressions.
