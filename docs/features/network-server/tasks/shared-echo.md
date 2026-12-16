---
id: "T12"
title: "Verify shared Manager echo and half-close ordering"
layer: "tests"
deps: ["T9"]
acs: ["AC-07", "AC-08", "AC-11", "AC-12", "AC-15"]
dod: "Test_End_To_End passes 100 consecutive exchanges and a deterministic 16 MiB comparison with one final Closed per endpoint."
files_hint: ["testsuite/src/test_end_to_end.adb", "testsuite/src/test_end_to_end.ads", "testsuite/src/testsuite.adb"]
file: "docs/features/network-server/tasks/shared-echo.md"
status: "done"
blocks: ["T13"]
owner: "TBD lead"
estimate: "6h"
context_budget: "M"
step: "COMMIT"
---

# T12 — Verify shared Manager echo and half-close ordering

## Place in the sequence

- **Blocked by** T9 — Dispatch admission and failures through the matching server
- **Blocks** T13 — Measure descriptor lifetime and overload recovery
- **Wave 9** — after prerequisites. Serialize shared files with T9, T10, T13.

## Why (user story)

> **As a** Application developer
> **I want** to drive incoming and outgoing connections through one Manager
> **So that** I can exchange data in both directions using one event loop.
>
> — [`spec.md §4, US-04, verbatim`](../spec.md)

Use Unused_Port and three slots for Listen, Connect and admission with callback depth and event traces.

## Inlined context

> One Manager handles both directions. The application supplies a fresh Listener
> for each admitted connection. That Listener receives the same events and Stream
> as an outgoing connection and follows the same close rules.
>
> — [`spec.md §1, approach, abridged`](../spec.md)

> | N4 Large payload | Echo 16 MiB with zero missing, extra or changed bytes. | Send a deterministic payload over loopback, drain replies while sending and compare the entire response with the original byte sequence. |
> | N5 Stability | 100 consecutive successful runs of AC-15. | Repeat the shared Manager loopback scenario and record every outcome. |
>
> — [`spec.md §6, quality constraints, abridged`](../spec.md)

> | R7 | Another process may claim the test port before Listen. | Low | Follow the testsuite's Unused_Port convention and report binding failures explicitly. | Library maintainer |
>
> — [`sad.md §11, risk controls, abridged`](../sad.md)

> ├── Network.Generic_Managers   Listen, Server_Listener, slot ownership and dispatch
> ├── Network.Streams            Shared bidirectional byte interface
> testsuite/                     Client regression and server scenarios
>
> — [`sad.md §5, responsibilities, abridged`](../sad.md)

> Both Listeners run in the same application. Each callback returns before the next begins. The loop groups work across calls to Process_Events without prescribing which endpoint becomes ready first (US-02, US-04, AC-06–08, AC-11–12, AC-15).
>             S->>C: Deliver Can_Read or Can_Write for an open direction
>             C->>S: Send known nonempty bytes, echo received bytes in order or drain replies while sending
>             S-->>C: Report the actual byte count
>             C-->>S: Retain unsent bytes and return from the callback
>         else An endpoint finishes sending during a callback
>             S->>C: Dispatch the callback that completes sending
>             C->>S: Close output after the last request byte or after input ends and all echoes are sent
>             S-->>C: Return immediately with input unaffected
>             C-->>S: Finish the callback
>             S->>C: Deliver Output_Closed once
>             C-->>S: Return from Output_Closed
>         else The peer ends output and all input has been read
>             S->>C: Deliver Input_Closed once without error
>             C-->>S: Return without discarding pending output
>             S->>C: Deliver Closed once as the final event
>             C-->>S: Return from Closed
>             S->>S: Release that Listener and its slot
>     Note over C,S: Never deliver readiness for a closed direction
>     C->>C: Compare the complete reply with the original payload byte for byte
>     Note over C,S: Both connections closed cleanly. The reply has identical length, content and order.
>
> — [`sad.md §6, runtime, abridged`](../sad.md)

> Wait once, apply all existing connection events, drain their callbacks and release completed slots, process ready listening sockets, then deliver pending events for new connections. Consume each connection event before any slot can be reused. In the acceptance phase inspect only listening slots, whose identities remain stable throughout the call.
>
> — [`adr/0005-process-existing-connections-before-accepting-new-ones.md §Decision outcome, ADR-0005, abridged`](../adr/0005-process-existing-connections-before-accepting-new-ones.md)

If a slice is incomplete or conflicts with code, open the linked source and follow it. Do not guess.

## Data delta

No DB changes.

> Use loopback sockets and application-owned test Context values for overload recovery, callback ordering and byte-for-byte echo through half-close. Run the existing client scenarios unchanged (SAD §§6.2, 6.5–6.6). These scenarios need no stored fixtures.
>
> — [`data-model.md §Test fixtures, in-memory constraints, abridged`](../data-model.md)

## API contract

> With three slots, listen on loopback and use Connect on the same Manager for the other end. The admitted Listener receives Connected first with both directions open. Rejected applies only to outgoing attempts. Follow the existing Stream contract on both ends.
>
> — [`contracts/public-api.md §Exchange bytes and shut down, Ada contract, abridged`](../contracts/public-api.md)

> For example, send `abc` on Can_Write, retaining any unsent suffix. Close output after the last byte. Output_Closed follows the callback once and input remains usable. On Can_Read, consume the bytes actually returned. A clean peer half-close delivers Input_Closed once without error after draining input. The server finishes writing its echo before closing output. The client receives exactly `abc`. With both directions closed, Closed runs once and the Manager frees the Listener before reusing its slot.
>
> — [`contracts/public-api.md §Exchange bytes and shut down, Ada contract, abridged`](../contracts/public-api.md)

## Acceptance criteria

### AC-07 (US-02) — domain invariant

> **Given** a new Listener supplied by the factory
> **When** the Manager delivers its first event
> **Then** the event is Connected with both directions of the Stream open.
>
> — [`spec.md §5, AC-07, verbatim`](../spec.md)

### AC-08 (US-02) — cross-context

> **Given** an established incoming connection
> **When** the application exchanges data and closes either direction
> **Then** the Listener observes the same readiness, byte transfer, half-close and terminal event rules as for an established outgoing connection.
>
> — [`spec.md §5, AC-08, verbatim`](../spec.md)

### AC-11 (US-04) — cross-context

> **Given** a Manager with capacity for a listening socket and both ends of a connection
> **When** the application connects to its own listening address through that Manager
> **Then** the same event loop delivers events to both Listeners and each can exchange bytes with the other.
>
> — [`spec.md §5, AC-11, verbatim`](../spec.md)

### AC-12 (US-04) — domain invariant

> **Given** several events are pending across listening sockets and connections
> **When** the Manager dispatches callbacks during event processing or shutdown
> **Then** each callback returns before the next begins, including factory and failure callbacks.
>
> — [`spec.md §5, AC-12, verbatim`](../spec.md)

### AC-15 (US-04) — happy

> **Given** the library client and echo server share one Manager on loopback
> **When** the client sends a known nonempty byte sequence and finishes sending
> **Then** the client receives exactly the same bytes in order and both connections close cleanly.
>
> — [`spec.md §5, AC-15, verbatim`](../spec.md)

## Checklist

- [x] Use Unused_Port and three slots for Listen, Connect and admission with callback depth and event traces — `testsuite/src/test_end_to_end.adb`.
- [x] Drain replies during sends, compare every byte and repeat the clean close scenario — `testsuite/src/test_end_to_end.adb`, `testsuite/src/test_end_to_end.ads`, `testsuite/src/testsuite.adb`.

## Edge cases

| Case | Behaviour |
|---|---|
| Input ends with output pending | Flush before output close and reject readiness after direction close |

## Definition of Done

- [x] Test_End_To_End passes 100 consecutive exchanges and a deterministic 16 MiB comparison with one final Closed per endpoint.
- [x] Check the constraints above and run `alr build` and `alr -C testsuite/ run` without regressions.
