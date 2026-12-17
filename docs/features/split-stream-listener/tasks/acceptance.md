---
id: "T10"
title: "Trace fresh factory products and serialized callbacks"
layer: "tests"
deps: ["T5"]
acs: ["AC-07", "AC-08"]
dod: "Server_Scenarios and Test_Stress show Connected first, one terminal release per established peer and peak callback depth one."
files_hint: ["testsuite/src/server_scenarios.adb", "testsuite/src/test_stress.adb"]
status: "done"
blocks: ["T11"]
owner: "TBD lead"
estimate: "5h"
context_budget: "M"
step: "COMMIT"
---

# T10 — Trace fresh factory products and serialized callbacks

## Place in the sequence

- **Blocked by** T5 — Migrate the TCP client and echo server
- **Blocks** T11 — Verify readiness after either half-close
- **Wave** 5 · Shared files with T4, T11

## Why (user story)

> **As an** Application developer
> **I want** my server factory to supply a fresh Connection_Listener
> **So that** I can initialize each accepted connection before processing stream events.
>
> — `spec.md §4, US-04, verbatim` · [Full text](../spec.md)

Trace fresh factory products and serialized callbacks.

## Inlined context

> Separate the five stream events from the two connection events. Keep detailed diagnostics on each concrete transport stream. The owner accepts a source-breaking migration for clients and server factories (brief §7).
>
> — `spec.md §1, Listener split, abridged` · [Full text](../spec.md)

> **Silver proof** · 0 newly unproved runtime checks in changed units · Compare individual findings against revision 2e71885 under identical proof settings, accounting for moved declarations.
> **Callback serialization** · At most 1 active callback per Manager · Record peak callback depth across event processing and shutdown with multiple connections.
>
> — `spec.md §6, Quality targets, abridged` · [Full text](../spec.md)

> **A second listener instantiation breaks type identity** · Medium · Share one instance across each protocol and its managers. Build the proof client and both examples. · Library maintainer
>
> — `sad.md §11, Risk mitigation, abridged` · [Full text](../sad.md)

> **Manager → Connection** · Keep a non-null typed listener in each occupied connection slot under ADR-0005. Deliver takes one event at a time.
>
> — `sad.md §5, Boundary, abridged` · [Full text](../sad.md)

> S->>C: Call Create_Listener for this connection
> C-->>S: Transfer a fresh non-null Connection_Listener
> S->>S: Store the listener in the connection slot
> S->>C: Deliver Connected first with both directions open
> Note over S,C: Stream events now follow the same rules as for an outgoing connection
> Deliver each direction’s closure once as soon as due. Suppress Can_Read after Input_Closed and Can_Write after Output_Closed. The opposite open direction remains eligible for readiness. Reverse the directions for failed input. A failure affecting both open directions supplies the same original cause to each callback, with a clear between them. Closed follows both closures exactly once. A value saved in Context survives listener release.
>
> — `sad.md §6, Event delivery, abridged` · [Full text](../sad.md)

> Declare Connected and Rejected as abstract primitives. Connected requires both directions open. Rejected receives Network.Errors.Error and no Stream. Keep Server_Listener and endpoint types in this package.
>
> — `0002-define-connection-listeners-in-generic-managers.md §Decision outcome, ADR-0002, abridged` · [Full text](../adr/0002-define-connection-listeners-in-generic-managers.md)

> Choose option 2. Network.Generic_Listeners takes `type Context (<>) is limited private;`. Replace the formal type in Network.Generic_Managers with a formal package.
>
> — `0004-pass-the-listener-instance-to-managers.md §Decision outcome, ADR-0004, abridged` · [Full text](../adr/0004-pass-the-listener-instance-to-managers.md)

> Immediate failure leaves the caller's pointer intact. Successful transfer clears it. Preserve the access value when transitioning to Connected. On Rejected or Closed, complete the callback before releasing the slot and freeing the listener exactly once.
>
> — `0005-retain-typed-ownership-in-manager-slots.md §Decision outcome, ADR-0005, abridged` · [Full text](../adr/0005-retain-typed-ownership-in-manager-slots.md)

If a slice is unclear or conflicts with code, read the linked original. Follow the source and avoid guessing.

## Data delta

No DB changes.

> **Slot.Listener, Slot.Connection** · Connection_Listener_Access, Network.Connections.Connection · Connecting and Connected require a non-null owner of a Connection_Listener'Class object alongside its connection.
> * **Incoming (AC-07).** Each successful acceptance transfers a fresh non-null listener from Create_Listener into its own connection slot. Connected runs first. The listening slot retains the factory.
> Dispatch is serialized. Either direction can end first. Deliver its closure once without waiting for the other direction, suppress further readiness for that direction and keep the other usable. After both closures, dispatch Closed once and release the listener after it returns (AC-08, AC-08a).
>
> — `data-model.md §Entities, In-memory state, abridged` · [Full text](../data-model.md)

## API contract

> **Server_Listener** · Create_Listener (IPv4_Octets, Port_Number, out Connection_Listener_Access) · Each accepted peer gets a fresh non-null owner. The Manager stores it separately from the factory.
> **Connection_Listener** · Connected (Stream) · First event after acceptance or outgoing establishment. Both directions are open.
>
> — `events.md §Setup, Ada contract, abridged` · [Full text](../contracts/events.md)

## Acceptance criteria

### AC-07

> **Given** a server accepts a connection
> **When** its factory transfers a fresh Connection_Listener to the Manager
> **Then** Connected is the first event for that listener, with both directions open.
>
> — `spec.md §5, AC-07, verbatim` · [Full text](../spec.md)

### AC-08

> **Given** an outgoing or accepted connection has received Connected
> **When** both directions finish
> **Then** each direction receives its closure event once. Closed follows both exactly once as the final event, before the Manager releases the listener.
>
> — `spec.md §5, AC-08, verbatim` · [Full text](../spec.md)

## Checklist

- [x] Locate the relevant declarations and scenarios in `testsuite/src/server_scenarios.adb`, `testsuite/src/test_stress.adb`.
- [x] Accept two peers and track distinct handlers through Closed. Count entry and exit in shared Context across Process_Events and Shutdown with pending and established clients.
- [x] Check the edge case below and capture the result for review.

## Edge cases

| Case | Behaviour |
|---|---|
| Second peer arrives | Retain the factory and initialize the new peer before readiness. |

## Definition of Done

- [x] Server_Scenarios and Test_Stress show Connected first, one terminal release per established peer and peak callback depth one.
- [x] Verify the quoted constraints and check touched Ada units for style and compiler warnings.
- [x] Run `alr build` and `alr -C testsuite/ run`.
