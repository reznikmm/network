---
id: "T9"
title: "Dispatch admission and failures through the matching server"
layer: "app"
deps: ["T2", "T8"]
acs: ["AC-06", "AC-07", "AC-09", "AC-10", "AC-12"]
dod: "Test_Managers verifies peer order, Context identity, serial callbacks, Connected first and recovery after a full Manager."
files_hint: ["source/network-generic_managers.adb", "testsuite/src/test_managers.adb", "testsuite/src/test_managers.ads", "testsuite/src/testsuite.adb"]
file: "docs/features/network-server/tasks/admission.md"
status: "done"
blocks: ["T10", "T11", "T12"]
owner: "TBD lead"
estimate: "7h"
context_budget: "M"
step: "COMMIT"
---

# T9 — Dispatch admission and failures through the matching server

## Place in the sequence

- **Blocked by** T2 — Adopt accepted descriptors into established connections · T8 — Drain existing events before slot reuse
- **Blocks** T10 — Exercise admission failures and mixed shutdown · T11 — Build the standalone SPARK echo server · T12 — Verify shared Manager echo and half-close ordering
- **Wave 8** — after prerequisites. Serialize shared files with T6, T7, T8, T10, T12, T13.

## Why (user story)

> **As a** Application developer
> **I want** to create a fresh Listener for each admitted connection
> **So that** I can reuse my existing Stream and event handling code.
>
> — [`spec.md §4, US-02, verbatim`](../spec.md)

Revisit only stable listeners once per wait and route overload, accept errors and Adopt failures to their owner.

## Inlined context

> Each listening socket occupies one slot in the Manager's shared capacity.
> When all slots are occupied, the Manager accepts the incoming connection and
> immediately closes it without calling the factory. When capacity is available,
> the factory must return a fresh, non-null Listener. Returning null violates
> the factory contract.
>
> — [`spec.md §1, approach, abridged`](../spec.md)

> | N1 Silver proof | Zero unproved checks, flow errors or flow warnings in the library and echo server example. No suppressed warnings or proof justifications. | Inspect proof reports for all non-generic units, dedicated proof instantiations of generic units and the example. Review sources and proof settings for suppressions. |
> - **Data classification:** confidential — payloads may contain sensitive application data. The library does not persist or log payloads or peer addresses.
>
> — [`spec.md §6, quality constraints, abridged`](../spec.md)

> | R3 | Admission failure may leak or double-close a descriptor. | High | Test each handoff and registration failure, check descriptor counts and verify the cleanup contracts. | Library maintainer |
> | R4 | Persistent resource errors can cause repeated immediate wakeups and failure callbacks. | Medium | Limit each ready listening socket to one attempt per wait. Exercise repeated failures and check progress on other sockets. | Library maintainer |
> | R5 | Factory allocation may raise Storage_Error outside the allocation model of GNATprove. | Medium | Document the assumption of sufficient storage and provision the factory for the configured capacity. | Application developer |
>
> — [`sad.md §11, risk controls, abridged`](../sad.md)

> ├── Network.Generic_Managers   Listen, Server_Listener, slot ownership and dispatch
> Network.Listening_Sockets returns an accepted descriptor and remote endpoint to the Manager. The Manager either closes the excess descriptor or transfers it to Adopt. The transport packages do not invoke application callbacks.
>
> — [`sad.md §5, responsibilities, abridged`](../sad.md)

> 1. Wait once, using zero timeout when events are already pending.
> 2. Apply the returned events for existing connections before reusing any slot.
> 3. Drain their pending events, including those caused by callbacks. Free completed slots after terminal callbacks return.
> 4. Revisit the wait results for listening sockets only. Attempt one accept per ready listening socket. Complete each factory or failure callback before starting another.
> 5. Deliver pending events for newly admitted connections, starting with Connected and both Stream directions open.
> The listening registration survives every branch. Each successful accept yields a separate descriptor. The Manager closes it on overload and Adopt closes it on registration failure. A would-block result produces no failure callback (AC-09, AC-10, N7).
>
> — [`sad.md §6, runtime, abridged`](../sad.md)

> Register listening sockets with EPOLLIN and omit EPOLLET. Preserve the existing edge mask for data connections. A ready listening socket gets one non-blocking accept attempt per wait. A would-block result means no connection is available. Report actual failures through Accept_Failed and keep the registration active. If capacity is exhausted after a successful accept, close the new descriptor before reporting Resources_Exhausted and skip the factory.
>
> — [`adr/0002-use-level-triggered-listening-sockets.md §Decision outcome, ADR-0002, abridged`](../adr/0002-use-level-triggered-listening-sockets.md)

> After finding capacity, the Manager passes the accepted descriptor and free slot index to Network.Connections.Adopt with the shared poll set. Adopt takes responsibility for the descriptor on entry. If registration fails, Adopt closes it once and leaves the Connection closed. The Manager reports the original error through Accept_Failed without calling the factory or closing the descriptor again.
>
> — [`adr/0003-adopt-accepted-sockets-before-calling-the-factory.md §Decision outcome, ADR-0003, abridged`](../adr/0003-adopt-accepted-sockets-before-calling-the-factory.md)

> Wait once, apply all existing connection events, drain their callbacks and release completed slots, process ready listening sockets, then deliver pending events for new connections. Consume each connection event before any slot can be reused. In the acceptance phase inspect only listening slots, whose identities remain stable throughout the call.
>
> — [`adr/0005-process-existing-connections-before-accepting-new-ones.md §Decision outcome, ADR-0005, abridged`](../adr/0005-process-existing-connections-before-accepting-new-ones.md)

If a slice is incomplete or conflicts with code, open the linked source and follow it. Do not guess.

## Data delta

No DB changes.

> | Factory inputs | Remote IPv4 address, remote port and application Context | Pass the accepted peer endpoint once after successful Adopt. Context belongs to the application. The private Address representation does not prescribe the public signature (AC-06). |
> | Factory result | Listener_Access | Fresh and non-null for each admission. Install with the adopted Connection. Null violates the factory contract (spec §1). |
> | Accept_Failed input | Error | Kind is Error_Kind. Code is Operating_System_Code in 0 .. 2**31 - 1. Notify only the corresponding Server_Listener (AC-09–10). |
>
> — [`data-model.md §Entities, in-memory constraints, abridged`](../data-model.md)

## API contract

> ```ada
>    procedure Create_Listener
>      (Self           : in out Server_Listener;
>       Remote_Address : IPv4_Octets;
>       Remote_Port    : Port_Number;
>       Context        : in out Generic_Managers.Context;
>       Listener       : out Listener_Access)
>    is abstract
>    with Global => null, Post'Class => Listener /= null;
>
>    procedure Accept_Failed
>      (Self    : in out Server_Listener;
>       Error   : Network.Errors.Error;
>       Context : in out Generic_Managers.Context)
>    is abstract
>    with Global => null;
> ```
>
> — [`contracts/public-api.md §Register a server, Ada contract, abridged`](../contracts/public-api.md)

> | Queue empty or would-block | Return silently. |
> | Actual accept error | Call Accept_Failed with the mapped Error and original kernel code, even for resource failures. |
> | Accepted at capacity | Close the excess socket first, then call Accept_Failed with (Resources_Exhausted, 0). |
> | Accepted but registration fails | Adopt closes the socket before Accept_Failed receives the original Error. |
> | Registered successfully | Call Create_Listener exactly once with the peer's octets in written order, port and Context. |
>
> — [`contracts/public-api.md §Drive admission and callbacks, Ada contract, abridged`](../contracts/public-api.md)

## Acceptance criteria

### AC-06 (US-02) — happy

> **Given** a listening socket and a free slot
> **When** the Manager accepts a connection
> **Then** the corresponding Server_Listener factory receives the remote IPv4 address, remote port and application Context exactly once and must supply a fresh non-null Listener to the Manager.
>
> — [`spec.md §5, AC-06, verbatim`](../spec.md)

### AC-07 (US-02) — domain invariant

> **Given** a new Listener supplied by the factory
> **When** the Manager delivers its first event
> **Then** the event is Connected with both directions of the Stream open.
>
> — [`spec.md §5, AC-07, verbatim`](../spec.md)

### AC-09 (US-03) — error

> **Given** a listening socket and no free slots
> **When** the Manager accepts another connection
> **Then** it immediately closes that connection without invoking the factory, then calls Accept_Failed with Resources_Exhausted on the corresponding Server_Listener and keeps listening.
>
> — [`spec.md §5, AC-09, verbatim`](../spec.md)

### AC-10 (US-03) — error

> **Given** an active listening socket
> **When** the operating system reports an actual acceptance failure
> **Then** the corresponding Server_Listener receives Accept_Failed with the Error and its operating system code, and listening remains active.
>
> — [`spec.md §5, AC-10, verbatim`](../spec.md)

### AC-12 (US-04) — domain invariant

> **Given** several events are pending across listening sockets and connections
> **When** the Manager dispatches callbacks during event processing or shutdown
> **Then** each callback returns before the next begins, including factory and failure callbacks.
>
> — [`spec.md §5, AC-12, verbatim`](../spec.md)

## Checklist

- [x] Revisit only stable listeners once per wait and route overload, accept errors and Adopt failures to their owner — `source/network-generic_managers.adb`.
- [x] After Adopt invoke Create_Listener once, install the complete Connected variant and drain new events — `source/network-generic_managers.adb`, `testsuite/src/test_managers.adb`, `testsuite/src/test_managers.ads`, `testsuite/src/testsuite.adb`.

## Edge cases

| Case | Behaviour |
|---|---|
| Stale readiness | Never dispatch an old event to a newly installed Listener |
| Empty queue | Skip both callbacks |
| Overload | Close before notification and skip the factory |

## Definition of Done

- [x] Test_Managers verifies peer order, Context identity, serial callbacks, Connected first and recovery after a full Manager.
- [x] Check the constraints above and run `alr build` and `alr -C testsuite/ run` without regressions.
