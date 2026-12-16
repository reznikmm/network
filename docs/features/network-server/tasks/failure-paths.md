---
id: "T10"
title: "Exercise admission failures and mixed shutdown"
layer: "tests"
deps: ["T9"]
acs: ["AC-09", "AC-10", "AC-12", "AC-14"]
dod: "Test_Failures checks original codes, progress and single close and Test_Closes verifies final callbacks, exact releases and reuse."
files_hint: ["testsuite/src/test_failures.adb", "testsuite/src/test_closes.adb", "testsuite/src/test_failures.ads", "testsuite/src/test_closes.ads", "testsuite/src/testsuite.adb"]
file: "docs/features/network-server/tasks/failure-paths.md"
status: "done"
blocks: ["T14"]
owner: "TBD lead"
estimate: "6h"
context_budget: "M"
step: "COMMIT"
---

# T10 — Exercise admission failures and mixed shutdown

## Place in the sequence

- **Blocked by** T9 — Dispatch admission and failures through the matching server
- **Blocks** T14 — Record Silver, regression and security evidence
- **Wave 9** — after prerequisites. Serialize shared files with T9, T12, T13.

## Why (user story)

> **As a** Application developer
> **I want** to release listening sockets, connections and their application objects in one shutdown
> **So that** I can safely reuse the Manager.
>
> — [`spec.md §4, US-05, verbatim`](../spec.md)

Induce actual accept and registration errors in isolated fixtures and track descriptors, callback depth and factory counts.

## Inlined context

> Once listening starts, the Manager reports failures to the Server_Listener
> through `Accept_Failed`, passing an Error and keeping the listening socket
> active. The same callback reports slot exhaustion after the Manager closes
> the excess connection. The Error kind for slot exhaustion is `Resources_Exhausted`.
>
> — [`spec.md §1, approach, abridged`](../spec.md)

> | N3 Descriptor lifetime | Zero growth in open descriptors after 1,000 incoming connection and close cycles. | Count process descriptors on loopback with the same listening socket active before the first cycle and after the last connection closes. Include orderly closes and peer resets. |
>   - A client reset or other connection-specific failure affects only that connection. The Manager continues serving other clients.
>
> — [`spec.md §6, quality constraints, abridged`](../spec.md)

> | R3 | Admission failure may leak or double-close a descriptor. | High | Test each handoff and registration failure, check descriptor counts and verify the cleanup contracts. | Library maintainer |
> | R4 | Persistent resource errors can cause repeated immediate wakeups and failure callbacks. | Medium | Limit each ready listening socket to one attempt per wait. Exercise repeated failures and check progress on other sockets. | Library maintainer |
>
> — [`sad.md §11, risk controls, abridged`](../sad.md)

> ├── Network.Generic_Managers   Listen, Server_Listener, slot ownership and dispatch
> testsuite/                     Client regression and server scenarios
>
> — [`sad.md §5, responsibilities, abridged`](../sad.md)

> The listening registration survives every branch. Each successful accept yields a separate descriptor. The Manager closes it on overload and Adopt closes it on registration failure. A would-block result produces no failure callback (AC-09, AC-10, N7).
> Shutdown performs no waits or accepts. It visits slots once in index order. Each completed iteration leaves all visited slots Available. A Server_Listener may be released before or after the Listeners it created. Application callbacks must be independent of that ordering. After the pass the Manager closes the poll set and can be initialized again (AC-12, AC-14).
>
> — [`sad.md §6, runtime, abridged`](../sad.md)

> Register listening sockets with EPOLLIN and omit EPOLLET. Preserve the existing edge mask for data connections. A ready listening socket gets one non-blocking accept attempt per wait. A would-block result means no connection is available. Report actual failures through Accept_Failed and keep the registration active. If capacity is exhausted after a successful accept, close the new descriptor before reporting Resources_Exhausted and skip the factory.
>
> — [`adr/0002-use-level-triggered-listening-sockets.md §Decision outcome, ADR-0002, abridged`](../adr/0002-use-level-triggered-listening-sockets.md)

> After finding capacity, the Manager passes the accepted descriptor and free slot index to Network.Connections.Adopt with the shared poll set. Adopt takes responsibility for the descriptor on entry. If registration fails, Adopt closes it once and leaves the Connection closed. The Manager reports the original error through Accept_Failed without calling the factory or closing the descriptor again.
>
> — [`adr/0003-adopt-accepted-sockets-before-calling-the-factory.md §Decision outcome, ADR-0003, abridged`](../adr/0003-adopt-accepted-sockets-before-calling-the-factory.md)

If a slice is incomplete or conflicts with code, open the linked source and follow it. Do not guess.

## Data delta

No DB changes.

> | Listening | One listening socket and one non-null Server_Listener | Successful Listen clears the caller's owning reference. Accept failures leave both resources in place. |
> Connection_State tracks transport independently. Released means the descriptor has closed and terminal delivery is due. Keep the slot occupied through terminal delivery even as transport reaches Closed. Free the Listener once before reuse. Shutdown visits each slot once, closes held sockets, frees each owned callback object once and leaves the Manager ready for reinitialization (AC-12–14).
>
> — [`data-model.md §Entities, in-memory constraints, abridged`](../data-model.md)

## API contract

> | Queue empty or would-block | Return silently. |
> | Actual accept error | Call Accept_Failed with the mapped Error and original kernel code, even for resource failures. |
> | Accepted at capacity | Close the excess socket first, then call Accept_Failed with (Resources_Exhausted, 0). |
> | Accepted but registration fails | Adopt closes the socket before Accept_Failed receives the original Error. |
>
> — [`contracts/public-api.md §Drive admission and callbacks, Ada contract, abridged`](../contracts/public-api.md)

> Call `Shutdown (Manager_Instance, State)` on an open Manager. In one pass, skip available slots, close listening sockets and free their Server_Listeners, and finish pending or established connections with required end events and terminal Rejected or Closed before freeing each Listener. Close the poll set last. Each owned object is released exactly once. Is_Open and Holds_Listeners are then false and Initialize can run again.
>
> — [`contracts/public-api.md §Exchange bytes and shut down, Ada contract, abridged`](../contracts/public-api.md)

## Acceptance criteria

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

### AC-14 (US-05) — domain invariant

> **Given** a Manager owns listening sockets and established connections
> **When** the application calls Shutdown
> **Then** all sockets close, all owned Listener and Server_Listener objects are released exactly once and the closed Manager can be initialized again.
>
> — [`spec.md §5, AC-14, verbatim`](../spec.md)

## Checklist

- [x] Induce actual accept and registration errors in isolated fixtures and track descriptors, callback depth and factory counts — `testsuite/src/test_failures.adb`.
- [x] Exercise repeated failures alongside other ready sockets and shut down mixed slots in both ownership orders — `testsuite/src/test_failures.adb`, `testsuite/src/test_closes.adb`, `testsuite/src/test_failures.ads`, `testsuite/src/test_closes.ads`, `testsuite/src/testsuite.adb`.

## Edge cases

| Case | Behaviour |
|---|---|
| Kernel resource error | Keep nonzero code and registration |
| Shutdown with queued peer | Perform no further accept |

## Definition of Done

- [x] Test_Failures checks original codes, progress and single close and Test_Closes verifies final callbacks, exact releases and reuse.
- [x] Check the constraints above and run `alr build` and `alr -C testsuite/ run` without regressions.
