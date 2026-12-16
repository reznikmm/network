---
id: "T13"
title: "Measure descriptor lifetime and overload recovery"
layer: "tests"
deps: ["T12"]
acs: ["AC-08", "AC-09", "AC-15"]
dod: "Test_Stress records zero descriptor growth over 1000 cycles and 100 consecutive recoveries at baseline counts."
files_hint: ["testsuite/src/test_stress.adb", "testsuite/src/test_stress.ads", "testsuite/src/testsuite.adb"]
file: "docs/features/network-server/tasks/recovery.md"
status: "done"
blocks: ["T14"]
owner: "TBD lead"
estimate: "5h"
context_budget: "M"
step: "COMMIT"
---

# T13 — Measure descriptor lifetime and overload recovery

## Place in the sequence

- **Blocked by** T12 — Verify shared Manager echo and half-close ordering
- **Blocks** T14 — Record Silver, regression and security evidence
- **Wave 10** — after prerequisites. Serialize shared files with T9, T10, T12.

## Why (user story)

> **As a** Application developer
> **I want** to receive notifications of operating system failures and exhausted capacity
> **So that** I can diagnose why connections are being lost while the server keeps listening.
>
> — [`spec.md §4, US-03, verbatim`](../spec.md)

Count descriptors and live objects with one listener held open across orderly closes and resets.

## Inlined context

> Once listening starts, the Manager reports failures to the Server_Listener
> through `Accept_Failed`, passing an Error and keeping the listening socket
> active. The same callback reports slot exhaustion after the Manager closes
> the excess connection. The Error kind for slot exhaustion is `Resources_Exhausted`.
>
> — [`spec.md §1, approach, abridged`](../spec.md)

> | N3 Descriptor lifetime | Zero growth in open descriptors after 1,000 incoming connection and close cycles. | Count process descriptors on loopback with the same listening socket active before the first cycle and after the last connection closes. Include orderly closes and peer resets. |
> | N7 Capacity recovery | 100 consecutive overload and recovery cycles with no leaked resources or failed recoveries. | Fill all slots, observe AC-09, release a connection and complete a fresh echo exchange without restarting the listener. After each cycle compare descriptor and live Listener counts with the listening-only baseline. |
>
> — [`spec.md §6, quality constraints, abridged`](../spec.md)

> | R3 | Admission failure may leak or double-close a descriptor. | High | Test each handoff and registration failure, check descriptor counts and verify the cleanup contracts. | Library maintainer |
>
> — [`sad.md §11, risk controls, abridged`](../sad.md)

> testsuite/                     Client regression and server scenarios
> Network.Listening_Sockets returns an accepted descriptor and remote endpoint to the Manager. The Manager either closes the excess descriptor or transfers it to Adopt. The transport packages do not invoke application callbacks.
>
> — [`sad.md §5, responsibilities, abridged`](../sad.md)

> The listening registration survives every branch. Each successful accept yields a separate descriptor. The Manager closes it on overload and Adopt closes it on registration failure. A would-block result produces no failure callback (AC-09, AC-10, N7).
>     else Accepted with no free slot
>         OS-->>Lib: Return accepted descriptor
>         Lib->>OS: Close excess descriptor
>         Lib->>Host: Accept_Failed with Resources_Exhausted
>         Host-->>Lib: Return without a factory call
>         Host->>Lib: Continue processing until a connection closes
>         Lib->>Lib: Release completed slot
>         Host->>Lib: Process a fresh arrival
>         Lib->>OS: Accept and register using recovered capacity
>         OS-->>Lib: Registration succeeds
>         Lib->>Host: Invoke factory
>         Host-->>Lib: Transfer fresh Listener
>         Lib->>Host: Deliver Connected and resume echo processing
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

> Use loopback sockets and application-owned test Context values for overload recovery, callback ordering and byte-for-byte echo through half-close. Run the existing client scenarios unchanged (SAD §§6.2, 6.5–6.6). These scenarios need no stored fixtures.
>
> — [`data-model.md §Test fixtures, in-memory constraints, abridged`](../data-model.md)

## API contract

> | Accepted at capacity | Close the excess socket first, then call Accept_Failed with (Resources_Exhausted, 0). |
>
> — [`contracts/public-api.md §Drive admission and callbacks, Ada contract, abridged`](../contracts/public-api.md)

> All failure paths skip the factory and keep listening. For example, after an overload notification, releasing a connection allows a later peer such as `127.0.0.1:49152` to reach Create_Listener with `[127, 0, 0, 1]` and `49152`. The application must provision enough storage and transfer a fresh non-null Listener. Returning null violates the postcondition. The library never logs or persists peer addresses or payloads.
>
> — [`contracts/public-api.md §Drive admission and callbacks, Ada contract, abridged`](../contracts/public-api.md)

## Acceptance criteria

### AC-08 (US-02) — cross-context

> **Given** an established incoming connection
> **When** the application exchanges data and closes either direction
> **Then** the Listener observes the same readiness, byte transfer, half-close and terminal event rules as for an established outgoing connection.
>
> — [`spec.md §5, AC-08, verbatim`](../spec.md)

### AC-09 (US-03) — error

> **Given** a listening socket and no free slots
> **When** the Manager accepts another connection
> **Then** it immediately closes that connection without invoking the factory, then calls Accept_Failed with Resources_Exhausted on the corresponding Server_Listener and keeps listening.
>
> — [`spec.md §5, AC-09, verbatim`](../spec.md)

### AC-15 (US-04) — happy

> **Given** the library client and echo server share one Manager on loopback
> **When** the client sends a known nonempty byte sequence and finishes sending
> **Then** the client receives exactly the same bytes in order and both connections close cleanly.
>
> — [`spec.md §5, AC-15, verbatim`](../spec.md)

## Checklist

- [x] Count descriptors and live objects with one listener held open across orderly closes and resets — `testsuite/src/test_stress.adb`.
- [x] Fill capacity, verify close before notification, release a slot and echo on a new arrival each cycle — `testsuite/src/test_stress.adb`, `testsuite/src/test_stress.ads`, `testsuite/src/testsuite.adb`.

## Edge cases

| Case | Behaviour |
|---|---|
| Peer reset | Keep other clients active and restore baseline after cleanup |

## Definition of Done

- [x] Test_Stress records zero descriptor growth over 1000 cycles and 100 consecutive recoveries at baseline counts.
- [x] Check the constraints above and run `alr build` and `alr -C testsuite/ run` without regressions.
