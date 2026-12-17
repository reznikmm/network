---
id: "T24"
title: "Exercise admission failures and fresh listener pairs"
layer: "tests"
deps: ["T20"]
acs: ["AC-07", "AC-07a", "AC-08"]
dod: "Server_Scenarios and Test_Stress pass recovery and distinct-owner checks with peak depth one."
files_hint: ["testsuite/src/server_scenarios.adb", "testsuite/src/test_stress.adb"]
status: "done"
blocks: ["T25"]
owner: "TBD lead"
estimate: "6h"
context_budget: "M"
step: "COMMIT"
---

# T24 — Exercise admission failures and fresh listener pairs

## Place in the sequence

- **Blocked by** T20 — Publish a compilable listener migration in the README
- **Blocks** T25 — Verify half-close and established shutdown for both origins
- **Wave 7** Independent within this wave. T25 reuses the scenario files from T21 and T24.

## Why (user story)

> **As an** Application developer
> **I want** my Server_Listener to return a fresh Connection_Listener from Accepted and report acceptance errors through Accept_Failed
> **So that** I can handle each incoming connection independently and keep listening after an acceptance error.
>
> — `spec.md §4, US-04, verbatim` · [Full text](../spec.md)

Exercise socket acceptance failure, registration failure and capacity exhaustion separately.

## Inlined context

> Accepted returns a Connection_Listener. Connected returns a Stream_Listener for either an outgoing or an accepted connection. The Manager keeps both objects alive through connection termination. The Connection_Listener receives transport diagnostics directly, even when the socket has already been released. This removes the need for Network.TCP.Last_Error and Current_Error.
>
> — `spec.md §1, listener boundaries, abridged` · [Full text](../spec.md)

> Callback serialization · At most 1 active callback per Manager · Record peak callback depth across event processing and shutdown with multiple connections.
>
> — `spec.md §6, quality targets, abridged` · [Full text](../spec.md)

> An established listener is freed before Disconnected returns or released twice · High · Trace object identities and finalization order for both origins, including shutdown after half-close. · Library maintainer
>
> — `sad.md §11, risk mitigation, abridged` · [Full text](../sad.md)

> Manager → Connection · Own the typed connection and stream listeners in the same slot under ADR-0008. Dispatch each directional cause under ADR-0007.
>
> — `sad.md §5, boundary, abridged` · [Full text](../sad.md)

> The server keeps listening after either failure. Neither failure creates a listener or emits connection events. On success Accepted and Connected each run once. Accepted connections never receive Rejected.
> Dispatch each directional closure once as soon as it is due. Suppress readiness on a closed direction. The open direction remains usable. Only after both closures does Closed run once, followed by Disconnected once. Both listeners remain alive through the final return.
>
> — `sad.md §6, dispatch, abridged` · [Full text](../sad.md)

> Choose option 2. Network.Generic_Listeners takes `type Context (<>) is limited private;`. Replace the formal type in Network.Generic_Managers with a formal package.
>
> — `adr/0004-pass-the-listener-instance-to-managers.md §Decision outcome, ADR-0004, verbatim` · [Full text](../adr/0004-pass-the-listener-instance-to-managers.md)

> Choose option 1. Generic_Listeners supplies Stream_Listener and Context under ADR-0004. Generic_Managers defines independent Server_Listener and Connection_Listener interfaces. Connect consumes its owner only on success. Accepted supplies a fresh connection listener. Connected supplies a separate fresh stream listener before stream events. Rejected ends an unsuccessful outgoing attempt without creating a stream listener.
>
> — `adr/0008-separate-listener-interfaces-and-own-two-objects-per-connection.md §Decision outcome, ADR-0008, verbatim` · [Full text](../adr/0008-separate-listener-interfaces-and-own-two-objects-per-connection.md)

If a slice is incomplete or conflicts with the code, read the linked source in full and follow it.

## Data delta

No DB changes.

> Slot.Server, Slot.Socket · Server_Listener_Access, Network.Listening_Sockets.Socket · Listening requires a non-null factory and an open socket.
> Stream listener owner · Access to Listeners.Stream_Listener'Class · Absent during setup. Connected returns a fresh non-null owner distinct from the connection listener. Both reside in the same slot.
> **Incoming (AC-07–07a).** The listening slot retains its server listener. After Accepted, the new connection receives Connected first and never receives Rejected. A socket or capacity failure produces only Accept_Failed on the server listener. The server continues listening.
>
> — `data-model.md §Entities, listener state, abridged` · [Full text](../data-model.md)

## API contract

> Server_Listener · Accepted (IPv4_Octets, Port_Number, out Connection_Listener_Access) · After registration, peer [192, 0, 2, 2] on port 50000 gets a fresh non-null connection owner.
> Server_Listener · Accept_Failed (Network.Errors.Error) · Forward the acceptance or registration error, or (Resources_Exhausted, 0) for full capacity. Skip Accepted and all connection events. Keep listening.
> Connection_Listener · Connected (Stream, out Stream_Listener_Access) · On either path, the first callback runs once with both directions open. Transfer a separate fresh non-null stream owner before any stream event.
>
> — `contracts/events.md §Admission and setup, callbacks, abridged` · [Full text](../contracts/events.md)

> Stream_Listener · Closed · Last stream event, once after both closures.
> Connection_Listener · Disconnected · Last connection event, once after Closed returns.
>
> — `contracts/events.md §Established connection, callbacks, abridged` · [Full text](../contracts/events.md)

## Acceptance criteria

### AC-07

> **Given** a server accepts a connection with capacity available
> **When** the Manager calls Accepted once with the peer address, port and Context
> **Then** Accepted returns a fresh non-null Connection_Listener to the Manager. Its first event is Connected, exactly once with both directions open. Connected returns a fresh non-null Stream_Listener before any stream event. The accepted connection never receives Rejected.
>
> — `spec.md §5, AC-07, verbatim` · [Full text](../spec.md)

### AC-07a

> **Given** an active server
> **When** acceptance fails or connection capacity is exhausted
> **Then** the Server_Listener receives Accept_Failed with the transport error and code or the capacity error, respectively. No Accepted or connection event occurs for that attempt. The server keeps listening.
>
> — `spec.md §5, AC-07a, verbatim` · [Full text](../spec.md)

### AC-08

> **Given** Connected has returned a Stream_Listener for an outgoing or accepted connection
> **When** both directions finish
> **Then** each direction receives its closure event once. Closed follows both exactly once as the last stream event. After Closed returns, the Manager calls Disconnected exactly once as the last connection event. The Manager retains both listeners until Disconnected returns, then releases the Stream_Listener first and the Connection_Listener second, each exactly once.
>
> — `spec.md §5, AC-08, verbatim` · [Full text](../spec.md)

## Checklist

- [ ] Inspect `testsuite/src/server_scenarios.adb`, `testsuite/src/test_stress.adb`.
- [ ] Exercise socket acceptance failure, registration failure and capacity exhaustion separately. Recover capacity and admit another peer. Record address, port, Context, owner identities, callback depth and finalization order across concurrent sessions.
- [ ] Verify the outcome below and record any failing trace or compiler diagnostic.

## Edge cases

| Case | Behaviour |
|---|---|
| Capacity full | Only Accept_Failed receives Resources_Exhausted with code 0. |

## Definition of Done

- [ ] Server_Scenarios and Test_Stress pass recovery and distinct-owner checks with peak depth one.
- [ ] Check the quoted constraints and compile touched units without new warnings.
- [ ] Run `alr build && alr -C testsuite/ run`.
