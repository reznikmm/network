---
id: "T17"
title: "Split runtime test listeners and record callback identities"
layer: "wiring"
deps: ["T16"]
acs: ["AC-06", "AC-07", "AC-08", "AC-10"]
dod: "The migrated runtime suite passes with separate listener identities and no legacy factory or getter calls."
files_hint: ["source/network-generic_managers.ads", "testsuite/src/example_clients.ads", "testsuite/src/example_clients.adb", "testsuite/src/server_scenarios.adb", "testsuite/src/test_managers.adb", "testsuite/src/test_closes.adb", "testsuite/src/test_failures.adb", "testsuite/src/test_stress.adb"]
status: "done"
blocks: ["T18"]
owner: "TBD lead"
estimate: "8h"
context_budget: "L"   # justified: Shared test listeners and their concrete overrides must compile together.
step: "COMMIT"
---

# T17 — Split runtime test listeners and record callback identities

## Place in the sequence

- **Blocked by** T16 — Remove TCP diagnostic views and retain event causes
- **Blocks** T18 — Migrate the TCP client and echo server to separate objects
- **Wave 3** Compile together with T15–T20 through `source/network-generic_managers.ads`. Use a shared gate and commit after T20.

## Why (user story)

> **As a** Library maintainer
> **I want** examples and tests to exercise the new listener requirements
> **So that** consumers can migrate and detect an incomplete or misplaced listener before execution.
>
> — `spec.md §4, US-05, verbatim` · [Full text](../spec.md)

Split Example_Clients into connection and stream implementations sharing Context.

## Inlined context

> Accepted returns a Connection_Listener. Connected returns a Stream_Listener for either an outgoing or an accepted connection. The Manager keeps both objects alive through connection termination. The Connection_Listener receives transport diagnostics directly, even when the socket has already been released. This removes the need for Network.TCP.Last_Error and Current_Error.
>
> — `spec.md §1, listener boundaries, abridged` · [Full text](../spec.md)

> Diagnostic isolation · 0 stale or misattributed causes · Compare each flag, kind and code against the expected event in AC-02 through AC-04, including the last direction after socket release.
>
> — `spec.md §6, quality targets, abridged` · [Full text](../spec.md)

> Separate Generic_Listeners instances produce incompatible types · Medium · Share the instance between the protocol and its managers. Compile both examples and the proof client. · Library maintainer
>
> — `sad.md §11, risk mitigation, abridged` · [Full text](../sad.md)

> Generic_Managers → Generic_Listeners · Accept the application’s instance and use its stream listener type for the result of Connected.
>
> — `sad.md §5, boundary, abridged` · [Full text](../sad.md)

> The server keeps listening after either failure. Neither failure creates a listener or emits connection events. On success Accepted and Connected each run once. Accepted connections never receive Rejected.
> Dispatch each directional closure once as soon as it is due. Suppress readiness on a closed direction. The open direction remains usable. Only after both closures does Closed run once, followed by Disconnected once. Both listeners remain alive through the final return.
>
> — `sad.md §6, dispatch, abridged` · [Full text](../sad.md)

> Choose option 2. Network.Generic_Listeners takes `type Context (<>) is limited private;`. Replace the formal type in Network.Generic_Managers with a formal package.
>
> — `adr/0004-pass-the-listener-instance-to-managers.md §Decision outcome, ADR-0004, verbatim` · [Full text](../adr/0004-pass-the-listener-instance-to-managers.md)

> Choose option 1. Consume the directional outcome once and keep its value locally through dispatch. On failure call Input_Failed or Output_Failed before the matching closure. On clean closure send only a false flag. A shared failure supplies the same value twice, once per direction. Separate failures preserve separate values. No order is required between directions.
>
> — `adr/0007-deliver-directional-failures-to-connection-listeners.md §Decision outcome, ADR-0007, verbatim` · [Full text](../adr/0007-deliver-directional-failures-to-connection-listeners.md)

> Choose option 1. Generic_Listeners supplies Stream_Listener and Context under ADR-0004. Generic_Managers defines independent Server_Listener and Connection_Listener interfaces. Connect consumes its owner only on success. Accepted supplies a fresh connection listener. Connected supplies a separate fresh stream listener before stream events. Rejected ends an unsuccessful outgoing attempt without creating a stream listener.
>
> — `adr/0008-separate-listener-interfaces-and-own-two-objects-per-connection.md §Decision outcome, ADR-0008, verbatim` · [Full text](../adr/0008-separate-listener-interfaces-and-own-two-objects-per-connection.md)

If a slice is incomplete or conflicts with the code, read the linked source in full and follow it.

## Data delta

No DB changes.

> The application supplies a limited Context of unknown discriminants through Network.Generic_Listeners. Network.Generic_Managers takes that instance as Listeners. Each callback borrows the application's Context in out. The three limited interfaces are independent (AC-01, AC-09).
> Connection_Listener · Connected receives a general stream with both directions open and returns a fresh stream listener. Rejected, Input_Failed and Output_Failed each receive a Network.Errors.Error. Disconnected takes no additional data.
> Stream_Listener · Can_Read and Can_Write receive Network.Streams.Stream'Class with the relevant direction open. Input_Closed and Output_Closed receive the stream with that direction closed and a Boolean Error flag. Closed takes no additional data.
>
> — `data-model.md §Entities, listener state, abridged` · [Full text](../data-model.md)

## API contract

> Server_Listener · Accepted (IPv4_Octets, Port_Number, out Connection_Listener_Access) · After registration, peer [192, 0, 2, 2] on port 50000 gets a fresh non-null connection owner.
> Connection_Listener · Connected (Stream, out Stream_Listener_Access) · On either path, the first callback runs once with both directions open. Transfer a separate fresh non-null stream owner before any stream event.
>
> — `contracts/events.md §Admission and setup, callbacks, abridged` · [Full text](../contracts/events.md)

> Connection_Listener · Input_Failed (Network.Errors.Error) · Deliver (Reset, 104) once before failed Input_Closed. Skip on clean input.
> Connection_Listener · Output_Failed (Network.Errors.Error) · Deliver (Other, 32) once before failed Output_Closed. Skip on clean output.
> Stream_Listener · Closed · Last stream event, once after both closures.
> Connection_Listener · Disconnected · Last connection event, once after Closed returns.
>
> — `contracts/events.md §Established connection, callbacks, abridged` · [Full text](../contracts/events.md)

> The Manager borrows Context during dispatch. Connect requires a non-null owner and an unconstrained result. An immediate error preserves the original owner and schedules nothing. A successful transfer returns No_Error and nulls the caller's access before setup resolves. Only the current owner may free a listener.
> Accepted for [192, 0, 2, 2], port 50000 · Transfer a fresh listener per acceptance. The factory stays registered. · Returning null violates the postcondition. A stream-only product fails type checking.
> Connected with both directions open and State · Transfer a fresh, distinct stream listener before readiness · A null result violates the postcondition. A connection-only result fails type checking.
>
> — `contracts/public-api.md §Manager and factory, ownership, abridged` · [Full text](../contracts/public-api.md)

## Acceptance criteria

### AC-06

> **Given** Connect returns without an error, transferring ownership of the outgoing Connection_Listener to the Manager and setting the caller’s reference to null
> **When** the attempt resolves
> **Then** success delivers Connected exactly once with both directions open. Connected returns a fresh non-null Stream_Listener to the Manager before any stream event. Failure delivers only Rejected exactly once with the full transport error and no Stream. The Manager releases the Connection_Listener after Rejected returns.
>
> — `spec.md §5, AC-06, verbatim` · [Full text](../spec.md)

### AC-07

> **Given** a server accepts a connection with capacity available
> **When** the Manager calls Accepted once with the peer address, port and Context
> **Then** Accepted returns a fresh non-null Connection_Listener to the Manager. Its first event is Connected, exactly once with both directions open. Connected returns a fresh non-null Stream_Listener before any stream event. The accepted connection never receives Rejected.
>
> — `spec.md §5, AC-07, verbatim` · [Full text](../spec.md)

### AC-08

> **Given** Connected has returned a Stream_Listener for an outgoing or accepted connection
> **When** both directions finish
> **Then** each direction receives its closure event once. Closed follows both exactly once as the last stream event. After Closed returns, the Manager calls Disconnected exactly once as the last connection event. The Manager retains both listeners until Disconnected returns, then releases the Stream_Listener first and the Connection_Listener second, each exactly once.
>
> — `spec.md §5, AC-08, verbatim` · [Full text](../spec.md)

### AC-10

> **Given** clients and servers migrated to the three interfaces
> **When** the Library maintainer builds examples and runs tests
> **Then** examples build and tests pass without adapters. The transport exposes neither Last_Error nor Current_Error. No standalone Failed or Stopped callback is added.
>
> — `spec.md §5, AC-10, verbatim` · [Full text](../spec.md)

## Checklist

- [ ] Inspect `testsuite/src/example_clients.ads`, `testsuite/src/example_clients.adb`, `testsuite/src/server_scenarios.adb`, `testsuite/src/test_managers.adb`, `testsuite/src/test_closes.adb`, `testsuite/src/test_failures.adb`, `testsuite/src/test_stress.adb`.
- [ ] Split Example_Clients into connection and stream implementations sharing Context. Migrate inline listeners in server, manager, close, failure and stress scenarios. Replace lookup assertions with saved callback arguments. Record entry, return, identity, depth and finalization without weakening existing checks.
- [ ] Verify the outcome below and record any failing trace or compiler diagnostic.

## Edge cases

| Case | Behaviour |
|---|---|
| Two generic instances share the same Context type | Use the identical Listeners instance for both products. |

## Definition of Done

- [ ] The migrated runtime suite passes with separate listener identities and no legacy factory or getter calls.
- [ ] Check the quoted constraints and compile touched units without new warnings.
- [ ] Run at the shared gate `alr build && alr -C testsuite/ run && sh testsuite/compile/check.sh && alr -C examples/tcp_client build && alr -C examples/tcp_echo_server build`.
