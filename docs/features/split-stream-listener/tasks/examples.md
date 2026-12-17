---
id: "T18"
title: "Migrate the TCP client and echo server to separate objects"
layer: "wiring"
deps: ["T17"]
acs: ["AC-06", "AC-07", "AC-10"]
dod: "Both alr -C examples/tcp_client build and alr -C examples/tcp_echo_server build pass without adapters."
files_hint: ["source/network-generic_managers.ads", "examples/tcp_client/src/", "examples/tcp_echo_server/src/"]
status: "done"
blocks: ["T19"]
owner: "TBD lead"
estimate: "5h"
context_budget: "M"
step: "COMMIT"
---

# T18 — Migrate the TCP client and echo server to separate objects

## Place in the sequence

- **Blocked by** T17 — Split runtime test listeners and record callback identities
- **Blocks** T19 — Check twelve required callbacks and three typed boundaries
- **Wave 4** Compile together with T15–T20 through `source/network-generic_managers.ads`. Use a shared gate and commit after T20.

## Why (user story)

> **As a** Library maintainer
> **I want** examples and tests to exercise the new listener requirements
> **So that** consumers can migrate and detect an incomplete or misplaced listener before execution.
>
> — `spec.md §4, US-05, verbatim` · [Full text](../spec.md)

Split Simple_Clients and the echo handler into connection and stream objects.

## Inlined context

> Accepted returns a Connection_Listener. Connected returns a Stream_Listener for either an outgoing or an accepted connection. The Manager keeps both objects alive through connection termination. The Connection_Listener receives transport diagnostics directly, even when the socket has already been released. This removes the need for Network.TCP.Last_Error and Current_Error.
>
> — `spec.md §1, listener boundaries, abridged` · [Full text](../spec.md)

> Diagnostic isolation · 0 stale or misattributed causes · Compare each flag, kind and code against the expected event in AC-02 through AC-04, including the last direction after socket release.
>
> — `spec.md §6, quality targets, abridged` · [Full text](../spec.md)

> Calling Shutdown from an active callback releases its listener prematurely · High · Document the caller restriction for all Ada clients. Exercise an application stop flag followed by synchronous Shutdown after Process_Events returns. · Library maintainer
>
> — `sad.md §11, risk mitigation, abridged` · [Full text](../sad.md)

> The application owns the event loop. It can read a stop flag in its own Context after Process_Events returns. The proof instantiation, examples and tests consume the same library boundary.
>
> — `sad.md §5, boundary, abridged` · [Full text](../sad.md)

> Each attempt resolves once. Rejected is the sole callback on an unsuccessful transferred attempt. No Stream exists on either rejection path.
> The server keeps listening after either failure. Neither failure creates a listener or emits connection events. On success Accepted and Connected each run once. Accepted connections never receive Rejected.
> Dispatch each directional closure once as soon as it is due. Suppress readiness on a closed direction. The open direction remains usable. Only after both closures does Closed run once, followed by Disconnected once. Both listeners remain alive through the final return.
>
> — `sad.md §6, dispatch, abridged` · [Full text](../sad.md)

> Choose option 2. Network.Generic_Listeners takes `type Context (<>) is limited private;`. Replace the formal type in Network.Generic_Managers with a formal package.
>
> — `adr/0004-pass-the-listener-instance-to-managers.md §Decision outcome, ADR-0004, verbatim` · [Full text](../adr/0004-pass-the-listener-instance-to-managers.md)

> Choose option 1. A callback must never call Shutdown on its dispatching Manager, even from a shutdown callback. The rule is a caller obligation. Neither GNATprove analysis of the library nor an open-state check provides a runtime guard for arbitrary Ada clients.
>
> — `adr/0006-keep-shutdown-synchronous-outside-callbacks.md §Decision outcome, ADR-0006, verbatim` · [Full text](../adr/0006-keep-shutdown-synchronous-outside-callbacks.md)

> Choose option 1. Consume the directional outcome once and keep its value locally through dispatch. On failure call Input_Failed or Output_Failed before the matching closure. On clean closure send only a false flag. A shared failure supplies the same value twice, once per direction. Separate failures preserve separate values. No order is required between directions.
>
> — `adr/0007-deliver-directional-failures-to-connection-listeners.md §Decision outcome, ADR-0007, verbatim` · [Full text](../adr/0007-deliver-directional-failures-to-connection-listeners.md)

> Choose option 1. Generic_Listeners supplies Stream_Listener and Context under ADR-0004. Generic_Managers defines independent Server_Listener and Connection_Listener interfaces. Connect consumes its owner only on success. Accepted supplies a fresh connection listener. Connected supplies a separate fresh stream listener before stream events. Rejected ends an unsuccessful outgoing attempt without creating a stream listener.
>
> — `adr/0008-separate-listener-interfaces-and-own-two-objects-per-connection.md §Decision outcome, ADR-0008, verbatim` · [Full text](../adr/0008-separate-listener-interfaces-and-own-two-objects-per-connection.md)

If a slice is incomplete or conflicts with the code, read the linked source in full and follow it.

## Data delta

No DB changes.

> Server_Listener · Accepted receives peer IPv4_Octets and Port_Number and returns a fresh Connection_Listener_Access. Accept_Failed receives the admission error.
> Connection_Listener · Connected receives a general stream with both directions open and returns a fresh stream listener. Rejected, Input_Failed and Output_Failed each receive a Network.Errors.Error. Disconnected takes no additional data.
> Stream_Listener · Can_Read and Can_Write receive Network.Streams.Stream'Class with the relevant direction open. Input_Closed and Output_Closed receive the stream with that direction closed and a Boolean Error flag. Closed takes no additional data.
>
> — `data-model.md §Entities, listener state, abridged` · [Full text](../data-model.md)

## API contract

> Server_Listener · Accepted (IPv4_Octets, Port_Number, out Connection_Listener_Access) · After registration, peer [192, 0, 2, 2] on port 50000 gets a fresh non-null connection owner.
> Server_Listener · Accept_Failed (Network.Errors.Error) · Forward the acceptance or registration error, or (Resources_Exhausted, 0) for full capacity. Skip Accepted and all connection events. Keep listening.
> Connection_Listener · Connected (Stream, out Stream_Listener_Access) · On either path, the first callback runs once with both directions open. Transfer a separate fresh non-null stream owner before any stream event.
> Connection_Listener · Rejected (Network.Errors.Error) · A failed outgoing attempt after transfer delivers only the original error, for example (Refused, 111). Release the connection owner on return.
>
> — `contracts/events.md §Admission and setup, callbacks, abridged` · [Full text](../contracts/events.md)

> Connection_Listener · Input_Failed (Network.Errors.Error) · Deliver (Reset, 104) once before failed Input_Closed. Skip on clean input.
> Connection_Listener · Output_Failed (Network.Errors.Error) · Deliver (Other, 32) once before failed Output_Closed. Skip on clean output.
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

### AC-10

> **Given** clients and servers migrated to the three interfaces
> **When** the Library maintainer builds examples and runs tests
> **Then** examples build and tests pass without adapters. The transport exposes neither Last_Error nor Current_Error. No standalone Failed or Stopped callback is added.
>
> — `spec.md §5, AC-10, verbatim` · [Full text](../spec.md)

## Checklist

- [ ] Inspect `examples/tcp_client/src/`, `examples/tcp_echo_server/src/`.
- [ ] Split Simple_Clients and the echo handler into connection and stream objects. Return a new connection from Accepted and a new stream from each Connected. Preserve byte processing and error reporting. Keep application stop decisions outside callbacks.
- [ ] Verify the outcome below and record any failing trace or compiler diagnostic.

## Edge cases

| Case | Behaviour |
|---|---|
| Immediate Connect error | Free only the retained client owner. |

## Definition of Done

- [ ] Both alr -C examples/tcp_client build and alr -C examples/tcp_echo_server build pass without adapters.
- [ ] Check the quoted constraints and compile touched units without new warnings.
- [ ] Run at the shared gate `alr build && alr -C testsuite/ run && sh testsuite/compile/check.sh && alr -C examples/tcp_client build && alr -C examples/tcp_echo_server build`.
