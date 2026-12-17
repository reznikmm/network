---
id: "T15"
title: "Separate the listener interfaces and dispatch to two owners"
layer: "app"
deps: []
acs: ["AC-02", "AC-06", "AC-07", "AC-08", "AC-08b"]
dod: "The library and proof instance compile and the migrated suite observes Closed before Disconnected with ordered finalization."
files_hint: ["source/network-generic_managers.ads", "source/network-generic_managers.adb", "source/network-proof_instantiation.ads"]
status: "done"
blocks: ["T16"]
owner: "TBD lead"
estimate: "8h"
context_budget: "M"
step: "COMMIT"
---

# T15 — Separate the listener interfaces and dispatch to two owners

## Place in the sequence

- **Blocked by** None
- **Blocks** T16 — Remove TCP diagnostic views and retain event causes
- **Wave 1** Compile together with T15–T20 through `source/network-generic_managers.ads`. Use a shared gate and commit after T20.

## Why (user story)

> **As an** Application developer
> **I want** to supply a Connection_Listener for an outgoing attempt
> **So that** I can track ownership and distinguish startup failure, rejection and success.
>
> — `spec.md §4, US-03, verbatim` · [Full text](../spec.md)

Replace inherited primitives and Create_Listener in the Manager spec and body.

## Inlined context

> Accepted returns a Connection_Listener. Connected returns a Stream_Listener for either an outgoing or an accepted connection. The Manager keeps both objects alive through connection termination. The Connection_Listener receives transport diagnostics directly, even when the socket has already been released. This removes the need for Network.TCP.Last_Error and Current_Error.
>
> — `spec.md §1, listener boundaries, abridged` · [Full text](../spec.md)

> Diagnostic isolation · 0 stale or misattributed causes · Compare each flag, kind and code against the expected event in AC-02 through AC-04, including the last direction after socket release.
>
> — `spec.md §6, quality targets, abridged` · [Full text](../spec.md)

> An established listener is freed before Disconnected returns or released twice · High · Trace object identities and finalization order for both origins, including shutdown after half-close. · Library maintainer
>
> — `sad.md §11, risk mitigation, abridged` · [Full text](../sad.md)

> Manager → Connection · Own the typed connection and stream listeners in the same slot under ADR-0008. Dispatch each directional cause under ADR-0007.
>
> — `sad.md §5, boundary, abridged` · [Full text](../sad.md)

> Each attempt resolves once. Rejected is the sole callback on an unsuccessful transferred attempt. No Stream exists on either rejection path.
> The server keeps listening after either failure. Neither failure creates a listener or emits connection events. On success Accepted and Connected each run once. Accepted connections never receive Rejected.
> Dispatch each directional closure once as soon as it is due. Suppress readiness on a closed direction. The open direction remains usable. Only after both closures does Closed run once, followed by Disconnected once. Both listeners remain alive through the final return.
> The flag is optional application policy. Shutdown may also be called directly between event processing calls. For each established connection, close still-open directions as an ordinary Close would, with false flags and no new diagnostics. Preserve earlier failures. Run only the outstanding steps of the established flow. Cancel pending outgoing attempts as above. Release server registrations and close the poll set before returning.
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

> Slot.Listener, Slot.Connection · Connection_Listener_Access, Network.Connections.Connection · Connecting and Connected require a non-null owner of a Connection_Listener'Class object alongside its connection.
> Stream listener owner · Access to Listeners.Stream_Listener'Class · Absent during setup. Connected returns a fresh non-null owner distinct from the connection listener. Both reside in the same slot.
> For each pending directional closure, Take_Event copies the selected Optional_Error into a local value that survives descriptor release. Dispatch checks Is_Error before reading Value. For a failure, the affected connection listener receives Input_Failed or Output_Failed exactly once with the original kind and code. After that callback returns, the stream listener receives the matching closure with Error true. Clean closure delivers only the closure with Error false (AC-02–04).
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

### AC-02

> **Given** one direction fails and the other closes cleanly, in either order
> **When** the Manager reports the two outcomes
> **Then** only the failed direction produces a diagnostic, exactly once through Input_Failed for input or Output_Failed for output. The Connection_Listener receives the original Error kind and operating-system code even after socket release. A copy remains valid after disconnection. Only the failed direction's closure carries Error set to true.
>
> For every failure, including those in AC-03, Input_Failed returns before Input_Closed for failed input, and Output_Failed returns before Output_Closed for failed output. This rule imposes no order between directions.
>
> — `spec.md §5, AC-02, verbatim` · [Full text](../spec.md)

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

### AC-08b

> **Given** an established outgoing or accepted connection
> **When** the Application developer calls Shutdown outside any callback of that Manager
> **Then** the Manager closes each still-open direction as for an ordinary Close, with Error set to false and no new diagnostic. Previously recorded failures retain their original diagnostics and flags. The Manager delivers any remaining events under AC-02, AC-03 and AC-08 without repeating events already delivered. Shutdown completes only after both listeners have been released.
>
> — `spec.md §5, AC-08b, verbatim` · [Full text](../spec.md)

## Checklist

- [ ] Inspect `source/network-generic_managers.ads`, `source/network-generic_managers.adb`, `source/network-proof_instantiation.ads`.
- [ ] Replace inherited primitives and Create_Listener in the Manager spec and body. Add Stream_Listener_Access and non-null out results on Accepted and Connected. Preserve Global and direction contracts. Register before transfer, then store both owners. Replace Publish and Clear calls with direct dispatch of the Take_Event error after checking Is_Error. Route readiness and closures to the stream, diagnostics to the connection and drain pending events in Deliver and Shutdown. Update slot aggregates, Holds_Listeners and release paths. Recheck the shared proof instance.
- [ ] Verify the outcome below and record any failing trace or compiler diagnostic.

## Edge cases

| Case | Behaviour |
|---|---|
| Rejected setup | Release only the connection owner after return. |

## Definition of Done

- [ ] The library and proof instance compile and the migrated suite observes Closed before Disconnected with ordered finalization.
- [ ] Check the quoted constraints and compile touched units without new warnings.
- [ ] Run at the shared gate `alr build && alr -C testsuite/ run && sh testsuite/compile/check.sh && alr -C examples/tcp_client build && alr -C examples/tcp_echo_server build`.
