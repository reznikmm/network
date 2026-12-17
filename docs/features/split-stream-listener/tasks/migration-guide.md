---
id: "T20"
title: "Publish a compilable listener migration in the README"
layer: "docs"
deps: ["T19"]
acs: ["AC-01", "AC-09", "AC-10"]
dod: "testsuite/compile/check.sh compiles the extracted migration.adb and passes its positive and negative fixtures."
files_hint: ["source/network-generic_managers.ads", "README.md"]
status: "done"
blocks: ["T21", "T22", "T23", "T24"]
owner: "TBD lead"
estimate: "4h"
context_budget: "M"
step: "COMMIT"
---

# T20 — Publish a compilable listener migration in the README

## Place in the sequence

- **Blocked by** T19 — Check twelve required callbacks and three typed boundaries
- **Blocks** T21 — Trace both diagnostic orders through socket release · T22 — Check shared causes and isolation across slot reuse · T23 — Trace outgoing ownership and pending cancellation · T24 — Exercise admission failures and fresh listener pairs
- **Wave 6** Compile together with T15–T20 through `source/network-generic_managers.ads`. Use a shared gate and commit after T20.

## Why (user story)

> **As a** Library maintainer
> **I want** examples and tests to exercise the new listener requirements
> **So that** consumers can migrate and detect an incomplete or misplaced listener before execution.
>
> — `spec.md §4, US-05, verbatim` · [Full text](../spec.md)

Rewrite the extracted migration unit with one shared generic instance and three independent roles.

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

> The application supplies a limited Context of unknown discriminants through Network.Generic_Listeners. Network.Generic_Managers takes that instance as Listeners. Each callback borrows the application's Context in out. The three limited interfaces are independent (AC-01, AC-09).
> Connection_Listener · Connected receives a general stream with both directions open and returns a fresh stream listener. Rejected, Input_Failed and Output_Failed each receive a Network.Errors.Error. Disconnected takes no additional data.
>
> — `data-model.md §Entities, listener state, abridged` · [Full text](../data-model.md)

## API contract

> Server_Listener · Accepted (IPv4_Octets, Port_Number, out Connection_Listener_Access) · After registration, peer [192, 0, 2, 2] on port 50000 gets a fresh non-null connection owner.
> Connection_Listener · Connected (Stream, out Stream_Listener_Access) · On either path, the first callback runs once with both directions open. Transfer a separate fresh non-null stream owner before any stream event.
>
> — `contracts/events.md §Admission and setup, callbacks, abridged` · [Full text](../contracts/events.md)

> Connection_Listener · Input_Failed (Network.Errors.Error) · Deliver (Reset, 104) once before failed Input_Closed. Skip on clean input.
> Connection_Listener · Output_Failed (Network.Errors.Error) · Deliver (Other, 32) once before failed Output_Closed. Skip on clean output.
> Connection_Listener · Disconnected · Last connection event, once after Closed returns.
>
> — `contracts/events.md §Established connection, callbacks, abridged` · [Full text](../contracts/events.md)

> A callback may set a stop flag in Context. The Manager ignores that flag and finishes ordinary dispatch. After Process_Events returns with the Manager open, the application may call Shutdown. Never call Shutdown from a callback on the same Manager, including during shutdown.
>
> — `contracts/events.md §Shutdown and delivery guarantees, callbacks, abridged` · [Full text](../contracts/events.md)

> The Manager borrows Context during dispatch. Connect requires a non-null owner and an unconstrained result. An immediate error preserves the original owner and schedules nothing. A successful transfer returns No_Error and nulls the caller's access before setup resolves. Only the current owner may free a listener.
> Accepted for [192, 0, 2, 2], port 50000 · Transfer a fresh listener per acceptance. The factory stays registered. · Returning null violates the postcondition. A stream-only product fails type checking.
> Connected with both directions open and State · Transfer a fresh, distinct stream listener before readiness · A null result violates the postcondition. A connection-only result fails type checking.
>
> — `contracts/public-api.md §Manager and factory, ownership, abridged` · [Full text](../contracts/public-api.md)

## Acceptance criteria

### AC-01

> **Given** an Application developer extending Stream_Listener with protocol events
> **When** the developer implements Can_Read, Can_Write, Input_Closed, Output_Closed and Closed
> **Then** the protocol needs no connection callbacks or transport error types. Only Input_Closed and Output_Closed take a Boolean Error flag. Closed still receives only the listener and Context.
>
> — `spec.md §5, AC-01, verbatim` · [Full text](../spec.md)

### AC-09

> **Given** three independent interfaces with no inheritance between them
> **When** the Library maintainer compiles a minimal implementation of each
> **Then** Server_Listener requires only Accepted and Accept_Failed. Connection_Listener requires only Connected, Rejected, Input_Failed, Output_Failed and Disconnected. Stream_Listener requires only the five callbacks in AC-01. Omitting any required callback prevents a concrete implementation from compiling. A stream-only listener cannot satisfy Connect or the result of Accepted, and a connection-only listener cannot satisfy the result of Connected.
>
> — `spec.md §5, AC-09, verbatim` · [Full text](../spec.md)

### AC-10

> **Given** clients and servers migrated to the three interfaces
> **When** the Library maintainer builds examples and runs tests
> **Then** examples build and tests pass without adapters. The transport exposes neither Last_Error nor Current_Error. No standalone Failed or Stopped callback is added.
>
> — `spec.md §5, AC-10, verbatim` · [Full text](../spec.md)

## Checklist

- [ ] Inspect `README.md`.
- [ ] Rewrite the extracted migration unit with one shared generic instance and three independent roles. Explain ownership on both Connect outcomes, saved causes, shutdown and final release. Preserve the README extraction format.
- [ ] Verify the outcome below and record any failing trace or compiler diagnostic.

## Edge cases

| Case | Behaviour |
|---|---|
| A callback requests shutdown | Set application state and wait for Process_Events to return. |

## Definition of Done

- [ ] testsuite/compile/check.sh compiles the extracted migration.adb and passes its positive and negative fixtures.
- [ ] Check the quoted constraints and compile touched units without new warnings.
- [ ] Run at the shared gate `alr build && alr -C testsuite/ run && sh testsuite/compile/check.sh && alr -C examples/tcp_client build && alr -C examples/tcp_echo_server build`.
