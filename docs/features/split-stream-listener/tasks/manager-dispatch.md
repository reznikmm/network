---
id: "T3"
title: "Transfer typed listeners and scope diagnostics in Deliver"
layer: "app"
deps: ["T1", "T2"]
acs: ["AC-02", "AC-03", "AC-04", "AC-05", "AC-06", "AC-06a", "AC-07", "AC-08", "AC-08a", "AC-09"]
dod: "The proof instance builds and the migrated manager, failure and closure suites pass."
files_hint: ["source/network-generic_managers.ads", "source/network-generic_managers.adb", "source/network-proof_instantiation.ads"]
status: "done"
blocks: ["T4"]
owner: "TBD lead"
estimate: "8h"
context_budget: "L"   # justified: The manager contract and its dispatch implementation must compile together.
step: "COMMIT"
---

# T3 — Transfer typed listeners and scope diagnostics in Deliver

## Place in the sequence

- **Blocked by** T1 — Define the five stream events and compile a protocol extension, T2 — Implement both TCP diagnostic views on Connection
- **Blocks** T4 — Migrate the runtime suite to shared listener instances
- **Wave** 2 · Shared files with T4, T5
- T3–T5 are compile-coupled through `network-generic_managers.ads`. Run the shared gate and commit together after T5.

## Why (user story)

> **As an** Application developer
> **I want** to supply a Connection_Listener for an outgoing attempt
> **So that** I can track ownership and distinguish startup failure, rejection and success.
>
> — `spec.md §4, US-03, verbatim` · [Full text](../spec.md)

Transfer typed listeners and scope diagnostics in Deliver.

## Inlined context

> Separate the five stream events from the two connection events. Keep detailed diagnostics on each concrete transport stream. The owner accepts a source-breaking migration for clients and server factories (brief §7).
> The current transport represents cancellation of a pending outgoing attempt by Shutdown with Error kind Other and operating-system code 0.
>
> — `spec.md §1, Listener split, abridged` · [Full text](../spec.md)

> **Silver proof** · 0 newly unproved runtime checks in changed units · Compare individual findings against revision 2e71885 under identical proof settings, accounting for moved declarations.
> **Diagnostic isolation** · 0 stale or misattributed causes · Compare each flag, kind and code against the expected event in AC-02 through AC-04, including the last direction after socket release.
> **Callback serialization** · At most 1 active callback per Manager · Record peak callback depth across event processing and shutdown with multiple connections.
>
> — `spec.md §6, Quality targets, abridged` · [Full text](../spec.md)

> **Slot reuse or descriptor release exposes the wrong cause** · High · Exercise both final directions, shared failures, clean reuse and a healthy peer stream during security review. · Library maintainer
>
> — `sad.md §11, Risk mitigation, abridged` · [Full text](../sad.md)

> **Manager → Connection** · Keep a non-null typed listener in each occupied connection slot under ADR-0005. Deliver takes one event at a time.
>
> — `sad.md §5, Boundary, abridged` · [Full text](../sad.md)

> Immediate failure schedules no callback. Both rejection branches deliver exactly one event without a Stream. For an accepted socket, Server_Listener.Create_Listener transfers a fresh non-null listener. Its first event is Connected with both directions open. Both establishment paths continue with the same dispatch loop.
> C->>C: Copy Output_End then release descriptor
> M->>C: Publish the copied failure
> M->>C: Clear Current_Error
> Deliver each direction’s closure once as soon as due. Suppress Can_Read after Input_Closed and Can_Write after Output_Closed. The opposite open direction remains eligible for readiness. Reverse the directions for failed input. A failure affecting both open directions supplies the same original cause to each callback, with a clear between them. Closed follows both closures exactly once. A value saved in Context survives listener release.
>
> — `sad.md §6, Event delivery, abridged` · [Full text](../sad.md)

> Choose both views. The private connection implements Network.TCP.Stream. The public package declares these operations.
>
> — `0001-expose-tcp-diagnostics-through-both-stream-views.md §Decision outcome, ADR-0001, abridged` · [Full text](../adr/0001-expose-tcp-diagnostics-through-both-stream-views.md)

> Declare Connected and Rejected as abstract primitives. Connected requires both directions open. Rejected receives Network.Errors.Error and no Stream. Keep Server_Listener and endpoint types in this package.
>
> — `0002-define-connection-listeners-in-generic-managers.md §Decision outcome, ADR-0002, abridged` · [Full text](../adr/0002-define-connection-listeners-in-generic-managers.md)

> After Take_Event, for either directional closure, publish its returned value, dispatch with Error.Is_Error, then clear Current_Error to No_Error before the next event. A clean closure publishes No_Error. Only this dispatch path publishes a failure. A shared failure uses the same original kind and code for both deliveries, clearing the snapshot between them. Stream operations while a callback runs preserve the snapshot even if they queue another event.
>
> — `0003-scope-current-error-to-directional-callbacks.md §Decision outcome, ADR-0003, abridged` · [Full text](../adr/0003-scope-current-error-to-directional-callbacks.md)

> Choose option 2. Network.Generic_Listeners takes `type Context (<>) is limited private;`. Replace the formal type in Network.Generic_Managers with a formal package.
>
> — `0004-pass-the-listener-instance-to-managers.md §Decision outcome, ADR-0004, abridged` · [Full text](../adr/0004-pass-the-listener-instance-to-managers.md)

> Choose direct storage. Generic_Managers declares Connection_Listener_Access designating Connection_Listener'Class. Instantiate its Free after all primitives to avoid premature freezing. Keep the server overload separate. Connect uses an in out access parameter. Create_Listener returns a non-null value of that same access type. No narrowing conversion occurs in Deliver.
>
> — `0005-retain-typed-ownership-in-manager-slots.md §Decision outcome, ADR-0005, abridged` · [Full text](../adr/0005-retain-typed-ownership-in-manager-slots.md)

If a slice is unclear or conflicts with code, read the linked original. Follow the source and avoid guessing.

## Data delta

No DB changes.

> **Slot.Listener, Slot.Connection** · Connection_Listener_Access, Network.Connections.Connection · Connecting and Connected require a non-null owner of a Connection_Listener'Class object alongside its connection.
> * **Outgoing (AC-05, AC-06, AC-06a).** Connect takes a non-null in out Connection_Listener_Access, a String address and an unconstrained out Optional_Error. Immediate failure leaves the caller's listener untouched and delivers nothing. Success returns No_Error and nulls the caller's access. The first callback is Connected or terminal Rejected. Pending shutdown delivers Rejected once with Other and code 0. The Manager releases the listener after rejection returns and before Shutdown returns.
> * **Incoming (AC-07).** Each successful acceptance transfers a fresh non-null listener from Create_Listener into its own connection slot. Connected runs first. The listening slot retains the factory.
> For each directional closure, Take_Event copies the selected cause before any final descriptor release. Deliver publishes that value even in Released and passes its Is_Error discriminant as Error. The snapshot survives stream operations during the callback. On normal return Deliver clears it to No_Error. Publishing and clearing preserve the descriptor, State, Pending and both end causes (AC-02, AC-03, AC-04).
>
> — `data-model.md §Entities, In-memory state, abridged` · [Full text](../data-model.md)

## API contract

> **`Managers.Connect (Service, "192.0.2.1:8080", Client, Result);`** · Client becomes null, then Connected on establishment · With "bad", Invalid_Address and code 0 leave Client unchanged. After transfer, failure goes to Rejected instead.
> **Create_Listener for [192, 0, 2, 2], port 50000** · Transfer a fresh listener per acceptance. The factory stays registered. · Returning null violates the postcondition. A stream-only product fails type checking.
> **`Managers.Shutdown (Service, State);`** · Service closes and holds no listeners · Pending setup ends with Rejected (Other, 0). Calling on a closed Manager violates Pre.
>
> — `public-api.md §Manager and factory, Ada contract, abridged` · [Full text](../contracts/public-api.md)

> 1. Copy the selected direction's cause before final descriptor release. Keep the other cause independent.
> 2. Publish that copy on this connection for the entire directional callback. Error equals the copy's Is_Error. Repeated Last_Error calls agree even across stream operations.
> 3. Clear the snapshot to No_Error on normal return. A copy saved in Context survives listener release.
>
> — `events.md §Diagnostic lifetime and delivery guarantees, Snapshot, abridged` · [Full text](../contracts/events.md)

## Acceptance criteria

### AC-02

> **Given** either direction fails and the other closes cleanly, in either order
> **When** the Application developer observes each closure
> **Then** Error is true only for the failed direction. Throughout that callback, repeated Last_Error queries return the original Error kind and code even if the socket has been released. A copy taken during that callback retains both values after the callback returns and after both directions have closed. The clean callback reports No_Error.
>
> — `spec.md §5, AC-02, verbatim` · [Full text](../spec.md)

### AC-03

> **Given** both directions of a Stream are open
> **When** a single transport failure closes both directions
> **Then** Input_Closed and Output_Closed each receive Error set to true. Throughout each callback, Last_Error reports the same original Error kind and operating-system code.
>
> — `spec.md §5, AC-03, verbatim` · [Full text](../spec.md)

### AC-04

> **Given** a failure belongs to one Stream and one direction
> **When** an Application developer queries Last_Error on another healthy Stream or makes any valid query outside the queried Stream's failed closure callback
> **Then** the result is No_Error. The query requires no event precondition and reveals no pending or previous cause.
>
> — `spec.md §5, AC-04, verbatim` · [Full text](../spec.md)

### AC-05

> **Given** a client supplies a Connection_Listener
> **When** the attempt fails immediately
> **Then** the client retains ownership, receives the startup error and receives no callback.
>
> — `spec.md §5, AC-05, verbatim` · [Full text](../spec.md)

### AC-06

> **Given** the Manager takes ownership of an outgoing Connection_Listener
> **When** the attempt resolves
> **Then** the first event is Connected with both directions open on success, or Rejected with the full transport error on failure. Rejected receives no Stream and ends delivery before the Manager releases the listener.
>
> — `spec.md §5, AC-06, verbatim` · [Full text](../spec.md)

### AC-06a

> **Given** the Manager owns an outgoing Connection_Listener whose attempt is still pending
> **When** the Application developer calls Shutdown
> **Then** the Manager delivers Rejected exactly once with the cancellation diagnostic defined in §1 and no Stream. It delivers no other event to that listener and releases it after Rejected returns, before Shutdown returns.
>
> — `spec.md §5, AC-06a, verbatim` · [Full text](../spec.md)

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

### AC-08a

> **Given** a connected Stream with both directions open
> **When** one direction finishes while the other remains open
> **Then** the Manager delivers that direction's closure event without waiting for the other direction to finish. No Can_Read follows Input_Closed and no Can_Write follows Output_Closed. The open direction remains usable and eligible for readiness events. Closed follows only after both closure events.
>
> — `spec.md §5, AC-08a, verbatim` · [Full text](../spec.md)

### AC-09

> **Given** a Stream_Listener without the connection role
> **When** an Application developer supplies it for an outgoing connection or returns it from a server factory
> **Then** both uses fail at compile time because the connection role is required. A Connection_Listener qualifies for both uses. Connected and Rejected are both abstract. A concrete listener that lacks an implementation of either callback fails to compile, even when used only for accepted connections.
>
> — `spec.md §5, AC-09, verbatim` · [Full text](../spec.md)

## Checklist

- [x] Locate the relevant declarations and scenarios in `source/network-generic_managers.ads`, `source/network-generic_managers.adb`, `source/network-proof_instantiation.ads`.
- [x] Replace the Context formal and both ownership boundaries. Update Free, slot transitions and the Arbitrary_Context proof instance. Publish each Take_Event cause around its Boolean callback and clear on return. Keep rejection separate. Instantiate Generic_Listeners once and pass that instance to Generic_Managers.
- [x] Check the edge case below and capture the result for review.

## Edge cases

| Case | Behaviour |
|---|---|
| Pending shutdown | Reject once with Other and code 0 before freeing the listener. |

## Definition of Done

- [x] The proof instance builds and the migrated manager, failure and closure suites pass.
- [x] Verify the quoted constraints and check touched Ada units for style and compiler warnings.
- [x] Run `alr build` and `alr -C testsuite/ run`. Build both example crates in the shared gate.
