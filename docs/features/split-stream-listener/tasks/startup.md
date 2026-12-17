---
id: "T23"
title: "Trace outgoing ownership and pending cancellation"
layer: "tests"
deps: ["T20"]
acs: ["AC-05", "AC-06", "AC-06a"]
dod: "Test_Managers passes retained-owner, successful transfer, refusal and pending shutdown traces with peak depth one."
files_hint: ["testsuite/src/test_managers.adb"]
status: "done"
blocks: ["T26"]
owner: "TBD lead"
estimate: "5h"
context_budget: "M"
step: "COMMIT"
---

# T23 — Trace outgoing ownership and pending cancellation

## Place in the sequence

- **Blocked by** T20 — Publish a compilable listener migration in the README
- **Blocks** T26 — Repeat Silver analysis and review ownership and isolation
- **Wave 7** Independent within this wave.

## Why (user story)

> **As an** Application developer
> **I want** to supply a Connection_Listener for an outgoing attempt
> **So that** I can track ownership and distinguish startup failure, rejection and success.
>
> — `spec.md §4, US-03, verbatim` · [Full text](../spec.md)

Compare access identity on invalid address and registration failure.

## Inlined context

> Accepted returns a Connection_Listener. Connected returns a Stream_Listener for either an outgoing or an accepted connection. The Manager keeps both objects alive through connection termination. The Connection_Listener receives transport diagnostics directly, even when the socket has already been released. This removes the need for Network.TCP.Last_Error and Current_Error.
>
> — `spec.md §1, listener boundaries, abridged` · [Full text](../spec.md)

> Callback serialization · At most 1 active callback per Manager · Record peak callback depth across event processing and shutdown with multiple connections.
>
> — `spec.md §6, quality targets, abridged` · [Full text](../spec.md)

> Calling Shutdown from an active callback releases its listener prematurely · High · Document the caller restriction for all Ada clients. Exercise an application stop flag followed by synchronous Shutdown after Process_Events returns. · Library maintainer
>
> — `sad.md §11, risk mitigation, abridged` · [Full text](../sad.md)

> Manager → Connection · Own the typed connection and stream listeners in the same slot under ADR-0008. Dispatch each directional cause under ADR-0007.
>
> — `sad.md §5, boundary, abridged` · [Full text](../sad.md)

> Each attempt resolves once. Rejected is the sole callback on an unsuccessful transferred attempt. No Stream exists on either rejection path.
> The flag is optional application policy. Shutdown may also be called directly between event processing calls. For each established connection, close still-open directions as an ordinary Close would, with false flags and no new diagnostics. Preserve earlier failures. Run only the outstanding steps of the established flow. Cancel pending outgoing attempts as above. Release server registrations and close the poll set before returning.
>
> — `sad.md §6, dispatch, abridged` · [Full text](../sad.md)

> Choose option 1. A callback must never call Shutdown on its dispatching Manager, even from a shutdown callback. The rule is a caller obligation. Neither GNATprove analysis of the library nor an open-state check provides a runtime guard for arbitrary Ada clients.
>
> — `adr/0006-keep-shutdown-synchronous-outside-callbacks.md §Decision outcome, ADR-0006, verbatim` · [Full text](../adr/0006-keep-shutdown-synchronous-outside-callbacks.md)

> Choose option 1. Generic_Listeners supplies Stream_Listener and Context under ADR-0004. Generic_Managers defines independent Server_Listener and Connection_Listener interfaces. Connect consumes its owner only on success. Accepted supplies a fresh connection listener. Connected supplies a separate fresh stream listener before stream events. Rejected ends an unsuccessful outgoing attempt without creating a stream listener.
>
> — `adr/0008-separate-listener-interfaces-and-own-two-objects-per-connection.md §Decision outcome, ADR-0008, verbatim` · [Full text](../adr/0008-separate-listener-interfaces-and-own-two-objects-per-connection.md)

If a slice is incomplete or conflicts with the code, read the linked source in full and follow it.

## Data delta

No DB changes.

> **Outgoing (AC-05–06a).** Immediate Connect failure leaves the caller's reference unchanged and produces no callback. Successful registration clears that reference. The Manager calls Connected once on establishment. If setup fails, it calls only Rejected with the original cause and releases the connection listener on return. Shutdown of a pending attempt follows the same rejection path with Other and code 0. Neither rejection creates a stream listener.
>
> — `data-model.md §Entities, listener state, abridged` · [Full text](../data-model.md)

## API contract

> Connection_Listener · Connected (Stream, out Stream_Listener_Access) · On either path, the first callback runs once with both directions open. Transfer a separate fresh non-null stream owner before any stream event.
> Connection_Listener · Rejected (Network.Errors.Error) · A failed outgoing attempt after transfer delivers only the original error, for example (Refused, 111). Release the connection owner on return.
>
> — `contracts/events.md §Admission and setup, callbacks, abridged` · [Full text](../contracts/events.md)

> A callback may set a stop flag in Context. The Manager ignores that flag and finishes ordinary dispatch. After Process_Events returns with the Manager open, the application may call Shutdown. Never call Shutdown from a callback on the same Manager, including during shutdown.
> Reject each pending attempt once with (Other, 0). Close remaining open directions cleanly without new diagnostics. Preserve recorded failures and deliver only outstanding events in the order above. Shutdown returns synchronously with all listeners released and the Manager closed.
>
> — `contracts/events.md §Shutdown and delivery guarantees, callbacks, abridged` · [Full text](../contracts/events.md)

> The Manager borrows Context during dispatch. Connect requires a non-null owner and an unconstrained result. An immediate error preserves the original owner and schedules nothing. A successful transfer returns No_Error and nulls the caller's access before setup resolves. Only the current owner may free a listener.
> `Managers.Connect (Service, "192.0.2.1:8080", Client, Result);` · Client becomes null, then Connected on establishment · With "bad", Invalid_Address and code 0 leave Client unchanged. After transfer, failure goes to Rejected instead.
> `Managers.Shutdown (Service, State);` · Service closes and holds no listeners · Pending setup ends with Rejected (Other, 0). Calling on a closed Manager violates Pre.
>
> — `contracts/public-api.md §Manager and factory, ownership, abridged` · [Full text](../contracts/public-api.md)

## Acceptance criteria

### AC-05

> **Given** a client supplies a Connection_Listener
> **When** Connect returns a startup error
> **Then** the client retains ownership of the same Connection_Listener, its reference remains unchanged and no callback occurs for this attempt.
>
> — `spec.md §5, AC-05, verbatim` · [Full text](../spec.md)

### AC-06

> **Given** Connect returns without an error, transferring ownership of the outgoing Connection_Listener to the Manager and setting the caller’s reference to null
> **When** the attempt resolves
> **Then** success delivers Connected exactly once with both directions open. Connected returns a fresh non-null Stream_Listener to the Manager before any stream event. Failure delivers only Rejected exactly once with the full transport error and no Stream. The Manager releases the Connection_Listener after Rejected returns.
>
> — `spec.md §5, AC-06, verbatim` · [Full text](../spec.md)

### AC-06a

> **Given** the Manager owns an outgoing Connection_Listener whose attempt is still pending
> **When** the Application developer calls Shutdown outside any callback of that Manager
> **Then** the Manager delivers Rejected exactly once with the cancellation diagnostic defined in §1 and no Stream. It delivers no other event to that listener and releases it after Rejected returns.
>
> Shutdown is synchronous. A callback must never call Shutdown on the Manager dispatching it, including during shutdown itself. A callback may record the application's intent to stop in Context. The application can then call Shutdown after Process_Events returns. The Manager does not inspect this application state.
>
> Before Shutdown returns, the Manager rejects all still-pending attempts, terminates established connections under AC-08b, releases all listeners and closes the Manager.
>
> — `spec.md §5, AC-06a, verbatim` · [Full text](../spec.md)

## Checklist

- [ ] Inspect `testsuite/src/test_managers.adb`.
- [ ] Compare access identity on invalid address and registration failure. Trace transfer on success, asynchronous refusal and cancellation of multiple pending attempts. Count callbacks and finalizers, including the absence of stream creation on rejection.
- [ ] Verify the outcome below and record any failing trace or compiler diagnostic.

## Edge cases

| Case | Behaviour |
|---|---|
| Pending at Shutdown | Rejected receives Other with code 0 exactly once before release. |

## Definition of Done

- [ ] Test_Managers passes retained-owner, successful transfer, refusal and pending shutdown traces with peak depth one.
- [ ] Check the quoted constraints and compile touched units without new warnings.
- [ ] Run `alr build && alr -C testsuite/ run`.
