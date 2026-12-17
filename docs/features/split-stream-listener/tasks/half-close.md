---
id: "T25"
title: "Verify half-close and established shutdown for both origins"
layer: "tests"
deps: ["T21", "T24"]
acs: ["AC-08", "AC-08a", "AC-08b"]
dod: "Test_Closes and Server_Scenarios pass both half-close orders and outstanding-only shutdown traces at depth one."
files_hint: ["testsuite/src/test_closes.adb", "testsuite/src/server_scenarios.adb"]
status: "done"
blocks: ["T26"]
owner: "TBD lead"
estimate: "6h"
context_budget: "M"
step: "COMMIT"
---

# T25 — Verify half-close and established shutdown for both origins

## Place in the sequence

- **Blocked by** T21 — Trace both diagnostic orders through socket release · T24 — Exercise admission failures and fresh listener pairs
- **Blocks** T26 — Repeat Silver analysis and review ownership and isolation
- **Wave 8** Independent within this wave. T25 reuses the scenario files from T21 and T24.

## Why (user story)

> **As an** Application developer
> **I want** to supply a Connection_Listener for an outgoing attempt
> **So that** I can track ownership and distinguish startup failure, rejection and success.
>
> — `spec.md §4, US-03, verbatim` · [Full text](../spec.md)

For each origin finish either direction first and exercise opposite readiness.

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

> Dispatch each directional closure once as soon as it is due. Suppress readiness on a closed direction. The open direction remains usable. Only after both closures does Closed run once, followed by Disconnected once. Both listeners remain alive through the final return.
> The flag is optional application policy. Shutdown may also be called directly between event processing calls. For each established connection, close still-open directions as an ordinary Close would, with false flags and no new diagnostics. Preserve earlier failures. Run only the outstanding steps of the established flow. Cancel pending outgoing attempts as above. Release server registrations and close the poll set before returning.
>
> — `sad.md §6, dispatch, abridged` · [Full text](../sad.md)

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

> Dispatch runs one callback at a time per Manager. Either direction may close first. Its readiness events cease immediately while the other direction remains usable. After both closures, deliver Closed once, wait for its return, then deliver Disconnected once. Retain both listeners until Disconnected returns. Release the stream listener first, then the connection listener, and clear the slot before reuse (AC-08–08a).
> Call Shutdown outside callbacks on the dispatching Manager. It closes any remaining open directions cleanly, preserves recorded failures and delivers only outstanding events. It returns with the Manager closed and all listeners released (AC-08b).
>
> — `data-model.md §Entities, listener state, abridged` · [Full text](../data-model.md)

## API contract

> Stream_Listener · Can_Read (Stream) · Input ready, even after output ends. Stop at Input_Closed.
> Stream_Listener · Can_Write (Stream) · Output ready, even after input ends. Stop at Output_Closed.
> Stream_Listener · Closed · Last stream event, once after both closures.
> Connection_Listener · Disconnected · Last connection event, once after Closed returns.
>
> — `contracts/events.md §Established connection, callbacks, abridged` · [Full text](../contracts/events.md)

> A callback may set a stop flag in Context. The Manager ignores that flag and finishes ordinary dispatch. After Process_Events returns with the Manager open, the application may call Shutdown. Never call Shutdown from a callback on the same Manager, including during shutdown.
> Reject each pending attempt once with (Other, 0). Close remaining open directions cleanly without new diagnostics. Preserve recorded failures and deliver only outstanding events in the order above. Shutdown returns synchronously with all listeners released and the Manager closed.
>
> — `contracts/events.md §Shutdown and delivery guarantees, callbacks, abridged` · [Full text](../contracts/events.md)

## Acceptance criteria

### AC-08

> **Given** Connected has returned a Stream_Listener for an outgoing or accepted connection
> **When** both directions finish
> **Then** each direction receives its closure event once. Closed follows both exactly once as the last stream event. After Closed returns, the Manager calls Disconnected exactly once as the last connection event. The Manager retains both listeners until Disconnected returns, then releases the Stream_Listener first and the Connection_Listener second, each exactly once.
>
> — `spec.md §5, AC-08, verbatim` · [Full text](../spec.md)

### AC-08a

> **Given** a connected Stream with both directions open
> **When** one direction finishes while the other remains open
> **Then** the Manager delivers that direction's closure event without waiting for the other direction to finish. No Can_Read follows Input_Closed and no Can_Write follows Output_Closed. The open direction remains usable and eligible for readiness events. Neither Closed nor Disconnected occurs until both directions have closed.
>
> — `spec.md §5, AC-08a, verbatim` · [Full text](../spec.md)

### AC-08b

> **Given** an established outgoing or accepted connection
> **When** the Application developer calls Shutdown outside any callback of that Manager
> **Then** the Manager closes each still-open direction as for an ordinary Close, with Error set to false and no new diagnostic. Previously recorded failures retain their original diagnostics and flags. The Manager delivers any remaining events under AC-02, AC-03 and AC-08 without repeating events already delivered. Shutdown completes only after both listeners have been released.
>
> — `spec.md §5, AC-08b, verbatim` · [Full text](../spec.md)

## Checklist

- [ ] Inspect `testsuite/src/test_closes.adb`, `testsuite/src/server_scenarios.adb`.
- [ ] For each origin finish either direction first and exercise opposite readiness. Request a stop through Context and call Shutdown after dispatch. Cover both pending and delivered failures. Trace callback returns, releases and the closed empty Manager.
- [ ] Verify the outcome below and record any failing trace or compiler diagnostic.

## Edge cases

| Case | Behaviour |
|---|---|
| Shutdown after a failed half-close | Preserve its cause without replay and close the remaining direction cleanly. |

## Definition of Done

- [ ] Test_Closes and Server_Scenarios pass both half-close orders and outstanding-only shutdown traces at depth one.
- [ ] Check the quoted constraints and compile touched units without new warnings.
- [ ] Run `alr build && alr -C testsuite/ run`.
