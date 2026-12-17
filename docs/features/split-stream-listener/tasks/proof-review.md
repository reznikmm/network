---
id: "T26"
title: "Repeat Silver analysis and review ownership and isolation"
layer: "tests"
deps: ["T22", "T23", "T25"]
acs: ["AC-04", "AC-08", "AC-08b", "AC-10"]
dod: "GNATprove completes with zero newly unproved runtime checks and the verification report records passing builds, fixtures, runtime suite and security review."
files_hint: ["docs/features/split-stream-listener/verification.md"]
status: "done"
blocks: []
owner: "TBD lead"
estimate: "6h"
context_budget: "M"
step: "COMMIT"
---

# T26 — Repeat Silver analysis and review ownership and isolation

## Place in the sequence

- **Blocked by** T22 — Check shared causes and isolation across slot reuse · T23 — Trace outgoing ownership and pending cancellation · T25 — Verify half-close and established shutdown for both origins
- **Blocks** None
- **Wave 9** Independent within this wave.

## Why (user story)

> **As a** Library maintainer
> **I want** examples and tests to exercise the new listener requirements
> **So that** consumers can migrate and detect an incomplete or misplaced listener before execution.
>
> — `spec.md §4, US-05, verbatim` · [Full text](../spec.md)

Preserve the previous ecababc proof evidence.

## Inlined context

> Accepted returns a Connection_Listener. Connected returns a Stream_Listener for either an outgoing or an accepted connection. The Manager keeps both objects alive through connection termination. The Connection_Listener receives transport diagnostics directly, even when the socket has already been released. This removes the need for Network.TCP.Last_Error and Current_Error.
>
> — `spec.md §1, listener boundaries, abridged` · [Full text](../spec.md)

> SPARK Silver proof · 0 newly unproved runtime checks in changed units · Compare individual findings against revision 2e71885 under identical proof settings, accounting for moved declarations.
>
> — `spec.md §6, quality targets, abridged` · [Full text](../spec.md)

> Changes to generic interfaces or ownership prevent Silver verification · High · Run the proof instantiation and compare findings against 2e71885 under §10. Incomplete analysis blocks release. · Library maintainer
>
> — `sad.md §11, risk mitigation, abridged` · [Full text](../sad.md)

> The application owns the event loop. It can read a stop flag in its own Context after Process_Events returns. The proof instantiation, examples and tests consume the same library boundary.
>
> — `sad.md §5, boundary, abridged` · [Full text](../sad.md)

> Dispatch each directional closure once as soon as it is due. Suppress readiness on a closed direction. The open direction remains usable. Only after both closures does Closed run once, followed by Disconnected once. Both listeners remain alive through the final return.
> For a shared failure, deliver the same original kind and code once per direction. For separate failures, use the corresponding retained value even after descriptor release. A copied value survives disconnection. Interleaved healthy connections receive no diagnostic and both closure flags are false. Slot reuse starts with fresh outcomes.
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

> Dispatch runs one callback at a time per Manager. Either direction may close first. Its readiness events cease immediately while the other direction remains usable. After both closures, deliver Closed once, wait for its return, then deliver Disconnected once. Retain both listeners until Disconnected returns. Release the stream listener first, then the connection listener, and clear the slot before reuse (AC-08–08a).
> Call Shutdown outside callbacks on the dispatching Manager. It closes any remaining open directions cleanly, preserves recorded failures and delivers only outstanding events. It returns with the Manager closed and all listeners released (AC-08b).
>
> — `data-model.md §Entities, listener state, abridged` · [Full text](../data-model.md)

## API contract

> Connection_Listener · Input_Failed (Network.Errors.Error) · Deliver (Reset, 104) once before failed Input_Closed. Skip on clean input.
> Connection_Listener · Output_Failed (Network.Errors.Error) · Deliver (Other, 32) once before failed Output_Closed. Skip on clean output.
> Stream_Listener · Closed · Last stream event, once after both closures.
> Connection_Listener · Disconnected · Last connection event, once after Closed returns.
>
> — `contracts/events.md §Established connection, callbacks, abridged` · [Full text](../contracts/events.md)

> Reject each pending attempt once with (Other, 0). Close remaining open directions cleanly without new diagnostics. Preserve recorded failures and deliver only outstanding events in the order above. Shutdown returns synchronously with all listeners released and the Manager closed.
>
> — `contracts/events.md §Shutdown and delivery guarantees, callbacks, abridged` · [Full text](../contracts/events.md)

## Acceptance criteria

### AC-04

> **Given** two established connections with distinct listeners
> **When** one connection fails while the other closes cleanly
> **Then** only the affected Connection_Listener receives the failure details. Neither Stream_Listener receives a transport error. Both flags on the healthy connection are false.
>
> — `spec.md §5, AC-04, verbatim` · [Full text](../spec.md)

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

### AC-10

> **Given** clients and servers migrated to the three interfaces
> **When** the Library maintainer builds examples and runs tests
> **Then** examples build and tests pass without adapters. The transport exposes neither Last_Error nor Current_Error. No standalone Failed or Stopped callback is added.
>
> — `spec.md §5, AC-10, verbatim` · [Full text](../spec.md)

## Checklist

- [ ] Inspect `docs/features/split-stream-listener/verification.md`.
- [ ] Preserve the previous ecababc proof evidence. Compare individual findings against 2e71885 with identical GNATprove settings, including moved declarations and Network.Proof_Instantiation. Inventory migrated consumers and record both example builds, compile checks and runtime results. Review owner identities, admission data, slot clearing, peak depth and cause isolation.
- [ ] Verify the outcome below and record any failing trace or compiler diagnostic.

## Edge cases

| Case | Behaviour |
|---|---|
| Unsupported construct or incomplete analysis | Record the blocker and withhold release. |

## Definition of Done

- [ ] GNATprove completes with zero newly unproved runtime checks and the verification report records passing builds, fixtures, runtime suite and security review.
- [ ] Check the quoted constraints and compile touched units without new warnings.
- [ ] Run `alr build && alr -C testsuite/ run && sh testsuite/compile/check.sh && alr -C examples/tcp_client build && alr -C examples/tcp_echo_server build && alr exec -- gnatprove -P network.gpr`.
