---
id: "T11"
title: "Verify readiness after either half-close"
layer: "tests"
deps: ["T7", "T10"]
acs: ["AC-08", "AC-08a"]
dod: "Test_Closes and Server_Scenarios pass both orders with immediate closure and one final Closed before release."
files_hint: ["testsuite/src/test_closes.adb", "testsuite/src/server_scenarios.adb"]
status: "done"
blocks: ["T13"]
owner: "TBD lead"
estimate: "4h"
context_budget: "M"
step: "COMMIT"
---

# T11 — Verify readiness after either half-close

## Place in the sequence

- **Blocked by** T7 — Exercise independent failures through descriptor release, T10 — Trace fresh factory products and serialized callbacks
- **Blocks** T13 — Verify Silver proof and record the security review
- **Wave** 6 · Shared files with T4, T7, T10

## Why (user story)

> **As an** Application developer
> **I want** my server factory to supply a fresh Connection_Listener
> **So that** I can initialize each accepted connection before processing stream events.
>
> — `spec.md §4, US-04, verbatim` · [Full text](../spec.md)

Verify readiness after either half-close.

## Inlined context

> Separate the five stream events from the two connection events. Keep detailed diagnostics on each concrete transport stream. The owner accepts a source-breaking migration for clients and server factories (brief §7).
>
> — `spec.md §1, Listener split, abridged` · [Full text](../spec.md)

> **Silver proof** · 0 newly unproved runtime checks in changed units · Compare individual findings against revision 2e71885 under identical proof settings, accounting for moved declarations.
> **Callback serialization** · At most 1 active callback per Manager · Record peak callback depth across event processing and shutdown with multiple connections.
>
> — `spec.md §6, Quality targets, abridged` · [Full text](../spec.md)

> **Slot reuse or descriptor release exposes the wrong cause** · High · Exercise both final directions, shared failures, clean reuse and a healthy peer stream during security review. · Library maintainer
>
> — `sad.md §11, Risk mitigation, abridged` · [Full text](../sad.md)

> **Generic_Listeners → Streams** · Define readiness and closure contracts using only the general Stream and Context.
>
> — `sad.md §5, Boundary, abridged` · [Full text](../sad.md)

> Note over S,C: Suppress Can_Read and keep output usable
> Note over S,C: Suppress Can_Write and keep input usable
> S->>C: Deliver Closed once with only the listener and Context
> S->>S: Release listener
>
> — `sad.md §6, Event delivery, abridged` · [Full text](../sad.md)

> Declare Connected and Rejected as abstract primitives. Connected requires both directions open. Rejected receives Network.Errors.Error and no Stream. Keep Server_Listener and endpoint types in this package.
>
> — `0002-define-connection-listeners-in-generic-managers.md §Decision outcome, ADR-0002, abridged` · [Full text](../adr/0002-define-connection-listeners-in-generic-managers.md)

> After Take_Event, for either directional closure, publish its returned value, dispatch with Error.Is_Error, then clear Current_Error to No_Error before the next event. A clean closure publishes No_Error. Only this dispatch path publishes a failure. A shared failure uses the same original kind and code for both deliveries, clearing the snapshot between them. Stream operations while a callback runs preserve the snapshot even if they queue another event.
>
> — `0003-scope-current-error-to-directional-callbacks.md §Decision outcome, ADR-0003, abridged` · [Full text](../adr/0003-scope-current-error-to-directional-callbacks.md)

> Immediate failure leaves the caller's pointer intact. Successful transfer clears it. Preserve the access value when transitioning to Connected. On Rejected or Closed, complete the callback before releasing the slot and freeing the listener exactly once.
>
> — `0005-retain-typed-ownership-in-manager-slots.md §Decision outcome, ADR-0005, abridged` · [Full text](../adr/0005-retain-typed-ownership-in-manager-slots.md)

If a slice is unclear or conflicts with code, read the linked original. Follow the source and avoid guessing.

## Data delta

No DB changes.

> **Input_Is_Closed, Output_Is_Closed** · Boolean · Initially False. Track closure visible to the listener.
> Dispatch is serialized. Either direction can end first. Deliver its closure once without waiting for the other direction, suppress further readiness for that direction and keep the other usable. After both closures, dispatch Closed once and release the listener after it returns (AC-08, AC-08a).
>
> — `data-model.md §Entities, In-memory state, abridged` · [Full text](../data-model.md)

## API contract

> **Can_Read (Stream)** · Input ready, including after output ends · Never after Input_Closed
> **Can_Write (Stream)** · Output ready, including after input ends · Never after Output_Closed
> **Input_Closed (Stream, Boolean)** · False on clean input end · True on input failure
> **Output_Closed (Stream, Boolean)** · False on clean output end · True on output failure
> **Closed** · Once after both closures, then release on return · No early delivery, Stream or error argument, even after two failures
>
> — `events.md §Established stream, Ada contract, abridged` · [Full text](../contracts/events.md)

## Acceptance criteria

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

## Checklist

- [x] Locate the relevant declarations and scenarios in `testsuite/src/test_closes.adb`, `testsuite/src/server_scenarios.adb`.
- [x] Run both half-close orders for accepted and outgoing peers. Drive actual traffic on the surviving side and count readiness, closures and final release per handler.
- [x] Check the edge case below and capture the result for review.

## Edge cases

| Case | Behaviour |
|---|---|
| Readiness queued on ended side | Suppress it while the opposite side continues transferring bytes. |

## Definition of Done

- [x] Test_Closes and Server_Scenarios pass both orders with immediate closure and one final Closed before release.
- [x] Verify the quoted constraints and check touched Ada units for style and compiler warnings.
- [x] Run `alr build` and `alr -C testsuite/ run`.
