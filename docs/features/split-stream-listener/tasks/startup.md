---
id: "T9"
title: "Trace outgoing transfer, rejection and pending shutdown"
layer: "tests"
deps: ["T5"]
acs: ["AC-05", "AC-06", "AC-06a"]
dod: "Test_Managers confirms ownership and exact event counts for all four startup paths."
files_hint: ["testsuite/src/test_managers.adb"]
status: "done"
blocks: ["T13"]
owner: "TBD lead"
estimate: "5h"
context_budget: "M"
step: "COMMIT"
---

# T9 — Trace outgoing transfer, rejection and pending shutdown

## Place in the sequence

- **Blocked by** T5 — Migrate the TCP client and echo server
- **Blocks** T13 — Verify Silver proof and record the security review
- **Wave** 5 · Shared files with T4

## Why (user story)

> **As an** Application developer
> **I want** to supply a Connection_Listener for an outgoing attempt
> **So that** I can track ownership and distinguish startup failure, rejection and success.
>
> — `spec.md §4, US-03, verbatim` · [Full text](../spec.md)

Trace outgoing transfer, rejection and pending shutdown.

## Inlined context

> Separate the five stream events from the two connection events. Keep detailed diagnostics on each concrete transport stream. The owner accepts a source-breaking migration for clients and server factories (brief §7).
> The current transport represents cancellation of a pending outgoing attempt by Shutdown with Error kind Other and operating-system code 0.
>
> — `spec.md §1, Listener split, abridged` · [Full text](../spec.md)

> **Silver proof** · 0 newly unproved runtime checks in changed units · Compare individual findings against revision 2e71885 under identical proof settings, accounting for moved declarations.
> **Callback serialization** · At most 1 active callback per Manager · Record peak callback depth across event processing and shutdown with multiple connections.
>
> — `spec.md §6, Quality targets, abridged` · [Full text](../spec.md)

> **A second listener instantiation breaks type identity** · Medium · Share one instance across each protocol and its managers. Build the proof client and both examples. · Library maintainer
>
> — `sad.md §11, Risk mitigation, abridged` · [Full text](../sad.md)

> **Manager → Connection** · Keep a non-null typed listener in each occupied connection slot under ADR-0005. Deliver takes one event at a time.
>
> — `sad.md §5, Boundary, abridged` · [Full text](../sad.md)

> M-->>App: Startup error and unchanged ownership
> M-->>App: No_Error and null caller access
> M->>L: Rejected with Other and code 0
> M->>M: Release listener
> M-->>App: Return after shutdown
> M->>L: Rejected with original Error
> M->>L: Connected with both directions open
>
> — `sad.md §6, Event delivery, abridged` · [Full text](../sad.md)

> Declare Connected and Rejected as abstract primitives. Connected requires both directions open. Rejected receives Network.Errors.Error and no Stream. Keep Server_Listener and endpoint types in this package.
>
> — `0002-define-connection-listeners-in-generic-managers.md §Decision outcome, ADR-0002, abridged` · [Full text](../adr/0002-define-connection-listeners-in-generic-managers.md)

> Immediate failure leaves the caller's pointer intact. Successful transfer clears it. Preserve the access value when transitioning to Connected. On Rejected or Closed, complete the callback before releasing the slot and freeing the listener exactly once.
>
> — `0005-retain-typed-ownership-in-manager-slots.md §Decision outcome, ADR-0005, abridged` · [Full text](../adr/0005-retain-typed-ownership-in-manager-slots.md)

If a slice is unclear or conflicts with code, read the linked original. Follow the source and avoid guessing.

## Data delta

No DB changes.

> * **Outgoing (AC-05, AC-06, AC-06a).** Connect takes a non-null in out Connection_Listener_Access, a String address and an unconstrained out Optional_Error. Immediate failure leaves the caller's listener untouched and delivers nothing. Success returns No_Error and nulls the caller's access. The first callback is Connected or terminal Rejected. Pending shutdown delivers Rejected once with Other and code 0. The Manager releases the listener after rejection returns and before Shutdown returns.
> **Rejection** · Network.Errors.Error · Initially Other with code 0. Setup failure supplies the original cause directly to Rejected.
>
> — `data-model.md §Entities, In-memory state, abridged` · [Full text](../data-model.md)

## API contract

> **`Managers.Connect (Service, "192.0.2.1:8080", Client, Result);`** · Client becomes null, then Connected on establishment · With "bad", Invalid_Address and code 0 leave Client unchanged. After transfer, failure goes to Rejected instead.
> **`Managers.Shutdown (Service, State);`** · Service closes and holds no listeners · Pending setup ends with Rejected (Other, 0). Calling on a closed Manager violates Pre.
>
> — `public-api.md §Manager and factory, Ada contract, abridged` · [Full text](../contracts/public-api.md)

## Acceptance criteria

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

## Checklist

- [x] Locate the relevant declarations and scenarios in `testsuite/src/test_managers.adb`.
- [x] Record access identity, first event, callback return and release order for invalid address, success, asynchronous refusal and pending cancellation. Free only retained clients.
- [x] Check the edge case below and capture the result for review.

## Edge cases

| Case | Behaviour |
|---|---|
| Shutdown during setup | Observe one streamless Rejected and release before Shutdown returns. |

## Definition of Done

- [x] Test_Managers confirms ownership and exact event counts for all four startup paths.
- [x] Verify the quoted constraints and check touched Ada units for style and compiler warnings.
- [x] Run `alr build` and `alr -C testsuite/ run`.
