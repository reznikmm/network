---
id: "T2"
title: "Implement both TCP diagnostic views on Connection"
layer: "domain"
deps: []
acs: ["AC-04"]
dod: "A probe compiles both call forms and checks No_Error on fresh and non-TCP streams."
files_hint: ["source/network-tcp.ads", "source/network-tcp.adb", "source/network-connections.ads", "source/network-connections.adb", "testsuite/compile/tcp_query/"]
status: "done"
blocks: ["T3"]
owner: "TBD lead"
estimate: "6h"
context_budget: "L"   # justified: One final proof and security report reconciles all dependent lifecycle checks.
step: "COMMIT"
---

# T2 — Implement both TCP diagnostic views on Connection

## Place in the sequence

- **Blocked by** —
- **Blocks** T3 — Transfer typed listeners and scope diagnostics in Deliver
- **Wave** 1 · Own lane

## Why (user story)

> **As an** Application developer
> **I want** to inspect and copy the current transport failure
> **So that** I can diagnose the correct direction after the callback returns.
>
> — `spec.md §4, US-02, verbatim` · [Full text](../spec.md)

Implement both TCP diagnostic views on Connection.

## Inlined context

> The owner subsequently confirmed that Last_Error on the current transport returns Optional_Error without an event precondition. It reports No_Error outside a failed direction’s closure callback whenever the Stream can validly be queried. Future transports retain their own diagnostic types.
>
> — `spec.md §1, Listener split, abridged` · [Full text](../spec.md)

> **Silver proof** · 0 newly unproved runtime checks in changed units · Compare individual findings against revision 2e71885 under identical proof settings, accounting for moved declarations.
> **Diagnostic isolation** · 0 stale or misattributed causes · Compare each flag, kind and code against the expected event in AC-02 through AC-04, including the last direction after socket release.
>
> — `spec.md §6, Quality targets, abridged` · [Full text](../spec.md)

> **A typed TCP argument makes the package-qualified overload ambiguous** · Medium · Use prefixed dispatch for TCP views and compile both recommended forms. · Library maintainer
>
> — `sad.md §11, Risk mitigation, abridged` · [Full text](../sad.md)

> **Connections → TCP → Streams** · The private Connection implements TCP.Stream. The public wrapper dispatches through that interface without naming the private child.
>
> — `sad.md §5, Boundary, abridged` · [Full text](../sad.md)

> C->>S: Query Last_Error on A
> S-->>C: Return No_Error
> C->>S: Query Last_Error on B
> S-->>C: Return No_Error
>
> — `sad.md §6, Event delivery, abridged` · [Full text](../sad.md)

> Choose both views. The private connection implements Network.TCP.Stream. The public package declares these operations.
>
> — `0001-expose-tcp-diagnostics-through-both-stream-views.md §Decision outcome, ADR-0001, abridged` · [Full text](../adr/0001-expose-tcp-diagnostics-through-both-stream-views.md)

> Choose the snapshot. Initialize Current_Error to No_Error. Keep writes inside private Network.Connections operations called by Deliver. Their contracts preserve the descriptor, lifecycle state, pending events and both end causes. The setter accepts Released connections. Last_Error reads only Current_Error and requires no descriptor.
>
> — `0003-scope-current-error-to-directional-callbacks.md §Decision outcome, ADR-0003, abridged` · [Full text](../adr/0003-scope-current-error-to-directional-callbacks.md)

If a slice is unclear or conflicts with code, read the linked original. Follow the source and avoid guessing.

## Data delta

No DB changes.

> **Current_Error** · Network.Errors.Optional_Error · New per-connection snapshot, initially No_Error. Only Deliver publishes and clears it through private connection operations.
> For each directional closure, Take_Event copies the selected cause before any final descriptor release. Deliver publishes that value even in Released and passes its Is_Error discriminant as Error. The snapshot survives stream operations during the callback. On normal return Deliver clears it to No_Error. Publishing and clearing preserve the descriptor, State, Pending and both end causes (AC-02, AC-03, AC-04).
>
> — `data-model.md §Entities, In-memory state, abridged` · [Full text](../data-model.md)

## API contract

> **General callback parameter** · `Context.Input_Cause := Network.TCP.Last_Error (Stream);` · Copy of the input cause in Input_Closed · No_Error, including unrelated transports
> **TCP.Stream'Class** · `Context.Output_Cause := Stream.Last_Error;` · Copy of the output cause in Output_Closed · No_Error
> Both forms work for either direction without an event precondition. For example, a reset with code 104 yields `(Is_Error => True, Value => (Kind => Reset, Code => 104))`. Read Value only when Is_Error is True. No_Error has Is_Error False and no Value. Network.Errors defines the eight kinds and the code range 0 .. 2**31 - 1. Preserve the operating-system code. Library-detected errors carry zero.
>
> — `public-api.md §TCP diagnostics, Ada contract, abridged` · [Full text](../contracts/public-api.md)

## Acceptance criteria

### AC-04

> **Given** a failure belongs to one Stream and one direction
> **When** an Application developer queries Last_Error on another healthy Stream or makes any valid query outside the queried Stream's failed closure callback
> **Then** the result is No_Error. The query requires no event precondition and reveals no pending or previous cause.
>
> — `spec.md §5, AC-04, verbatim` · [Full text](../spec.md)

## Checklist

- [x] Locate the relevant declarations and scenarios in `source/network-tcp.ads`, `source/network-tcp.adb`, `source/network-connections.ads`, `source/network-connections.adb`, `testsuite/compile/tcp_query/`.
- [x] Add the guarded wrapper and overriding snapshot reader. Add private publish and clear operations with frame conditions covering Released and preserve the snapshot across stream operations.
- [x] Check the edge case below and capture the result for review.

## Edge cases

| Case | Behaviour |
|---|---|
| Unrelated stream | Return No_Error without converting it. |

## Definition of Done

- [x] A probe compiles both call forms and checks No_Error on fresh and non-TCP streams.
- [x] Verify the quoted constraints and check touched Ada units for style and compiler warnings.
- [x] Run `alr build` and `alr -C testsuite/ run`.
