---
id: "T7"
title: "Exercise independent failures through descriptor release"
layer: "tests"
deps: ["T5"]
acs: ["AC-02", "AC-04"]
dod: "Test_Closes passes all four order cases with matching flags, saved copies and clean No_Error results."
files_hint: ["testsuite/src/test_closes.adb"]
status: "done"
blocks: ["T11"]
owner: "TBD lead"
estimate: "5h"
context_budget: "M"
step: "COMMIT"
---

# T7 — Exercise independent failures through descriptor release

## Place in the sequence

- **Blocked by** T5 — Migrate the TCP client and echo server
- **Blocks** T11 — Verify readiness after either half-close
- **Wave** 5 · Shared files with T4, T11

## Why (user story)

> **As an** Application developer
> **I want** to inspect and copy the current transport failure
> **So that** I can diagnose the correct direction after the callback returns.
>
> — `spec.md §4, US-02, verbatim` · [Full text](../spec.md)

Exercise independent failures through descriptor release.

## Inlined context

> The owner subsequently confirmed that Last_Error on the current transport returns Optional_Error without an event precondition. It reports No_Error outside a failed direction’s closure callback whenever the Stream can validly be queried. Future transports retain their own diagnostic types.
>
> — `spec.md §1, Listener split, abridged` · [Full text](../spec.md)

> **Silver proof** · 0 newly unproved runtime checks in changed units · Compare individual findings against revision 2e71885 under identical proof settings, accounting for moved declarations.
> **Diagnostic isolation** · 0 stale or misattributed causes · Compare each flag, kind and code against the expected event in AC-02 through AC-04, including the last direction after socket release.
>
> — `spec.md §6, Quality targets, abridged` · [Full text](../spec.md)

> **Slot reuse or descriptor release exposes the wrong cause** · High · Exercise both final directions, shared failures, clean reuse and a healthy peer stream during security review. · Library maintainer
>
> — `sad.md §11, Risk mitigation, abridged` · [Full text](../sad.md)

> **Connections → TCP → Streams** · The private Connection implements TCP.Stream. The public wrapper dispatches through that interface without naming the private child.
>
> — `sad.md §5, Boundary, abridged` · [Full text](../sad.md)

> C->>C: Copy the error into Context
> S->>S: Clear Current_Error
> C->>C: Copy Output_End then release descriptor
> C-->>L: Same original kind and code
> M->>C: Clear Current_Error
>
> — `sad.md §6, Event delivery, abridged` · [Full text](../sad.md)

> Choose both views. The private connection implements Network.TCP.Stream. The public package declares these operations.
>
> — `0001-expose-tcp-diagnostics-through-both-stream-views.md §Decision outcome, ADR-0001, abridged` · [Full text](../adr/0001-expose-tcp-diagnostics-through-both-stream-views.md)

> After Take_Event, for either directional closure, publish its returned value, dispatch with Error.Is_Error, then clear Current_Error to No_Error before the next event. A clean closure publishes No_Error. Only this dispatch path publishes a failure. A shared failure uses the same original kind and code for both deliveries, clearing the snapshot between them. Stream operations while a callback runs preserve the snapshot even if they queue another event.
>
> — `0003-scope-current-error-to-directional-callbacks.md §Decision outcome, ADR-0003, abridged` · [Full text](../adr/0003-scope-current-error-to-directional-callbacks.md)

If a slice is unclear or conflicts with code, read the linked original. Follow the source and avoid guessing.

## Data delta

No DB changes.

> **Input_End, Output_End** · Network.Errors.Optional_Error · Independent causes, initially No_Error. A clean end also has No_Error.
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

### AC-02

> **Given** either direction fails and the other closes cleanly, in either order
> **When** the Application developer observes each closure
> **Then** Error is true only for the failed direction. Throughout that callback, repeated Last_Error queries return the original Error kind and code even if the socket has been released. A copy taken during that callback retains both values after the callback returns and after both directions have closed. The clean callback reports No_Error.
>
> — `spec.md §5, AC-02, verbatim` · [Full text](../spec.md)

### AC-04

> **Given** a failure belongs to one Stream and one direction
> **When** an Application developer queries Last_Error on another healthy Stream or makes any valid query outside the queried Stream's failed closure callback
> **Then** the result is No_Error. The query requires no event precondition and reveals no pending or previous cause.
>
> — `spec.md §5, AC-04, verbatim` · [Full text](../spec.md)

## Checklist

- [x] Locate the relevant declarations and scenarios in `testsuite/src/test_closes.adb`.
- [x] Cross failed input and failed output with clean-first and failure-first order. Query twice around a valid stream operation and compare the saved Context copy after Closed.
- [x] Check the edge case below and capture the result for review.

## Edge cases

| Case | Behaviour |
|---|---|
| Last direction fails | Both reads retain the injected kind and code after descriptor release. |

## Definition of Done

- [x] Test_Closes passes all four order cases with matching flags, saved copies and clean No_Error results.
- [x] Verify the quoted constraints and check touched Ada units for style and compiler warnings.
- [x] Run `alr build` and `alr -C testsuite/ run`.
