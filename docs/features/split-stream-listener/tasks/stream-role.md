---
id: "T1"
title: "Define the five stream events and compile a protocol extension"
layer: "ports"
deps: []
acs: ["AC-01"]
dod: "The stream_role fixture compiles with five overrides and no setup or error dependency."
files_hint: ["source/network-generic_listeners.ads", "testsuite/compile/stream_role/"]
status: "done"
blocks: ["T3"]
owner: "TBD lead"
estimate: "4h"
context_budget: "M"
step: "COMMIT"
---

# T1 — Define the five stream events and compile a protocol extension

## Place in the sequence

- **Blocked by** —
- **Blocks** T3 — Transfer typed listeners and scope diagnostics in Deliver
- **Wave** 1 · Own lane

## Why (user story)

> **As an** Application developer
> **I want** to implement a Stream_Listener with only readiness and closure events
> **So that** a protocol can extend it without transport dependencies.
>
> — `spec.md §4, US-01, verbatim` · [Full text](../spec.md)

Define the five stream events and compile a protocol extension.

## Inlined context

> Separate the five stream events from the two connection events. Keep detailed diagnostics on each concrete transport stream. The owner accepts a source-breaking migration for clients and server factories (brief §7).
>
> — `spec.md §1, Listener split, abridged` · [Full text](../spec.md)

> **Silver proof** · 0 newly unproved runtime checks in changed units · Compare individual findings against revision 2e71885 under identical proof settings, accounting for moved declarations.
>
> — `spec.md §6, Quality targets, abridged` · [Full text](../spec.md)

> **A second listener instantiation breaks type identity** · Medium · Share one instance across each protocol and its managers. Build the proof client and both examples. · Library maintainer
>
> — `sad.md §11, Risk mitigation, abridged` · [Full text](../sad.md)

> **Generic_Listeners → Streams** · Define readiness and closure contracts using only the general Stream and Context.
>
> — `sad.md §5, Boundary, abridged` · [Full text](../sad.md)

> The client implements the five Stream_Listener callbacks. The service delivers them one at a time. Only the two directional closures carry a Boolean Error flag. This example shows two clean closures.
>
> — `sad.md §6, Event delivery, abridged` · [Full text](../sad.md)

> Choose option 4. Network.Generic_Listeners depends only on Network.Streams. Its limited interface Stream_Listener declares abstract Can_Read, Can_Write, Input_Closed, Output_Closed and Closed. Only the directional closures take Boolean Error. Closed takes only Self and Context.
>
> — `0002-define-connection-listeners-in-generic-managers.md §Decision outcome, ADR-0002, abridged` · [Full text](../adr/0002-define-connection-listeners-in-generic-managers.md)

> Choose option 2. Network.Generic_Listeners takes `type Context (<>) is limited private;`. Replace the formal type in Network.Generic_Managers with a formal package.
>
> — `0004-pass-the-listener-instance-to-managers.md §Decision outcome, ADR-0004, abridged` · [Full text](../adr/0004-pass-the-listener-instance-to-managers.md)

If a slice is unclear or conflicts with code, read the linked original. Follow the source and avoid guessing.

## Data delta

No DB changes.

> The application instantiates Network.Generic_Listeners with a limited private Context of unknown discriminants. Network.Generic_Managers takes that instance as Listeners. All callbacks share Listeners.Context through an in out parameter. The Manager borrows it during dispatch.
> **Stream_Listener.Can_Read, Can_Write** · Network.Streams.Stream'Class, with the corresponding direction open
> **Stream_Listener.Input_Closed, Output_Closed** · Same stream view with the corresponding direction closed, plus Boolean Error
> **Stream_Listener.Closed** · None
>
> — `data-model.md §Entities, In-memory state, abridged` · [Full text](../data-model.md)

## API contract

> A protocol can extend this limited interface with its own primitives. It needs no dependency on Network.Errors.
>
> — `public-api.md §Stream role, Ada contract, abridged` · [Full text](../contracts/public-api.md)

## Acceptance criteria

### AC-01

> **Given** an Application developer extending Stream_Listener with protocol events
> **When** the developer implements Can_Read, Can_Write, Input_Closed, Output_Closed and Closed
> **Then** the protocol needs no connection callbacks or transport error types. Only Input_Closed and Output_Closed take a Boolean Error flag. Closed still receives only the listener and Context.
>
> — `spec.md §5, AC-01, verbatim` · [Full text](../spec.md)

## Checklist

- [x] Locate the relevant declarations and scenarios in `source/network-generic_listeners.ads`, `testsuite/compile/stream_role/`.
- [x] Declare the limited generic interface with class-wide direction checks and Global contracts. Compile a concrete extension with an extra protocol primitive using only Streams and Generic_Listeners.
- [x] Check the edge case below and capture the result for review.

## Edge cases

| Case | Behaviour |
|---|---|
| Direction already closed | Require closure for its end callback and openness for readiness. |

## Definition of Done

- [x] The stream_role fixture compiles with five overrides and no setup or error dependency.
- [x] Verify the quoted constraints and check touched Ada units for style and compiler warnings.
- [x] Run `alr build` and `alr -C testsuite/ run`.
