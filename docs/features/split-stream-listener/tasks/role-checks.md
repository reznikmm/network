---
id: "T6"
title: "Check both ownership boundaries at compile time"
layer: "tests"
deps: ["T5"]
acs: ["AC-01", "AC-09"]
dod: "The connection_role harness accepts a complete handler and rejects two stream-only uses and both incomplete handlers."
files_hint: ["testsuite/compile/connection_role/"]
status: "done"
blocks: ["T13"]
owner: "TBD lead"
estimate: "4h"
context_budget: "M"
step: "COMMIT"
---

# T6 — Check both ownership boundaries at compile time

## Place in the sequence

- **Blocked by** T5 — Migrate the TCP client and echo server
- **Blocks** T13 — Verify Silver proof and record the security review
- **Wave** 5 · Own lane

## Why (user story)

> **As a** Library maintainer
> **I want** examples and tests to exercise the new listener requirements
> **So that** consumers can migrate and detect an incomplete connection handler before execution.
>
> — `spec.md §4, US-05, verbatim` · [Full text](../spec.md)

Check both ownership boundaries at compile time.

## Inlined context

> Separate the five stream events from the two connection events. Keep detailed diagnostics on each concrete transport stream. The owner accepts a source-breaking migration for clients and server factories (brief §7).
>
> — `spec.md §1, Listener split, abridged` · [Full text](../spec.md)

> **Silver proof** · 0 newly unproved runtime checks in changed units · Compare individual findings against revision 2e71885 under identical proof settings, accounting for moved declarations.
> **Callback serialization** · At most 1 active callback per Manager · Record peak callback depth across event processing and shutdown with multiple connections.
>
> — `spec.md §6, Quality targets, abridged` · [Full text](../spec.md)

> **A second listener instantiation breaks type identity** · Medium · Share one instance across each protocol and its managers. Build the proof client and both examples. · Library maintainer
>
> — `sad.md §11, Risk mitigation, abridged` · [Full text](../sad.md)

> **Generic_Managers → Generic_Listeners** · Derive the connection role and require Connection_Listener_Access at Connect and Create_Listener.
>
> — `sad.md §5, Boundary, abridged` · [Full text](../sad.md)

> Immediate failure schedules no callback. Both rejection branches deliver exactly one event without a Stream. For an accepted socket, Server_Listener.Create_Listener transfers a fresh non-null listener. Its first event is Connected with both directions open. Both establishment paths continue with the same dispatch loop.
>
> — `sad.md §6, Event delivery, abridged` · [Full text](../sad.md)

> Declare Connected and Rejected as abstract primitives. Connected requires both directions open. Rejected receives Network.Errors.Error and no Stream. Keep Server_Listener and endpoint types in this package.
>
> — `0002-define-connection-listeners-in-generic-managers.md §Decision outcome, ADR-0002, abridged` · [Full text](../adr/0002-define-connection-listeners-in-generic-managers.md)

> Choose option 2. Network.Generic_Listeners takes `type Context (<>) is limited private;`. Replace the formal type in Network.Generic_Managers with a formal package.
>
> — `0004-pass-the-listener-instance-to-managers.md §Decision outcome, ADR-0004, abridged` · [Full text](../adr/0004-pass-the-listener-instance-to-managers.md)

> Choose direct storage. Generic_Managers declares Connection_Listener_Access designating Connection_Listener'Class. Instantiate its Free after all primitives to avoid premature freezing. Keep the server overload separate. Connect uses an in out access parameter. Create_Listener returns a non-null value of that same access type. No narrowing conversion occurs in Deliver.
>
> — `0005-retain-typed-ownership-in-manager-slots.md §Decision outcome, ADR-0005, abridged` · [Full text](../adr/0005-retain-typed-ownership-in-manager-slots.md)

If a slice is unclear or conflicts with code, read the linked original. Follow the source and avoid guessing.

## Data delta

No DB changes.

> Stream_Listener is a limited interface independent of Network.Errors. Connection_Listener extends it with both abstract setup callbacks. Concrete clients and factory products must implement both. Replace Listener and Listener_Access directly in examples and tests without an adapter (AC-01, AC-09, AC-10).
>
> — `data-model.md §Entities, In-memory state, abridged` · [Full text](../data-model.md)

## API contract

> Use one instance throughout the application. Two instantiations with the same Context declare distinct listener types.
> Replace Manager-instance Listener and Listener_Access with Connection_Listener and Connection_Listener_Access in clients, factories, examples and tests. Update the proof instantiation with Arbitrary_Context. Change both directional Error parameters to Boolean and copy diagnostics inside the callback if needed. Keep Rejected's full Error.
> A concrete connection handler must implement all five inherited events plus Connected and Rejected, even for incoming use only. Omitting either setup primitive fails compilation. A stream-only handler works for a protocol but cannot cross either ownership boundary. Build both examples and run the testsuite without an adapter.
>
> — `public-api.md §Migration, Ada contract, abridged` · [Full text](../contracts/public-api.md)

## Acceptance criteria

### AC-01

> **Given** an Application developer extending Stream_Listener with protocol events
> **When** the developer implements Can_Read, Can_Write, Input_Closed, Output_Closed and Closed
> **Then** the protocol needs no connection callbacks or transport error types. Only Input_Closed and Output_Closed take a Boolean Error flag. Closed still receives only the listener and Context.
>
> — `spec.md §5, AC-01, verbatim` · [Full text](../spec.md)

### AC-09

> **Given** a Stream_Listener without the connection role
> **When** an Application developer supplies it for an outgoing connection or returns it from a server factory
> **Then** both uses fail at compile time because the connection role is required. A Connection_Listener qualifies for both uses. Connected and Rejected are both abstract. A concrete listener that lacks an implementation of either callback fails to compile, even when used only for accepted connections.
>
> — `spec.md §5, AC-09, verbatim` · [Full text](../spec.md)

## Checklist

- [x] Locate the relevant declarations and scenarios in `testsuite/compile/connection_role/`.
- [x] Build positive Connect and factory clients using the same instance. Compile four isolated invalid units outside the normal build and match diagnostics to the offending lines.
- [x] Check the edge case below and capture the result for review.

## Edge cases

| Case | Behaviour |
|---|---|
| Missing Connected or Rejected | Each omission independently prevents a concrete factory product. |

## Definition of Done

- [x] The connection_role harness accepts a complete handler and rejects two stream-only uses and both incomplete handlers.
- [x] Verify the quoted constraints and check touched Ada units for style and compiler warnings.
- [x] Run `alr build` and `alr -C testsuite/ run`.
