---
id: "T19"
title: "Check twelve required callbacks and three typed boundaries"
layer: "tests"
deps: ["T18", "T14"]
acs: ["AC-01", "AC-09", "AC-10"]
dod: "The compile harness accepts all three roles and confirms all twelve missing overrides and three wrong-role errors."
files_hint: ["source/network-generic_managers.ads", "testsuite/compile/connection_role/", "testsuite/compile/check.sh"]
status: "done"
blocks: ["T20"]
owner: "TBD lead"
estimate: "6h"
context_budget: "M"
step: "COMMIT"
---

# T19 — Check twelve required callbacks and three typed boundaries

## Place in the sequence

- **Blocked by** T18 — Migrate the TCP client and echo server to separate objects · T14 — Check the five stream primitives in isolation
- **Blocks** T20 — Publish a compilable listener migration in the README
- **Wave 5** Compile together with T15–T20 through `source/network-generic_managers.ads`. Use a shared gate and commit after T20.

## Why (user story)

> **As a** Library maintainer
> **I want** examples and tests to exercise the new listener requirements
> **So that** consumers can migrate and detect an incomplete or misplaced listener before execution.
>
> — `spec.md §4, US-05, verbatim` · [Full text](../spec.md)

Migrate complete and invalid clients and update check.sh.

## Inlined context

> The revised public contract supersedes the inheritance and diagnostic lookup decisions in the idea brief and resolves its §8 question. Server_Listener, Connection_Listener and Stream_Listener are independent interfaces. None inherits from another.
>
> — `spec.md §1, listener boundaries, abridged` · [Full text](../spec.md)

> Diagnostic isolation · 0 stale or misattributed causes · Compare each flag, kind and code against the expected event in AC-02 through AC-04, including the last direction after socket release.
>
> — `spec.md §6, quality targets, abridged` · [Full text](../spec.md)

> Separate Generic_Listeners instances produce incompatible types · Medium · Share the instance between the protocol and its managers. Compile both examples and the proof client. · Library maintainer
>
> — `sad.md §11, risk mitigation, abridged` · [Full text](../sad.md)

> Generic_Managers → Generic_Listeners · Accept the application’s instance and use its stream listener type for the result of Connected.
>
> — `sad.md §5, boundary, abridged` · [Full text](../sad.md)

> The server keeps listening after either failure. Neither failure creates a listener or emits connection events. On success Accepted and Connected each run once. Accepted connections never receive Rejected.
> Both origins enter this flow after Connected returns. The example shows failed input first. Either direction can end first. A clean direction skips its diagnostic. Each closure flag reflects only that direction.
>
> — `sad.md §6, dispatch, abridged` · [Full text](../sad.md)

> Choose option 2. Network.Generic_Listeners takes `type Context (<>) is limited private;`. Replace the formal type in Network.Generic_Managers with a formal package.
>
> — `adr/0004-pass-the-listener-instance-to-managers.md §Decision outcome, ADR-0004, verbatim` · [Full text](../adr/0004-pass-the-listener-instance-to-managers.md)

> Choose option 1. Consume the directional outcome once and keep its value locally through dispatch. On failure call Input_Failed or Output_Failed before the matching closure. On clean closure send only a false flag. A shared failure supplies the same value twice, once per direction. Separate failures preserve separate values. No order is required between directions.
>
> — `adr/0007-deliver-directional-failures-to-connection-listeners.md §Decision outcome, ADR-0007, verbatim` · [Full text](../adr/0007-deliver-directional-failures-to-connection-listeners.md)

> Choose option 1. Generic_Listeners supplies Stream_Listener and Context under ADR-0004. Generic_Managers defines independent Server_Listener and Connection_Listener interfaces. Connect consumes its owner only on success. Accepted supplies a fresh connection listener. Connected supplies a separate fresh stream listener before stream events. Rejected ends an unsuccessful outgoing attempt without creating a stream listener.
>
> — `adr/0008-separate-listener-interfaces-and-own-two-objects-per-connection.md §Decision outcome, ADR-0008, verbatim` · [Full text](../adr/0008-separate-listener-interfaces-and-own-two-objects-per-connection.md)

If a slice is incomplete or conflicts with the code, read the linked source in full and follow it.

## Data delta

No DB changes.

> Server_Listener · Accepted receives peer IPv4_Octets and Port_Number and returns a fresh Connection_Listener_Access. Accept_Failed receives the admission error.
> Connection_Listener · Connected receives a general stream with both directions open and returns a fresh stream listener. Rejected, Input_Failed and Output_Failed each receive a Network.Errors.Error. Disconnected takes no additional data.
> Stream_Listener · Can_Read and Can_Write receive Network.Streams.Stream'Class with the relevant direction open. Input_Closed and Output_Closed receive the stream with that direction closed and a Boolean Error flag. Closed takes no additional data.
>
> — `data-model.md §Entities, listener state, abridged` · [Full text](../data-model.md)

## API contract

> Server_Listener · Accepted (IPv4_Octets, Port_Number, out Connection_Listener_Access) · After registration, peer [192, 0, 2, 2] on port 50000 gets a fresh non-null connection owner.
> Connection_Listener · Connected (Stream, out Stream_Listener_Access) · On either path, the first callback runs once with both directions open. Transfer a separate fresh non-null stream owner before any stream event.
>
> — `contracts/events.md §Admission and setup, callbacks, abridged` · [Full text](../contracts/events.md)

> Connection_Listener · Input_Failed (Network.Errors.Error) · Deliver (Reset, 104) once before failed Input_Closed. Skip on clean input.
> Connection_Listener · Output_Failed (Network.Errors.Error) · Deliver (Other, 32) once before failed Output_Closed. Skip on clean output.
> Connection_Listener · Disconnected · Last connection event, once after Closed returns.
>
> — `contracts/events.md §Established connection, callbacks, abridged` · [Full text](../contracts/events.md)

> The Manager borrows Context during dispatch. Connect requires a non-null owner and an unconstrained result. An immediate error preserves the original owner and schedules nothing. A successful transfer returns No_Error and nulls the caller's access before setup resolves. Only the current owner may free a listener.
> Accepted for [192, 0, 2, 2], port 50000 · Transfer a fresh listener per acceptance. The factory stays registered. · Returning null violates the postcondition. A stream-only product fails type checking.
> Connected with both directions open and State · Transfer a fresh, distinct stream listener before readiness · A null result violates the postcondition. A connection-only result fails type checking.
>
> — `contracts/public-api.md §Manager and factory, ownership, abridged` · [Full text](../contracts/public-api.md)

## Acceptance criteria

### AC-01

> **Given** an Application developer extending Stream_Listener with protocol events
> **When** the developer implements Can_Read, Can_Write, Input_Closed, Output_Closed and Closed
> **Then** the protocol needs no connection callbacks or transport error types. Only Input_Closed and Output_Closed take a Boolean Error flag. Closed still receives only the listener and Context.
>
> — `spec.md §5, AC-01, verbatim` · [Full text](../spec.md)

### AC-09

> **Given** three independent interfaces with no inheritance between them
> **When** the Library maintainer compiles a minimal implementation of each
> **Then** Server_Listener requires only Accepted and Accept_Failed. Connection_Listener requires only Connected, Rejected, Input_Failed, Output_Failed and Disconnected. Stream_Listener requires only the five callbacks in AC-01. Omitting any required callback prevents a concrete implementation from compiling. A stream-only listener cannot satisfy Connect or the result of Accepted, and a connection-only listener cannot satisfy the result of Connected.
>
> — `spec.md §5, AC-09, verbatim` · [Full text](../spec.md)

### AC-10

> **Given** clients and servers migrated to the three interfaces
> **When** the Library maintainer builds examples and runs tests
> **Then** examples build and tests pass without adapters. The transport exposes neither Last_Error nor Current_Error. No standalone Failed or Stopped callback is added.
>
> — `spec.md §5, AC-10, verbatim` · [Full text](../spec.md)

## Checklist

- [ ] Inspect `testsuite/compile/connection_role/`, `testsuite/compile/check.sh`.
- [ ] Migrate complete and invalid clients and update check.sh. Compile three minimal concrete roles. Add seven omission fixtures for the connection and server roles, include the five stream omissions from T14 and check the failing line and primitive. Reject a stream at Connect and Accepted and a connection at Connected. Check removed TCP queries and forbidden standalone events separately.
- [ ] Verify the outcome below and record any failing trace or compiler diagnostic.

## Edge cases

| Case | Behaviour |
|---|---|
| An invalid client fails on an unrelated import | Fail the harness unless the expected diagnostic matches. |

## Definition of Done

- [ ] The compile harness accepts all three roles and confirms all twelve missing overrides and three wrong-role errors.
- [ ] Check the quoted constraints and compile touched units without new warnings.
- [ ] Run at the shared gate `alr build && alr -C testsuite/ run && sh testsuite/compile/check.sh && alr -C examples/tcp_client build && alr -C examples/tcp_echo_server build`.
