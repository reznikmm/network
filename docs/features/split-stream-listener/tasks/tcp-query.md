---
id: "T16"
title: "Remove TCP diagnostic views and retain event causes"
layer: "domain"
deps: ["T15"]
acs: ["AC-02", "AC-03", "AC-10"]
dod: "Connection tests pass after descriptor release and a source audit finds no diagnostic getter or Current_Error state."
files_hint: ["source/network-generic_managers.ads", "source/network-tcp.ads", "source/network-tcp.adb", "source/network-connections.ads", "source/network-connections.adb", "testsuite/src/network-connection_tests.adb", "testsuite/compile/tcp_query/", "testsuite/compile/checks.gpr", "testsuite/compile/check.sh"]
status: "done"
blocks: ["T17"]
owner: "TBD lead"
estimate: "5h"
context_budget: "L"   # justified: The event producer and obsolete query fixtures must change together.
step: "COMMIT"
---

# T16 — Remove TCP diagnostic views and retain event causes

## Place in the sequence

- **Blocked by** T15 — Separate the listener interfaces and dispatch to two owners
- **Blocks** T17 — Split runtime test listeners and record callback identities
- **Wave 2** Compile together with T15–T20 through `source/network-generic_managers.ads`. Use a shared gate and commit after T20.

## Why (user story)

> **As an** Application developer
> **I want** to receive and copy the original transport error in Input_Failed or Output_Failed
> **So that** I can diagnose the correct direction after the callback returns.
>
> — `spec.md §4, US-02, verbatim` · [Full text](../spec.md)

Derive Connection directly from Network.Streams.Stream.

## Inlined context

> Accepted returns a Connection_Listener. Connected returns a Stream_Listener for either an outgoing or an accepted connection. The Manager keeps both objects alive through connection termination. The Connection_Listener receives transport diagnostics directly, even when the socket has already been released. This removes the need for Network.TCP.Last_Error and Current_Error.
>
> — `spec.md §1, listener boundaries, abridged` · [Full text](../spec.md)

> Diagnostic isolation · 0 stale or misattributed causes · Compare each flag, kind and code against the expected event in AC-02 through AC-04, including the last direction after socket release.
>
> — `spec.md §6, quality targets, abridged` · [Full text](../spec.md)

> Descriptor release or slot reuse misattributes a diagnostic · High · Record both directions per listener across interleaved healthy and failing connections, then reuse the slot. · Library maintainer
>
> — `sad.md §11, risk mitigation, abridged` · [Full text](../sad.md)

> Connections → Streams · Implement the byte stream directly and retain directional outcomes independently of the descriptor.
>
> — `sad.md §5, boundary, abridged` · [Full text](../sad.md)

> Both origins enter this flow after Connected returns. The example shows failed input first. Either direction can end first. A clean direction skips its diagnostic. Each closure flag reflects only that direction.
> For a shared failure, deliver the same original kind and code once per direction. For separate failures, use the corresponding retained value even after descriptor release. A copied value survives disconnection. Interleaved healthy connections receive no diagnostic and both closure flags are false. Slot reuse starts with fresh outcomes.
>
> — `sad.md §6, dispatch, abridged` · [Full text](../sad.md)

> Choose option 1. Consume the directional outcome once and keep its value locally through dispatch. On failure call Input_Failed or Output_Failed before the matching closure. On clean closure send only a false flag. A shared failure supplies the same value twice, once per direction. Separate failures preserve separate values. No order is required between directions.
>
> — `adr/0007-deliver-directional-failures-to-connection-listeners.md §Decision outcome, ADR-0007, verbatim` · [Full text](../adr/0007-deliver-directional-failures-to-connection-listeners.md)

If a slice is incomplete or conflicts with the code, read the linked source in full and follow it.

## Data delta

No DB changes.

> Input_End, Output_End · Network.Errors.Optional_Error · Independent causes, initially No_Error. A clean end also has No_Error.
> For each pending directional closure, Take_Event copies the selected Optional_Error into a local value that survives descriptor release. Dispatch checks Is_Error before reading Value. For a failure, the affected connection listener receives Input_Failed or Output_Failed exactly once with the original kind and code. After that callback returns, the stream listener receives the matching closure with Error true. Clean closure delivers only the closure with Error false (AC-02–04).
>
> — `data-model.md §Entities, listener state, abridged` · [Full text](../data-model.md)

## API contract

> Connection_Listener · Input_Failed (Network.Errors.Error) · Deliver (Reset, 104) once before failed Input_Closed. Skip on clean input.
> Connection_Listener · Output_Failed (Network.Errors.Error) · Deliver (Other, 32) once before failed Output_Closed. Skip on clean output.
> Stream_Listener · Input_Closed (Stream, Boolean) · False on clean input end, True after Input_Failed returns.
> Stream_Listener · Output_Closed (Stream, Boolean) · False on clean output end, True after Output_Failed returns.
>
> — `contracts/events.md §Established connection, callbacks, abridged` · [Full text](../contracts/events.md)

## Acceptance criteria

### AC-02

> **Given** one direction fails and the other closes cleanly, in either order
> **When** the Manager reports the two outcomes
> **Then** only the failed direction produces a diagnostic, exactly once through Input_Failed for input or Output_Failed for output. The Connection_Listener receives the original Error kind and operating-system code even after socket release. A copy remains valid after disconnection. Only the failed direction's closure carries Error set to true.
>
> For every failure, including those in AC-03, Input_Failed returns before Input_Closed for failed input, and Output_Failed returns before Output_Closed for failed output. This rule imposes no order between directions.
>
> — `spec.md §5, AC-02, verbatim` · [Full text](../spec.md)

### AC-03

> **Given** both directions are open
> **When** one transport failure ends both
> **Then** Input_Failed and Output_Failed each deliver the same original kind and code exactly once. Input_Closed and Output_Closed each carry Error set to true. If separate failures end the directions, each diagnostic carries its own cause.
>
> — `spec.md §5, AC-03, verbatim` · [Full text](../spec.md)

### AC-10

> **Given** clients and servers migrated to the three interfaces
> **When** the Library maintainer builds examples and runs tests
> **Then** examples build and tests pass without adapters. The transport exposes neither Last_Error nor Current_Error. No standalone Failed or Stopped callback is added.
>
> — `spec.md §5, AC-10, verbatim` · [Full text](../spec.md)

## Checklist

- [ ] Inspect `source/network-tcp.ads`, `source/network-tcp.adb`, `source/network-connections.ads`, `source/network-connections.adb`, `testsuite/src/network-connection_tests.adb`, `testsuite/compile/tcp_query/`, `testsuite/compile/checks.gpr`, `testsuite/compile/check.sh`.
- [ ] Derive Connection directly from Network.Streams.Stream. Remove the obsolete TCP view, the Last_Error overloads and callback state including Publish and Clear. Preserve Take_Event outputs, the data predicate and Linux contracts. Convert private tests to inspect selected event values. Retire the positive network-query fixture and its project and runner references.
- [ ] Verify the outcome below and record any failing trace or compiler diagnostic.

## Edge cases

| Case | Behaviour |
|---|---|
| Descriptor already released | Take_Event returns the saved cause without a socket query. |

## Definition of Done

- [ ] Connection tests pass after descriptor release and a source audit finds no diagnostic getter or Current_Error state.
- [ ] Check the quoted constraints and compile touched units without new warnings.
- [ ] Run at the shared gate `alr build && alr -C testsuite/ run && sh testsuite/compile/check.sh && alr -C examples/tcp_client build && alr -C examples/tcp_echo_server build`.
