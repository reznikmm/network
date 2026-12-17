---
id: "T22"
title: "Check shared causes and isolation across slot reuse"
layer: "tests"
deps: ["T20"]
acs: ["AC-02", "AC-03", "AC-04"]
dod: "Test_Failures and the private connection tests pass shared-cause, interleaving and clean reuse checks."
files_hint: ["testsuite/src/test_failures.adb", "testsuite/src/network-connection_tests.adb"]
status: "done"
blocks: ["T26"]
owner: "TBD lead"
estimate: "5h"
context_budget: "M"
step: "COMMIT"
---

# T22 — Check shared causes and isolation across slot reuse

## Place in the sequence

- **Blocked by** T20 — Publish a compilable listener migration in the README
- **Blocks** T26 — Repeat Silver analysis and review ownership and isolation
- **Wave 7** Independent within this wave.

## Why (user story)

> **As an** Application developer
> **I want** to receive and copy the original transport error in Input_Failed or Output_Failed
> **So that** I can diagnose the correct direction after the callback returns.
>
> — `spec.md §4, US-02, verbatim` · [Full text](../spec.md)

Drive one failure across both directions.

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

> For a shared failure, deliver the same original kind and code once per direction. For separate failures, use the corresponding retained value even after descriptor release. A copied value survives disconnection. Interleaved healthy connections receive no diagnostic and both closure flags are false. Slot reuse starts with fresh outcomes.
>
> — `sad.md §6, dispatch, abridged` · [Full text](../sad.md)

> Choose option 1. Consume the directional outcome once and keep its value locally through dispatch. On failure call Input_Failed or Output_Failed before the matching closure. On clean closure send only a false flag. A shared failure supplies the same value twice, once per direction. Separate failures preserve separate values. No order is required between directions.
>
> — `adr/0007-deliver-directional-failures-to-connection-listeners.md §Decision outcome, ADR-0007, verbatim` · [Full text](../adr/0007-deliver-directional-failures-to-connection-listeners.md)

> Choose option 1. Generic_Listeners supplies Stream_Listener and Context under ADR-0004. Generic_Managers defines independent Server_Listener and Connection_Listener interfaces. Connect consumes its owner only on success. Accepted supplies a fresh connection listener. Connected supplies a separate fresh stream listener before stream events. Rejected ends an unsuccessful outgoing attempt without creating a stream listener.
>
> — `adr/0008-separate-listener-interfaces-and-own-two-objects-per-connection.md §Decision outcome, ADR-0008, verbatim` · [Full text](../adr/0008-separate-listener-interfaces-and-own-two-objects-per-connection.md)

If a slice is incomplete or conflicts with the code, read the linked source in full and follow it.

## Data delta

No DB changes.

> Input_End, Output_End · Network.Errors.Optional_Error · Independent causes, initially No_Error. A clean end also has No_Error.
> A shared failure supplies the same cause once per direction. Separate causes remain independent. The application can save a copy in Context beyond disconnection. No diagnostic getter or per-callback error field is needed (AC-10).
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

### AC-04

> **Given** two established connections with distinct listeners
> **When** one connection fails while the other closes cleanly
> **Then** only the affected Connection_Listener receives the failure details. Neither Stream_Listener receives a transport error. Both flags on the healthy connection are false.
>
> — `spec.md §5, AC-04, verbatim` · [Full text](../spec.md)

## Checklist

- [ ] Inspect `testsuite/src/test_failures.adb`, `testsuite/src/network-connection_tests.adb`.
- [ ] Drive one failure across both directions. Interleave a healthy peer and reuse the failing slot with fresh listeners. Compare identities, flags and saved kind and code before and after reuse.
- [ ] Verify the outcome below and record any failing trace or compiler diagnostic.

## Edge cases

| Case | Behaviour |
|---|---|
| A healthy stream occupies a recycled slot | Both flags are false and no failure callback runs. |

## Definition of Done

- [ ] Test_Failures and the private connection tests pass shared-cause, interleaving and clean reuse checks.
- [ ] Check the quoted constraints and compile touched units without new warnings.
- [ ] Run `alr build && alr -C testsuite/ run`.
