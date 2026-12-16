# Epic — split-stream-listener

[Specification](../spec.md) · [Architecture](../sad.md) · [Data model](../data-model.md) · [Ada API](../contracts/public-api.md) · [Events](../contracts/events.md) · [Decisions](../adr/)

## Goal

Let protocols implement five stream events independently of connection setup. Preserve ownership and event order while making the original TCP failure available throughout each failed closure.

## Scope

- Include the Ada library, proof instance, examples, tests and README.
- Exclude compatibility adapters, new protocols and persistent diagnostic history.

## Task map

T1 and T2 can start together. T3 through T5 share one compilation gate and commit. After T5, independent test and documentation work can proceed in parallel. T11 waits for both scenario files.

```mermaid
flowchart TD
    T1["T1 stream-role"]
    T2["T2 tcp-query"]
    T3["T3 manager-dispatch"]
    T4["T4 test-consumers"]
    T5["T5 examples"]
    T6["T6 role-checks"]
    T7["T7 diagnostic-orders"]
    T8["T8 isolation"]
    T9["T9 startup"]
    T10["T10 acceptance"]
    T11["T11 half-close"]
    T12["T12 migration-guide"]
    T13["T13 proof-review"]
    T1 --> T3
    T2 --> T3
    T3 --> T4
    T4 --> T5
    T5 --> T6
    T5 --> T7
    T5 --> T8
    T5 --> T9
    T5 --> T10
    T7 --> T11
    T10 --> T11
    T5 --> T12
    T6 --> T13
    T8 --> T13
    T9 --> T13
    T11 --> T13
    T12 --> T13
```

## Tasks

[Tracker](tracker.md) · [Machine contract](../tasks.json)

| # | Task | Layer | Blocked by | DoD (short) |
|---|---|---|---|---|
| T1 | [Define the five stream events and compile a protocol extension](stream-role.md) | ports | — | The stream_role fixture compiles with five overrides and no setup or error dependency. |
| T2 | [Implement both TCP diagnostic views on Connection](tcp-query.md) | domain | — | A probe compiles both call forms and checks No_Error on fresh and non-TCP streams. |
| T3 | [Transfer typed listeners and scope diagnostics in Deliver](manager-dispatch.md) | app | T1, T2 | The proof instance builds and the migrated manager, failure and closure suites pass. |
| T4 | [Migrate the runtime suite to shared listener instances](test-consumers.md) | wiring | T3 | The migrated testsuite passes including end-to-end and stress scenarios. |
| T5 | [Migrate the TCP client and echo server](examples.md) | wiring | T4 | Both alr -C examples/tcp_client build and alr -C examples/tcp_echo_server build pass without adapters. |
| T6 | [Check both ownership boundaries at compile time](role-checks.md) | tests | T5 | The connection_role harness accepts a complete handler and rejects two stream-only uses and both incomplete handlers. |
| T7 | [Exercise independent failures through descriptor release](diagnostic-orders.md) | tests | T5 | Test_Closes passes all four order cases with matching flags, saved copies and clean No_Error results. |
| T8 | [Verify shared causes and isolation across streams and reuse](isolation.md) | tests | T5 | Test_Failures and Network.Connection_Tests confirm two identical causes and zero leaks to the control or reused slot. |
| T9 | [Trace outgoing transfer, rejection and pending shutdown](startup.md) | tests | T5 | Test_Managers confirms ownership and exact event counts for all four startup paths. |
| T10 | [Trace fresh factory products and serialized callbacks](acceptance.md) | tests | T5 | Server_Scenarios and Test_Stress show Connected first, one terminal release per established peer and peak callback depth one. |
| T11 | [Verify readiness after either half-close](half-close.md) | tests | T7, T10 | Test_Closes and Server_Scenarios pass both orders with immediate closure and one final Closed before release. |
| T12 | [Document and compile the migration examples](migration-guide.md) | docs | T5 | README snippets compile against the library and every baseline consumer has a migrated counterpart. |
| T13 | [Verify Silver proof and record the security review](proof-review.md) | tests | T6, T8, T9, T11, T12 | Silver comparison shows zero new unproved runtime checks and the full suite, role fixtures, example builds and security review pass. |

## Risks / Hard rules

Share one listener instance per protocol. Use prefixed dispatch for typed TCP views and guard conversions. Keep callbacks serialized per Manager. Clear each diagnostic before the next event, including after descriptor release. Review ownership and isolation across slot reuse. Compare Silver findings individually against 2e71885.

— `spec.md §6, quality targets, abridged` · [Full text](../spec.md)
— `sad.md §11, risk mitigations, abridged` · [Full text](../sad.md)
