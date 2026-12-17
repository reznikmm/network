# Epic — split-stream-listener

[Specification](../spec.md) · [Architecture](../sad.md) · [Data model](../data-model.md) · [Ada API](../contracts/public-api.md) · [Events](../contracts/events.md) · [Decisions](../adr/)

## Goal

Keep the five stream callbacks independent of transport details. Give each established connection two distinct listeners and deliver failures to the connection listener before the corresponding stream closure.

## Scope

- Include Manager dispatch, connection state, the proof instance, both examples, test clients and the README.
- Exclude new protocols, compatibility adapters, diagnostic history and standalone Failed or Stopped callbacks.

## Task map

T14 can run alongside T15. T15–T20 share the Manager contract and one compilation gate. Run T21–T24 in parallel after migration. T25 extends the scenarios from T21 and T24.

```mermaid
flowchart TD
    T14["T14 stream-role"]
    T15["T15 manager-dispatch"]
    T16["T16 tcp-query"]
    T17["T17 test-consumers"]
    T18["T18 examples"]
    T19["T19 role-checks"]
    T20["T20 migration-guide"]
    T21["T21 diagnostic-orders"]
    T22["T22 isolation"]
    T23["T23 startup"]
    T24["T24 acceptance"]
    T25["T25 half-close"]
    T26["T26 proof-review"]
    T15 --> T16
    T16 --> T17
    T17 --> T18
    T18 --> T19
    T14 --> T19
    T19 --> T20
    T20 --> T21
    T20 --> T22
    T20 --> T23
    T20 --> T24
    T21 --> T25
    T24 --> T25
    T22 --> T26
    T23 --> T26
    T25 --> T26
```

## Tasks

[Tracker](tracker.md) · [Machine contract](../tasks.json)

T1–T12 completed the earlier design. T13 reached a blocked Silver gate at ecababc because GNATprove 16.2 could not analyze inherited interfaces. The earlier plan at `04b6a53` is available through Git history. T14–T26 track the revised contract. T26 must repeat the comparison before release.

| # | Task | Layer | Blocked by | Definition of Done |
|---|---|---|---|---|
| T14 | [Check the five stream primitives in isolation](stream-role.md) | tests | — | The protocol.ads compile check accepts the extension without transport types and each omission fails on the intended override. |
| T15 | [Separate the listener interfaces and dispatch to two owners](manager-dispatch.md) | app | — | The library and proof instance compile and the migrated suite observes Closed before Disconnected with ordered finalization. |
| T16 | [Remove TCP diagnostic views and retain event causes](tcp-query.md) | domain | T15 | Connection tests pass after descriptor release and a source audit finds no diagnostic getter or Current_Error state. |
| T17 | [Split runtime test listeners and record callback identities](test-consumers.md) | wiring | T16 | The migrated runtime suite passes with separate listener identities and no legacy factory or getter calls. |
| T18 | [Migrate the TCP client and echo server to separate objects](examples.md) | wiring | T17 | Both alr -C examples/tcp_client build and alr -C examples/tcp_echo_server build pass without adapters. |
| T19 | [Check twelve required callbacks and three typed boundaries](role-checks.md) | tests | T18, T14 | The compile harness accepts all three roles and confirms all twelve missing overrides and three wrong-role errors. |
| T20 | [Publish a compilable listener migration in the README](migration-guide.md) | docs | T19 | testsuite/compile/check.sh compiles the extracted migration.adb and passes its positive and negative fixtures. |
| T21 | [Trace both diagnostic orders through socket release](diagnostic-orders.md) | tests | T20 | Test_Closes passes both direction orders and compares original kind and code after disconnection. |
| T22 | [Check shared causes and isolation across slot reuse](isolation.md) | tests | T20 | Test_Failures and the private connection tests pass shared-cause, interleaving and clean reuse checks. |
| T23 | [Trace outgoing ownership and pending cancellation](startup.md) | tests | T20 | Test_Managers passes retained-owner, successful transfer, refusal and pending shutdown traces with peak depth one. |
| T24 | [Exercise admission failures and fresh listener pairs](acceptance.md) | tests | T20 | Server_Scenarios and Test_Stress pass recovery and distinct-owner checks with peak depth one. |
| T25 | [Verify half-close and established shutdown for both origins](half-close.md) | tests | T21, T24 | Test_Closes and Server_Scenarios pass both half-close orders and outstanding-only shutdown traces at depth one. |
| T26 | [Repeat Silver analysis and review ownership and isolation](proof-review.md) | tests | T22, T23, T25 | GNATprove completes with zero newly unproved runtime checks and the verification report records passing builds, fixtures, runtime suite and security review. |

## Risks / Hard rules

- Keep one active callback per Manager at most. Call Shutdown only outside its callbacks.
- Keep causes isolated after descriptor release and slot reuse. Guard Optional_Error.Value with Is_Error.
- Retain both owners through Disconnected, then release the stream first.
- Require a security review and complete Silver analysis with zero new unproved runtime checks against 2e71885.
