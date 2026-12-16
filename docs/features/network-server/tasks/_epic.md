# Epic — network-server

[Specification](../spec.md) · [Design](../sad.md) · [Data model](../data-model.md) · [Ada API](../contracts/public-api.md) · [Decisions](../adr/)

## Goal

Accept numeric IPv4 connections and drive both ends of an echo exchange with one Manager. Preserve client behavior and verify the library and runnable echo server at Silver.

## Scope

Extend Linux bindings, polling, connection adoption and Manager ownership. Include loopback tests and the example. Defer port zero, endpoint discovery, independent listener shutdown and custom admission policies.

## Task map

T1 and T2 can start together. After T9 the standalone example can proceed alongside the tests. Serialize test registration in `testsuite/src/testsuite.adb`.

```mermaid
flowchart LR
    T1["T1 address in use"]
    T2["T2 adopt"]
    T3["T3 bindings"]
    T4["T4 poll mode"]
    T5["T5 listening sockets"]
    T6["T6 slot lifecycle"]
    T7["T7 listen"]
    T8["T8 event phases"]
    T9["T9 admission"]
    T10["T10 failure paths"]
    T11["T11 echo example"]
    T12["T12 shared echo"]
    T13["T13 recovery"]
    T14["T14 verification"]
    T1 --> T3
    T3 --> T4
    T4 --> T5
    T5 --> T6
    T6 --> T7
    T7 --> T8
    T2 --> T9
    T8 --> T9
    T9 --> T10
    T9 --> T11
    T9 --> T12
    T12 --> T13
    T10 --> T14
    T11 --> T14
    T13 --> T14
```

## Tasks

[Tracker](tracker.md) · [Machine contract](../tasks.json)

| # | Task | Layer | Blocked by | DoD (short) |
|---|---|---|---|---|
| T1 | [Map EADDRINUSE in the shared converter](address-in-use.md) | domain | — | Test_Errors and Network.Linux_Tests verify the new kind, original code and nonempty description and all original client scenarios pass. |
| T2 | [Adopt accepted descriptors into established connections](adopt.md) | infra | — | Network.Connection_Tests verifies first event, open directions and descriptor counts after failed registration. |
| T3 | [Bind Linux listening and nonblocking accept operations](bindings.md) | infra | T1 | Network.Linux_Tests checks bind conflict, empty queue, real failure and a loopback peer endpoint. |
| T4 | [Register level-triggered input for listening sockets](poll-mode.md) | infra | T3 | Network.Poll_Tests demonstrates repeated listening readiness and unchanged edge behavior for data sockets. |
| T5 | [Implement private listening socket ownership](listening-sockets.md) | infra | T4 | Network.Linux_Tests checks setup rollback, successful accept, would-block and close against descriptor baselines. |
| T6 | [Represent slot ownership and release each variant at shutdown](slot-lifecycle.md) | domain | T5 | Test_Managers covers rejection, establishment, shutdown and reuse and the concrete Manager proof passes before Listen creates live server slots. |
| T7 | [Register servers and transfer ownership only on success](listen.md) | ports | T6 | Test_Managers checks both live registrations, every setup outcome, null on success, unchanged owner on failure and exactly one release per server. |
| T8 | [Drain existing events before slot reuse](event-phases.md) | app | T7 | Test_Managers checks callback depth and pending work with multiple connections and all client scenarios pass. |
| T9 | [Dispatch admission and failures through the matching server](admission.md) | app | T2, T8 | Test_Managers verifies peer order, Context identity, serial callbacks, Connected first and recovery after a full Manager. |
| T10 | [Exercise admission failures and mixed shutdown](failure-paths.md) | tests | T9 | Test_Failures checks original codes, progress and single close and Test_Closes verifies final callbacks, exact releases and reuse. |
| T11 | [Build the standalone SPARK echo server](echo-example.md) | app | T9 | The tcp_echo_server loopback smoke test returns the exact request through half-close and the example passes Silver. |
| T12 | [Verify shared Manager echo and half-close ordering](shared-echo.md) | tests | T9 | Test_End_To_End passes 100 consecutive exchanges and a deterministic 16 MiB comparison with one final Closed per endpoint. |
| T13 | [Measure descriptor lifetime and overload recovery](recovery.md) | tests | T12 | Test_Stress records zero descriptor growth over 1000 cycles and 100 consecutive recoveries at baseline counts. |
| T14 | [Record Silver, regression and security evidence](verification.md) | docs | T10, T11, T13 | The client regression suite and separate Silver reports support evidence of 17 passing criteria, unchanged client results, all seven measured targets met and a completed security review. |

## Risks / Hard rules

- Preserve the shared capacity, sequential callbacks and exactly one owner per descriptor. Drain old events before reuse.
- Keep Manager and polling code in SPARK. Document every Trusted binding and prohibit proof suppressions.
- Never log or persist peer endpoints or payloads. Review allocation assumptions and inbound security before merge.
- Capture the first integrated results as soon as each check runs. Compare the final run against them in T14.
