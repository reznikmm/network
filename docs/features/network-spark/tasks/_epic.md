# Epic — network-spark

> **Spec:** [spec.md](../spec.md) · **Design:** [sad.md](../sad.md) · **Data model:** none (the library has no data store, sad.md §6 notes) · **API:** [public-api.md](../contracts/public-api.md) (a `library-sdk` contract; no OpenAPI) · **ADRs:** [adr/](../adr/)

## Goal

Ship the first thin slice of `network` in SPARK: an outgoing IPv4 TCP connection on Linux with epoll, a write, a read until the peer ends the stream, and a close, with every failure returned as an Error kind value. The library is proved at Silver with every trusted contract in one list, and the example client is proved too (spec §2 Goals). Every connection reaches exactly one terminal event and leaks nothing.

## Scope

- **In:** `source/` units `Network.Errors`, `Network.Addresses`, `Network.Streams`, `Network.Linux`, `Network.Polls`, `Network.Connections`, `Network.Generic_Managers`, `Network.Proof_Instantiation`; proof settings in `network.gpr`; the `testsuite/` loopback peer, example client and scenarios; the GitHub Actions workflow.
- **Out (spec §3):** incoming connections (server side); IPv6 and host names; operating systems other than Linux and other event mechanisms; a connect timeout from a clock in the Context; Gold-level proofs; API stability and publication to the crate index.

## Task map

Same DAG as [tasks.json](../tasks.json). Wave 1 runs four branches in parallel (T1, T2, T3, T6); wave 9 runs four test tasks in parallel (T14–T17). Lanes serialized by shared files: T4→T5 (`Network.Linux`), T8→T9→T10 (`Network.Connections`), T11→T12→T13 (`Network.Generic_Managers`).

```mermaid
flowchart LR
    T1["T1 domain: Network.Errors + proof settings"]
    T2["T2 domain: Network.Addresses parser"]
    T3["T3 domain: Stream interface"]
    T4["T4 infra: Linux socket calls + errno map"]
    T5["T5 infra: Linux epoll calls"]
    T6["T6 tests: loopback peer + fd counter"]
    T7["T7 infra: Network.Polls"]
    T8["T8 infra: connection open/abandon"]
    T9["T9 infra: connection state machine"]
    T10["T10 infra: Stream on connection"]
    T11["T11 app: Manager Initialize + Connect"]
    T12["T12 app: Process_Events"]
    T13["T13 app: Shutdown"]
    T14["T14 tests: example client + AC-15"]
    T15["T15 tests: refused + reset scenarios"]
    T16["T16 tests: close scenarios"]
    T17["T17 tests: leak + 1 MiB scenarios"]
    T18["T18 wiring: CI workflow"]
    T1 --> T4
    T2 --> T4
    T4 --> T5
    T5 --> T7
    T4 --> T8
    T6 --> T8
    T7 --> T9
    T8 --> T9
    T3 --> T10
    T9 --> T10
    T1 --> T11
    T2 --> T11
    T7 --> T11
    T8 --> T11
    T10 --> T12
    T11 --> T12
    T12 --> T13
    T6 --> T14
    T13 --> T14
    T6 --> T15
    T13 --> T15
    T6 --> T16
    T13 --> T16
    T6 --> T17
    T13 --> T17
    T14 --> T18
    T15 --> T18
    T16 --> T18
    T17 --> T18
```

## Tasks

See [tracker.md](./tracker.md) for status. Machine contract: [tasks.json](../tasks.json).

| # | Task | Layer | Blocked by | DoD (short) |
|---|---|---|---|---|
| T1 | [Define Error kinds and their descriptions in Network.Errors and store the proof settings in network.gpr](./t01-define-error-kinds-and-proof-settings.md) | domain | — | `Test_Errors.Test_Description` passes in `alr -C testsuite/ run` |
| T2 | [Parse the "a.b.c.d:port" address text in Network.Addresses](./t02-parse-ipv4-address-text.md) | domain | — | `Network.Address_Tests` passes every row above in `alr -C testsuite/ run` |
| T3 | [Declare the Stream limited interface in Network.Streams](./t03-declare-stream-interface.md) | domain | — | `gnatprove` proves `Network.Streams` and `Stream_Usage_Proof` with 0 unproved checks and no flow warning |
| T4 | [Bind the socket calls with trusted contracts and map errno to Error kinds in Network.Linux](./t04-bind-socket-calls-and-map-errno.md) | infra | T1, T2 | `Network.Linux_Tests` passes in `alr -C testsuite/ run` |
| T5 | [Bind the epoll calls with trusted contracts in Network.Linux](./t05-bind-epoll-calls.md) | infra | T4 | the new `Network.Linux_Tests` cases pass in `alr -C testsuite/ run` |
| T6 | [Build the loopback test peer and the open-descriptor counter in the testsuite](./t06-build-loopback-test-peer.md) | tests | — | the peer and counter self-tests pass in `alr -C testsuite/ run` |
| T7 | [Wrap the epoll set in Network.Polls: create, register, wait with a timeout, close](./t07-wrap-epoll-set-in-polls.md) | infra | T5 | `Network.Poll_Tests` passes in `alr -C testsuite/ run` |
| T8 | [Open and abandon a non-blocking TCP connection in Network.Connections](./t08-open-and-abandon-connection.md) | infra | T4, T6 | `Network.Connection_Tests` open/abandon cases pass in `alr -C testsuite/ run`, with the descriptor count unchanged |
| T9 | [Turn kernel edges into readiness and pending events per connection, in end-event order](./t09-connection-state-machine.md) | infra | T7, T8 | the state-machine cases of `Network.Connection_Tests` pass in `alr -C testsuite/ run`, descriptor count unchanged |
| T10 | [Implement Stream on the connection: read, write and the three close operations](./t10-implement-stream-on-connection.md) | infra | T3, T9 | the Stream cases of `Network.Connection_Tests` pass in `alr -C testsuite/ run` |
| T11 | [Declare the Listener interface and the Manager with Initialize and Connect, plus the proof instantiation](./t11-manager-initialize-and-connect.md) | app | T1, T2, T7, T8 | `Test_Managers` Initialize/Connect cases pass in `alr -C testsuite/ run` |
| T12 | [Implement Process_Events: one bounded wait, then deliver pending events one callback at a time](./t12-process-events-delivery-loop.md) | app | T10, T11 | the AC-01, AC-11, AC-16, AC-17 cases of `Test_Managers` pass in `alr -C testsuite/ run` |
| T13 | [Implement Shutdown: end every connection, free every Listener, close the epoll set](./t13-manager-shutdown.md) | app | T12 | the AC-18 case of `Test_Managers` passes in `alr -C testsuite/ run`, descriptor count equal before `Initialize` and after `Shutdown` |
| T14 | [Write the example client proved at Silver and the connect-write-read-close scenario on loopback](./t14-example-client-and-end-to-end-scenario.md) | tests | T6, T13 | `gnatprove` over `Example_Clients` reports 0 unproved checks and no flow warning; `grep -n "exception" testsuite/src/example_clients.ad?` finds no handler |
| T15 | [Add loopback scenarios for a refused connect and a peer reset](./t15-refused-and-reset-scenarios.md) | tests | T6, T13 | `Test_Refused` and `Test_Reset` pass in `alr -C testsuite/ run`, 20 consecutive runs locally |
| T16 | [Add loopback scenarios for graceful close and the three close operations](./t16-close-operation-scenarios.md) | tests | T6, T13 | the four `Test_Closes` cases pass in `alr -C testsuite/ run`, 20 consecutive runs locally |
| T17 | [Add the 1000-cycle descriptor-leak scenario and the 1 MiB partial-write scenario](./t17-descriptor-leak-and-large-payload-scenarios.md) | tests | T6, T13 | `Test_Large_Payload` and `Test_No_Leak` pass in `alr -C testsuite/ run` |
| T18 | [Add the GitHub Actions workflow: build, proofs, analysis scans, testsuite and 100 end-to-end runs](./t18-ci-workflow.md) | wiring | T14, T15, T16, T17 | the workflow passes on a pushed branch, with `gnatprove.out` attached and the version in the log |

## Risks / Hard rules

- **N1 Proof completeness:** 0 unproved checks at Silver in every non-generic unit and in `Network.Proof_Instantiation`; no proof-justification annotations; no flow-analysis errors or warnings (spec §6).
- **N2 Trusted boundary:** only the body of `Network.Linux` is `SPARK_Mode => Off`; every trusted contract lives in its specification and allows every failure its manual page lists (spec §6, AC-14; ADR-0003).
- **Global state:** `Global => null` on Listener primitives and kernel calls; no library-level variables; the Context is the only global path (sad.md §8).
- **Containers:** one bounded slot array, no `Ada.Containers`, no Indefinite containers, no `sparklib` in v1 (spec §1; sad.md §1 override).
- **Categorization:** `Network`, `Network.Errors`, `Network.Streams` are `Pure`; every other unit is `Preelaborate`; `Manager` has `Preelaborable_Initialization` (contracts/public-api.md §2).
- **AGENTS.md:** Ada 2022; no `null;` exception handlers; no extra subtype conversions; no abbreviations; `gnatformat`.
- **Known risk (sad.md §11):** Linux may accept a whole 1 MiB on loopback; if T17 cannot observe a partial write, stop and change the spec, do not weaken the test.
- **Known risk (sad.md §11):** gnatprove FSF 16.2 fails on tagged records with components declared inside a generic, so keep them outside `Network.Generic_Managers`.
- **Shared file:** every test task adds its line to `testsuite/src/testsuite.adb` (kept out of `files_hint` so test tasks still run in parallel); on merge, keep every entry.
