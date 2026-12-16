---
status: Draft
owner: "QA"
reviewers: ["Implementing engineer", "Tech Lead", "Security Lead"]
updated_at: "2026-12-16"
feature_size: "M"
---

# Test plan — network-server

Verify that one Manager can listen, admit peers, exchange bytes and recover capacity while preserving the existing client contract. Follow [spec §§5–6](spec.md), the [runtime sequences](sad.md#6-runtime-view) and the [ownership model](data-model.md).

## Levels

Use unit tests for parsing, integration tests for socket and Manager state, contract tests for observable callback and ownership rules, e2e tests for complete application flows and load tests for repeated or large transfers. AC-17 checks the Silver contract statically through two reports, outside runtime execution.

## AC coverage

| AC | Test name | Level | Expected outcome |
|---|---|---|---|
| AC-01 | Start listening before any peer exists | integration | Listen returns successfully without a client. The Manager takes ownership and clears the caller’s reference. |
| AC-02 | Enforce numeric endpoint grammar | unit | Only four decimal octets and a valid decimal port pass the [client grammar](../network-spark/spec.md). |
| AC-02 | Reject malformed input immediately | integration | Listen reports an invalid address with a zero system code before any setup call. |
| AC-03 | Bind an exclusively held endpoint | integration | Report the address conflict with the original system code. |
| AC-04 | Roll back each failed Listen | integration | For malformed input, full capacity and every setup failure, preserve caller ownership, invoke no callback and leave slot and descriptor counts unchanged. |
| AC-05 | Keep two listening registrations active | integration | Two free slots hold two independent servers. A third valid endpoint fails for lack of capacity. Both originals continue handling arrivals. |
| AC-06 | Route each peer to its own factory | contract | After registration the matching factory receives the peer’s actual IPv4 address, port and application Context once and supplies a fresh non-null Listener. |
| AC-07 | Observe the first incoming event | contract | Connected arrives first with input and output open. |
| AC-08 | Exercise half-close from either end | e2e | Apply the outgoing stream rules to both roles. Check readiness, partial byte counts, independent directions, one end event per direction, no readiness after closure and one final Closed. |
| AC-09 | Refuse an arrival at capacity | integration | Close the excess socket before notifying only its server of exhaustion with a zero system code. Skip the factory and keep listening. |
| AC-10 | Surface a real acceptance failure | integration | Only the matching server receives the failure with its original system code. No factory runs. Admit a peer after the fault clears. |
| AC-11 | Connect through the same Manager | e2e | With three slots, one event loop drives both Listeners and each receives bytes sent by the other. |
| AC-12 | Serialize callbacks across registrations | contract | With simultaneous work, callback depth never exceeds one across factories, failures, stream events and shutdown. |
| AC-13 | Check access through the former owner | contract | While the Manager owns the server, the previous owning reference remains empty and provides no access. |
| AC-14 | Release mixed registrations and restart | integration | Shutdown closes every socket and the poll set, releases each owned object once and allows the same Manager to initialize and listen again. |
| AC-15 | Echo a nonempty request through half-close | e2e | Send known bytes and finish output. Receive exactly those bytes in order and observe clean closure at both ends. |
| AC-16 | Replay every original client scenario | e2e | Compare the run list with the pre-change inventory. Every scenario runs and passes its unchanged expectations. |
| AC-17 | Check both Silver reports | contract | The library and echo server example each report zero unproved runtime checks. |

## Edge cases / error paths

| Criterion | Exercise | Expected observation |
|---|---|---|
| AC-02 | Parse octets 0 and 255 and ports 1 and 65535. Reject hostnames, missing fields, octet 256, ports 0 and 65536, leading zeros and whitespace. | Boundary values parse. Invalid inputs fail before socket creation even when capacity is exhausted. |
| AC-04 | Fail socket creation, binding, listening and poll registration separately. | Preserve the first failure and its system code. Reuse the retained object and the same capacity after removing the fault. |
| AC-06 | Queue multiple peers on each of two listening sockets. | Each ready socket gets one attempt per wait. Subsequent waits admit the remaining peers without another arrival. |
| AC-07 | Complete an existing connection in the same wait as an arrival with all slots occupied. | The old terminal callback returns before slot reuse. The new Listener receives no stale readiness. |
| AC-08 | Reset one peer while another transfers data. | Only the reset connection fails. The survivor completes its exchange. |
| AC-09 | Release a slot after refusing an excess peer. | A fresh peer completes echo through the original listening socket. |
| AC-10 | Attempt acceptance on an empty queue. | No callback runs and the next arrival succeeds. |
| AC-10 | Fail registration after acceptance. | Close the descriptor exactly once before reporting the original registration failure. Skip the factory. |
| AC-10 | Repeat actual acceptance failures alongside a ready connection. | Limit attempts to one per ready socket per wait. The connection still makes progress. |
| AC-14 | Shut down with a queued arrival, a pending outgoing connection and established peers. | No wait or admission occurs. Pending rejection and established terminal events precede release of their respective Listeners. Allow either release order between server and child objects. |

## Test data

- Give each test a fresh Manager, application Context, distinct server identities and a new Listener per admission. Use real loopback sockets. Obtain an unused nonzero port for Listen and keep an exclusive holder open for AC-03. Compare factory arguments with the peer’s local endpoint in memory.
- Track callback entry and exit, descriptor ownership, releases and live objects by registration. Record a listening-only baseline with all temporary peers closed. Run resource failures in isolated processes. For example, exhaust available descriptors after queuing a peer, restore capacity and retry. Verify failure ordering at the callback boundary.
- Use bounded waits and report the scenario, phase and counts on timeout. After each test, including failures, stop peers, shut down any open Manager, release caller-owned objects and compare against the pre-test baseline. Restore any changed limits.
- Review library output and persistence for payloads and peer addresses. Fail on any disclosure. Confirm that admission alone grants no application privileges.

## NFR validation (load)

Run each workload as fast as the previous operation permits. Measure elapsed time over the specified work and record completed operations or bytes per second. The specification sets completion and correctness targets without a minimum throughput.

| Requirement | Pace and duration | Pass condition |
|---|---|---|
| N3 | Run one incoming connection at a time for 1,000 cycles, alternating orderly closes and resets. | After the last close, descriptor growth is zero with the same listening socket active. |
| N4 | Stream one deterministic 16 MiB request until both ends close. Drain replies concurrently and retain unsent tails. | Compare every byte and the total length. Zero missing, extra, reordered or changed bytes. |
| N5 | Run AC-15 sequentially 100 times with independent fixtures. | Record 100 consecutive successes with no retries masking failures. |
| N7 | Run 100 consecutive cycles on one listening registration. Fill capacity, trigger AC-09, release a connection, echo through a fresh peer and close all connections. | Every recovery succeeds. Descriptor and live Listener counts match the listening-only baseline after each cycle. |

### Static verification

- **N1** Run a full Silver pass for the library and example, including all non-generic units and dedicated generic proof instantiations. Require zero unproved checks, flow errors and flow warnings. Inspect sources and settings for suppressed warnings and proof justifications. Reject either.
- **N2** Compare the complete binding and exclusion inventory with the documented Trusted contracts. Require 100% coverage. Only operating system call bindings may be excluded. Verify that Manager and polling logic remain in scope.
- **N6** Time one full library proof with project settings on the maintainer’s machine. Require at most 10 minutes of wall time. Record example time separately.

## CI placement

Run unit, callback contract, integration and client regression checks on each pull request, including one shared echo exchange. Schedule the full e2e and load suites and repeat them before release. Before merge, compare first integrated and final evidence for every criterion and requirement, including both Silver reports and the required security review, as specified in [T14](tasks/verification.md).
