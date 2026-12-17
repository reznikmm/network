---
status: Draft
owner: "QA"
reviewers: ["Implementing engineer", "Tech Lead"]
updated_at: "2026-12-17"
feature_size: "M"
---

# Test plan — split-stream-listener

Verify that server admission, connection diagnostics and protocol events reach
the correct listeners throughout setup, half-close and shutdown. Use the
[acceptance criteria](spec.md#5-acceptance-criteria), [runtime flows](sad.md)
and [ownership model](data-model.md) as the oracle.

## Levels

| Level | Scope |
|---|---|
| contract | Compile minimal consumers and inspect public declarations. |
| integration | Exercise the Manager against temporary loopback peers and controlled socket faults. |
| e2e | Drive client and server lifecycles through public entry points. |
| load | Repeat concurrent lifecycles and check every event trace. |

## AC coverage

| AC | Test name | Level | Expected outcome |
|---|---|---|---|
| AC-01 | Compile a protocol in isolation | contract | Can_Read, Can_Write, Input_Closed, Output_Closed and Closed suffice without connection callbacks or transport types. Only directional closures take a Boolean Error. Closed takes only the listener and Context. |
| AC-02 | Fail one direction and close the other cleanly | integration | Try each failed direction first and last. Only its flag is true. Its sole diagnostic preserves kind and system code after socket release. A saved copy survives disconnection. |
| AC-03 | Reset both open directions together | integration | Each direction reports the same original kind and code exactly once and closes with a true flag. |
| AC-03 | End directions with distinct failures | integration | Each direction reports its own kind and code exactly once and closes with a true flag. |
| AC-04 | Interleave failed and healthy peers | integration | Only the affected connection listener gets diagnostics. Neither protocol sees transport details. Both healthy flags are false. |
| AC-04 | Reuse a failed peer's slot | integration | A fresh healthy pair inherits no diagnostic or failure flag. |
| AC-05 | Reject invalid input at startup | integration | Connect returns an error. The caller retains the identical listener and releases it. No callback occurs even after dispatch. |
| AC-06 | Establish an outgoing stream | e2e | Registration clears the caller's reference. Connected runs once with both directions open and returns a fresh non-null stream listener before any stream event. |
| AC-06 | Refuse an attempt after registration | integration | The caller's reference is null. Only Rejected runs once with the full original error. No stream exists. The Manager releases the listener once after return. |
| AC-06a | Cancel several pending attempts | e2e | Each receives only one Rejected with the cancellation diagnostic from §1 and no stream. Each listener is released after its callback returns. |
| AC-07 | Admit two simultaneous peers | e2e | Accepted runs once per peer with matching address, port and Context and returns a distinct non-null connection listener. Its first event is Connected, once with both directions open. It returns a fresh non-null stream listener before stream events. No Rejected occurs. |
| AC-07a | Fail socket acceptance | integration | Only the server receives Accept_Failed with the original kind and code. |
| AC-07a | Fail registration after acceptance | integration | Only the server receives Accept_Failed with the registration cause and code. |
| AC-07a | Exhaust connection capacity | integration | Only the server receives Accept_Failed with the capacity diagnostic. Admission resumes when a slot becomes available. |
| AC-08 | Finish both directions in either order | e2e | Each closes once. Closed runs once as the final stream event. After it returns, Disconnected runs once as the final connection event. Both listeners survive its return, then the Manager releases the stream listener followed by the connection listener, once each. |
| AC-08a | Transfer bytes after either half-close | e2e | Observe the first closure while holding the other direction open. No Can_Read follows Input_Closed and no Can_Write follows Output_Closed. The remaining direction signals readiness and transfers the expected bytes before either final event. |
| AC-08b | Shut down a fully open connection | e2e | Both directions close cleanly with false flags and no diagnostic. AC-08 completes before Shutdown returns. |
| AC-08b | Shut down after a directional failure | e2e | Pending failures retain their causes and flags. Delivered events never repeat. Only still-open directions close cleanly. All remaining callbacks and releases finish before return. |
| AC-09 | Compile each independent role | contract | No role inherits another. Accepted and Accept_Failed suffice for the server. Connected, Rejected, Input_Failed, Output_Failed and Disconnected suffice for connections. AC-01 suffices for streams. |
| AC-09 | Omit each required callback in turn | contract | Each of the twelve concrete implementations fails to compile for the missing callback. |
| AC-09 | Supply the wrong listener role | contract | Reject stream-only listeners at Connect and as the result of Accepted. Reject a connection-only result from Connected. Check each misuse separately. |
| AC-10 | Inspect the public transport surface | contract | Neither Last_Error nor Current_Error is exposed. No standalone Failed or Stopped callback exists. |
| AC-10 | Build and exercise migrated consumers | e2e | Inventory affected consumers at 2e71885. Both examples build and the complete suite passes using the new interfaces without adapters. |

## Edge cases / error paths

- For every failure, trace entry and return. Input_Failed must return before
  Input_Closed and Output_Failed before Output_Closed for the corresponding
  failure. Allow either order across directions.
- For each AC-07a case, assert no Accepted or connection event for the failed
  attempt, remove the fault and admit a new peer on the same server.
- Run AC-08 through AC-08b for outgoing and accepted connections. Include
  queued readiness at half-close and failures both pending and already reported.
- Combine AC-06a and AC-08b with a listening server. Set a stop flag in Context
  during a callback and verify that processing returns without automatic
  shutdown. Call Shutdown outside dispatch. Before it returns, all pending
  attempts must resolve, all registrations and listeners must be released
  and the Manager must be closed.

## Test data

Create a fresh Manager, Context, temporary loopback endpoints and unique
listener identities per case. Record callback entry, return, direction,
flags, copied causes, open directions and finalization in Context. Compare
with an independent ledger of peer actions and injected faults. Use a real
peer reset for shared failure and controlled distinct causes for separate
failures. Force a failure after successful registration to cover deferred
refusal independently of immediate startup errors.

Use bounded waits and report the peer, expected event and trace on timeout.
On success or failure, clear injected faults, shut down any live Manager
outside callbacks, release caller-owned listeners, close peers and check
that live listener and descriptor counts return to baseline.

## NFR validation (load)

The following rates and durations set the test workload. The acceptance
thresholds come from [§6](spec.md#6-non-functional-requirements).

| Scenario | Workload | Pass condition |
|---|---|---|
| Diagnostic isolation | Start 1 failed and healthy pair per second for 60 seconds. Rotate AC-02 through AC-04, including socket release and slot reuse. | 0 stale or misattributed causes. Every flag, kind and code matches the ledger. |
| Callback serialization | Start 1 mixed shutdown scenario per second for 60 seconds with multiple established and pending connections per Manager. | Peak active callback count per Manager is at most 1 across dispatch and shutdown. Final depth is 0. |

Require all 60 iterations of each scenario to complete. Report incomplete
runs separately from threshold violations.

### Static proof

Run one complete Silver analysis per revision under identical settings
on 2e71885 and the candidate. Compare individual runtime checks in changed
units, matching moved declarations. Require 0 newly unproved checks.
Incomplete analysis blocks release. Request rate and duration do not
apply to this static comparison.

## CI placement

- On every pull request, run contract and integration checks, build examples
  and run the existing suite including its end-to-end cases.
- Schedule repeated load scenarios and rerun them before release. Before
  merge, complete the proof comparison and review diagnostic isolation and
  listener ownership against recorded traces.
