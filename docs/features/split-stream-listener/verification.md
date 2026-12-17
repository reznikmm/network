# Listener split verification

## Candidate 3a4a2ae

Silver passed on the independent listener interfaces. The original report for
`ecababc` below records the earlier inheritance blocker and its evidence.

### Proof comparison

Both revisions were exported from Git into separate clean directories. Each
used the development profile, `alr build` and `alr exec -- gnatprove -P network.gpr`
with GNATprove FSF 16.2.0 and `-j0 --level=0 --checks-as-errors=on --warnings=error`.

| Revision | Run-time checks proved | Total proved | Unproved |
|---|---:|---:|---:|
| 2e71885 | 242 | 468 | 0 |
| 3a4a2ae | 262 | 491 | 0 |

Neither run had unresolved findings. The comparison includes the stream
primitives moved into Generic_Listeners and the manager instantiated in
Network.Proof_Instantiation. The extra checks comprise 20 run-time checks,
two non-aliasing checks and one functional contract. The loop unrolling
messages in the manager instance are informational. Neither revision needed
a justification or a suppressed check. The transport now implements
Network.Streams.Stream directly. Independent listener interfaces remove
both unsupported derivations.

### Ownership and security review

- AC-01, AC-09 and AC-10 cover Protocol, Complete, the README migration,
  Simple_Clients, the TCP echo server, Example_Clients, Server_Scenarios,
  Test_Managers, Test_Closes, Test_Failures and Test_Stress. The manager proof
  instance uses the same listener generic. The private Linux errno helper
  remains internal. No stream or connection exposes a diagnostic query.
- AC-02 through AC-04 use the error returned by Take_Event in the current
  slot. Deliver calls only its connection owner with that value, then passes
  the flag to its stream owner. There is no callback-scoped lookup state.
  Clean, shared and distinct causes were checked in both directions, including
  after descriptor release, disconnection and slot reuse. In the two-peer
  reset test only the reset peer received diagnostics.
- AC-05 through AC-07a cover registration rollback, retained access identity,
  transfer, refusal, two pending cancellations, admission faults, overload
  and recovery. Accepted sees the loopback address and the client port after
  registration. Connected returns a separate stream owner. Rejection creates
  no stream. Callbacks must return normally and transfer fresh objects.
- AC-08 through AC-08b cover both half-close orders and both origins.
  Shutdown runs outside dispatch. Process_Events drains callback-generated
  events before returning, so the pending failure test exercises Finish
  directly on a watched connection. The public shutdown test checks a
  delivered failure and the remaining clean closures. Closed precedes
  Disconnected. Release clears the slot and frees the stream owner before
  the connection owner. Controlled markers check this order per pair.

### Build and runtime checks

| Check | Result |
|---|---|
| Library, TCP client and TCP echo server | Built with Alire |
| Proof annotation audit | Passed for 23 files |
| Runtime suite | 62 of 62 passed with assertions, real Linux loopback sockets and fault injection |
| Compilation harness | Protocol, Complete and the extracted README procedure compiled. Twelve missing overrides and three incompatible roles failed at the marked lines. |

Docker was unavailable. The local socket tests ran directly on Linux.
No Docker integration run is claimed.

### Load validation

A temporary export of the candidate used the same library with a reduced
test driver. It ran Test_Mixed_Shutdown, Test_Server_Recovery,
Test_Diagnostic_Orders and Test_Reset in that order. Only the temporary
driver and the mixed shutdown fixture were changed. The fixture used five
slots for a server, two established connections to separate sink peers
and two pending attempts. It exercised both server registration orders.
A new process started once per second for 60 seconds.

All 60 runs passed all four cases. None was incomplete. No cause was stale
or attributed to the healthy peer. Mixed shutdown recorded peak depth one
and final depth zero, with two closures, two rejections and five connection
or server releases per registration order. The stream lifetime markers
checked release order separately.

### Additional proof runs

After the example builds selected the release profile for the library,
the default prover timed out on the manager default initial condition in
Network.Proof_Instantiation. A retry with `--timeout=5` proved all 491 checks.
The default command then passed in the same workspace with proof results
available for reuse. The clean development comparison above used the project
defaults on both sides.

The README proof for Example_Clients and Stream_Usage_Proof passed with
806 checks after the library proof completed. In the TCP client, the first
failure is saved in the connection callbacks. Output_Closed has no work
left and no longer asserts a cross-callback condition outside its contract.
The client proof timed out on the End_Slot postcondition at the default
time limit. The following run proved all 751 checks without changing the
project settings or adding proof exemptions.

```sh
cd examples/tcp_client
alr exec -- gnatprove -P tcp_client.gpr -u simple_clients.adb --timeout=5
```

## Historical verification at ecababc

The following report describes the superseded interface design.

The runtime and compilation gates passed at `ecababc`. **Silver is blocked.**
Keep the feature out of release until the proof gate succeeds.

### Proof comparison

Both checkouts used GNATprove FSF 16.2.0, the development profile,
`alr build` and `alr exec -- gnatprove -P network.gpr`. The project selects
`-j0 --level=0 --checks-as-errors=on --warnings=error`.

| Revision | Result |
|---|---|
| `2e71885` | All 468 checks proved. There were no unresolved checks to carry forward. |
| `ecababc` | Flow analysis stopped on unsupported interface inheritance. The number of new unproved runtime checks is unknown. |

The primary diagnostic is `interface derived from other interfaces is not yet supported`.
It affects two declarations.

- `source/network-tcp.ads:14` adds the TCP interface between the original
  general stream and the concrete connection. The diagnostics on Connection
  and its operations follow from that declaration.
- `source/network-generic_managers.ads:28` extends the five operations moved
  to Generic_Listeners with Connected and Rejected. The manager instance
  moved from `network-proof_instantiation.ads:19` to line 22 after adding
  the shared listener instance. The same issue prevents checking dispatch
  and the two ownership boundaries in that instance.

The README proof commands for the testsuite client and Simple_Clients
also failed on inherited interfaces. The compiler accepted all three projects.
No assumptions, proof exclusions or warning suppressions were added.

A local experiment with abstract record extensions broke slot assignment
and the use of Old on limited connections. A copyable TCP base changed the
public contract and still left termination of Last_Error and both directional
callback preconditions unproved. Neither experiment is in the patch.
Retaining the accepted API requires prover support. A change to that API
would require reconsidering ADR-0001 and ADR-0002.

### Checks and security review

| Evidence | Outcome |
|---|---|
| `alr build` and `scripts/check-proof-annotations.sh` | Build passed and 25 units passed the annotation scan. |
| `testsuite/compile/check.sh` | Protocol extension, complete client and factory, README procedure and diagnostic probe passed. Both stream-only uses and each missing setup callback failed at the expected line. |
| `alr -C testsuite/ run` | 62 of 62 passed with assertions enabled, including Linux loopback and stress tests. Docker was unavailable. No Docker integration result is claimed. |
| `alr -C examples/tcp_client build` and `alr -C examples/tcp_echo_server build` | Both passed. |

The baseline inventory covered Proof_Instantiation, Simple_Clients, both
example applications, Example_Clients, Server_Scenarios, Test_Managers,
Test_Closes, Test_Failures and Test_Stress. Each uses the new contract.
No legacy manager listener alias remains.

- **Ownership (AC-05 through AC-08).** Connect moves the typed access
  value only after registration. An invalid address preserved its identity
  for caller deallocation. Refusal and pending cancellation each led to
  Rejected before finalization. Cancellation carried Other with code zero.
  Admit requests a fresh handler after registration. Two simultaneous peers
  received distinct identities and finished separately. The mixed shutdown
  and two-peer tests recorded peak depth one and final depth zero.
- **Isolation (AC-02 through AC-04).** Deliver publishes the selected cause
  on the connection after Take_Event and clears it on normal callback return.
  The snapshot is separate from socket state. Four injected orders exercised
  both views, clean flags and saved copies after release. Real resets produced
  identical kind and code for both ends. A live control, fresh connection,
  unrelated stream and reused slot exposed no stale cause. No borrowed stream
  reference is retained. Callbacks must return normally as specified.
- **Half-close (AC-08a).** Both accepted and outgoing sides sent a 16 MiB
  payload after input ended. The other side read after output ended. Both
  sides reached Closed once and the live handler count returned to zero.
- **Role separation (AC-01, AC-09, AC-10).** The protocol fixture imports
  only Streams and Generic_Listeners. Both ownership boundaries require
  Connection_Listener_Access. The query checks membership before conversion.
