# Network server verification

Run on 2026-12-16 in the Linux workspace with Alire 2.1.1 and GNATprove
FSF 16.2.0. The baseline at `1e7c7ee` passed 54 tests. The first integrated
run after T13 and the final run each passed 60 of 60. Comparing the original
test registrations to the final pass list found all 54 original names.
Loopback and fault tests ran locally. No Docker service was required or run.

## Acceptance evidence

Both integrated runs passed the following checks. The final run additionally
counted closes at failed registration and factory calls per server.

| Criteria | Evidence | Observed outcome |
|---|---|---|
| AC-01, AC-13 | Test_Listen | Successful registration clears the owning reference before any peer arrives. |
| AC-02 | Address_Tests, Test_Listen | The shared parser rejects malformed endpoints. Port zero wins over capacity and returns code zero. |
| AC-03, AC-04 | Test_Listen, Linux_Tests | Exclusive bind returns 98. Injected socket, listen and registration failures retain 24. References and descriptor counts survive each failure. |
| AC-05, AC-06 | Test_Server_Failures, Test_Admission | Two queued peers per endpoint reach their respective factories over two waits. The reported loopback address and source port match the connecting socket. |
| AC-07 | Test_Admission, Connection_Tests | The old Closed callback finishes before the new factory runs. Connected arrives with both directions open and no stale write event. |
| AC-08, AC-11, AC-15 | Test_Shared_Echo | Three slots drive both ends. Each side gets one clean input end, output end and terminal callback. Both byte counts and payloads match. |
| AC-09 | Test_Server_Recovery | At notification only the two client sockets and the admitted socket remain above the listening baseline. The excess peer reads EOF and the factory count stays unchanged. |
| AC-10 | Test_Server_Failures | Real accept4 and epoll_ctl calls with invalid descriptors return EBADF. The final run also injects EMFILE on acceptance and observes exactly one close on failed adoption. Subsequent peers succeed. |
| AC-12, AC-14 | Test_Mixed_Shutdown, Test_Admission, Test_Shared_Echo | No nested callbacks. Both slot orders release three owned objects, deliver the required end events and allow reinitialization. |
| AC-16 | Testsuite registration comparison | All 54 original scenarios pass. |
| AC-17 | Separate reports below | No unproved runtime checks in either target. |

## Quality targets

| Target | First integrated run | Final run |
|---|---|---|
| N1 Silver | 468 library and 730 example project checks proved | Same totals, zero flow warnings, errors, justifications or unproved checks |
| N2 Trusted boundary | Linux body only | Same exclusion. Annotation scan includes the server example and both proved client units |
| N3 Descriptor lifetime | Zero growth over 1,000 cycles | Same baseline after every cycle, alternating clean EOF and reset |
| N4 Large payload | 16 MiB matched | All bytes compared in both directions while sending and draining |
| N5 Stability | 100/100 exchanges | 100/100 exchanges |
| N6 Full proof wall time | Library 8 s, example 16 s | Library 9 s, example 17 s on this host, below the 600 s library budget |
| N7 Recovery | 100/100 cycles | 100/100 fresh eight-byte echoes after overload, zero live handlers and baseline descriptors each time |

The first full proof measurement followed the integrated tests. Both timing
runs used forced analysis. The library report covers 11 units including
Network.Proof_Instantiation, with 242 runtime checks. The example report
covers 12 units including dependencies, with 398 runtime checks. The example
total includes library work. The earlier incremental example-only pass
proved 262 checks. The separate testsuite client proof passed 289 checks. Inspect each project's
`.obj/development/gnatprove/gnatprove.out` after running the following commands.

```sh
alr build
alr -C testsuite run
scripts/check-proof-annotations.sh
alr exec -- gnatprove -P network.gpr --level=0 -f
cd examples/tcp_echo_server
alr build
python3 smoke.py
alr exec -- gnatprove -P tcp_echo_server.gpr -u tcp_echo_server.adb --level=1 -f
```

The standalone smoke test sends 131,328 binary bytes, shuts down writing,
compares the reply through EOF and checks that the process remains active.
It requires a free loopback port 8080.

## Trusted boundary and security review

Reviewed the implementation, contracts and error paths against the
[public API](contracts/public-api.md). The only excluded library body is
[Network.Linux](../../../source/network-linux.adb). Its
[specification](../../../source/network-linux.ads) documents the assumptions
for all 15 trusted operations.

| Operations | Assumption checked |
|---|---|
| Open_Socket, Bind, Listen, Accept_Peer, Connect | Linux IPv4 ABI, network byte order, nonblocking and close-on-exec flags, errno capture before cleanup |
| Get_Pending_Error, Receive, Send, Shutdown | SO_ERROR, byte bounds, would-block handling, send without SIGPIPE and independent stream directions |
| Create_Poll, Add_Watch, Remove_Watch, Wait | Packed epoll event layout, slot key, bounded count, level input for listeners and edge readiness for streams |
| Close, Close_Socket | Descriptor invalidation, explicit watch removal on release, bounded drain for data sockets and no retry of close |

The existing compiler warning pair around System.OS_Constants covers GNAT
portability diagnostics. No GNATprove suppression, assumption or proof
justification was added. The generic Manager is checked via concrete
instantiations. The C fault wrappers are linked only into the testsuite.

Peer metadata and bytes stay in memory. The library neither logs nor persists
them. The example binds only to loopback. The kernel supplies the peer
endpoint, which provides no authentication. A zero peer port is rejected and
the descriptor closed. The factory runs only after a successful watch.
Capacity checks bound live sockets, and a single accept per ready socket
bounds admission work in one wait. Persistent kernel failures can wake
successive waits immediately. Applications must provision listener storage,
return a fresh non-null owner, keep callbacks bounded and handle failures.
The example limits pending output to 16 KiB per client and stops on a
kernel admission error. The review found no outstanding implementation
blocker. Independent review remains a separate stage.
