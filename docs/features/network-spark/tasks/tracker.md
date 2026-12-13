# Tracker — network-spark

> Status of every task in the epic. `implement` updates **Status** and **Step** after every
> subagent it runs (and commits them with the task), so this table shows where the run is right now.
> Status: `todo` · `in_progress` · `blocked` · `review` · `done`.
> Step: `SELECT` · `RED` · `GREEN` · `REFACTOR` · `GATE` · `REVIEW` · `COMMIT` (`—` before the task starts).
> A `blocked` row carries its reason in Step, e.g. `GATE — lint red after 3 retries`.

| # | Task | Layer | Owner | Estimate | Blocked by | Status | Step |
|---|---|---|---|---|---|---|---|
| T1 | Define Error kinds and their descriptions in Network.Errors and store the proof settings in network.gpr | domain | Max Reznik | S | — | done | COMMIT |
| T2 | Parse the "a.b.c.d:port" address text in Network.Addresses | domain | Max Reznik | S | — | done | COMMIT |
| T3 | Declare the Stream limited interface in Network.Streams | domain | Max Reznik | S | — | done | COMMIT |
| T4 | Bind the socket calls with trusted contracts and map errno to Error kinds in Network.Linux | infra | Max Reznik | M | T1, T2 | done | COMMIT |
| T5 | Bind the epoll calls with trusted contracts in Network.Linux | infra | Max Reznik | S | T4 | done | COMMIT |
| T6 | Build the loopback test peer and the open-descriptor counter in the testsuite | tests | Max Reznik | M | — | done | COMMIT |
| T7 | Wrap the epoll set in Network.Polls: create, register, wait with a timeout, close | infra | Max Reznik | M | T5 | done | COMMIT |
| T8 | Open and abandon a non-blocking TCP connection in Network.Connections | infra | Max Reznik | S | T4, T6 | done | COMMIT |
| T9 | Turn kernel edges into readiness and pending events per connection, in end-event order | infra | Max Reznik | M | T7, T8 | done | COMMIT |
| T10 | Implement Stream on the connection: read, write and the three close operations | infra | Max Reznik | M | T3, T9 | done | COMMIT |
| T11 | Declare the Listener interface and the Manager with Initialize and Connect, plus the proof instantiation | app | Max Reznik | M | T1, T2, T7, T8 | done | COMMIT |
| T12 | Implement Process_Events: one bounded wait, then deliver pending events one callback at a time | app | Max Reznik | M | T10, T11 | done | COMMIT |
| T13 | Implement Shutdown: end every connection, free every Listener, close the epoll set | app | Max Reznik | S | T12 | done | COMMIT |
| T14 | Write the example client proved at Silver and the connect-write-read-close scenario on loopback | tests | Max Reznik | M | T6, T13 | done | COMMIT |
| T15 | Add loopback scenarios for a refused connect and a peer reset | tests | Max Reznik | S | T6, T13 | done | COMMIT |
| T16 | Add loopback scenarios for graceful close and the three close operations | tests | Max Reznik | M | T6, T13 | done | COMMIT |
| T17 | Add the 1000-cycle descriptor-leak scenario and the 16 MiB partial-write scenario | tests | Max Reznik | M | T6, T13 | done | COMMIT |
| T18 | Add the GitHub Actions workflow: build, proofs, analysis scans, testsuite and 100 end-to-end runs | wiring | Max Reznik | M | T14, T15, T16, T17 | done | COMMIT |
| T19 | Fix a failed read after Close_Input and ENOTCONN from shutdown, drop the unused readiness flags | infra | Max Reznik | S | — | done | COMMIT |
| T20 | Open sockets close-on-exec, remove from epoll and drain before close, guard the epoll_event layout | infra | Max Reznik | M | T19 | done | COMMIT |
| T21 | Tighten the proof-annotation scan and pin the CI toolchain | wiring | Max Reznik | S | — | done | COMMIT |
| T22 | Test Close_Input against data sent after the call and make the echo peer tolerate a client reset | tests | Max Reznik | S | T19, T20 | done | COMMIT |
| T23 | Assert end events before Shutdown, same-call delivery, reset on write and tighter leak checks | tests | Max Reznik | M | T20 | done | COMMIT |
| T24 | Sync sad.md and T17 with the 16 MiB upload of N4 and with the release behaviour | docs | Max Reznik | S | T20 | done | COMMIT |
| T25 | Make the SPARK_Mode check pipefail-safe, cover the proved clients and reject any pragma Warnings (Off | wiring | Max Reznik | S | — | done | COMMIT |
| T26 | Check Close drains on the peer side, correct the reset-on-write comment, fix fcntl convention and redundant conversions | tests | Max Reznik | M | — | done | COMMIT |
| T27 | Record the CI pins in sad.md, drop the readiness flag from public-api.md, quote the current N4 in T17, correct the x86-64 guard comment | docs | Max Reznik | S | — | in_progress | GREEN |

**Total:** 27 tasks (T19–T24: review 2026-12-12 follow-up; T25–T27: review 2026-12-13 follow-up), ~20 person-days (S = ½ day, M = 1 day).
