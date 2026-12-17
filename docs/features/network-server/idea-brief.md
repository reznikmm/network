---
status: Draft
owner: "Max Reznik"
updated_at: "2026-12-13"
depth: "medium"
---

# Idea brief — network-server

## 1. Raw idea

> давай спробуємо зробити серверну частину по аналогії з клієнтською, яку ми щойно зробили?

## 2. Problem

- `network` v1 (feature `network-spark`, branch `topic/spark`) can only open outgoing TCP IPv4
  connections. An application cannot accept incoming connections, so it cannot be a server
  (source-verified: `docs/features/network-spark/idea-brief.md` §5 lists "TCP listen/accept
  (server side)" as out of scope for v1; `source/network-generic_managers.ads` has `Connect` and
  no listen/accept operation).
- Desired outcome: the same SPARK, Silver-proved, event-driven library also accepts incoming TCP
  IPv4 connections. Accepted connections are handled the same way as outgoing ones: errors are
  values, and events go to `Listener` callbacks with a `Stream` (owner-reported intent, "by analogy
  with the client part").
- Observable result the owner asked for: an echo server example next to `examples/tcp_client`,
  proved at Silver like the client example (owner decision, 2026-12-13).

## 3. Users

- Now: the owner, continuing the SPARK experiment of `network-spark`. The API may change freely
  (owner-reported, 2026-12-13).
- Library users who already write client `Listener`s; for them a server connection should look
  the same as a client one, so the same Listener code can serve both (owner intent: same Manager,
  same events, same `Stream`).
- No downstream project or external user was named.

## 4. Why now

No external trigger or deadline. The client part (`network-spark`) is finished and shipped on
`topic/spark` (changelog, two review rounds), so the server is the next step of the same
experiment (owner-reported, 2026-12-13; changelog source-verified at `topic/spark` 49ba85c).

## 5. Out of scope

Excluded from the first server version (owner decision, 2026-12-13; may come later):

- Listening on port 0 and asking which port the operating system chose.
- Stopping one listening socket without shutting down the whole Manager. A listening socket lives
  until `Shutdown`.
- An application-level choice to refuse an incoming connection (by peer address, by a limit).
- Everything `network-spark` already excludes: IPv6, platforms other than Linux and poll
  mechanisms other than epoll, Gold-level proofs, API stability, publishing to Alire.

Owner-required constraints (confirmed 2026-12-13):

- Server support is added to the existing `Manager` (`Network.Generic_Managers`), not to a
  separate server manager. Client and server connections share one poll set and one slot array,
  and accepted connections deliver the same `Listener` events and the same `Stream` as outgoing
  ones.
- For every accepted connection, a server-side listener (a new interface, primitives with
  `Global => null`, the same generic `Context`) is called back and allocates a new `Listener`.
  It returns that `Listener` as an owning `Listener_Access`, and the Manager moves it into a slot,
  just as `Connect` does (ADR-0001 of `network-spark`).
- Everything `network-spark` already requires still applies: the whole library is in SPARK at
  Silver, errors are values, there are no `sparklib` containers in v1, and the `AGENTS.md` rules
  hold.
- Work happens on branch `topic/server`, created from `topic/spark`. The client brief moved to
  `docs/features/network-spark/idea-brief.md`.

## 6. Risks

The weakest consequential assumption is that accepted connections fit the client's slot and
event model without changing it. A listening socket is a new kind of slot entry with its own
events: no `Stream`, and possibly repeated accept failures. Edge-triggered epoll (ADR-0004) also
means every pending connection has to be accepted until the call would block. If this does not
fit the current state machine, the client's public contract may change (for example the slot
predicate or `Process_Events`). This is easy to reverse: it is an experiment with no external
users.

Other risks:

- The closed set of Error kinds (`network-spark` spec AC-09) has no kind for "address in use".
  A `Listen` on a busy port would report "other" with the code, unless the set grows, and growing
  it changes the published contract of `network-spark`.
- A slot is shared by client connections, server connections and possibly the listening socket.
  When the slot array is full, the library has to do something with an incoming connection that
  the application cannot refuse in v1, and this policy is not defined yet.
- The factory callback can return `null`. Unless a contract forbids it, `null` becomes a hidden
  way to refuse a connection, and the owner has excluded refusing from v1.
- gnatprove does not model a failed allocation. `new` in the application's factory can still raise
  `Storage_Error`. This is application code, as in the client, where the application also
  allocates its Listener, so the library's Silver claim does not change.
- Without port 0, tests listen on a port found by the testsuite's `Unused_Port` (bind to 0, read
  the port, close). Another process can take that port before `Listen`. The client tests already
  accept this race.

Evidence ledger:

| Claim / question | Class | Source / origin | Finding / limit |
|---|---|---|---|
| v1 has no server side | source-verified | `topic/spark` 49ba85c: `docs/idea-brief.md` §5, `source/network-generic_managers.ads` | Only `Connect`; no listen/accept |
| The Manager owns Listeners by moving them into a bounded slot array | source-verified | `topic/spark` 49ba85c: `docs/features/network-spark/sad.md` §4 item 1, ADR-0001 | Listener types cannot hold owning access components |
| A `Global => null` dispatching callback can allocate a Listener with `new` and return it through `out Listener_Access` | source-verified | gnatprove FSF 16.2, `--level=1`, scratch sketch with a generic formal Context, 2026-12-13: "all checks proved (6 checks)" | Sketch only, not run against the real `Generic_Managers` |
| Error kinds are a closed set without "address in use" | source-verified | `topic/spark` 49ba85c: `docs/features/network-spark/spec.md` AC-09 | Mapping EADDRINUSE is a specify/design choice |
| The testsuite can find a free loopback port | source-verified | `topic/spark` 49ba85c: `testsuite/src/loopback_peers.adb` `Unused_Port` | Port can be taken between the probe and `Listen` |
| The server is wanted as a continuation of the experiment, with no deadline | owner-reported | interview, 2026-12-13 | — |

The critique was done inline by the interviewer, not by an independent reviewer. The change is an
experiment that is easy to reverse and has no external users.

## 7. Recommendation

Direction (owner-accepted, 2026-12-13): add a TCP IPv4 server side to the existing
`Network.Generic_Managers.Manager`. A `Listen`-like operation takes a numeric
`"a.b.c.d:port"` address (same text form as `Connect`) and a server-side listener. For each
incoming connection, the server-side listener allocates a new `Listener`, and the Manager moves it
into a slot. From then on the connection is the same as a client one: the same events, the same
`Stream`, the same close semantics, and errors as values. The whole library stays proved at Silver.

Intended result: gnatprove reports Silver for the library and for a new `examples/tcp_echo_server`
(name to be settled in specify). A testsuite scenario where the library's client connects to the
library's server through one Manager, exchanges data and closes, passes on loopback. The existing
client scenarios still pass.

Major tradeoff: the client and server share one Manager and one slot array. This keeps the API
small and lets one Listener type serve both directions. In return, the slot model and the
connection state machine must also cover listening sockets, and the client's internals change.

Rejected alternatives:

- A separate server Manager: a cleaner split, but it duplicates the public API and the event
  loop (owner chose the shared Manager).
- A pool of Listeners supplied in advance: no allocation inside callbacks, but the application
  has to guess how many connections it will need (owner chose the factory callback).
- No change: the library stays client-only, which does not continue the experiment.

Proposed next action: `specify network-server`. It should fix the policy for a full slot array,
the meaning of a `null` factory result, how the listening socket and accept failures are
reported, and whether "address in use" becomes a new Error kind.

Outcome: ready-for-specify

## 8. Open questions

| Question | Consequence | Blocking? | Verification action | Owner |
|---|---|---|---|---|
| What happens to an incoming connection when the slot array is full (accept and close at once, leave it in the backlog, ...)? | Observable behaviour under load; whether a peer sees a reset or a hang | Nonblocking for specify; must be an AC | Decide in specify, prove the chosen path in design | Max Reznik |
| Is a `null` result from the factory forbidden by contract, or does it mean "close this connection"? | Decides whether v1 refusal (excluded) slips in through the back door | Nonblocking | Decide in specify (`Post'Class` or AC) | Max Reznik |
| Does "address in use" become a new Error kind, or does it stay "other" with the code? | Changes the closed Error-kind set of `network-spark` AC-09 | Nonblocking | Decide in specify | Max Reznik |
| How are accept failures that happen later (for example "no free descriptor") reported, if at all? | The server-side listener's event set | Nonblocking | Decide in specify; check against epoll edge semantics in design | Max Reznik |
| Does the listening socket take a slot, and does it change the slot predicate or the connection state machine? | Size of the change to proved client internals | Nonblocking for specify; design question | Design sketch checked with gnatprove | unassigned |
