---
id: T8
title: "Open and abandon a non-blocking TCP connection in Network.Connections"
layer: "infra"
deps: ["T4", "T6"]
blocks: ["T9", "T11"]
acs: ["AC-02b", "AC-03"]
files_hint: ["source/network-connections.ads", "source/network-connections.adb", "testsuite/src/network-connection_tests.ads", "testsuite/src/network-connection_tests.adb"]
owner: "Max Reznik"
estimate: "S"
context_budget: "M"
status: "done"
step: "COMMIT"
---

<!-- The governing rule of this file: **inline the slice the task actually needs, name where it came
from, and keep the link as the fallback for when the slice turns out not to be enough.** A task is
self-contained: it carries its own context instead of sending the executing agent off to reconstruct it.

Every inlined chunk ends with a one-line **provenance signature**:
`<file> §<section>, <identifier>, verbatim|abridged` — e.g. `spec.md §5, AC-02, verbatim`,
`data-model.md §Entities, table order, abridged`. Never «see the spec».

**Inline budget.** Exactly what THIS task needs: only its own acceptance criteria, only the
data-model fields and endpoints it touches. Cut a long chunk to the essential, mark it `abridged`,
and link the full text. `context_budget` in the frontmatter carries the measured number, and an `L`
either gets split or gets its `# justified:` reason on that line — the `tasks` skill checks both.

**Divergence risk.** An inline is a snapshot taken at breakdown time; upstream can move after it.
The source always wins — which is exactly why every chunk carries a signature pointing at where the
truth lives.

**To the executing agent:** work from what is inlined here. If a slice is insufficient, ambiguous,
or contradicts the code in front of you, open the named file for the full text and follow that.
Do not invent the missing part. -->

# T8 — Open and abandon a non-blocking TCP connection in Network.Connections

## Place in the sequence

- **Blocked by:** T4 — socket calls, T6 — loopback peer · **Blocks:** T9 — connection state machine, T11 — Manager Connect · **Wave:** 3.
- **Lane:** shares `source/network-connections.ads/.adb` and `testsuite/src/network-connection_tests.*` with T9 and T10 — serialized (T8 → T9 → T10).

## Why (user story)

> **As an** Application developer
> **I want** to start an outgoing connection to a textual numeric IPv4 address and port and learn the outcome (connected or rejected) as an event on my Listener
> **So that** Connect returns without waiting for the connection to complete or be rejected, and no call raises an exception
>
> — `spec.md §4, US-01, verbatim` · full text: [spec.md](../spec.md)

This task delivers the socket-and-connect step of Connect, including every failure the kernel reports at once.

## Inlined context

> else the kernel has no free descriptor: Connections->>Linux: non-blocking socket; Linux-->>Connections: failure with its code; Connections-->>Managers: resources exhausted with the code
> else the kernel reports the connect failure at once: Connections->>Linux: non-blocking socket and connect; Linux-->>Connections: refused or unreachable with its code; Connections->>Linux: close the descriptor; Connections-->>Managers: Error kind and code
> else the epoll watch limit is reached: […] Managers->>Connections: abandon the connection; Connections->>Linux: close the descriptor
>
> — `sad.md §6, flow 3 branches 3–5, abridged` · full text: [sad.md](../sad.md)

> Connections->>Linux: non-blocking socket and connect; Linux-->>Connections: connect in progress; Note: on a failure reported at once the socket is closed, no slot is taken, Connect returns the Error kind and the caller keeps the Listener
>
> — `sad.md §6, flow 1 steps 7–9, abridged` · full text: [sad.md](../sad.md)

> Connect returns at once […] "resources exhausted" (a full slot table with code 0, or the kernel's code), or the Error kind of a connect failure the kernel reports at once; in every such case the caller keeps the Listener, the socket (if one was created) is closed and no slot is taken
>
> — `sad.md §8, Error handling, abridged` · full text: [sad.md](../sad.md)

> `network-connections.ads/.adb` — TCP stream implementation and per-connection state machine: readiness and pending-event flags, end-event order
>
> — `sad.md §5, folder tree, abridged (layout condensed)` · full text: [sad.md](../sad.md)

> **Hard rule (N3):** after 1000 connect/close cycles on loopback, the process's open-descriptor count equals the count before the cycles
>
> — `spec.md §6, N3, abridged` · full text: [spec.md](../spec.md)

**Fallback:** insufficient or contradicted by the code → read the named file in full
([sad.md](../sad.md) · [public-api.md](../contracts/public-api.md)). Do not guess.

## Data delta

No DB changes.

## API contract

Internal — no API surface (`private package Network.Connections`). Type design for this task: a `Connection` record (descriptor + state `Connecting`, …) that T10 later turns into an implementation of `Network.Streams.Stream`.

## Acceptance criteria

### AC-02b — error (no free resources)

> **Given** the Manager has no free slot for a new connection, or the operating system has no free descriptor
> **When** the Application developer calls Connect with a valid address
> **Then** Connect returns the Error kind "resources exhausted" at once (with the operating-system error code when the operating system reported it), the Listener is not handed to the Manager, and the Listener receives no event; besides "invalid address" and "resources exhausted", Connect itself returns only the Error kind of a connect failure the operating system reports at once (for example "unreachable" when there is no route), with the same effect: the Listener stays with the Application developer and receives no event; every connect failure the operating system reports later arrives as rejected
>
> — `spec.md §5, AC-02b, verbatim` · full text: [spec.md](../spec.md)

### AC-03 — error

> **Given** nothing is listening on a loopback port
> **When** the Application developer calls Connect with that address and lets the Manager process events
> **Then** exactly one of two outcomes happens, depending on when the operating system reports the refusal: either Connect itself returns the Error kind "refused" with the operating-system error code, and the Listener is not handed to the Manager and receives no event; or the Listener receives rejected exactly once with the Error kind "refused" and the operating-system error code, and receives neither connected nor a Stream; rejected is the terminal event of that connection (no closed follows it), and the Manager releases the Listener after the rejected callback returns
>
> — `spec.md §5, AC-03, verbatim` · full text: [spec.md](../spec.md)

This task covers the "at once" outcomes at the connection level; the slot check is T11, the later `rejected` is T9.

## Checklist

- [ ] `Open (Address, Connection, Error)`: socket (failure → mapped kind with code, typically `Resources_Exhausted`), non-blocking, `connect`; `EINPROGRESS` or immediate success → state `Connecting`; any other failure → close the descriptor, return the mapped kind with code — `source/network-connections.ads/.adb`
- [ ] `Abandon (Connection)`: close the descriptor, leave the connection with no descriptor — same files
- [ ] Postconditions: with an error no descriptor is held; without error the state is `Connecting`
- [ ] Tests (public testsuite child, body `with`s `Network.Connections`): open to the T6 peer → no error; open to a closed loopback port → no error (in progress) or `Refused` with code; open then abandon; descriptor count unchanged after each — `testsuite/src/network-connection_tests.ads/.adb`

## Edge cases

| Case | Behaviour |
|---|---|
| `connect` returns 0 at once on loopback | treated as in progress; the output edge (T9) confirms it |
| `ECONNREFUSED` at once | `Refused` with code, descriptor closed |
| `ENETUNREACH` at once | `Unreachable` with code, descriptor closed |
| `socket` fails with `EMFILE`/`ENFILE` | `Resources_Exhausted` with code, nothing to close |

## Definition of Done

- [ ] `Network.Connection_Tests` open/abandon cases pass in `alr -C testsuite/ run`, with the descriptor count unchanged
- [ ] `gnatprove` proves `Network.Connections` with 0 unproved checks and no flow warning
- [ ] every Hard Rule inlined above still holds; `alr build` clean; `gnatformat` leaves no diff
