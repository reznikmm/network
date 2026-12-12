---
id: T7
title: "Wrap the epoll set in Network.Polls: create, register, wait with a timeout, close"
layer: "infra"
deps: ["T5"]
blocks: ["T9", "T11"]
acs: ["AC-17"]
files_hint: ["source/network-polls.ads", "source/network-polls.adb", "testsuite/src/network-poll_tests.ads", "testsuite/src/network-poll_tests.adb"]
owner: "Max Reznik"
estimate: "M"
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

# T7 — Wrap the epoll set in Network.Polls: create, register, wait with a timeout, close

## Place in the sequence

- **Blocked by:** T5 — epoll calls · **Blocks:** T9 — connection state machine (consumes edge events), T11 — Manager Initialize and Connect · **Wave:** 4.
- **Lane:** own lane.

## Why (user story)

> **As an** Application developer
> **I want** to write and read through a Stream when my Listener is told it is ready, accepting partial writes and reads, where a readiness event comes at least once per transition to ready and may also come when nothing is ready (a read or write after it then returns zero bytes), and my Listener reads until a read returns zero bytes
> **So that** I can move payloads larger than one call without polling
>
> — `spec.md §4, US-02, verbatim` · full text: [spec.md](../spec.md)

This task delivers the one bounded wait per `Process_Events` call and the edge events per slot.

## Inlined context

> `network-polls.ads/.adb` — epoll set: register, wait, edge events per slot (ADR-0004)
> Dependencies point downward: generic Manager → TCP stream and polling → trusted kernel binding
>
> — `sad.md §5, folder tree + style paragraph, abridged` · full text: [sad.md](../sad.md)

> `Process_Events (Manager, Context, Timeout)` with `Timeout : Duration` and a precondition `Timeout in 0.0 .. Maximum_Timeout`; if any slot already has pending events the wait uses a zero timeout; one `epoll_wait` per call (a failed wait, in practice `EINTR` after a signal, counts as a wait with no kernel events, so the call may return before `Timeout`)
>
> — `sad.md §8, Event processing, abridged` · full text: [sad.md](../sad.md)

> Polls->>Linux: epoll create — alt the kernel creates the epoll set: Polls-->>Managers: no error — else the kernel refuses (descriptor limit of the process or the system, or no memory): Linux-->>Polls: failure with its code; Polls-->>Managers: Error kind of the code, resources exhausted for those codes
>
> — `sad.md §6, flow 8 steps 2–9, abridged` · full text: [sad.md](../sad.md)

> else the epoll watch limit is reached: Polls->>Linux: epoll add; Linux-->>Polls: failure with its code; Polls-->>Managers: resources exhausted with the code
>
> — `sad.md §6, flow 3 last branch, abridged` · full text: [sad.md](../sad.md)

> `EBADF`, `EINVAL` and `EFAULT` would mean a library bug: the `epoll` descriptor is valid while `Is_Open`, the event count is `Capacity`, and the buffer is the library's own. Any failed wait is treated as a wait that returned no kernel events
>
> — `contracts/public-api.md §5, Rules «Process_Events and a failing epoll_wait», abridged` · full text: [public-api.md](../contracts/public-api.md)

> **Hard rule:** all Manager and polling logic is analysed
>
> — `spec.md §6, N2, abridged` · full text: [spec.md](../spec.md)

> **Hard rule:** Memory: Manager memory is fixed by its capacity; the library declares no library-level variables
>
> — `sad.md §8, Memory bounds + Global state, abridged` · full text: [sad.md](../sad.md)

**Fallback:** insufficient or contradicted by the code → read the named file in full
([sad.md](../sad.md) · [public-api.md](../contracts/public-api.md) · [ADR-0004](../adr/0004-deliver-edge-triggered-readiness-through-pending-flags-per-slot.md)). Do not guess.

## Data delta

No DB changes.

## API contract

Internal — no API surface (`private package Network.Polls`, `Preelaborate`, `SPARK_Mode`).

## Acceptance criteria

### AC-17 — happy path (event processing)

> **Given** an Application developer has a Manager with open connections
> **When** the Application developer calls the Manager's event processing with a timeout
> **Then** the call waits for operating-system events no longer than the timeout (a zero timeout means it does not wait), delivers every event available, including events caused by operations inside callbacks, and returns; Listener callbacks are called only inside event processing or Shutdown (AC-18), never inside Connect, a read, a write or a close operation
>
> — `spec.md §5, AC-17, verbatim` · full text: [spec.md](../spec.md)

This task covers "waits no longer than the timeout (zero means it does not wait)"; delivery is T12.

## Checklist

- [ ] `Network.Polls`: a poll-set type (closed / open with its descriptor), `Create (Set, Error)`, `Register (Set, Descriptor, Slot, Error)`, `Remove (Set, Descriptor)`, `Wait (Set, Timeout : Duration, Events : in out Event_Array, Count : out Natural)` converting `Timeout` to milliseconds without overflow (rounding up so a positive timeout below 1 ms still waits), `Close (Set)`; every failure of `Wait` yields `Count = 0`; edge events carry slot index, input, output, error and hang-up flags — `source/network-polls.ads/.adb`
- [ ] Tests (public testsuite child, body `with`s `Network.Polls`): create/close leaves the descriptor count unchanged; `Wait` with 0.0 returns at once; `Wait` with 0.2 and no events returns after ≥ 0.2 s; a loopback connection reports an output edge for its slot — `testsuite/src/network-poll_tests.ads/.adb`

## Edge cases

| Case | Behaviour |
|---|---|
| `Timeout = 0.0` | `epoll_wait` with 0 ms: no wait |
| `Timeout = Maximum_Timeout` (2 147 483.647 s) | 2 147 483 647 ms, no overflow |
| `Create` refused (`EMFILE`, `ENFILE`, `ENOMEM`) | error with the kernel's code, kind `Resources_Exhausted`; no descriptor stays open |
| `Register` hits the watch limit (`ENOSPC`) | `Resources_Exhausted` with the code |
| `Wait` fails (`EINTR`, or any other code) | zero events, no error output |

## Definition of Done

- [ ] `Network.Poll_Tests` passes in `alr -C testsuite/ run`
- [ ] `gnatprove` proves `Network.Polls` with 0 unproved checks and no flow warning
- [ ] every Hard Rule inlined above still holds; `alr build` clean; `gnatformat` leaves no diff
