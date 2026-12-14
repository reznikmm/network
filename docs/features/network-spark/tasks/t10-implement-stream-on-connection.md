---
id: T10
title: "Implement Stream on the connection: read, write and the three close operations"
layer: "infra"
deps: ["T3", "T9"]
blocks: ["T12"]
acs: ["AC-04", "AC-05", "AC-08a"]
files_hint: ["source/network-connections.ads", "source/network-connections.adb", "testsuite/src/network-connection_tests.ads", "testsuite/src/network-connection_tests.adb"]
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

# T10 — Implement Stream on the connection: read, write and the three close operations

## Place in the sequence

- **Blocked by:** T3 — Stream interface, T9 — connection state machine · **Blocks:** T12 — Process_Events · **Wave:** 6.
- **Lane:** shares `source/network-connections.*` and `testsuite/src/network-connection_tests.*` with T8 and T9 — serialized (last of the three).

## Why (user story)

> **As an** Application developer
> **I want** to write and read through a Stream when my Listener is told it is ready, accepting partial writes and reads, where a readiness event comes at least once per transition to ready and may also come when nothing is ready (a read or write after it then returns zero bytes), and my Listener reads until a read returns zero bytes
> **So that** I can move payloads larger than one call without polling
>
> — `spec.md §4, US-02, verbatim` · full text: [spec.md](../spec.md)

This task delivers the operations a Listener calls inside a callback; they only change slot state and set flags.

## Inlined context

> `Network.Connections` keeps the cause in the slot: "try again" clears the readiness flag of that direction; end of input sets a pending input closed without error; a failure (for example a reset) is kept with its operating-system code and sets pending end events that carry its Error kind. After close input, any zero-byte read sets a pending input closed: without error, or with the Error kind for a failure (ADR-0007).
>
> — `sad.md §6, flow 2 rule, abridged` · full text: [sad.md](../sad.md)

> Close input calls `shutdown` for reading and marks the slot "input close requested"; it discards nothing: the input direction stays open, data received before or after the call stays readable, and the first zero-byte read after the call sets pending input closed; after the callback that called close input returns with no input closed pending, the library sets pending can read itself, without a kernel call, so that a read can end the input. Close output calls `shutdown` for writing and does not discard input still being read. Close calls both and discards unread data, with input closed and output closed and no further can read.
>
> — `sad.md §8, Close operations, abridged` · full text: [sad.md](../sad.md)

> Sockets are non-blocking; `send` uses `MSG_NOSIGNAL`, so a write to a reset connection returns `EPIPE` instead of raising `SIGPIPE`
>
> — `sad.md §8, Kernel I/O calls, verbatim` · full text: [sad.md](../sad.md)

> `Read` and `Write` never change the closed state of either direction […] `Close_Input` changes no closed state: `Is_Input_Closed` stays false until the Manager delivers `Input_Closed` (ADR-0007). […] Calling a close operation on an already closed direction is allowed and changes nothing.
>
> — `contracts/public-api.md §4, Rules, abridged` · full text: [public-api.md](../contracts/public-api.md)

> **Hard rule:** A hostile peer sends an endless stream of data: the library never buffers more than the array the Application developer passes to a read, so memory use stays bounded.
>
> — `spec.md §6.1, Abuse cases, verbatim` · full text: [spec.md](../spec.md)

**Fallback:** insufficient or contradicted by the code → read the named file in full
([sad.md](../sad.md) · [public-api.md](../contracts/public-api.md) · [ADR-0007](../adr/0007-shut-down-reading-on-close-input-and-deliver-can-read-until-a-read-returns-zero.md)). Do not guess.

## Data delta

No DB changes.

## API contract

- `Network.Connections.Connection` becomes `new Network.Streams.Stream with …` and overrides all seven primitives with the `Pre'Class`/`Post'Class` of `contracts/public-api.md §4` (T3 holds them).
- Add `After_Callback (Connection)`: if close input was requested and no input closed is pending, set pending can read (ADR-0007); T12 calls it after every callback.

— `contracts/public-api.md §4, Network.Streams, abridged` · full text: [public-api.md](../contracts/public-api.md)

## Acceptance criteria

### AC-04 — happy path (partial write)

> **Given** a connected Stream whose peer is not reading yet, and a payload larger than the operating system accepts at once
> **When** the Application developer writes the payload from the Listener's can write callback
> **Then** at least one write accepts fewer bytes than given or none (the scenario fails if this never happens, so the socket buffers are set small enough), each write returns at once without waiting for more room and reports only the number of bytes accepted (possibly fewer than given, possibly zero); zero means one of: no room for now, output closed, or a failed connection, and the write itself does not say which; if the output has ended or failed, output closed follows, carrying the Error kind and operating-system code for a failure; otherwise the Listener receives can write again at least once after more bytes can be accepted; can write may also come when no bytes can be accepted, and a write then returns zero; after the peer reads, every byte has arrived in the order written
>
> — `spec.md §5, AC-04, verbatim` · full text: [spec.md](../spec.md)

### AC-05 — error (read outcomes)

> **Given** a connected Stream whose peer has sent data
> **When** the Listener, on can read, reads until a read returns zero bytes
> **Then** every read returns at once with the data already available, without waiting for more, and reports only the number of bytes read; zero bytes means one of: no data for now, end of input, or a failed connection, and the read itself does not say which; if the input has ended or failed, input closed follows (carrying the Error kind and operating-system code for a failure, or no error for a graceful end); otherwise the next arrival of data triggers can read again at least once; can read may also come when no data is available, and a read then returns zero bytes without ending the input
>
> — `spec.md §5, AC-05, verbatim` · full text: [spec.md](../spec.md)

### AC-08a — happy path (close operations)

> **Given** a connected Stream
> **When** the Application developer calls one of the three close operations — close input, close output, or close (both directions)
> **Then** the operation returns at once without waiting for the peer, and after the running callback returns: for close output the Listener receives output closed; for close input, the input direction stays open until input closed is delivered: data the library has received stays readable, including data that arrives after the call, and reads work as in AC-05, also inside the callback that called close input (can read may come again without new data, as in AC-05), except that the first read returning zero bytes ends the input: input closed without error follows instead of a later can read; if the callback that called close input returns before a read returned zero bytes, the Listener receives can read after that callback, even when no new data has arrived, so that a read can end the input; if the connection fails first, input closed carries the Error kind as in AC-05 and AC-07; data that arrives after the call may still be read before input closed, and the Listener calls close to stop at once; a Listener that, after close input, neither reads until a read returns zero nor calls close may never receive closed for that connection, which is then released only by Shutdown (AC-18); a close output while input is still being read does not discard it; for close, unread data is discarded and the Listener receives input closed and output closed without any further can read; once both directions are closed, closed follows as in AC-06, whether or not the peer has ended its output
>
> — `spec.md §5, AC-08a, verbatim` · full text: [spec.md](../spec.md)

## Checklist

- [ ] Derive `Connection` from `Network.Streams.Stream`; `Is_Input_Closed`/`Is_Output_Closed` read the closed flags of T9 — `source/network-connections.ads`
- [ ] `Read`: `recv` into `Data`; > 0 bytes → `Last`; 0 → pending input closed (no error); `EAGAIN` → clear input readiness; failure → keep it, set both pending end events; after close input requested, every zero-byte read sets pending input closed — `source/network-connections.adb`
- [ ] `Write`: `send` with `MSG_NOSIGNAL`; partial count; `EAGAIN` → clear output readiness; failure (`EPIPE`, `ECONNRESET`) → keep it, set pending end events
- [ ] `Close_Input` (`shutdown` read, mark requested), `Close_Output` (`shutdown` write, closed flag + pending output closed), `Close` (both, discard unread data, both pending, cancel pending can read); `After_Callback`
- [ ] Tests driving a connected connection against the T6 peer: partial write to the slow reader, read until zero then input closed due, close input then read until zero → input closed without error, close → both end events and no can read, write after reset → zero bytes and output closed with `Reset` — `testsuite/src/network-connection_tests.adb`

## Edge cases

| Case | Behaviour |
|---|---|
| `Read` with nothing available | zero bytes, readiness cleared, no end event |
| `Read`/`Write` during a callback after a reset | zero bytes; `Is_*_Closed` unchanged until the Manager marks them |
| close input, callback returns without a zero-byte read | `After_Callback` sets pending can read |
| close input then the peer resets | input closed carries `Reset` with code |
| `Close_Output` while input still readable | input not discarded |

## Definition of Done

- [ ] the Stream cases of `Network.Connection_Tests` pass in `alr -C testsuite/ run`
- [ ] `gnatprove` proves `Network.Connections` (every overriding meets the class-wide contracts) with 0 unproved checks
- [ ] every Hard Rule inlined above still holds; `alr build` clean; `gnatformat` leaves no diff
