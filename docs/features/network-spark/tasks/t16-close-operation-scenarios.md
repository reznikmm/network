---
id: T16
title: "Add loopback scenarios for graceful close and the three close operations"
layer: "tests"
deps: ["T6", "T13"]
blocks: ["T18"]
acs: ["AC-08", "AC-08a"]
files_hint: ["testsuite/src/test_closes.ads", "testsuite/src/test_closes.adb"]
owner: "Max Reznik"
estimate: "M"
context_budget: "S"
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

# T16 — Add loopback scenarios for graceful close and the three close operations

## Place in the sequence

- **Blocked by:** T6 — loopback peer, T13 — Shutdown · **Blocks:** T18 — CI workflow · **Wave:** 9 (parallel with T14, T15, T17).
- **Lane:** own lane.

## Why (user story)

> **As an** Application developer
> **I want** a separate end event for each direction of a Stream (input closed, output closed) and one common closed event once both directions are closed, including when the peer ends or resets the connection
> **So that** I can react to a half-closed connection, resources are released, no readiness event arrives for a direction after it is closed, and no event at all arrives after closed
>
> — `spec.md §4, US-03, verbatim` · full text: [spec.md](../spec.md)

This task checks the close paths end to end through the public API.

## Inlined context

> Close input […] discards nothing: the input direction stays open, data received before or after the call stays readable, and the first zero-byte read after the call sets pending input closed; after the callback that called close input returns with no input closed pending, the library sets pending can read itself […] Close output […] does not discard input still being read. Close calls both and discards unread data, with input closed and output closed and no further can read.
>
> — `sad.md §8, Close operations, abridged` · full text: [sad.md](../sad.md)

**Fallback:** insufficient or contradicted by the code → read the named file in full
([spec.md](../spec.md) · [sad.md](../sad.md) flow 5 · [ADR-0007](../adr/0007-shut-down-reading-on-close-input-and-deliver-can-read-until-a-read-returns-zero.md)). Do not guess.

## Data delta

No DB changes.

## API contract

Internal — no API surface (uses the public API).

## Acceptance criteria

### AC-08 — happy path (graceful close)

> **Given** a connected Stream whose peer has ended its output, and the Listener has received input closed
> **When** the Application developer closes the output direction
> **Then** the Listener receives output closed and then closed, and no open descriptor or Manager registration remains for that connection
>
> — `spec.md §5, AC-08, verbatim` · full text: [spec.md](../spec.md)

### AC-08a — happy path (close operations)

> **Given** a connected Stream
> **When** the Application developer calls one of the three close operations — close input, close output, or close (both directions)
> **Then** the operation returns at once without waiting for the peer, and after the running callback returns: for close output the Listener receives output closed; for close input, the input direction stays open until input closed is delivered: data the library has received stays readable, including data that arrives after the call, and reads work as in AC-05, also inside the callback that called close input (can read may come again without new data, as in AC-05), except that the first read returning zero bytes ends the input: input closed without error follows instead of a later can read; if the callback that called close input returns before a read returned zero bytes, the Listener receives can read after that callback, even when no new data has arrived, so that a read can end the input; if the connection fails first, input closed carries the Error kind as in AC-05 and AC-07; data that arrives after the call may still be read before input closed, and the Listener calls close to stop at once; a Listener that, after close input, neither reads until a read returns zero nor calls close may never receive closed for that connection, which is then released only by Shutdown (AC-18); a close output while input is still being read does not discard it; for close, unread data is discarded and the Listener receives input closed and output closed without any further can read; once both directions are closed, closed follows as in AC-06, whether or not the peer has ended its output
>
> — `spec.md §5, AC-08a, verbatim` · full text: [spec.md](../spec.md)

## Checklist

- [ ] `Test_Closes.Test_Graceful` (AC-08): peer ends output; on input closed the Listener closes output; assert output closed then closed, descriptor count back — `testsuite/src/test_closes.ads/.adb`
- [ ] `Test_Close_Input`: close input in can read and return without reading → can read arrives, read until zero → input closed without error; data sent by the peer after the call is still read
- [ ] `Test_Close_Output`: close output while the peer is still sending → output closed, input still read to the end
- [ ] `Test_Close`: close with unread data → input closed and output closed without error, no further can read, then closed
- [ ] Register all in `testsuite/src/testsuite.adb`

## Edge cases

| Case | Behaviour |
|---|---|
| close input then neither read nor close | no closed until `Shutdown`, which then delivers the end events and closed |
| close on an already closed direction | changes nothing |

## Definition of Done

- [ ] the four `Test_Closes` cases pass in `alr -C testsuite/ run`, 20 consecutive runs locally
- [ ] no `null;` exception handler; `gnatformat` leaves no diff
