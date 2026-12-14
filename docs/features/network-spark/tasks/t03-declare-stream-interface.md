---
id: T3
title: "Declare the Stream limited interface in Network.Streams"
layer: "domain"
deps: []
blocks: ["T10"]
acs: ["AC-04", "AC-05"]
files_hint: ["source/network-streams.ads", "testsuite/src/stream_usage_proof.ads", "testsuite/src/stream_usage_proof.adb"]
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

# T3 — Declare the Stream limited interface in Network.Streams

## Place in the sequence

- **Blocked by:** — · **Blocks:** T10 — Implement Stream on the connection · **Wave:** 1 (a new interface with no implementer yet, so it compiles green alone).
- **Lane:** own lane.

## Why (user story)

> **As an** Application developer
> **I want** to write and read through a Stream when my Listener is told it is ready, accepting partial writes and reads, where a readiness event comes at least once per transition to ready and may also come when nothing is ready (a read or write after it then returns zero bytes), and my Listener reads until a read returns zero bytes
> **So that** I can move payloads larger than one call without polling
>
> — `spec.md §4, US-02, verbatim` · full text: [spec.md](../spec.md)

This task fixes the contracts a Listener proves against: byte count only, and closed state stable during a callback.

## Inlined context

> **Chosen:** Option 1. A decorator Listener that holds the inner Listener and an in-memory stream by value, reads raw bytes from the real `Stream'Class`, and calls the inner Listener with its own stream proved on a sketch (11 of 11 checks, 2026-12-11).
>
> — `adr/0002, Decision outcome, abridged` · full text: [ADR-0002](../adr/0002-pass-streams-to-listeners-as-a-class-wide-interface.md)

The full specification to write (`Pure`, `with Ada.Streams`, `use type Ada.Streams.Stream_Element_Offset`) is §4 of the contract: `Is_Input_Closed`, `Is_Output_Closed`, `Read` (`Data : in out`), `Write`, `Close_Input`, `Close_Output`, `Close`, each `is abstract` with `Global => null`. Copy it verbatim from [public-api.md §4](../contracts/public-api.md); the contracts that matter:

> `Read`: `Pre'Class => not Self.Is_Input_Closed and then Data'First > Ada.Streams.Stream_Element_Offset'First`, `Post'Class => (Last <= Data'Last and then (Last >= Data'First or else Last + 1 = Data'First)) and not Self.Is_Input_Closed and Self.Is_Output_Closed = Self.Is_Output_Closed'Old`
> `Write`: the mirror image (output not closed; input closed state unchanged).
> `Close_Input`: `Post'Class => Self.Is_Input_Closed = Self.Is_Input_Closed'Old and Self.Is_Output_Closed = Self.Is_Output_Closed'Old`
> `Close_Output`: `Post'Class => Self.Is_Output_Closed and Self.Is_Input_Closed = Self.Is_Input_Closed'Old`
> `Close`: `Post'Class => Self.Is_Input_Closed and Self.Is_Output_Closed`
>
> - **`Data` of `Read` is `in out`**, not `out`: SPARK requires an `out` array to be fully initialised on return, while a read fills only `Data'First .. Last`.
> - **`Post'Class` is written without `Data'First - 1`**: a class-wide postcondition must be well-defined without its `Pre'Class` (an overriding may weaken the precondition), and the subtraction cannot be proved free of overflow there.
>
> — `contracts/public-api.md §4, Network.Streams code + Rules, abridged` · full text: [public-api.md](../contracts/public-api.md)

> A `Can_Read` that reads until zero bytes keeps `not Stream.Is_Input_Closed` as a loop invariant, which `Read`'s `Post'Class` re-establishes on every iteration; the same loop works after `Close_Input` in the same callback, whose `Post'Class` keeps the input open.
>
> — `contracts/public-api.md §9, last paragraph, verbatim` · full text: [public-api.md](../contracts/public-api.md)

> **Hard rule:** `Pre'Class` / `Post'Class` on dispatching primitives; Silver level with no proof-justification annotations and no flow-analysis errors or warnings
>
> — `sad.md §8, Proof conventions, abridged` · full text: [sad.md](../sad.md)

**Fallback:** insufficient or contradicted by the code → read the named file in full
([public-api.md](../contracts/public-api.md) · [sad.md](../sad.md) · [adr/](../adr/)). Do not guess.

## Data delta

No DB changes.

## API contract

- Public unit `Network.Streams` (`Pure`): `type Stream is limited interface` and the seven abstract primitives of `contracts/public-api.md §4`, verbatim.

— `contracts/public-api.md §4, Network.Streams, abridged` · full text: [public-api.md](../contracts/public-api.md)

## Acceptance criteria

The interface encodes the "byte count only, zero is ambiguous" half of these ACs; the behaviour behind it is T10.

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

## Checklist

- [ ] Write `Network.Streams` verbatim from `contracts/public-api.md §4` — `source/network-streams.ads`
- [ ] Add a proof-only testsuite unit `Stream_Usage_Proof` with SPARK procedures on `Stream'Class`: read until zero bytes (loop invariant `not Stream.Is_Input_Closed`), the same after `Close_Input`, and write after a check of `Is_Output_Closed` — `testsuite/src/stream_usage_proof.ads/.adb`
- [ ] Prove both with `gnatprove`

## Edge cases

| Case | Behaviour |
|---|---|
| `Data'First = Stream_Element_Offset'First` | excluded by `Pre'Class` (no `Last` for zero bytes would exist) |
| `Data` empty (`Data'Last < Data'First`) | excluded by `Pre'Class` (`Data'Length > 0`, owner decision at implement, 2026-12-12) |
| a close operation on an already closed direction | allowed; `Post'Class` still holds |

## Definition of Done

- [ ] `gnatprove` proves `Network.Streams` and `Stream_Usage_Proof` with 0 unproved checks and no flow warning
- [ ] `alr build` and `alr -C testsuite/ build` clean; `gnatformat` leaves no diff
- [ ] every Hard Rule inlined above still holds
