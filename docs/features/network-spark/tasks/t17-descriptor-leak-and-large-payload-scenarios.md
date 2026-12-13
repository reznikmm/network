---
id: T17
title: "Add the 1000-cycle descriptor-leak scenario and the 16 MiB partial-write scenario"
layer: "tests"
deps: ["T6", "T13"]
blocks: ["T18"]
acs: ["AC-04"]
files_hint: ["testsuite/src/test_stress.ads", "testsuite/src/test_stress.adb"]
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

# T17 — Add the 1000-cycle descriptor-leak scenario and the 16 MiB partial-write scenario

## Place in the sequence

- **Blocked by:** T6 — loopback peer, T13 — Shutdown · **Blocks:** T18 — CI workflow · **Wave:** 9 (parallel with T14, T15, T16).
- **Lane:** own lane.

## Why (user story)

> **As an** Application developer
> **I want** to write and read through a Stream when my Listener is told it is ready, accepting partial writes and reads, where a readiness event comes at least once per transition to ready and may also come when nothing is ready (a read or write after it then returns zero bytes), and my Listener reads until a read returns zero bytes
> **So that** I can move payloads larger than one call without polling
>
> — `spec.md §4, US-02, verbatim` · full text: [spec.md](../spec.md)

This task proves the large-payload and no-leak behaviour against the real kernel.

## Inlined context

> **N3 No descriptor leak** — after 1000 connect/close cycles on loopback, the process's open-descriptor count equals the count before the cycles; the cycles mix graceful close, peer reset and refused connect, and the Manager exists before the first count
> **N4 Large payloads** — a 16 MiB payload (larger than the largest send buffer Linux grows to by default, `net.ipv4.tcp_wmem` maximum 4 MiB) is written from the client to the peer intact, with at least one partial or zero-byte write observed, and a 1 MiB payload is read from the peer intact (owner decision, `implement` stage, 2026-12-12: a 1 MiB write is accepted at once on loopback)
>
> — `spec.md §6, N3 + N4, abridged` · full text: [spec.md](../spec.md)

> Spec AC-04 and N4 need an observed partial or zero-byte write, but Linux grows loopback socket buffers automatically and may accept a whole 1 MiB payload at once — The test peer sets a small receive buffer and does not read at first (QG-3); if a partial write is still not observed, add a send-buffer setting to the library, which needs a spec change
>
> — `sad.md §11, risk 3, abridged (risk and mitigation cells joined)` · full text: [sad.md](../sad.md)

**Fallback:** insufficient or contradicted by the code → read the named file in full
([spec.md](../spec.md) · [sad.md](../sad.md)). If no partial write can be observed, stop and report: it needs a spec change, do not weaken the test.

## Data delta

No DB changes.

## API contract

Internal — no API surface (uses the public API).

## Acceptance criteria

### AC-04 — happy path (partial write)

> **Given** a connected Stream whose peer is not reading yet, and a payload larger than the operating system accepts at once
> **When** the Application developer writes the payload from the Listener's can write callback
> **Then** at least one write accepts fewer bytes than given or none (the scenario fails if this never happens, so the socket buffers are set small enough), each write returns at once without waiting for more room and reports only the number of bytes accepted (possibly fewer than given, possibly zero); zero means one of: no room for now, output closed, or a failed connection, and the write itself does not say which; if the output has ended or failed, output closed follows, carrying the Error kind and operating-system code for a failure; otherwise the Listener receives can write again at least once after more bytes can be accepted; can write may also come when no bytes can be accepted, and a write then returns zero; after the peer reads, every byte has arrived in the order written
>
> — `spec.md §5, AC-04, verbatim` · full text: [spec.md](../spec.md)

## Checklist

- [ ] `Test_Stress.Test_Large_Payload`: T6 *slow reader* peer; write 1 MiB from can write; count partial or zero-byte writes (fail if none); release the peer; compare bytes; then 1 MiB from the peer to the client, compared — `testsuite/src/test_stress.ads/.adb`
  - Implementation note (2026-12-12): with 1 MiB no partial write was observed (the send buffer grows to 4 MiB on loopback). Owner decision: the upload is 16 MiB, the download stays 1 MiB; spec N4 and sad.md §11 risk 3 updated.
- [ ] `Test_Stress.Test_No_Leak`: `Initialize`, count descriptors, 1000 cycles rotating graceful close / peer reset / refused connect, count again (equal), `Shutdown`
- [ ] Register both in `testsuite/src/testsuite.adb`

## Edge cases

| Case | Behaviour |
|---|---|
| refused reported by `Connect` itself in a cycle | Listener freed by the test; still counts as a cycle |
| a cycle that never reaches closed within a bound | the test fails with the cycle number |

## Definition of Done

- [ ] `Test_Large_Payload` and `Test_No_Leak` pass in `alr -C testsuite/ run`
- [ ] at least one partial or zero-byte write is reported by the test log
- [ ] no `null;` exception handler; `gnatformat` leaves no diff
