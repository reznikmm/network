---
id: T6
title: "Build the loopback test peer and the open-descriptor counter in the testsuite"
layer: "tests"
deps: []
blocks: ["T8", "T14", "T15", "T16", "T17"]
acs: ["AC-15"]
files_hint: ["testsuite/src/loopback_peers.ads", "testsuite/src/loopback_peers.adb", "testsuite/src/descriptor_counters.ads", "testsuite/src/descriptor_counters.adb"]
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

# T6 — Build the loopback test peer and the open-descriptor counter in the testsuite

## Place in the sequence

- **Blocked by:** — · **Blocks:** T8 — open and abandon a connection, T14 — example client and AC-15, T15 — refused and reset scenarios, T16 — close scenarios, T17 — descriptor-leak and large-payload scenarios · **Wave:** 1 (independent of the library: it uses the compiler's socket package).
- **Lane:** own lane. Later test tasks use the peer and must not change its interface without updating every caller.

## Why (user story)

> **As a** Library maintainer
> **I want** a testsuite scenario that runs the connect → write → read until end → close slice against a real loopback peer (written outside the library, running in the same test process)
> **So that** the proved behaviour and the real behaviour agree
>
> — `spec.md §4, US-08, verbatim` · full text: [spec.md](../spec.md)

This task delivers the peer and the descriptor counter every runtime scenario uses.

## Inlined context

> `loopback peer` — test peer on 127.0.0.1 (spec AC-15, N3, N4, N5)
>
> — `sad.md §5, folder tree, abridged` · full text: [sad.md](../sad.md)

> testsuite scenarios that count the entries of `/proc/self/fd` after Initialize and after the cycles, and again after Shutdown against the count before Initialize; a reset scenario using a peer that closes with a zero linger time; a refused-connect scenario that accepts either outcome of spec AC-03
>
> — `sad.md §10, QG-2 How verify, verbatim` · full text: [sad.md](../sad.md)

> testsuite scenario comparing the bytes received with the bytes sent in each direction, with a loopback peer that sets a small receive buffer and does not read at first, and fails if no partial or zero-byte write was seen
>
> — `sad.md §10, QG-3 How verify, verbatim` · full text: [sad.md](../sad.md)

> **Hard rule (N3):** after 1000 connect/close cycles on loopback, the process's open-descriptor count equals the count before the cycles; the cycles mix graceful close, peer reset and refused connect, and the Manager exists before the first count
>
> — `spec.md §6, N3, abridged` · full text: [spec.md](../spec.md)

> Testsuite: separate crate `testsuite/` (`trendy_test`), pinned to the library by path.
>
> — `sad.md §2, Technical, verbatim` · full text: [sad.md](../sad.md)

Design note for this task: the Manager is single-threaded and `Process_Events` blocks up to its timeout, so the peer runs in its own Ada task (or is otherwise driven independently) inside the test process. Test code is not SPARK and may use `GNAT.Sockets`, but no `null;` exception handler.

**Fallback:** insufficient or contradicted by the code → read the named file in full
([spec.md](../spec.md) · [sad.md](../sad.md)). Do not guess.

## Data delta

No DB changes.

## API contract

Internal — no API surface (test helpers only).

## Acceptance criteria

### AC-15 — happy path (end-to-end on loopback)

> **Given** a loopback peer that receives bytes, replies, and then ends its output
> **When** the testsuite runs the connect → write → read until end → close scenario
> **Then** connected arrives before any Stream event, every byte written reaches the peer and every reply byte is read in order, and closed arrives exactly once as the last event; the exact interleaving of readiness events is not asserted
>
> — `spec.md §5, AC-15, verbatim` · full text: [spec.md](../spec.md)

This task builds the **Given** (the peer); the scenario itself is T14.

## Checklist

- [ ] `Loopback_Peers`: listen on `127.0.0.1` with an OS-chosen port and report it; modes — *echo then end* (receive N bytes, reply with given bytes, shut down writing), *reset* (accept, then close with `SO_LINGER` 0), *slow reader* (small `SO_RCVBUF`, do not read until told, then read and keep every byte), *sink* (read and keep everything); plus a helper that returns a loopback port with nothing listening — `testsuite/src/loopback_peers.ads/.adb`
- [ ] `Descriptor_Counters.Count` returns the number of entries in `/proc/self/fd` — `testsuite/src/descriptor_counters.ads/.adb`
- [ ] Self-tests with plain `GNAT.Sockets` clients: echo round trip, reset seen by the client, descriptor count returns to its start value after open/close — register in `testsuite/src/testsuite.adb`

## Edge cases

| Case | Behaviour |
|---|---|
| port with nothing listening | obtained by binding then closing a socket; a connect to it is refused |
| peer task still blocked when a test ends | the test stops it (no hang, no leaked descriptor) |
| `/proc/self/fd` count taken while the directory itself is open | the counter subtracts its own descriptor, so two calls in a row agree |

## Definition of Done

- [ ] the peer and counter self-tests pass in `alr -C testsuite/ run`
- [ ] descriptor count before and after 100 self-test open/close cycles is equal
- [ ] no `null;` exception handler; `gnatformat` leaves no diff
