---
id: T14
title: "Write the example client proved at Silver and the connect-write-read-close scenario on loopback"
layer: "tests"
deps: ["T6", "T13"]
blocks: ["T18"]
acs: ["AC-13", "AC-15"]
files_hint: ["testsuite/src/example_clients.ads", "testsuite/src/example_clients.adb", "testsuite/src/test_end_to_end.ads", "testsuite/src/test_end_to_end.adb", "testsuite/testsuite.gpr"]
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

# T14 — Write the example client proved at Silver and the connect-write-read-close scenario on loopback

## Place in the sequence

- **Blocked by:** T6 — loopback peer, T13 — Shutdown · **Blocks:** T18 — CI workflow · **Wave:** 9 (parallel with T15, T16, T17).
- **Lane:** own lane (only task touching `testsuite/testsuite.gpr`).

## Why (user story)

> **As an** Application developer
> **I want** to run the proof tool over my Listener and client code, including my instantiation of the library, and reach Silver without writing exception handlers
> **So that** the no-exception guarantee extends to my application
>
> — `spec.md §4, US-06, verbatim` · full text: [spec.md](../spec.md)

> **As a** Library maintainer
> **I want** a testsuite scenario that runs the connect → write → read until end → close slice against a real loopback peer (written outside the library, running in the same test process)
> **So that** the proved behaviour and the real behaviour agree
>
> — `spec.md §4, US-08, verbatim` · full text: [spec.md](../spec.md)

This task delivers the reference client of both stories: proved code that the AC-15 scenario runs.

## Inlined context

The shape of the client is `contracts/public-api.md §9` (procedure `Run (Manager : in out Managers.Manager; Context : in out Counter_Context)` with `Pre => not Managers.Is_Open (Manager) and not Managers.Holds_Listeners (Manager)`: Initialize → on error `Free` → Connect → on error `Free`, else a `Process_Events` loop → `Shutdown`). Key rules:

> **Proof of a client that ends a Manager's scope.** `Shutdown`'s postcondition `not Holds_Listeners (Self)` proves that no Listener leaks. The last `Shutdown` before the end of the Manager's scope is reported by flow analysis as "set but not used", and spec AC-13 (with N1) allows no flow warnings, so the example client keeps its Manager in a scope that outlives the call, for example as an `in out` parameter of the procedure that runs the event loop.
>
> **Every callback is abstract.** […] each Listener type declares all seven
>
> Client code declares `Error : Network.Errors.Optional_Error;` without a discriminant
>
> — `contracts/public-api.md §5 Rules + §3 Rules, abridged` · full text: [public-api.md](../contracts/public-api.md)

> `gnatprove` over the testsuite's example client and its instantiation (spec AC-13).
>
> — `sad.md §7, CI step 3, verbatim` · full text: [sad.md](../sad.md)

> **Hard rule (N5):** the end-to-end scenario (AC-15) passes 100 consecutive runs
>
> — `spec.md §6, N5, abridged` · full text: [spec.md](../spec.md)

> **Hard rule:** Don't suppress exception with `null;` exception handler
>
> — `AGENTS.md, Ground Rules, verbatim` · full text: [AGENTS.md](../../../../AGENTS.md)

**Fallback:** insufficient or contradicted by the code → read the named file in full
([public-api.md](../contracts/public-api.md) · [sad.md](../sad.md) · [spec.md](../spec.md)). Do not guess.

## Data delta

No DB changes.

## API contract

Internal — no API surface (consumes the public `Network.Generic_Managers` API as an Application developer would).

## Acceptance criteria

### AC-13 — happy path (client proof)

> **Given** the example client in the testsuite, with its Listener and its instantiation of the library
> **When** the Application developer runs the proof at the Silver level
> **Then** the report shows zero unproved checks (as defined in N1) and the client contains no exception handler
>
> — `spec.md §5, AC-13, verbatim` · full text: [spec.md](../spec.md)

### AC-15 — happy path (end-to-end on loopback)

> **Given** a loopback peer that receives bytes, replies, and then ends its output
> **When** the testsuite runs the connect → write → read until end → close scenario
> **Then** connected arrives before any Stream event, every byte written reaches the peer and every reply byte is read in order, and closed arrives exactly once as the last event; the exact interleaving of readiness events is not asserted
>
> — `spec.md §5, AC-15, verbatim` · full text: [spec.md](../spec.md)

## Checklist

- [ ] `Example_Clients` (`SPARK_Mode`): a Context with an event log (bounded), an echo Listener that writes its payload on can write, reads until zero on can read, closes output on input closed; the instantiation; `Run` as in §9 — `testsuite/src/example_clients.ads/.adb`
- [ ] Add a `package Prove` (or a separate proof project) so `gnatprove` can run over `Example_Clients` only — `testsuite/testsuite.gpr`
- [ ] `Test_End_To_End`: T6 peer in *echo then end* mode, run `Run`, assert: connected first, payload received by the peer intact, reply read intact and in order, closed exactly once and last, descriptor count unchanged — `testsuite/src/test_end_to_end.ads/.adb`; register in `testsuite/src/testsuite.adb`

## Edge cases

| Case | Behaviour |
|---|---|
| the reply arrives in several can read events | bytes concatenated in order |
| can read with nothing available | read returns zero, no end of input |
| the peer ends output before the client wrote everything | client still writes until done, then closes output |

## Definition of Done

- [ ] `gnatprove` over `Example_Clients` reports 0 unproved checks and no flow warning; `grep -n "exception" testsuite/src/example_clients.ad?` finds no handler
- [ ] `Test_End_To_End` passes in `alr -C testsuite/ run`, and 100 consecutive runs pass locally
- [ ] `gnatformat` leaves no diff
