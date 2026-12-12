---
id: T18
title: "Add the GitHub Actions workflow: build, proofs, analysis scans, testsuite and 100 end-to-end runs"
layer: "wiring"
deps: ["T14", "T15", "T16", "T17"]
blocks: []
acs: ["AC-09", "AC-14"]
files_hint: [".github/workflows/ci.yml", "scripts/check-proof-annotations.sh"]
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

# T18 — Add the GitHub Actions workflow: build, proofs, analysis scans, testsuite and 100 end-to-end runs

## Place in the sequence

- **Blocked by:** T14 — example client and AC-15, T15 — refused and reset, T16 — close scenarios, T17 — leak and payload · **Blocks:** — · **Wave:** 10 (last: it runs everything).
- **Lane:** own lane.

## Why (user story)

> **As a** Library maintainer
> **I want** the proof tool to report Silver for every non-generic library unit and for a dedicated proof instantiation of every generic library unit (kept in the library, with an arbitrary Context), with every trusted contract listed in one reviewable place
> **So that** it is clear what the Silver claim covers and it does not depend on any particular application
>
> — `spec.md §4, US-07, verbatim` · full text: [spec.md](../spec.md)

This task makes the Silver claim and the runtime scenarios checked on every push.

## Inlined context

> one GitHub Actions workflow runs on every push and pull request on an Ubuntu runner, with a `gnatprove` installed by the workflow itself (§2), in this order:
> 1. `alr build` of the library.
> 2. `gnatprove` at the Silver level over every library unit and `Network.Proof_Instantiation` (spec N1, N6).
> 3. `gnatprove` over the testsuite's example client and its instantiation (spec AC-13).
> 4. A scan that fails if `SPARK_Mode => Off` appears anywhere except the body of `Network.Linux` (spec N2).
> 5. `alr -C testsuite run` — scenarios for AC-15, N3 (1000 connect/close cycles mixing graceful close, peer reset and refused connect, counted after Initialize) and N4 (1 MiB each way, with at least one partial or zero-byte write observed).
> 6. The AC-15 scenario repeated 100 times (spec N5).
>
> **Monitoring:** Proof report: `gnatprove.out` summary (unproved checks, units analysed) kept as a CI artifact. Tool version: `gnatprove --version` printed into the CI log […] Proof wall-clock time recorded by CI for trend only
>
> — `sad.md §7, Deployment view, abridged` · full text: [sad.md](../sad.md)

> CI steps 2 and 4 (§7) — the `gnatprove.out` summary, a scan for `pragma Annotate` with `GNATprove` justifications, and the scan for `SPARK_Mode => Off` outside the body of `Network.Linux`
>
> — `sad.md §10, QG-1 How verify, abridged` · full text: [sad.md](../sad.md)

> **Hard rule (N1):** 0 unproved checks at the Silver level […] no proof-justification annotations (no check is marked as false positive or intentional) and no flow-analysis errors or warnings
>
> — `spec.md §6, N1, abridged` · full text: [spec.md](../spec.md)

**Fallback:** insufficient or contradicted by the code → read the named file in full
([sad.md](../sad.md) · [spec.md](../spec.md)). Do not guess.

## Data delta

No DB changes.

## API contract

Internal — no API surface.

## Acceptance criteria

### AC-09 — error (failures as values)

> **Given** the library proved at the Silver level
> **When** the Library maintainer reviews the proof report
> **Then** it shows that no exception can reach Application developer code for any outcome of an operating-system call that its trusted contract allows, including failure
>
> **Given** an operating-system error code the library does not recognise
> **When** it is turned into an Error kind
> **Then** the kind is "other" and the numeric code is preserved
>
> — `spec.md §5, AC-09, abridged (closing paragraph on the kind set dropped)` · full text: [spec.md](../spec.md)

### AC-14 — domain invariant (honest trusted contracts)

> **Given** the library sources
> **When** the Library maintainer runs the proof over every non-generic library unit and over the dedicated proof instantiation of every generic library unit
> **Then** the report shows zero unproved checks (as defined in N1), no library code other than operating-system call bindings is excluded from the analysis, every trusted contract appears in the trusted-contract list with what it assumes, and no trusted contract promises success of an operating-system call that its Linux manual page says can fail
>
> — `spec.md §5, AC-14, verbatim` · full text: [spec.md](../spec.md)

## Checklist

- [ ] Workflow with the six steps in order, `gnatprove --version` printed, proof time recorded, `gnatprove.out` uploaded as an artifact; the job fails on any unproved check or flow warning — `.github/workflows/ci.yml`
- [ ] Scan script: fails on `SPARK_Mode => Off` outside `source/network-linux.adb` and on any `pragma Annotate (GNATprove` / `Annotate => (GNATprove` in `source/` or the example client — `scripts/check-proof-annotations.sh`
- [ ] Step 6: run the AC-15 test 100 times, stop at the first failure (filter the trendy_test run to that test, or a loop over the binary)
- [ ] Run the scan script locally and push a branch to see the workflow pass
  - Implementation note (2026-12-12): the scan script passes locally and fails, naming file and line, on a planted `SPARK_Mode => Off` and on a planted `pragma Annotate (GNATprove, ...)` (reverted). The workflow passed on the pushed branch `topic/spark` (2026-12-12, run 49021109034) after two fixes: build the testsuite before proving the example client (Alire writes `config/testsuite_config.gpr` at build), and alr 2.1.1 with `trendy_test ~0.0.4` (0.0.3 has no `Operation.Assert`). trendy_test 0.0.4 has no test filter, so step 6 repeats the whole testsuite binary 100 times.

## Edge cases

| Case | Behaviour |
|---|---|
| a `SPARK_Mode => Off` added to any other unit | step 4 fails, naming the file and line |
| a justification annotation anywhere in `source/` | scan fails, naming the file and line |
| `gnatprove` differs from the maintainer's | visible from the printed version; N6 limit judged on the maintainer's machine |

## Definition of Done

- [ ] the workflow passes on a pushed branch, with `gnatprove.out` attached and the version in the log
- [ ] the scan script fails on a planted `SPARK_Mode => Off` in another unit and on a planted annotation (checked locally, then reverted)
- [ ] the proof summary shows 0 unproved checks for every library unit and `Network.Proof_Instantiation`
