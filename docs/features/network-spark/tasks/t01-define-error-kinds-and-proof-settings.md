---
id: T1
title: "Define Error kinds and their descriptions in Network.Errors and store the proof settings in network.gpr"
layer: "domain"
deps: []
blocks: ["T4", "T11"]
acs: ["AC-10"]
files_hint: ["source/network-errors.ads", "source/network-errors.adb", "network.gpr", "testsuite/src/test_errors.ads", "testsuite/src/test_errors.adb"]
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

# T1 — Define Error kinds and their descriptions in Network.Errors and store the proof settings in network.gpr

## Place in the sequence

- **Blocked by:** — · **Blocks:** T4 — Bind socket calls and map errno in Network.Linux, T11 — Manager: Listener, slots, Initialize, Connect · **Wave:** 1 (no library dependency; the first proved unit, so it also fixes the proof settings every later task reuses).
- **Lane:** own lane (only task touching `network.gpr`).

## Why (user story)

> **As an** Application developer
> **I want** every failure reported as an Error kind with the operating-system error code, and a function that gives a human-readable description of each Error kind
> **So that** I can branch on the kind without exception handlers and still log a readable message
>
> — `spec.md §4, US-04, verbatim` · full text: [spec.md](../spec.md)

This task delivers the Error kind values themselves and `Description`; the errno mapping comes in T4.

## Inlined context

> The Error kinds of v1 form a closed set: "invalid address", "refused", "unreachable" (network or host), "timed out", "reset", "resources exhausted", "other". Design fixes which operating-system codes map to each kind.
>
> — `spec.md §5, AC-09 (closing paragraph), verbatim` · full text: [spec.md](../spec.md)

```ada
package Network.Errors with SPARK_Mode is
   pragma Pure;

   type Error_Kind is
     (Invalid_Address,
      Refused,
      Unreachable,
      Timed_Out,
      Reset,
      Resources_Exhausted,
      Other);

   type Operating_System_Code is range 0 .. 2 ** 31 - 1;

   type Error is record
      Kind : Error_Kind;
      Code : Operating_System_Code;
   end record;

   type Optional_Error (Is_Error : Boolean := False) is record
      case Is_Error is
         when True =>
            Value : Error;

         when False =>
            null;
      end case;
   end record;

   No_Error : constant Optional_Error := (Is_Error => False);

   function Description (Kind : Error_Kind) return String
   with Post => Description'Result'Length > 0;

end Network.Errors;
```

> `Description` never raises; it is proved at Silver like every other subprogram (spec AC-10). Proposed texts (informative, not part of the contract): "invalid address", "connection refused", "network or host unreachable", "connection timed out", "connection reset by peer", "resources exhausted", "other operating-system error".
>
> — `contracts/public-api.md §3, Network.Errors code + Rules, abridged (comments dropped)` · full text: [public-api.md](../contracts/public-api.md)

> **Hard rule (N1):** 0 unproved checks at the Silver level in every non-generic library unit and in the dedicated proof instantiation of every generic library unit; no proof-justification annotations (no check is marked as false positive or intentional) and no flow-analysis errors or warnings
>
> — `spec.md §6, N1, abridged (measurement column dropped)` · full text: [spec.md](../spec.md)

> **Hard rule (N6):** full proof of the library ≤ 10 minutes on the maintainer's machine, with the gnatprove settings stored in the project file
>
> — `spec.md §6, N6, abridged` · full text: [spec.md](../spec.md)

> **Hard rule:** `SPARK_Mode => On` in every unit except the body of `Network.Linux`; Silver level with no proof-justification annotations and no flow-analysis errors or warnings; `gnatprove` settings in `network.gpr`
>
> — `sad.md §8, Proof conventions, abridged` · full text: [sad.md](../sad.md)

> **Hard rule:** Don't suppress exception with `null;` exception handler · Don't introduce extra (sub-)type conversions, like Integer to Natural. · Don't use abbreviations.
>
> — `AGENTS.md, Ground Rules, abridged` · full text: [AGENTS.md](../../../../AGENTS.md)

**Fallback:** insufficient or contradicted by the code → read the named file in full
([spec.md](../spec.md) · [sad.md](../sad.md) · [public-api.md](../contracts/public-api.md) ·
[adr/](../adr/)) and follow it. Do not guess.

## Data delta

No DB changes.

## API contract

- Public unit `Network.Errors` (`Pure`): `Error_Kind`, `Operating_System_Code`, `Error`, `Optional_Error`, `No_Error`, `Description` exactly as in the code block above.

— `contracts/public-api.md §3, Network.Errors, abridged` · full text: [public-api.md](../contracts/public-api.md)

## Acceptance criteria

### AC-10 — happy path (error description)

> **Given** any Error kind
> **When** the Application developer asks for its description
> **Then** the library returns a non-empty, fixed, human-readable text and never raises an exception
>
> — `spec.md §5, AC-10, verbatim` · full text: [spec.md](../spec.md)

## Checklist

- [ ] Add `package Prove` to `network.gpr` with the Silver-level switches (`--level=2` or the lowest level that proves, `--checks-as-errors=on`, `--warnings=error`); print the chosen switches in the PR description — `network.gpr`
- [ ] Write `Network.Errors` spec as above with `SPARK_Mode` — `source/network-errors.ads`
- [ ] Implement `Description` (case expression over `Error_Kind`) — `source/network-errors.adb`
- [ ] Add trendy_test `Test_Errors.Test_Description` iterating over every `Error_Kind` and asserting a non-empty text — `testsuite/src/test_errors.ads/.adb`; register it in `testsuite/src/testsuite.adb` (shared registration list: keep other tasks' entries on merge)
- [ ] Run `alr exec -- gnatprove -P network.gpr` and `gnatformat`

## Edge cases

| Case | Behaviour |
|---|---|
| every one of the seven kinds | a fixed, non-empty English text; no `others` branch needed |
| `Optional_Error` declared with an explicit discriminant | allowed by the type, but `Initialize`/`Connect` later require `not Error'Constrained` (T11) |

## Definition of Done

- [ ] `Test_Errors.Test_Description` passes in `alr -C testsuite/ run`
- [ ] `gnatprove -P network.gpr` reports 0 unproved checks and no flow warning for `Network` and `Network.Errors`, using only the settings in `network.gpr`
- [ ] every Hard Rule inlined above still holds
- [ ] `alr build` clean; `gnatformat` leaves no diff
