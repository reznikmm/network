---
id: T27
title: "Record the CI pins in sad.md, drop the readiness flag from public-api.md, quote the current N4 in T17, correct the x86-64 guard comment"
layer: "docs"
deps: []
blocks: []
acs: ["AC-04", "AC-05", "AC-14"]
files_hint: ["docs/features/network-spark/sad.md", "docs/features/network-spark/contracts/public-api.md", "docs/features/network-spark/tasks/t17-descriptor-leak-and-large-payload-scenarios.md", "source/network-linux.adb"]
owner: "Max Reznik"
estimate: "S"
context_budget: "S"
status: "todo"
step: "—"
---

# T27 — Record the CI pins in sad.md, drop the readiness flag from public-api.md, quote the current N4 in T17, correct the x86-64 guard comment

## Place in the sequence

- **Blocked by:** — · **Blocks:** — · **Origin:** review follow-up (N1, N2, N3, N4) from [review-2026-12-13.md](../_review/review-2026-12-13.md). Runs in parallel with T25 and T26 (no shared files).

## Why

Review 2026-12-13 returned CHANGES REQUESTED; the owner chose "Fix now" for N1, N2, N3, N4.

## Findings to fix

- **N1** `docs/features/network-spark/sad.md:57` (§2), `:736-737` (§11); F14. Contradicts `ci.yml:33, 40`. Fix: record the pins, lower or close the §11 risk.
- **N2** `docs/features/network-spark/contracts/public-api.md:191`; F10, ADR-0004. Fix: "try again" changes nothing; can read and can write come again at the next transition to ready.
- **N3** `docs/features/network-spark/tasks/t17-descriptor-leak-and-large-payload-scenarios.md:57`; F6, T24 DoD. Fix: quote the current spec N4 (16 MiB).
- **N4** `source/network-linux.adb:76-79`; F8. `System.OS_Constants.Target_Name` is static. Fix the comment (target names vary, a slice of a string is not static); the check itself stays.

— `_review/review-2026-12-13.md, N1, N2, N3, N4, verbatim` · ACs: AC-04, AC-05, AC-14 in [spec.md](../spec.md) §5.

## Checklist

- [ ] sad.md §2 names the pinned `gnat_native`, `gprbuild` and `gnatprove` versions from `ci.yml`; the §11 "not pinned" risk lowered or closed
- [ ] public-api.md byte-count paragraph matches ADR-0004 (no readiness flag cleared on "try again")
- [ ] T17 quotes spec N4 verbatim (16 MiB)
- [ ] `network-linux.adb` guard comment corrected; compile check of the unit and library proof clean

## Definition of Done

- [ ] no "not pinned" for the toolchain and no readiness flag cleared on "try again" left in the feature documents; T17 N4 quote equals spec N4
- [ ] `alr build` and the library proof clean; `gnatformat` leaves no diff
