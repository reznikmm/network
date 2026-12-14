---
id: T24
title: "Sync sad.md and T17 with the 16 MiB upload of N4 and with the release behaviour"
layer: "docs"
deps: ["T20"]
blocks: []
acs: ["AC-04"]
files_hint: ["docs/features/network-spark/sad.md", "docs/features/network-spark/tasks.json", "docs/features/network-spark/tasks/tracker.md", "docs/features/network-spark/tasks/t17-descriptor-leak-and-large-payload-scenarios.md"]
owner: "Max Reznik"
estimate: "S"
context_budget: "S"
status: "done"
step: "COMMIT"
---

# T24 — Sync sad.md and T17 with the 16 MiB upload of N4 and with the release behaviour

## Place in the sequence

- **Blocked by:** T20 · **Origin:** review follow-up (F6) from [review-2026-12-12.md](../_review/review-2026-12-12.md).

## Why

Review 2026-12-12 returned CHANGES REQUESTED; the owner chose "Fix now" for F6.

## Findings to fix

- **F6** `docs/features/network-spark/sad.md:628` (§7 step 5), `:713` (§10 QG-3) and the T17 title say "1 MiB each way"; spec N4 and `testsuite/src/test_stress.adb:21-26` use 16 MiB. Also check that sad.md §8 "Close operations" / §11 match the release behaviour after T20.

— `_review/review-2026-12-12.md, F6, abridged` · ACs: AC-04 in [spec.md](../spec.md) §5.

## Checklist

- [x] sad.md §7, §10 and the T17 title (tasks.json, tracker, task file) say 16 MiB
- [x] sad.md §8/§11 match T20

## Definition of Done

- [x] no "1 MiB" left for N4 in the feature documents
- [x] no `null;` exception handler; `gnatformat` leaves no diff
