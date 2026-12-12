---
id: T21
title: "Tighten the proof-annotation scan and pin the CI toolchain"
layer: "wiring"
deps: []
blocks: []
acs: ["AC-13", "AC-14"]
files_hint: ["scripts/check-proof-annotations.sh", ".github/workflows/ci.yml", "source/network.ads"]
owner: "Max Reznik"
estimate: "S"
context_budget: "S"
status: "todo"
step: "—"
---

# T21 — Tighten the proof-annotation scan and pin the CI toolchain

## Place in the sequence

- **Blocked by:** — · **Origin:** review follow-up (F3, F14, F18) from [review-2026-12-12.md](../_review/review-2026-12-12.md).

## Why

Review 2026-12-12 returned CHANGES REQUESTED; the owner chose "Fix now" for F3, F14, F18.

## Findings to fix

- **F3** `scripts/check-proof-annotations.sh:41-63`: the scan matches line by line, so a split `pragma Annotate` passes; a unit with no `SPARK_Mode` (today `source/network.ads`) is silently out of analysis; `pragma Assume` / `Assume` aspect and `pragma Warnings (GNATprove, Off, ...)` are not rejected. Match across lines; require `SPARK_Mode` in every `source/` unit except the `network-linux.adb` body; reject `Assume` and `Warnings (GNATprove`.
- **F14** `.github/workflows/ci.yml:33-36`: pin `gnatprove=16.2.0` and the toolchain `gnat_native=16.1.0 gprbuild=26.0.1` (the maintainer's versions).
- **F18** `.github/workflows/ci.yml:60-62`, `testsuite/src/stream_usage_proof.ads`: prove `stream_usage_proof.adb` with the example client; reject an `exception` handler in `example_clients.ad?`.

— `_review/review-2026-12-12.md, F3, F14, F18, abridged` · ACs: AC-13, AC-14 in [spec.md](../spec.md) §5.

## Checklist

- [ ] RED: the scan passes on the current tree only after `network.ads` gets `SPARK_Mode`; it fails, naming file and line, on planted samples: split `pragma Annotate`, `pragma Assume`, `pragma Warnings (GNATprove, Off, ...)`, a unit without `SPARK_Mode`, an `exception` handler in the example client (each reverted)
- [ ] GREEN: scan script, `with SPARK_Mode` on `source/network.ads`, CI pins and the extra `-u stream_usage_proof.adb`
- [ ] `Stream_Usage_Proof` proves locally with the client switches

## Definition of Done

- [ ] scan passes on the tree and fails on each planted sample; library and client proofs clean locally
- [ ] no `null;` exception handler; `gnatformat` leaves no diff
