---
id: T25
title: "Make the SPARK_Mode check pipefail-safe, cover the proved clients and reject any pragma Warnings (Off"
layer: "wiring"
deps: []
blocks: []
acs: ["AC-13", "AC-14"]
files_hint: ["scripts/check-proof-annotations.sh"]
owner: "Max Reznik"
estimate: "S"
context_budget: "S"
status: "done"
step: "COMMIT"
---

# T25 — Make the SPARK_Mode check pipefail-safe, cover the proved clients and reject any pragma Warnings (Off

## Place in the sequence

- **Blocked by:** — · **Blocks:** — · **Origin:** review follow-up (R2, R3, R4) from [review-2026-12-13.md](../_review/review-2026-12-13.md). Runs in parallel with T26 and T27 (no shared files).

## Why

Review 2026-12-13 returned CHANGES REQUESTED; the owner chose "Fix now" for R2, R3, R4.

## Findings to fix

- **R2** `scripts/check-proof-annotations.sh:20, 99`; AC-14, N2. `! sed ... | grep -qi spark_mode` under `set -o pipefail`: `grep -q` exits on the first match, sed can get SIGPIPE on a file over 4 KiB, the pipeline returns 141 and `!` reports "no SPARK_Mode" for a unit that has it. Owner decision: fix without perl, e.g. `grep -qi spark_mode <(sed 's/--.*//' "$file")`.
- **R3** `scripts/check-proof-annotations.sh:96-97`; AC-13. The presence check runs only for `source/*`; without `with SPARK_Mode` in `example_clients.ad?` or `stream_usage_proof.ad?`, gnatprove skips them and exits 0. Fix: apply the presence check to both clients.
- **R4** `scripts/check-proof-annotations.sh:87-88`; N1, AC-14. A tool-less `pragma Warnings (Off)` also silences GNATprove warnings and gets around `--warnings=error`. Fix: reject any `pragma Warnings (Off` in `source/` and the proved clients, with an explicit allow-list for the two `System.OS_Constants` patterns in `source/network-linux.ads:25-33`; extend the planted-violation check.

— `_review/review-2026-12-13.md, R2, R3, R4, verbatim` · ACs: AC-13, AC-14 in [spec.md](../spec.md) §5.

## Checklist

- [x] RED: on planted samples (each reverted) the current scan passes or misreports: a `source/` unit over 4 KiB with `SPARK_Mode` near the top (R2, run in a loop), `example_clients.ads` and `stream_usage_proof.ads` without `SPARK_Mode` (R3), `pragma Warnings (Off)` and `pragma Warnings (Off, "some text")` in a `source/` unit and in the example client (R4)
- [x] GREEN: process substitution instead of the pipe; presence check over `source/*` (except `network-linux.adb`) and both clients; a `Warnings (Off` scan with the two `network-linux.ads` patterns as the only allowed matches
- [x] the scan passes on the current tree and fails on every planted sample, naming file and line

## Definition of Done

- [x] scan passes on the tree, fails on each planted sample (R2 sample: 100 runs, no false report); library and client proofs clean locally
- [x] no perl; `bash -n` clean; the `ok:` summary line names the clients

Implementation note (2026-12-13): on planted trees (each a copy of `source/` and `testsuite/src/`), the old scan passed six samples: `example_clients.ads` and `stream_usage_proof.ads` without `SPARK_Mode`, `pragma Warnings (Off)` and a split `pragma Warnings (Off, "some text")` in `network-polls.adb`, `pragma Warnings (Off)` in `example_clients.adb`, a third `pragma Warnings (Off, "other")` in `network-linux.ads`; and it reported "no SPARK_Mode" for a 54 KiB `network-polls.ads` in 200 of 200 runs. The new scan fails on each sample, naming file and line, and has 0 false reports in 200 runs. The step 4 comment in `ci.yml` names the new checks. No Ada source changed, so the proofs are rerun at the T27 gate.
