---
id: T19
title: "Fix a failed read after Close_Input and ENOTCONN from shutdown, drop the unused readiness flags"
layer: "infra"
deps: []
blocks: []
acs: ["AC-05", "AC-07", "AC-08a"]
files_hint: ["source/network-connections.ads", "source/network-connections.adb", "testsuite/src/network-connection_tests.adb", "testsuite/src/network-connection_tests.ads"]
owner: "Max Reznik"
estimate: "S"
context_budget: "S"
status: "done"
step: "COMMIT"
---

# T19 — Fix a failed read after Close_Input and ENOTCONN from shutdown, drop the unused readiness flags

## Place in the sequence

- **Blocked by:** — · **Origin:** review follow-up (F1, F7, F10, F23) from [review-2026-12-12.md](../_review/review-2026-12-12.md).

## Why

Review 2026-12-12 returned CHANGES REQUESTED; the owner chose "Fix now" for F1, F7, F10, F23.

## Findings to fix

- **F1** `source/network-connections.adb:397-404`: with `Input_Close_Requested` set, a failed read goes to `End_Input`; recv has cleared SO_ERROR, so `Fail` never runs and output closed / closed never arrive (AC-07). Keep the Close_Input branch for `Code in 0 | Try_Again`; every other code goes to `Fail`.
- **F7** `source/network-connections.adb:454-462`: `Shut_Down` treats ENOTCONN on a socket already in TCP_CLOSE (after Close_Output and the peer's FIN) as a failure, so Close_Input reports kind Other, code 107 and cuts readable data short (AC-08a). Ignore ENOTCONN when `Status = 0 and Pending = 0`.
- **F10** `source/network-connections.ads:257-258`: `Input_Ready` / `Output_Ready` are only written. Remove them and every assignment.
- **F23** `source/network-connections.ads:51-55`: separate the preelaborable-initialization note from "Closed by default...".

— `_review/review-2026-12-12.md, F1, F7, F10, F23, abridged` · ACs: AC-05, AC-07, AC-08a in [spec.md](../spec.md) §5.

## Checklist

- [x] RED: connection-level test — Close_Input, the peer resets (linger 0), the read fails: both end events carry `Reset` with a non-zero code and closed follows without any write — `testsuite/src/network-connection_tests.adb`
- [x] RED: connection-level test — Close_Output, the peer sends data and ends its output, the client calls Close_Input before reading: input closed comes without error after the data is read to zero
- [x] GREEN: F1 and F7 in `network-connections.adb`; F10 and F23 in `network-connections.ads/.adb`
- [x] `alr exec -- gnatprove -P network.gpr` proves everything (Silver)

## Definition of Done

- [x] both new tests fail before the change and pass after; library proof is clean; testsuite green
- [x] no `null;` exception handler; `gnatformat` leaves no diff
