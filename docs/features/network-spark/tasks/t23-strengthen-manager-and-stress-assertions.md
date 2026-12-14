---
id: T23
title: "Assert end events before Shutdown, same-call delivery, reset on write and tighter leak checks"
layer: "tests"
deps: ["T20"]
blocks: []
acs: ["AC-02", "AC-07", "AC-15", "AC-17"]
files_hint: ["testsuite/src/example_clients.ads", "testsuite/src/example_clients.adb", "testsuite/src/test_end_to_end.adb", "testsuite/src/test_stress.adb", "testsuite/src/test_managers.adb", "testsuite/src/test_failures.adb", "testsuite/src/test_loopback_peers.adb", "testsuite/src/network-linux_tests.adb", "testsuite/src/test_closes.adb"]
owner: "Max Reznik"
estimate: "M"
context_budget: "S"
status: "done"
step: "COMMIT"
---

# T23 — Assert end events before Shutdown, same-call delivery, reset on write and tighter leak checks

## Place in the sequence

- **Blocked by:** T20 · **Origin:** review follow-up (F11, F13, F15, F16, F17, F19, F22 (tests)) from [review-2026-12-12.md](../_review/review-2026-12-12.md).

## Why

Review 2026-12-12 returned CHANGES REQUESTED; the owner chose "Fix now" for F11, F13, F15, F16, F17, F19, F22 (tests).

## Findings to fix

- **F11** `testsuite/src/example_clients.adb:262-272`, `test_end_to_end.adb:56-68`, `test_stress.adb:456-479`: end events are counted only after `Shutdown`, which delivers them itself. Assert `Counts (Closed) = 1` before `Shutdown` (a Context flag `Closed_Before_Shutdown` set by `Example_Clients.Run`; right after the loop in `Run_Transfer`). The example client must stay provable (AC-13).
- **F13** `testsuite/src/test_managers.adb:340`: in the iteration where `Counts (Can_Write)` first becomes 1, assert `Counts (Output_Closed) = 1` and `Counts (Closed) = 1`.
- **F15** `testsuite/src/test_failures.adb:347-351`: a variant whose Listener writes on every can write after `Release`; assert one input closed and one output closed with `Reset` and a non-zero code, then closed.
- **F16** `testsuite/src/test_failures.adb:330, 384`: count descriptors after `Initialize`, compare right after `Process_Until ... Closed`, keep the check after `Shutdown`.
- **F17** `testsuite/src/test_stress.adb:377-405`: refused cycles check `Error.Value.Kind = Refused`; record end-event errors and check `Reset` for reset cycles, no error for graceful cycles.
- **F19** `testsuite/src/test_managers.adb:506-510`: `Process_Events (Manager, Context, 0.0)` before `Shutdown`, assert `Context.Callbacks = 0`.
- **F22** blank lines around multi-line declarations: `test_stress.adb:360-362, 431-433`, `test_closes.adb:414-416`, `test_managers.adb:324-326`, `test_loopback_peers.adb:125-127`, `network-linux_tests.adb:231-235`.

— `_review/review-2026-12-12.md, F11, F13, F15, F16, F17, F19, F22 (tests), abridged` · ACs: AC-02, AC-07, AC-15, AC-17 in [spec.md](../spec.md) §5.

## Checklist

- [x] F11, F13, F15, F16, F17, F19 assertions; F22 blank lines
- [x] Example client still proves (`gnatprove -P testsuite.gpr -u example_clients.adb --level=0 --checks-as-errors=on --warnings=error`)
- [x] testsuite green 20 consecutive runs

## Definition of Done

- [x] testsuite green 20 consecutive runs; example client proof clean; `gnatformat` leaves no diff
- [x] no `null;` exception handler; `gnatformat` leaves no diff
