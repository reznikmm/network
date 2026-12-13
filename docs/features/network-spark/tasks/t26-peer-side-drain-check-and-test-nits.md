---
id: T26
title: "Check Close drains on the peer side, correct the reset-on-write comment, fix fcntl convention and redundant conversions"
layer: "tests"
deps: []
blocks: []
acs: ["AC-07", "AC-08a"]
files_hint: ["testsuite/src/loopback_peers.ads", "testsuite/src/loopback_peers.adb", "testsuite/src/network-connection_tests.adb", "testsuite/src/test_failures.ads", "testsuite/src/network-linux_tests.adb"]
owner: "Max Reznik"
estimate: "M"
context_budget: "S"
status: "done"
step: "COMMIT"
---

# T26 — Check Close drains on the peer side, correct the reset-on-write comment, fix fcntl convention and redundant conversions

## Place in the sequence

- **Blocked by:** — · **Blocks:** — · **Origin:** review follow-up (R1, R5, N5, N6) from [review-2026-12-13.md](../_review/review-2026-12-13.md). Runs in parallel with T25 and T27 (no shared files).

## Why

Review 2026-12-13 returned CHANGES REQUESTED; the owner chose "Fix now" for R1 (comment only), R5, N5, N6.

## Findings to fix

- **R1** `testsuite/src/test_failures.adb:151-153, 371-376`, `testsuite/src/test_failures.ads:21-24`; F15, AC-07. The RST arrives as one edge with EPOLLERR, EPOLLHUP and EPOLLOUT; `Handle_Edge` calls `Fail`, which clears the pending Can_Write, so no Write follows the reset and the test runs the same path as `Test_Reset`. Owner decision: the write branch is not reachable at Manager level this way; correct the comment in `test_failures.ads` to say what the test does. The write branch stays covered by `Network.Connection_Tests.Test_Write_After_Reset`.
- **R5** `testsuite/src/network-connection_tests.adb:108-177, 779-787`; sad.md §8, §11. `OutRsts` in `/proc/net/snmp` counts every reset in the network namespace, so another process on the runner can fail the test; a missing `OutRsts` token returns 0 and the check passes trivially. Owner decision: check on the peer side — a peer mode that sends half the reply, reads to the end and records whether it saw a reset; assert `not Was_Reset`.
- **N5** `testsuite/src/network-linux_tests.adb:32-36`. fcntl is variadic. Fix: `Convention => C_Variadic_2`.
- **N6** `testsuite/src/network-connection_tests.adb:824`, `testsuite/src/network-linux_tests.adb:288, 291`. `Network.Linux.Descriptor` is a subtype of `Interfaces.C.int`. Fix: drop `Interfaces.C.int (...)`.

— `_review/review-2026-12-13.md, R1, R5, N5, N6, abridged` · ACs: AC-07, AC-08a in [spec.md](../spec.md) §5.

## Checklist

- [x] R5: new `Loopback_Peers.Peer_Mode` value (sends half the reply, reads to the end of input, records a reset) and `Was_Reset (Peer)`; `Test_Close_Drains` asserts `not Was_Reset (Peer)`; `Reset_Count` and its `/proc/net/snmp` parsing removed
- [x] RED for R5: the new assertion fails when the drain before close in `Network.Connections` is disabled (reverted)
- [x] R1 comment, N5 convention, N6 conversions

## Definition of Done

- [x] testsuite green 20 consecutive runs; the R5 test fails against a library without the drain
- [x] no `null;` exception handler; no added type conversions; `gnatformat` leaves no diff

Implementation note (2026-12-13): the new mode is `Loopback_Peers.Half_Reply_Then_Read`; `Was_Reset` already existed and now also reports a reset seen while sending. The peer reads to the end of input and then sends one probe byte after 0.1 s: the client's `Close` shuts down its output first, so the peer sees an orderly end of input either way, and only the probe tells a drained close (send succeeds) from a close with unread data (the client's reset makes the send fail with ECONNRESET or EPIPE). RED: with `Drain => False` in `Network.Connections` the test failed at `Op.Assert (not Loopback_Peers.Was_Reset (Peer))`; the library change was reverted. Testsuite 54/54, 20 consecutive runs green.
