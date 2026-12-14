---
id: T20
title: "Open sockets close-on-exec, remove from epoll and drain before close, guard the epoll_event layout"
layer: "infra"
deps: ["T19"]
blocks: []
acs: ["AC-01", "AC-03", "AC-07", "AC-08", "AC-14"]
files_hint: ["source/network-linux.ads", "source/network-linux.adb", "source/network-polls.ads", "source/network-polls.adb", "source/network-connections.ads", "source/network-connections.adb", "source/network-generic_managers.adb", "source/network-proof_instantiation.ads", "testsuite/src/network-linux_tests.adb", "testsuite/src/test_closes.adb"]
owner: "Max Reznik"
estimate: "M"
context_budget: "S"
status: "done"
step: "COMMIT"
---

# T20 — Open sockets close-on-exec, remove from epoll and drain before close, guard the epoll_event layout

## Place in the sequence

- **Blocked by:** T19 · **Origin:** review follow-up (F2, F8, F20, F21, F22 (source)) from [review-2026-12-12.md](../_review/review-2026-12-12.md).

## Why

Review 2026-12-12 returned CHANGES REQUESTED; the owner chose "Fix now" for F2, F8, F20, F21, F22 (source).

## Findings to fix

- **F2** `source/network-connections.adb:416-441` (Release), `:79-94` (Abandon), `source/network-linux.adb:293-295`: sad.md §8 "Close operations" and flows 2, 4, 5, 7 say "discard received data, remove from epoll, close the descriptor"; the code only calls close(2). Open sockets with `SOCK_STREAM or SOCK_NONBLOCK or SOCK_CLOEXEC` (drop the FIONBIO call and its failure path), call `Network.Polls.Remove` before close for a registered socket, discard the receive queue before close so a close with unread data does not send RST.
- **F8** `source/network-linux.adb:55-71`: `C_Event` is the packed x86-64 layout; add a `Compile_Time_Error` for any other target and record the assumption in the trusted-contract header of `network-linux.ads`.
- **F20** `source/network-generic_managers.adb:50`: rename the local `Free` to `Free_Slot`.
- **F21** `source/network-polls.ads:24`: `subtype Slot_Number is Positive`, drop the conversions (`network-generic_managers.adb:94, 190`).
- **F22** `source/network-proof_instantiation.ads:13-16`: blank lines per AGENTS.md.

— `_review/review-2026-12-12.md, F2, F8, F20, F21, F22 (source), abridged` · ACs: AC-01, AC-03, AC-07, AC-08, AC-14 in [spec.md](../spec.md) §5.

## Checklist

- [x] RED: an opened socket has FD_CLOEXEC (fcntl F_GETFD) — `testsuite/src/network-linux_tests.adb`
- [x] RED: after a connection is released its descriptor is no longer in the epoll set (`/proc/self/fdinfo/<epoll fd>` has no `tfd:` line for it), at Manager level
- [x] RED: Close with unread data — the peer sees an orderly end of input, not a reset — `testsuite/src/test_closes.adb`
- [x] GREEN: F2 in `network-linux`, `network-polls`, `network-connections`, `network-generic_managers`
- [x] F8, F20, F21, F22 (no behaviour change)
- [x] `alr exec -- gnatprove -P network.gpr` proves everything (Silver)

## Definition of Done

- [x] new tests fail before and pass after; library proof clean; testsuite green; `gnatformat` leaves no diff
- [x] no `null;` exception handler; `gnatformat` leaves no diff
