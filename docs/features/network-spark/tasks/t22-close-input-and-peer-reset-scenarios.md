---
id: T22
title: "Test Close_Input against data sent after the call and make the echo peer tolerate a client reset"
layer: "tests"
deps: ["T19", "T20"]
blocks: []
acs: ["AC-08a"]
files_hint: ["testsuite/src/loopback_peers.ads", "testsuite/src/loopback_peers.adb", "testsuite/src/test_closes.adb", "testsuite/src/test_closes.ads"]
owner: "Max Reznik"
estimate: "S"
context_budget: "S"
status: "done"
step: "COMMIT"
---

# T22 — Test Close_Input against data sent after the call and make the echo peer tolerate a client reset

## Place in the sequence

- **Blocked by:** T19, T20 · **Origin:** review follow-up (F5, F12) from [review-2026-12-12.md](../_review/review-2026-12-12.md).

## Why

Review 2026-12-12 returned CHANGES REQUESTED; the owner chose "Fix now" for F5, F12.

## Findings to fix

- **F5** `testsuite/src/test_closes.adb:164, 418-419, 488-495`: the peer sends its reply and its end of output before Close_Input, so a no-op Close_Input passes; data sent after the call is never tested. Add a peer mode that sends part of the reply, waits for the client's `Release`, sends the rest and keeps its output open until stopped; assert input closed (no error) arrives while the peer has not ended, the bytes sent after `Release` are read, and a zero-byte read after Close_Input ends the input.
- **F12** `testsuite/src/loopback_peers.adb:340-357`: the `Echo_Then_End` branch fails with `Socket_Error` if the client's reset lands between `Send_Socket` and `Shutdown_Socket`; handle `Connection_Reset_By_Peer`, `Socket_Not_Connected`, `Broken_Pipe` there as `Receive_Until_End` does (`State.Set_Reset`, return).

— `_review/review-2026-12-12.md, F5, F12, abridged` · ACs: AC-08a in [spec.md](../spec.md) §5.

## Checklist

- [x] New peer mode + `Test_Close_Input` rewritten — fails with a no-op Close_Input (check by temporarily stubbing it, then revert)
- [x] F12 handler in the `Echo_Then_End` branch
- [x] `Test_Closes` green 20 consecutive runs

## Definition of Done

- [x] test_closes green 20 consecutive runs; the strengthened test fails against a no-op Close_Input
- [x] no `null;` exception handler; `gnatformat` leaves no diff
