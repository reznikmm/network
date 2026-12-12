---
status: Accepted
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-12"
feature_size: "S"
ticket: "network-spark"
---

# 0007 — Shut down reading on close input and peek for remaining input after the callback

- **Status:** Accepted
- **Date:** 2026-12-12
- **Deciders:** Max Reznik (Library maintainer), with Claude during the design reconcile of spec AC-08a

## Context

Specify (2026-12-12) resolved OQ-3 of `contracts/public-api.md` by changing spec AC-08a: close input no longer discards input. The input direction stays open until input closed is delivered; data the library has received stays readable, including data that arrives after the call; the first read returning zero bytes ends the input; and if no data remains when the callback that called close input returns, input closed follows right after that callback. Can read and can write come at least once per transition to ready and may also come when nothing is ready (spec US-02, AC-05, relaxed by design on 2026-12-12). The library therefore has to decide, right after that callback, whether input remains, and has to choose whether close input calls the kernel's read shutdown at all. A loopback check by design on Linux with edge-triggered `epoll` (2026-12-12) found: after `shutdown` for reading, `recv` on an empty buffer returns zero, and data that arrives later is still accepted and readable; the read shutdown itself makes `epoll` report input ready (`EPOLLIN | EPOLLRDHUP`) once, also when unread data remains; without a read shutdown, `recv` with `MSG_PEEK` on an empty buffer returns "try again".

## Decision drivers

- Spec AC-08a (close operations), AC-05 (read outcomes), AC-06 (end events), AC-16 (no re-entrant events).
- SAD §1 QG-3 faithful event delivery: no data lost after close input, which is what OQ-3 removed.
- SAD §1 QG-1 honest proof: every new kernel call adds a trusted contract to the `Network.Linux` list (spec AC-14, N2; ADR-0003).
- SAD §1 QG-2: every connection still reaches exactly one terminal event.

## Considered options

1. **Read shutdown at the call, peek after the callback**: close input calls `shutdown` for reading at once and marks the slot "input close requested"; after the callback returns, the library peeks one byte (`recv` with `MSG_PEEK`) to learn whether input remains.
2. **No read shutdown, peek after the callback**: close input only marks the slot; the first zero-byte read after the call ("try again" included) ends the input; the same peek runs after the callback; the kernel reports no extra readiness.
3. **No new kernel call**: decide from the slot's readiness flag alone. If a read has answered "try again" since the last edge, treat the input as empty.

## Decision outcome

**Chosen:** Option 1 (owner's choice, 2026-12-12). The owner's reason is recorded below the rules. The slot's rules are:

- Close input calls `shutdown` for reading and sets "input close requested". `Is_Input_Closed` stays false until the Manager delivers input closed, as for every other end event (SAD §6 rule).
- After close input, the first zero-byte read of any cause (nothing remains, end of input, "try again", failure) sets pending input closed. The library does not rely on the kernel returning zero instead of "try again". The event carries no error, or the Error kind and code for a failure.
- After the callback that called close input returns, if no input closed is pending yet, `Network.Connections` peeks one byte into a local variable. Zero or "try again" means nothing remains: pending input closed without error. A byte means data remains: no event. A failure sets the pending end events with its Error kind.
- Once input closed is pending, no can read is delivered (AC-06), so the readiness that the read shutdown causes is ignored. If data remains, that readiness produces one can read, which spec US-02 and AC-05 allow.
- Close (both directions) still discards unread data, as before.

Option 2 avoids the extra readiness and was the recommended option; the owner chose option 1 with that consequence known. Owner's reason: after the read shutdown the kernel itself reports drained input as end of file (`recv` returns 0, not "try again"), so the library reads until end of file exactly as after the peer's end of output, and the peek after the callback reads end of file the same way. The rule that any zero-byte read after close input ends the input stays only as a safeguard: `recv(2)` and `shutdown(2)` do not document this behaviour, it was observed on loopback (2026-12-12), and no trusted contract relies on it. Option 3 needs no new trusted contract but loses data that has reached the kernel and has not yet been reported by `epoll` when the callback returns, which spec AC-08a forbids.

## Consequences

**Positive**
- No input is lost after close input; spec AC-08a holds for a Listener that reads until a read returns zero.
- The input end is visible in the kernel too: after the read shutdown, reads on an empty buffer report zero instead of "try again".
- Ending input on any zero-byte read after close input keeps the state machine independent of how the kernel answers.

**Negative**
- One more trusted subprogram in `Network.Linux`: a non-blocking one-byte peek (`C_Recv` with `MSG_PEEK`), reviewed against `recv(2)` like the others (ADR-0003, spec AC-14).
- One extra system call after each callback that called close input without reading until zero.

**Neutral**
- A Listener that calls close input and stops before a read returns zero, while data remains, gets one more can read without new data, caused by the read shutdown's readiness; the relaxed spec US-02 and AC-05 allow it, and a read then returns the remaining data or zero.
- Switching to option 2 later removes one `shutdown` call and touches only `Network.Connections`; the peek stays.
- The public contract of `Close_Input` in `contracts/public-api.md` must change: its postcondition no longer states `Is_Input_Closed` (the `api` stage).

## Links

- Spec: [[../spec.md]] US-02, AC-05, AC-06, AC-08a, AC-14, §1 ¶4 (OQ-3), §8
- SAD: [[../sad.md]] §6 flow 5, §8, §11
- Related ADR: [[0003-bind-the-kernel-through-one-trusted-package-on-gnat-sockets-thin]], [[0004-deliver-edge-triggered-readiness-through-pending-flags-per-slot]]
