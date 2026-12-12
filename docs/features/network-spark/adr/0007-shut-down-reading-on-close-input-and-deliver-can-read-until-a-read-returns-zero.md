---
status: Accepted
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-12"
feature_size: "S"
ticket: "network-spark"
---

# 0007 — Shut down reading on close input and deliver can read until a read returns zero

- **Status:** Accepted
- **Date:** 2026-12-12
- **Deciders:** Max Reznik (Library maintainer), with Claude during the design reconcile of spec AC-08a

## Context

Specify (2026-12-12) resolved OQ-3 of `contracts/public-api.md` by changing spec AC-08a: close input no longer discards input. The input direction stays open until input closed is delivered. Data the library has received stays readable, including data that arrives after the call, and the first read returning zero bytes ends the input. Design then relaxed spec US-02, AC-04 and AC-05 (2026-12-12): can read and can write come at least once per transition to ready and may also come when nothing is ready. The library has to choose whether close input calls the kernel's read shutdown, and how input closed is reached when the callback that called close input returns before a read returned zero. A loopback check by design on Linux with edge-triggered `epoll` (2026-12-12) found three things. After `shutdown` for reading, `recv` on an empty buffer returns zero (end of file), and data that arrives later is still accepted and readable. The read shutdown itself makes `epoll` report input ready (`EPOLLIN | EPOLLRDHUP`) once, also when unread data remains. Without a read shutdown, `recv` on an empty buffer returns "try again".

## Decision drivers

- Spec AC-08a (close operations), US-02 and AC-05 (read outcomes, relaxed readiness), AC-06 (end events), AC-16 (no re-entrant events).
- SAD §1 QG-3 faithful event delivery: no data lost after close input, which is what OQ-3 removed.
- SAD §1 QG-1 honest proof: every kernel call adds a trusted contract to the `Network.Linux` list (spec AC-14, N2; ADR-0003), and the proof must not rest on behaviour the manual pages do not document.
- SAD §1 QG-2: every connection still reaches exactly one terminal event.

## Considered options

1. **Read shutdown at the call, peek after the callback**: close input calls `shutdown` for reading. After the callback, the library peeks one byte (`recv` with `MSG_PEEK`), and if nothing remains it delivers input closed right after the callback.
2. **No read shutdown, peek after the callback**: close input only marks the slot. The first zero-byte read after the call ("try again" included) ends the input, and the same peek runs after the callback.
3. **Read shutdown at the call, can read set by the library after the callback**: close input calls `shutdown` for reading. If the callback returns before a read returned zero, the library sets pending can read itself, without a kernel call, and the Listener ends the input with a read that returns zero.

## Decision outcome

**Chosen:** Option 3 (owner's choice, 2026-12-12). The slot's rules are:

- Close input calls `shutdown` for reading and sets "input close requested". `Is_Input_Closed` stays false until the Manager delivers input closed, as for every other end event (SAD §6 rule).
- After close input, the first zero-byte read of any cause (end of file, "try again", failure) sets pending input closed. The event carries no error, or the Error kind and code for a failure.
- If the callback that called close input returns with no input closed pending, the Manager sets pending can read for that slot. The readiness that the read shutdown causes, and every later arrival of data, also set it. Once input closed is pending, no can read is delivered (AC-06).
- Close (both directions) still discards unread data, as before.

Owner's reason for the read shutdown: after it, the kernel itself reports drained input as end of file (`recv` returns 0, not "try again"). The library therefore reads until end of file exactly as after the peer's end of output. The rule that any zero-byte read after close input ends the input stays only as a safeguard: `recv(2)` and `shutdown(2)` do not document this behaviour, it was observed on loopback (2026-12-12), and no trusted contract relies on it.

Owner's reason for setting can read instead of peeking: a read inside the Listener already tells the library whether input remains, so a separate peek repeats it. Further reasons, from the recommendation the owner accepted: the relaxed spec US-02 allows a can read with nothing ready. Without the peek, `Network.Linux` needs no new trusted subprogram, and the library does not depend on the kernel reporting readiness after the read shutdown. Options 1 and 2 deliver input closed one callback earlier, but each needs the peek. Option 2 also avoids the extra readiness caused by the read shutdown, which the relaxed spec now allows anyway.

## Consequences

**Positive**
- No input is lost after close input; spec AC-08a holds for a Listener that reads until a read returns zero.
- No new kernel call and no new trusted contract (QG-1); `Network.Linux` keeps the calls it already had, since `shutdown` is needed for close output too.
- Reaching input closed does not depend on undocumented kernel behaviour: the library sets can read itself, and any zero-byte read ends the input.

**Negative**
- Input closed comes one callback later than with a peek: the Listener has to read once more, and that read returns zero.
- A Listener that, after close input, does not read when it receives can read never receives input closed or closed; its connection is released only by Shutdown (spec AC-08a, AC-18; SAD §11 accepted debt).

**Neutral**
- A Listener can receive two can read events in a row without new data: the one set by the library and the one caused by the read shutdown's readiness. The relaxed spec US-02 and AC-05 allow this, and a read then returns zero, which ends the input.
- Dropping the read shutdown later (option 2 without the peek) touches only `Network.Connections`.
- The public contract of `Close_Input` in `contracts/public-api.md` must change: its postcondition no longer states `Is_Input_Closed` (the `api` stage).

## Links

- Spec: [[../spec.md]] US-02, AC-05, AC-06, AC-08a, AC-14, §1 ¶4 (OQ-3), §8
- SAD: [[../sad.md]] §6 flow 5, §8, §11, §12
- Related ADR: [[0003-bind-the-kernel-through-one-trusted-package-with-direct-libc-imports]], [[0004-deliver-edge-triggered-readiness-through-pending-flags-per-slot]]
