---
status: Accepted
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-12"
feature_size: "S"
ticket: "network-spark"
---

# 0004 — Deliver edge-triggered readiness through pending flags per slot

- **Status:** Accepted
- **Date:** 2026-12-11
- **Deciders:** Max Reznik (Library maintainer), with Claude during the design walk
- **Amended:** 2026-12-12 — after clarify a read or write reports only a byte count (spec AC-04, AC-05); the readiness flag is cleared on the kernel's "try again"; event processing per spec AC-17; no wake-up in v1 (ADR-0005 deprecated).
- **Amended:** 2026-12-12 — spec US-02, AC-04 and AC-05 now promise can read and can write at least once per transition to ready and allow extra ones with no upper bound; after close input, any zero-byte read sets pending input closed, and if the callback that called close input returns before such a read, the Manager sets pending can read itself (ADR-0007).
- **Amended:** 2026-12-13 (review 2026-12-12, F10) — no separate readiness flag is kept: it was written but never read. An edge sets pending can read or can write, and the kernel's "try again" changes nothing; after close input a failed read still ends both directions (spec AC-07).

## Context

The spec requires at least one readiness event per transition to ready (extra ones are allowed), with the Listener reading until a read returns zero bytes (US-02, AC-05); no callback while another is running, with pending events delivered afterwards (AC-16); and a strict order of end events, with closed last and exactly once (AC-06). The devil's-advocate review of the prototype found one-shot readiness notifications that stall a Listener and events delivered during or after the closing callback (spec §1). The Manager's internal state and its use of `epoll` follow from how events are detected and queued.

## Decision drivers

- SAD §1 QG-3 faithful event delivery (spec AC-04, AC-05, AC-16, AC-17, N4, N5).
- SAD §1 QG-2 exactly one terminal event per connection (spec AC-06, AC-07).
- SAD §1 QG-1: bounded state is easier to prove than an unbounded queue (spec N1).

## Considered options

1. **Edge-triggered `epoll` with readiness and pending-event flags per slot** — `EPOLLET`; a readiness flag per direction is set on an edge and cleared when the kernel answers a read or write with "try again" (the Listener sees zero bytes); each slot has a set of pending events instead of a queue entry; the Manager delivers them one at a time.
2. **Level-triggered `epoll` with interest-mask switching** — the kernel repeats readiness while data remains; the library removes a direction from the interest mask (`EPOLL_CTL_MOD`) after delivering and restores it after "try again".

## Decision outcome

**Chosen:** Option 1. It matches the spec's semantics directly, needs no extra system call per transition (and so no extra trusted contract), and its bounded per-slot flags cannot overflow. Operations called inside a callback (write, read, close a direction) only change the slot's state and flags; the Manager delivers pending events after the callback returns, in the order the connection state machine allows (connected or rejected; can read / can write; input closed; output closed; closed). Event processing (spec AC-17) waits once, with a zero timeout if any slot already has pending events, and then delivers pending events until none remain, including those caused by operations inside callbacks. The cause of a zero-byte read or write ("try again", end of input, failure) stays in the slot: "try again" clears the readiness flag, the other two set pending end events; after close input every zero-byte read sets pending input closed (ADR-0007).

## Consequences

**Positive**
- No re-entrancy by construction: callbacks are only called from the Manager's delivery loop (AC-16).
- The end-event order (AC-06) is an invariant of the per-slot state machine, which the proof tool can check.
- Memory is bounded: at most one pending event of each kind per slot.

**Negative**
- A bookkeeping bug in the readiness flags stalls a Listener silently (the kernel will not repeat an edge); AC-05, AC-15 and the 100-run stability check (N5) are the guard.
- A Listener that stops reading before a read returns zero bytes is not promised a further can read until new data arrives, and one that returns from can write without writing is not promised a further can write until the next transition to writable; v1 has no way to wake it (ADR-0005 deprecated, SAD §11 accepted debt).

**Neutral**
- Switching to level-triggered mode later is local to the Manager body and `Network.Linux`.

## Links

- Spec: [[../spec.md]] US-02, AC-04, AC-05, AC-06, AC-16, AC-17, N5
- SAD: [[../sad.md]] §4, §6
- Related ADR: [[0001-move-listeners-into-a-bounded-slot-array]], [[0003-bind-the-kernel-through-one-trusted-package-with-direct-libc-imports]], [[0007-shut-down-reading-on-close-input-and-deliver-can-read-until-a-read-returns-zero]]
