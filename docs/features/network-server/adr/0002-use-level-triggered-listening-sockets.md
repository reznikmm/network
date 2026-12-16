---
status: Accepted
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-16"
feature_size: "M"
ticket: "network-server"
---

# 0002 — Use level-triggered listening sockets

## Context

The existing poll set registers edge-triggered connections. An accept attempt can leave a queue nonempty, including after a resource error. Waiting for another edge alone could stall that queue.

## Decision drivers

- Keep listening after errors and recover after overload (AC-09, AC-10, N7).
- Give established connections time in the same event loop (AC-11, AC-12).
- Keep the polling logic in the proof scope (N1, N2).

## Considered options

1. Use level-triggered input and attempt one accept per reported listening socket.
2. Use edge-triggered input and drain the queue until it would block, with explicit retries after errors.
3. Use edge-triggered input and a bounded batch, tracking pending work across calls.

## Decision outcome

Choose option 1. Register listening sockets with EPOLLIN and omit EPOLLET. Preserve the existing edge mask for data connections. A ready listening socket gets one non-blocking accept attempt per wait. A would-block result means no connection is available. Report actual failures through Accept_Failed and keep the registration active. If capacity is exhausted after a successful accept, close the new descriptor before reporting Resources_Exhausted and skip the factory.

## Consequences

- **Positive.** A nonempty queue remains eligible on the next wait without a pending-accept flag. Acceptance work per wait is bounded.
- **Negative.** Bursts need repeated waits. Persistent resource errors can cause repeated immediate wakeups and failure callbacks.
- **Neutral.** Both registration modes share one poll set and event buffer.

## Links

- [Specification](../spec.md) US-03, US-04
- [SAD §4](../sad.md#4-solution-strategy)
- [Client readiness decision](../../network-spark/adr/0004-deliver-edge-triggered-readiness-through-pending-flags-per-slot.md)
- [Linux epoll semantics](https://man7.org/linux/man-pages/man7/epoll.7.html)
