---
status: Accepted
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-16"
feature_size: "M"
ticket: "network-server"
---

# 0005 — Process existing connections before accepting new ones

## Context

A single wait can report both a connection ending and a listening socket ready for acceptance. Poll events identify slots by index. Capacity can change during terminal delivery.

## Decision drivers

- Reuse capacity after cleanup and reject excess connections consistently (AC-09, N7).
- Drive both directions in one loop with sequential callbacks (AC-11, AC-12).
- Preserve client event delivery (AC-16).

## Considered options

1. Process and deliver existing connection events before accepting new connections.
2. Accept first using the capacity available before terminal delivery.
3. Process events and deliver callbacks in kernel return order.

## Decision outcome

Choose option 1. Wait once, apply all existing connection events, drain their callbacks and release completed slots, process ready listening sockets, then deliver pending events for new connections. Consume each connection event before any slot can be reused. In the acceptance phase inspect only listening slots, whose identities remain stable throughout the call.

## Consequences

- **Positive.** An incoming connection can use a slot released in the same call. Old readiness cannot reach its new occupant.
- **Negative.** Acceptance waits for existing callbacks to return. Separate phases require extra passes over bounded data.
- **Neutral.** Multiple ready listening sockets still compete for available slots. This decision provides no priority guarantee among them.

## Links

- [Specification](../spec.md) US-03, US-04
- [SAD §6](../sad.md#6-runtime-view)
- [ADR-0001](0001-use-four-discriminated-slot-states.md)
- [ADR-0002](0002-use-level-triggered-listening-sockets.md)
