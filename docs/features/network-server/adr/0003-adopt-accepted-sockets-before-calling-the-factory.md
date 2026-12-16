---
status: Accepted
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-16"
feature_size: "M"
ticket: "network-server"
---

# 0003 — Adopt accepted sockets before calling the factory

## Context

An accepted TCP socket is already established. The existing Watch contract requires a Connecting transport with no pending event. A fresh Listener must receive Connected first.

## Decision drivers

- Call the factory exactly once for an admitted connection (AC-06, AC-07).
- Reuse established Stream behavior and preserve client scenarios (AC-08, AC-16).
- Avoid leaks on registration failure (N3, N7).

## Considered options

1. Add Adopt to register and initialize an established connection in one operation.
2. Initialize the connection separately and broaden Watch to support both states.
3. Stage the socket in Connecting, use Watch and explicitly complete establishment.

## Decision outcome

Choose option 1. After finding capacity, the Manager passes the accepted descriptor and free slot index to Network.Connections.Adopt with the shared poll set. Adopt takes responsibility for the descriptor on entry. If registration fails, Adopt closes it once and leaves the Connection closed. The Manager reports the original error through Accept_Failed without calling the factory or closing the descriptor again.

On success the Connection owns the registered descriptor, has both directions open and has Connected pending first. The Manager calls the corresponding factory once with the remote IPv4 address, port and Context. It moves the fresh non-null Listener and Connection into a Connected slot and uses Deliver. The factory must satisfy its contract.

## Consequences

- **Positive.** Registration failure creates no orphan Listener. Watch keeps its client precondition.
- **Negative.** A second initialization path needs proof of registration, cleanup and first-event ordering.
- **Neutral.** Both directions share Stream operations, half-close and terminal delivery after installation.

## Links

- [Specification](../spec.md) US-02, US-03
- [SAD §4](../sad.md#4-solution-strategy)
- [ADR-0001](0001-use-four-discriminated-slot-states.md)
- [ADR-0002](0002-use-level-triggered-listening-sockets.md)
