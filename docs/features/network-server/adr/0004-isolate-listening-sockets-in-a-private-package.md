---
status: Accepted
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-16"
feature_size: "M"
ticket: "network-server"
---

# 0004 — Isolate listening sockets in a private package

## Context

Listening sockets live until Manager shutdown and can accept multiple connections. The existing Connection implements Stream and owns a single byte connection. The generic Manager coordinates application callbacks and shared capacity.

## Decision drivers

- Keep listening after an acceptance failure or overload (AC-09, AC-10).
- Preserve established connection behavior and release all resources on shutdown (AC-08, AC-14).
- Keep socket lifecycle logic inside the Silver proof scope (N1, N2).

## Considered options

1. Introduce the private child package Network.Listening_Sockets with its own socket type and contracts.
2. Add a separate listening socket type to Network.Connections so both types share private implementation details.
3. Keep the descriptor in the Manager slot and call Network.Linux and Network.Polls directly from Network.Generic_Managers.

## Decision outcome

Choose option 1. Network.Listening_Sockets handles socket creation, binding, listening, poll registration, non-blocking acceptance and closure. It cleans up partial setup on failure. Its contracts describe the lifetime of the listening descriptor independently of the application Context and callback types.

A successful accept transfers a distinct descriptor and remote endpoint to the Manager. The listening socket remains registered. The Manager closes an excess descriptor before reporting overload. Otherwise it transfers the descriptor to Network.Connections.Adopt, which owns cleanup on registration failure. Only the Manager invokes application callbacks.

## Consequences

- **Positive.** The listening lifecycle can be verified independently of generic callback dispatch and Stream operations.
- **Negative.** A descriptor crosses package boundaries. Proof and tests must cover each transfer and check that no failure path closes a descriptor twice or leaks it.
- **Neutral.** The public entry point remains Listen on the Manager. Both socket types share the existing poll set.

## Links

- [Specification](../spec.md) US-01, US-02, US-03, US-05
- [SAD §5](../sad.md#5-building-block-view)
- [ADR-0002](0002-use-level-triggered-listening-sockets.md)
- [ADR-0003](0003-adopt-accepted-sockets-before-calling-the-factory.md)
