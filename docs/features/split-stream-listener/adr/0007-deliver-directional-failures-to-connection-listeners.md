---
status: Accepted
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-17"
feature_size: "M"
ticket: "split-stream-listener"
---

# 0007 — Deliver directional failures to connection listeners

- **Status:** Accepted
- **Date:** 2026-12-17
- **Deciders:** Feature owner and architect
- **Supersedes:** ADR-0001 and ADR-0003

## Context

A descriptor may already be closed when the last closure is delivered. The connection state retains independent input and output outcomes.

## Decision drivers

Preserve the original kind and code. Keep transport diagnostics out of stream handlers.

## Considered options

1. Deliver the retained value directly before each failed closure.
2. Queue paired diagnostic and closure events at failure time. This requires additional state to preserve ordering and suppress repeats.

## Decision outcome

Choose option 1. Consume the directional outcome once and keep its value locally through dispatch. On failure call Input_Failed or Output_Failed before the matching closure. On clean closure send only a false flag. A shared failure supplies the same value twice, once per direction. Separate failures preserve separate values. No order is required between directions.

## Consequences

A copied cause survives disconnection. Remove the public TCP lookup layer and callback snapshot. The private Connection implements Network.Streams.Stream directly. Tests must distinguish recipients and directions even when slots are reused.

## Links

- [Specification](../spec.md) AC-02 through AC-04 and AC-10
- [Architecture](../sad.md) §§4–6
