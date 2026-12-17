---
status: Superseded by 0007
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-17"
feature_size: "M"
ticket: "split-stream-listener"
---

# 0003 — Scope Current_Error to directional callbacks

- **Status:** Superseded by 0007
- **Date:** 2026-12-16
- **Deciders:** Feature owner and architect

## Context

Network.Connections.Take_Event copies Input_End or Output_End before it can release the descriptor. Network.Generic_Managers.Deliver receives that Optional_Error. A listener can still query the connection object after descriptor release.

## Decision drivers

- Prevent stale and cross-stream diagnostics.
- Keep repeated reads stable while the remaining direction may change.
- Preserve the existing serialized delivery order and the Silver proof boundary.

## Considered options

1. Store a snapshot in Connection_Data.Current_Error. This costs one Optional_Error per connection and isolates reads from pending state.
2. Store an active direction and read Input_End or Output_End. This saves the copy but requires preserving those fields through release and every operation inside the callback.

## Decision outcome

Choose the snapshot. Initialize Current_Error to No_Error. Keep writes inside private Network.Connections operations called by Deliver. Their contracts preserve the descriptor, lifecycle state, pending events and both end causes. The setter accepts Released connections. Last_Error reads only Current_Error and requires no descriptor.

After Take_Event, for either directional closure, publish its returned value, dispatch with Error.Is_Error, then clear Current_Error to No_Error before the next event. A clean closure publishes No_Error. Only this dispatch path publishes a failure. A shared failure uses the same original kind and code for both deliveries, clearing the snapshot between them. Stream operations while a callback runs preserve the snapshot even if they queue another event.

The existing SPARK application model assumes callbacks return normally and dispatch is serialized. No exception is suppressed. Rejected uses the extracted Error value directly and never publishes a stream diagnostic.

## Consequences

- **Positive.** A copied value survives callback return and slot reuse. Simultaneous pending causes stay private.
- **Negative.** Each connection gains storage and every directional dispatch requires cleanup.
- **Neutral.** Descriptor release still occurs inside Take_Event. Listener release still follows the terminal callback.

## Links

- [Specification](../spec.md) US-02, AC-02 through AC-04 and AC-08a
- [Architecture](../sad.md) §4 and §6
- [ADR-0001](0001-expose-tcp-diagnostics-through-both-stream-views.md)
