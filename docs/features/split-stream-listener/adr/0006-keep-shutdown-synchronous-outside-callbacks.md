---
status: Accepted
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-17"
feature_size: "M"
ticket: "split-stream-listener"
---

# 0006 — Keep Shutdown synchronous outside callbacks

- **Status:** Accepted
- **Date:** 2026-12-17
- **Deciders:** Feature owner and architect

## Context

Shutdown can dispatch terminal callbacks and free listeners. Calling it from an active callback on the same Manager could destroy the object executing that callback. The earlier batch proposal also changed the return guarantees of two public operations.

## Decision drivers

- At most 1 active callback per Manager.
- Preserve ownership through terminal callback return and support SPARK Silver analysis.
- Keep application stop policy independent of the five stream operations.

## Considered options

1. Let the application call Shutdown outside callbacks. The application controls the event loop and may carry a stop flag in Context.
2. Accept a nested Shutdown call and store a pending request in the Manager. This requires access to the active Manager and conditional postconditions on both operations.
3. Supply a dedicated request parameter to callbacks. This makes the target explicit but changes the listener signatures.
4. Require a request protocol in Context. This couples a shared application type to manager identity and shutdown policy.

## Decision outcome

Choose option 1. A callback must never call Shutdown on its dispatching Manager, even from a shutdown callback. The rule is a caller obligation. Neither GNATprove analysis of the library nor an open-state check provides a runtime guard for arbitrary Ada clients.

Process_Events finishes ordinary dispatch and returns with the Manager open. The application may then call Shutdown. Reject still-pending attempts with Other and code 0. Close remaining established directions cleanly, preserve recorded failures and deliver outstanding terminal callbacks exactly once. Return only after closing the Manager and releasing every listener.

## Consequences

The implementation needs no processing or shutdown-request flags for this feature. An application that wants to stop from Can_Read must communicate with its own event loop. A stop flag cannot interrupt the active event batch. Test this path with multiple connections and verify callback depth and release order.

## Links

- [Specification](../spec.md) AC-06a and AC-08b
- [Architecture](../sad.md) §§2, 4
- [Review](../_review/review-2026-12-17.md) finding 4
