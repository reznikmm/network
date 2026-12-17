---
status: Superseded by 0008
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-17"
feature_size: "M"
ticket: "split-stream-listener"
---

# 0005 — Retain typed ownership in manager slots

- **Status:** Superseded by 0008
- **Date:** 2026-12-16
- **Deciders:** Feature owner and architect

## Context

Connect moves an owning access value only on successful startup. Create_Listener transfers a fresh listener for an accepted socket. The Manager must keep that object alive through its final callback.

## Decision drivers

- Reject stream-only listeners at compile time.
- Preserve the caller's ability to free a listener after immediate failure.
- Retain one owner through setup, shutdown and terminal delivery.

## Considered options

1. Keep Connection_Listener_Access directly in Connecting and Connected slots, preserving the existing non-null slot invariant.
2. Move ownership into a private connection holder with explicit transfer and release operations. This could centralize cleanup, but adds a new ownership boundary and proof obligations at every slot transition.

## Decision outcome

Choose direct storage. Generic_Managers declares Connection_Listener_Access designating Connection_Listener'Class. Instantiate its Free after all primitives to avoid premature freezing. Keep the server overload separate. Connect uses an in out access parameter. Create_Listener returns a non-null value of that same access type. No narrowing conversion occurs in Deliver.

Immediate failure leaves the caller's pointer intact. Successful transfer clears it. Preserve the access value when transitioning to Connected. On Rejected or Closed, complete the callback before releasing the slot and freeing the listener exactly once.

## Consequences

- **Positive.** Both producers and the owning slot enforce the connection role statically.
- **Negative.** The manager remains responsible for coordinating slot reset and deallocation across both terminal paths.
- **Neutral.** Applications migrate allocator and Free calls to the manager's connection type. Server registration ownership is unchanged.

## Links

- [Specification](../spec.md) US-03 through US-05
- [Architecture](../sad.md) §5 and §6
- [ADR-0002](0002-define-connection-listeners-in-generic-managers.md)
