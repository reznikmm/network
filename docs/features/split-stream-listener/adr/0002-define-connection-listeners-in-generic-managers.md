---
status: Superseded by 0008
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-17"
feature_size: "M"
ticket: "split-stream-listener"
---

# 0002 — Define connection listeners in Generic_Managers

- **Status:** Superseded by 0008
- **Date:** 2026-12-16
- **Deciders:** Feature owner and architect

## Context

A protocol needs five stream callbacks. Rejected carries Network.Errors.Error, which would introduce a transport dependency into any package declaring the connection role.

## Decision drivers

- Allow independent protocol compilation.
- Require setup callbacks at both connection entry points.
- Keep the number of generic instances small.

## Considered options

1. Keep both interfaces in Generic_Managers. Protocol extensions would depend on the manager.
2. Extract both into Generic_Listeners. This shares connection types across managers but brings Network.Errors into the base package.
3. Put the connection role in a generic child. This isolates dependencies but adds another instantiation.
4. Put only the stream role in Generic_Listeners and derive the connection role in Generic_Managers.

## Decision outcome

Choose option 4. Network.Generic_Listeners depends only on Network.Streams. Its limited interface Stream_Listener declares abstract Can_Read, Can_Write, Input_Closed, Output_Closed and Closed. Only the directional closures take Boolean Error. Closed takes only Self and Context.

Network.Generic_Managers derives the connection role from the supplied instance.

```ada
type Connection_Listener is
  limited interface and Listeners.Stream_Listener;
```

Declare Connected and Rejected as abstract primitives. Connected requires both directions open. Rejected receives Network.Errors.Error and no Stream. Keep Server_Listener and endpoint types in this package.

## Consequences

- **Positive.** Protocols compile without importing managers or Network.Errors.
- **Negative.** Different manager instances define distinct connection roles.
- **Neutral.** Accepted connections require a concrete Rejected implementation even though the Manager only sends Rejected for outgoing attempts.

## Links

- [Specification](../spec.md) US-01 and AC-09
- [Architecture](../sad.md) §4
- [ADR-0004](0004-pass-the-listener-instance-to-managers.md)
