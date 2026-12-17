---
status: Accepted
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-16"
feature_size: "M"
ticket: "split-stream-listener"
---

# 0004 — Pass the listener instance to managers

- **Status:** Accepted
- **Date:** 2026-12-16
- **Deciders:** Feature owner and architect

## Context

Moving Stream_Listener out of the manager makes Context and type identity part of the generic boundary. Separate instantiations with identical actual types still declare distinct listener types.

## Decision drivers

- Share a protocol interface across consumers.
- Preserve the limited, potentially indefinite application Context and its identity.

## Considered options

1. Instantiate Generic_Listeners inside each manager from its existing Context parameter. Clients could keep the original manager instantiation but would have to obtain the matching stream role through it.
2. Pass a pre-existing instance as a formal package. Protocols and managers can share that instance directly.

## Decision outcome

Choose option 2. Network.Generic_Listeners takes `type Context (<>) is limited private;`. Replace the formal type in Network.Generic_Managers with a formal package.

```ada
generic
   with package Listeners is new Network.Generic_Listeners (<>);

package Network.Generic_Managers with SPARK_Mode is
   --  Manager operations use Listeners.Context.
end Network.Generic_Managers;
```

Instantiate in dependency order, substituting Arbitrary_Context in Network.Proof_Instantiation.

```ada
package Listeners is new Network.Generic_Listeners (My_Context);

package Managers is new Network.Generic_Managers (Listeners);
```

## Consequences

- **Positive.** The manager sees Listeners.Context without repeating the actual type.
- **Negative.** Every manager instantiation changes, including the proof harness.
- **Neutral.** GNAT 16.1 compiled the revised generic boundary and Network.Proof_Instantiation in an isolated Ada 2022 copy. This establishes type compatibility only.

## Links

- [Specification](../spec.md) US-01 and US-05
- [Architecture](../sad.md) §4
- [ADR-0002](0002-define-connection-listeners-in-generic-managers.md)
