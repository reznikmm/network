---
status: Accepted
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-17"
feature_size: "M"
ticket: "split-stream-listener"
---

# 0008 — Separate listener interfaces and own two objects per connection

- **Status:** Accepted
- **Date:** 2026-12-17
- **Deciders:** Feature owner and architect
- **Supersedes:** ADR-0002 and ADR-0005

## Context

Server admission, connection diagnostics and stream readiness have distinct lifetimes. GNATprove stops on derived interfaces in this project.

## Decision drivers

Enforce roles at compile time and retain both objects until the last terminal callback returns.

## Considered options

1. Store typed owners together in each manager slot.
2. Keep a separate table of stream owners indexed by slot. This separates storage but requires synchronization on release and reuse.

## Decision outcome

Choose option 1. Generic_Listeners supplies Stream_Listener and Context under ADR-0004. Generic_Managers defines independent Server_Listener and Connection_Listener interfaces. Connect consumes its owner only on success. Accepted supplies a fresh connection listener. Connected supplies a separate fresh stream listener before stream events. Rejected ends an unsuccessful outgoing attempt without creating a stream listener.

## Consequences

After both closures call Closed, then Disconnected. Release the stream listener first and the connection listener second after Disconnected returns. A slot cannot be reused until both releases finish. The extra object requires allocation and independent lifetime tests.

## Links

- [Specification](../spec.md) AC-01 and AC-05 through AC-10
- [Architecture](../sad.md) §§4–6
