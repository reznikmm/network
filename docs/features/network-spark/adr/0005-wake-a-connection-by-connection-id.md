---
status: Deprecated
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-12"
feature_size: "S"
ticket: "network-spark"
---

# 0005 — Wake a connection for reading or writing by its connection identifier

- **Status:** Deprecated (2026-12-12)
- **Date:** 2026-12-12
- **Deciders:** Max Reznik (Library maintainer), with Claude during the design walk

> **Deprecated 2026-12-12** by the owner during the design reconciliation after clarify: v1 keeps reads and writes inside callbacks only and has no wake-up mechanism, to start simpler. `Connection_Id`, `Request_Write` and `Request_Read` are not part of v1, and no acceptance criterion was added. A later version may revive this decision; when it does, the owner also wants requests from inside callbacks (for a proxy between two connections). Passing the whole Manager to a callback is not possible in SPARK (the Listener being called is part of the Manager, which would alias); a request table kept apart from the slots and passed to callbacks as a `Requester'Class` parameter was discussed, and so was handing out an access value instead of an identifier, which SPARK ownership rules exclude (one owner per access value, and borrows cannot be stored). The stall this decision addressed is recorded as accepted debt in SAD §11.

## Context

With edge-triggered readiness (ADR-0004) a Listener receives can write once per transition to writable. If it has nothing to send at that moment and returns, the socket stays writable, no new edge arrives, and the Listener never gets can write again — while the application has no access to the Stream outside callbacks (ADR-0001). The same holds for reading: a Listener that stops reading before "no data for now" (for example because its own buffer is full) gets no further can read until new data arrives. Data for a connection can appear in the Context from application code between event-processing calls or from a callback of another connection. The owner raised this scenario during the §8 walk; the spec has no acceptance criterion for it yet.

## Decision drivers

- SAD §1 QG-3 faithful event delivery: no silently stalled Listener (spec §1 failure modes, AC-05).
- SAD §1 QG-1: a simple, provable Manager.
- ADR-0001: the application owns no Listener or Stream after Connect.
- SAD §6: all reads and writes happen inside callbacks; the Stream's closed state is stable during a callback.

## Considered options

1. **Connection identifier plus a request** — Connect returns a `Connection_Id` value (slot index and generation counter); `Request_Write (Manager, Id)` and `Request_Read (Manager, Id)` ask the Manager to deliver can write or can read again.
2. **A unique write token lent to the application** — an owning token gives the application the right to write through the Manager outside callbacks and must be returned or destroyed.
3. **The Manager polls the Listener** — a `Wants_To_Write (Self, Context)` function is asked for every writable slot before each wait.

## Decision outcome

**Chosen:** Option 1. It keeps every read and write inside callbacks and the application owning nothing; requests are plain values, and a stale or closed identifier is a harmless request that reports it did nothing. If the direction is ready, the next event processing delivers the event; if not, the event arrives with the next edge anyway. Option 2 splits the write path in two and leaves open when the token is returned; option 3 polls every slot on each loop and risks a busy loop.

## Consequences

**Positive**
- A Listener can always be woken; no stall when data arrives late.
- The generation counter makes a reused slot unreachable through an old identifier.

**Negative**
- Requests are made between event-processing calls, so a proxy that receives data in one connection's callback wakes the other connection only after the current event processing returns (one loop turn of delay).
- The application keeps identifiers in its Context and must tolerate stale ones.

**Neutral**
- Allowing requests from inside callbacks (an extra callback parameter) can be added later; it would change every callback signature.
- Not in v1 (see the deprecation note above).

## Links

- Spec: [[../spec.md]] US-02, AC-05
- SAD: [[../sad.md]] §8, §11
- Related ADR: [[0001-move-listeners-into-a-bounded-slot-array]], [[0004-deliver-edge-triggered-readiness-through-pending-flags-per-slot]]
