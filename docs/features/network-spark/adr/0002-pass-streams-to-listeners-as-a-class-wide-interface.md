---
status: Accepted
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-11"
feature_size: "S"
ticket: "network-spark"
---

# 0002 — Pass Streams to Listeners as a class-wide interface

- **Status:** Accepted
- **Date:** 2026-12-11
- **Deciders:** Max Reznik (Library maintainer), with Claude during the design walk

## Context

Every Listener callback receives the Stream it reads from and writes to (spec US-02, §1 ¶4). During the design walk the owner asked whether an Application developer can build own streams on top of the library — for example a base64 layer over the byte stream — and how such streams would be owned. Whether the callback parameter is a concrete type or an interface decides this, and changing it later rewrites the signature of every callback in every Listener.

## Decision drivers

- SAD §1 QG-1 honest proof: contracts must stay provable at Silver (spec N1).
- SAD §1 QG-3 faithful event delivery: Listener behaviour must be checkable (spec AC-04, AC-05).
- Owner question during the walk: composition of stream layers by the Application developer.
- SAD §2: a Listener cannot own other Listeners through access values, so composition must work by value.

## Considered options

1. **A limited interface `Stream`, received as `in out Stream'Class`** — the library's TCP stream is one implementation; an application layer can supply another.
2. **A concrete limited private `Stream` type** — a record with the descriptor and state flags; callbacks receive `in out Stream`.

## Decision outcome

**Chosen:** Option 1. A decorator Listener that holds the inner Listener and an in-memory stream by value, reads raw bytes from the real `Stream'Class`, and calls the inner Listener with its own stream proved on a sketch (11 of 11 checks, 2026-12-11). Option 2 has the simplest contracts but makes layering and socket-free Listener tests impossible, and switching later breaks every Listener.

## Consequences

**Positive**
- Application developers can stack layers chosen at compile time (a generic decorator over the inner Listener type).
- Listeners can be tested against an in-memory stream without sockets.
- Close to the prototype's `Network.Streams` shape.

**Negative**
- One more level of dispatching: Stream contracts are class-wide (`Pre'Class`, `Post'Class`) and must fit every implementation, which is more proof work than plain `Pre`/`Post`.
- Layers cannot be chosen at run time: a Listener cannot own another Listener through an access value.

**Neutral**
- The `Stream` interface does not depend on the Context, so it lives outside the generic package and is proved once.
- An in-memory stream implementation is not required for v1 and can be added later without changing the API.

## Links

- Spec: [[../spec.md]] US-02, US-03, §1 ¶4
- SAD: [[../sad.md]] §4, §5
- Related ADR: [[0001-move-listeners-into-a-bounded-slot-array]]
