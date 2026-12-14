---
status: Accepted
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-12"
feature_size: "S"
ticket: "network-spark"
---

# 0001 — Move Listeners into a bounded slot array owned by the Manager

- **Status:** Accepted
- **Date:** 2026-12-11
- **Deciders:** Max Reznik (Library maintainer), with Claude during the design walk
- **Amended:** 2026-12-12 — after clarify removed spec AC-12 and design changed AC-02b and AC-03: the Listener moves only on a successful Connect; references to AC-12 removed.

## Context

The spec makes the Manager the owner of every Listener and Stream handed to it, and requires that callbacks receive the Stream and the Context as parameters, never as pointers (spec §1 ¶4). SPARK ownership rules forbid aliasing of owning access values, so the Manager must take the Listener away from the Application developer. The spec also asked design to verify that `sparklib` formal containers can hold the owned values; that verification failed (SAD §2 Technical), and the spec dropped the requirement on 2026-12-12: `SPARK.Containers.Formal.Vectors` rejects owning access elements, and a wrapping record is rejected by the container's own `Copy_Element` instantiation check.

## Decision drivers

- SAD §1 QG-1 honest proof: 0 unproved checks at Silver (spec N1).
- SAD §1 QG-2 no leaked connection: exactly one terminal event and one release point per connection (spec AC-06, AC-07, N3).
- Spec AC-02, AC-02b, AC-03: on any Error kind returned by Connect the Application developer keeps the Listener; after rejected or closed the Manager releases it.
- Spec abuse case: descriptor exhaustion returns "resources exhausted".
- Owner direction (idea brief §1): event-driven Listener interfaces with `Global => null`.

## Considered options

1. **Move an owning `Listener'Class` access value into a slot of a bounded array** — the Listener is a limited interface in the generic over the Context; Connect takes the access value `in out` and leaves it `null`; the Manager keeps it in `Slots (1 .. Capacity)` next to the connection state.
2. **Take the Listener as a generic formal type** — `type Listener is private` plus formal callback procedures; values live in a `sparklib` formal vector; one Listener type per instantiation.

## Decision outcome

**Chosen:** Option 1. It keeps interfaces and several Listener types per Manager (owner direction), it proved on a sketch with an arbitrary Context (13 of 13 checks, gnatprove FSF 16.2, 2026-12-11), and the fixed capacity gives an honest "resources exhausted" instead of an unprovable allocation failure. Option 2 would let `sparklib` hold everything but forces one Listener type per instantiation and copies Listener values on insertion.

## Consequences

**Positive**
- Ownership is visible to the proof tool: after a successful Connect the caller's access value is `null`, and after a failed one it is unchanged (postcondition), so reuse of a handed-over Listener fails the proof.
- Callbacks receive `Self`, the Stream and the Context as `in out` parameters; no reference can escape a callback.
- One place frees each Listener: the Manager, after delivering rejected or closed.

**Negative**
- Capacity is fixed when the Manager is created; Connect fails with "resources exhausted" when every slot is in use.
- Dispatching calls need class-wide contracts (`Pre'Class`, `Post'Class`) that every Listener honours.
- A Listener type cannot contain owning access components (SPARK forbids owning components in tagged extensions, checked 2026-12-11), so a Listener holds its own state, including nested Listeners, by value.
- The Manager holds owning values and needs an explicit release procedure; otherwise the proof tool reports a possible memory leak at the end of the Manager's scope.
- `sparklib` is not used for the Listener table (owner-accepted debt, SAD §11).

**Neutral**
- Moving the table into a `sparklib` container later is local to the Manager body if a container accepting owning elements is found.

## Links

- Spec: [[../spec.md]] §1 ¶4, AC-02, AC-02b, AC-03, AC-06, AC-07
- SAD: [[../sad.md]] §4, §2, §11
- Related ADR: [[0002-pass-streams-to-listeners-as-a-class-wide-interface]]
