---
status: Accepted
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-16"
feature_size: "M"
ticket: "network-server"
---

# 0001 — Use four discriminated slot states

## Context

The client Manager finds free slots by testing for a null Listener. A listening socket owns a Server_Listener and has no connection Listener, so this test would allow Connect to overwrite a live socket.

## Decision drivers

- Share one capacity across both directions and all listening sockets (AC-05, AC-11).
- Release each owned object once and preserve Silver proof (AC-14, N1, N3).

## Considered options

1. Keep all fields in one record and constrain combinations with a predicate.
2. Use a discriminated record with one common kind for all data connections.
3. Extend Connection_State with Listening and reuse the connection descriptor.
4. Distinguish Connecting and Connected in the discriminant, sharing their fields.
5. Give Connecting and Connected separate variant branches.
6. Add Released to the slot discriminant to model pending terminal delivery.

## Decision outcome

Choose option 4. Available has no resources. Listening owns a listening socket and a Server_Listener. Connecting and Connected share a Connection and Listener. The separate kinds distinguish pending outgoing attempts from established connections while keeping the same ownership layout.

On outgoing establishment, reconstruct the slot with kind Connected before delivering Connected, preserving ownership of both fields. Incoming connections enter Connected directly. Transport release leaves the slot kind intact until Rejected or Closed returns and the Manager frees the Listener. Only Available can be reused. Shutdown also closes each listening socket and frees its Server_Listener.

## Consequences

- **Positive.** The variant prevents simultaneous server and connection ownership. A listening socket needs no Stream operations.
- **Negative.** The Manager must keep slot and transport transitions consistent. Verify whole-record moves and terminal cleanup against the real Connection and Manager invariants during integration.
- **Neutral.** Slot indices still identify registrations. The capacity remains fixed.

## Proof experiment

On 2026-12-16, GNATprove FSF 16.2.0 at level 1 discharged all 24 checks in an isolated generic model (3 flow checks and 21 prover checks). There were no flow warnings, unproved checks or justifications. A separate executable observed the original marker through a dispatching callback after the transition.

Initialize every element explicitly. The initial model without an array aggregate produced three initialization diagnostics. The following fragments show the array initialization and the whole-record assignment for an unconstrained Connecting slot with a non-null Listener.

```ada
Slots : Slot_Array (1 .. Capacity) :=
  [others => (Kind => Available)];
```

```ada
Self :=
  (Kind       => Connected,
   Listener   => Self.Listener,
   Connection => Self.Connection);
```

The model used an owning access-to-class-wide Listener and a tagged descriptor record. It checked that the new slot retained a non-null owner and the same descriptor value, then freed the Listener and returned the slot to Available. The marker check ran outside the proof. The actual Connection, kernel resources and Manager shutdown remain in scope for integration verification (SAD §11, R1).

## Links

- [Specification](../spec.md) US-01, US-04, US-05
- [SAD §4](../sad.md#4-solution-strategy)
- [ADR-0003](0003-adopt-accepted-sockets-before-calling-the-factory.md)
