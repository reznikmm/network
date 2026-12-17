---
status: Superseded by 0007
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-17"
feature_size: "M"
ticket: "split-stream-listener"
---

# 0001 — Expose TCP diagnostics through both stream views

- **Status:** Superseded by 0007
- **Date:** 2026-12-16
- **Deciders:** Feature owner and architect

## Context

Both directional callbacks receive Network.Streams.Stream'Class. A client cannot name the private Network.Connections.Connection. A final closure can arrive after the socket has been released.

## Decision drivers

- Keep transport diagnostics out of Network.Streams.Stream.
- Let clients copy the original failure from either callback without a live descriptor.
- Allow protocols to distinguish TCP support from a clean result when necessary.

## Considered options

1. Expose only a public TCP interface. Every general caller must check membership and convert.
2. Expose only a general query. Calling it is simple, but its result cannot establish support.
3. Expose both views. Keep a single implementation of the diagnostic lookup and document how to select the overload.

## Decision outcome

Choose both views. The private connection implements Network.TCP.Stream. The public package declares these operations.

```ada
with Network.Streams;
with Network.Errors;

package Network.TCP with SPARK_Mode is
   pragma Preelaborate;

   type Stream is limited interface and Network.Streams.Stream;

   function Last_Error
     (Self : Stream) return Network.Errors.Optional_Error
   is abstract
   with Global => null;

   function Last_Error
     (Self : Network.Streams.Stream'Class)
      return Network.Errors.Optional_Error
   with Global => null;
end Network.TCP;
```

The wrapper checks membership before converting and dispatches through the prefixed primitive.

```ada
package body Network.TCP with SPARK_Mode is
   function Last_Error
     (Self : Network.Streams.Stream'Class)
      return Network.Errors.Optional_Error is
     (if Self in Stream'Class then Stream'Class (Self).Last_Error
      else Network.Errors.No_Error);
end Network.TCP;
```

In Input_Closed and Output_Closed, respectively, clients can copy the value into application-defined Context fields. Both callbacks receive the general stream view.

```ada
Context.Input_Cause := Network.TCP.Last_Error (Stream);
```

```ada
Context.Output_Cause := Network.TCP.Last_Error (Stream);
```

The primitive reads the current callback's value from the connection, even after descriptor release. Every valid query outside that stream's failed directional callback returns No_Error. Neither operation requires an event precondition.

## Consequences

- **Positive.** The wrapper handles unrelated streams safely. Clients can explicitly test membership in Network.TCP.Stream'Class.
- **Negative.** For a variable declared as Network.TCP.Stream'Class, the package-qualified call is ambiguous. Use `Stream.Last_Error` for that view. GNAT 16.1 compiled both recommended forms in an isolated Ada 2022 probe and rejected the ambiguous form.
- **Neutral.** No_Error covers both an unrelated transport and a TCP stream with no visible failure. Silver verification remains part of implementation.

## Links

- [Specification](../spec.md) US-02, AC-02 through AC-04 and §8
- [Architecture](../sad.md) §4
