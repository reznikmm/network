---
status: Draft
feature_size: M
target_surface: library-sdk
updated_at: "2026-12-16"
---

# Public API — network-server

An application can listen and connect through one Manager. Each admitted peer gets its own Listener and the existing bidirectional Stream. This draft extends [Network.Generic_Managers](../../../../source/network-generic_managers.ads) and [Network.Errors](../../../../source/network-errors.ads). See the [origin and coverage tables](api-sync-report.md) for the design sources.

## Register a server

The following additions belong in the visible part of Network.Generic_Managers after Connect. The proposed factory name and public numeric types keep the private address parser out of application code.

```ada
   type Octet is range 0 .. 255;

   type IPv4_Octets is array (1 .. 4) of Octet;

   type Port_Number is range 1 .. 65_535;

   type Server_Listener is limited interface;

   type Server_Listener_Access is access Server_Listener'Class;

   procedure Create_Listener
     (Self           : in out Server_Listener;
      Remote_Address : IPv4_Octets;
      Remote_Port    : Port_Number;
      Context        : in out Generic_Managers.Context;
      Listener       : out Listener_Access)
   is abstract
   with Global => null, Post'Class => Listener /= null;

   procedure Accept_Failed
     (Self    : in out Server_Listener;
      Error   : Network.Errors.Error;
      Context : in out Generic_Managers.Context)
   is abstract
   with Global => null;

   procedure Listen
     (Self     : in out Open_Manager;
      Address  : String;
      Server   : in out Server_Listener_Access;
      Error    : out Network.Errors.Optional_Error)
   with
     Global => null,
     Pre    => Server /= null and not Error'Constrained,
     Post   =>
       (if Error.Is_Error then Server /= null else Server = null)
       and (if Error.Is_Error
              and then Error.Value.Kind = Network.Errors.Invalid_Address
            then Error.Value.Code = 0);
```

For example, with an open Manager, an owned Server and an unconstrained Error, call
`Listen (Manager_Instance, "127.0.0.1:8080", Server, Error)`.
Success returns No_Error as soon as registration completes. Server becomes null and the Manager owns the object until Shutdown. Each registration consumes one slot from the same Capacity as outgoing and admitted connections. With two free slots, listening on ports 8080 and 8081 leaves none for a third registration.

Evaluate these cases in order. Every failure leaves Server pointing to the original object, releases all resources acquired by the attempt and invokes no callback. Read Error.Value only when Error.Is_Error is true.

| Condition | Error.Value.Kind | Error.Value.Code |
|---|---|---|
| Invalid endpoint, including `127.0.0.1:0`, even at capacity | Invalid_Address | 0 |
| Valid endpoint and no free slot | Resources_Exhausted | 0 |
| Exclusive bind conflict | Address_In_Use | Original EADDRINUSE code |
| Other setup failure | Shared converter result | Original system code for kernel failures |

[Parse](../../../../source/network-addresses.ads) requires four dotted decimal octets in 0 .. 255 followed by a colon and a decimal port in 1 .. 65_535. Reject leading zeros and whitespace before any socket operation.

Add Address_In_Use to Error_Kind with a nonempty English Description. The shared converter maps EADDRINUSE in both directions and preserves all other mappings ([ADR-0006](../adr/0006-map-address-in-use-in-the-shared-error-converter.md)). Callers with exhaustive case statements must cover the new literal.

## Drive admission and callbacks

Call `Process_Events (Manager_Instance, State, 0.0)` to poll without waiting. The Manager finishes existing connection callbacks and reclaims completed slots first. It tries one non-blocking accept per ready listening socket per wait, then dispatches events for new connections. All callbacks run serially, including during Shutdown. Each receives the application's Context. A previous slot occupant's readiness never reaches its successor.

| Accept outcome | Action on the corresponding Server_Listener |
|---|---|
| Queue empty or would-block | Return silently. |
| Actual accept error | Call Accept_Failed with the mapped Error and original kernel code, even for resource failures. |
| Accepted at capacity | Close the excess socket first, then call Accept_Failed with (Resources_Exhausted, 0). |
| Accepted but registration fails | Adopt closes the socket before Accept_Failed receives the original Error. |
| Registered successfully | Call Create_Listener exactly once with the peer's octets in written order, port and Context. |

All failure paths skip the factory and keep listening. For example, after an overload notification, releasing a connection allows a later peer such as `127.0.0.1:49152` to reach Create_Listener with `[127, 0, 0, 1]` and `49152`. The application must provision enough storage and transfer a fresh non-null Listener. Returning null violates the postcondition. The library never logs or persists peer addresses or payloads.

## Exchange bytes and shut down

With three slots, listen on loopback and use Connect on the same Manager for the other end. The admitted Listener receives Connected first with both directions open. Rejected applies only to outgoing attempts. Follow the existing [Stream contract](../../../../source/network-streams.ads) on both ends.

For example, send `abc` on Can_Write, retaining any unsent suffix. Close output after the last byte. Output_Closed follows the callback once and input remains usable. On Can_Read, consume the bytes actually returned. A clean peer half-close delivers Input_Closed once without error after draining input. The server finishes writing its echo before closing output. The client receives exactly `abc`. With both directions closed, Closed runs once and the Manager frees the Listener before reusing its slot.

Call `Shutdown (Manager_Instance, State)` on an open Manager. In one pass, skip available slots, close listening sockets and free their Server_Listeners, and finish pending or established connections with required end events and terminal Rejected or Closed before freeing each Listener. Close the poll set last. Each owned object is released exactly once. Is_Open and Holds_Listeners are then false and Initialize can run again.
