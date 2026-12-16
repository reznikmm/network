---
status: Draft
owner: "Backend Lead"
reviewers: []
updated_at: "2026-12-16"
feature_size: "M"
---

# Public Ada API — split-stream-listener

This target API separates reusable stream callbacks from connection setup. The [event contract](events.md) specifies dispatch and lifetime. The declarations below show the affected public surface. Existing Manager state predicates, timeout bounds and server registration rules still apply.

## Stream role · US-01

A protocol can extend this limited interface with its own primitives. It needs no dependency on Network.Errors.

```ada
with Network.Streams;

generic
   type Context (<>) is limited private;
package Network.Generic_Listeners with SPARK_Mode is
   type Stream_Listener is limited interface;

   procedure Can_Read
     (Self    : in out Stream_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Generic_Listeners.Context)
   is abstract
   with Global => null, Pre'Class => not Stream.Is_Input_Closed;

   procedure Can_Write
     (Self    : in out Stream_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Generic_Listeners.Context)
   is abstract
   with Global => null, Pre'Class => not Stream.Is_Output_Closed;

   procedure Input_Closed
     (Self    : in out Stream_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out Generic_Listeners.Context)
   is abstract
   with Global => null, Pre'Class => Stream.Is_Input_Closed;

   procedure Output_Closed
     (Self    : in out Stream_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out Generic_Listeners.Context)
   is abstract
   with Global => null, Pre'Class => Stream.Is_Output_Closed;

   procedure Closed
     (Self : in out Stream_Listener; Context : in out Generic_Listeners.Context)
   is abstract
   with Global => null;
end Network.Generic_Listeners;
```

## TCP diagnostics · US-02

[ADR-0001](../adr/0001-expose-tcp-diagnostics-through-both-stream-views.md) defines two views of one per-stream snapshot.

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

Use the call matching the static view. A package-qualified call on a TCP class-wide argument is ambiguous.

| Argument | Example | During a failed TCP closure | Otherwise |
|---|---|---|---|
| General callback parameter | `Context.Input_Cause := Network.TCP.Last_Error (Stream);` | Copy of the input cause in Input_Closed | No_Error, including unrelated transports |
| TCP.Stream'Class | `Context.Output_Cause := Stream.Last_Error;` | Copy of the output cause in Output_Closed | No_Error |

Both forms work for either direction without an event precondition. For example, a reset with code 104 yields `(Is_Error => True, Value => (Kind => Reset, Code => 104))`. Read Value only when Is_Error is True. No_Error has Is_Error False and no Value. [Network.Errors](../../../../source/network-errors.ads) defines the eight kinds and the code range 0 .. 2**31 - 1. Preserve the operating-system code. Library-detected errors carry zero.

## Manager and factory · US-03, US-04

The generic header and selected declarations below share the same listener instance. The existing Manager and Open_Manager declarations precede Connect. The existing server Free overload and Listen remain available.

```ada
generic
   with package Listeners is new Network.Generic_Listeners (<>);
package Network.Generic_Managers with SPARK_Mode is
   use type Network.Errors.Error_Kind;

   use type Network.Errors.Operating_System_Code;

   type Connection_Listener is
     limited interface and Listeners.Stream_Listener;

   type Connection_Listener_Access is access Connection_Listener'Class;

   procedure Connected
     (Self    : in out Connection_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Listeners.Context)
   is abstract
   with
     Global    => null,
     Pre'Class => not Stream.Is_Input_Closed and not Stream.Is_Output_Closed;

   procedure Rejected
     (Self    : in out Connection_Listener;
      Error   : Network.Errors.Error;
      Context : in out Listeners.Context)
   is abstract
   with Global => null;

   procedure Free is new
     Ada.Unchecked_Deallocation
       (Connection_Listener'Class,
        Connection_Listener_Access);

   procedure Connect
     (Self     : in out Open_Manager;
      Address  : String;
      Listener : in out Connection_Listener_Access;
      Error    : out Network.Errors.Optional_Error)
   with
     Global => null,
     Pre    => Listener /= null and not Error'Constrained,
     Post   =>
       (if Error.Is_Error then Listener /= null else Listener = null)
       and (if Error.Is_Error
              and then Error.Value.Kind = Network.Errors.Invalid_Address
            then Error.Value.Code = 0);

   type Octet is range 0 .. 255;

   type IPv4_Octets is array (1 .. 4) of Octet;

   type Port_Number is range 1 .. 65_535;

   type Server_Listener is limited interface;

   type Server_Listener_Access is access Server_Listener'Class;

   procedure Create_Listener
     (Self           : in out Server_Listener;
      Remote_Address : IPv4_Octets;
      Remote_Port    : Port_Number;
      Context        : in out Listeners.Context;
      Listener       : out Connection_Listener_Access)
   is abstract
   with Global => null, Post'Class => Listener /= null;

   procedure Accept_Failed
     (Self    : in out Server_Listener;
      Error   : Network.Errors.Error;
      Context : in out Listeners.Context)
   is abstract
   with Global => null;

   procedure Process_Events
     (Self    : in out Open_Manager;
      Context : in out Listeners.Context;
      Timeout : Duration)
   with Global => null, Pre => Timeout in 0.0 .. Maximum_Timeout;

   procedure Shutdown
     (Self : in out Manager; Context : in out Listeners.Context)
   with
     Global => null,
     Pre    => Is_Open (Self),
     Post   => not Is_Open (Self) and not Holds_Listeners (Self);
```

The Manager borrows Context during dispatch. Connect requires a non-null owner and an unconstrained result. An immediate error preserves the original owner and schedules nothing. A successful transfer returns No_Error and nulls the caller's access before setup resolves. Only the current owner may free a listener.

| Example request | Successful outcome | Failure or invalid use |
|---|---|---|
| `Managers.Connect (Service, "192.0.2.1:8080", Client, Result);` | Client becomes null, then Connected on establishment | With "bad", Invalid_Address and code 0 leave Client unchanged. After transfer, failure goes to Rejected instead. |
| Create_Listener for [192, 0, 2, 2], port 50000 | Transfer a fresh listener per acceptance. The factory stays registered. | Returning null violates the postcondition. A stream-only product fails type checking. |
| `Managers.Shutdown (Service, State);` | Service closes and holds no listeners | Pending setup ends with Rejected (Other, 0). Calling on a closed Manager violates Pre. |

## Migration · US-05

Use one instance throughout the application. Two instantiations with the same Context declare distinct listener types.

```ada
package Listeners is new Network.Generic_Listeners (My_Context);

package Managers is new Network.Generic_Managers (Listeners);
```

Replace Manager-instance Listener and Listener_Access with Connection_Listener and Connection_Listener_Access in clients, factories, examples and tests. Update the proof instantiation with Arbitrary_Context. Change both directional Error parameters to Boolean and copy diagnostics inside the callback if needed. Keep Rejected's full Error.

A concrete connection handler must implement all five inherited events plus Connected and Rejected, even for incoming use only. Omitting either setup primitive fails compilation. A stream-only handler works for a protocol but cannot cross either ownership boundary. Build both examples and run the testsuite without an adapter.

The following existing operations retain their behavior during migration.

| Call | Example | Limit |
|---|---|---|
| Free | `Managers.Free (Client);` releases a retained client after startup failure | Never free a Manager-owned object. |
| Process_Events | `Managers.Process_Events (Service, State, 0.0);` polls without waiting | A negative timeout violates Pre. |
| Accept_Failed | The factory receives the original Error when acceptance fails | Successful acceptance uses Create_Listener. No connection listener receives this factory callback. |
