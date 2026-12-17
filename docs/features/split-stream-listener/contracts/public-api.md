---
status: Draft
owner: "Backend Lead"
reviewers: []
updated_at: "2026-12-17"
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
   pragma Preelaborate;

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

## Directional diagnostics · US-02

[ADR-0007](../adr/0007-deliver-directional-failures-to-connection-listeners.md) routes transport errors to the affected Connection_Listener. For example, Input_Failed receives (Reset, 104) and returns before Input_Closed receives True. Save the Error in Context to retain it after disconnection. Clean input produces only Input_Closed with False. Output follows the same rule.

[Network.Errors](../../../../source/network-errors.ads) defines eight kinds and the code range 0 .. 2**31 - 1. Preserve the operating-system code. Library-detected errors carry zero. Read Optional_Error.Value only when Is_Error is True. No_Error has Is_Error False and no Value.

## Manager and factory · US-02, US-03, US-04

The generic header and selected declarations below share the same listener instance. The existing Manager and Open_Manager declarations precede Connect. The existing server Free overload and Listen remain available.

```ada
generic
   with package Listeners is new Network.Generic_Listeners (<>);
package Network.Generic_Managers with SPARK_Mode is
   use type Network.Errors.Error_Kind;

   use type Network.Errors.Operating_System_Code;

   type Connection_Listener is limited interface;

   type Stream_Listener_Access is access Listeners.Stream_Listener'Class;

   type Connection_Listener_Access is access Connection_Listener'Class;

   procedure Connected
     (Self     : in out Connection_Listener;
      Stream   : in out Network.Streams.Stream'Class;
      Context  : in out Listeners.Context;
      Listener : out Stream_Listener_Access)
   is abstract
   with
     Global     => null,
     Pre'Class  => not Stream.Is_Input_Closed and not Stream.Is_Output_Closed,
     Post'Class => Listener /= null;

   procedure Rejected
     (Self    : in out Connection_Listener;
      Error   : Network.Errors.Error;
      Context : in out Listeners.Context)
   is abstract
   with Global => null;

   procedure Input_Failed
     (Self    : in out Connection_Listener;
      Error   : Network.Errors.Error;
      Context : in out Listeners.Context)
   is abstract
   with Global => null;

   procedure Output_Failed
     (Self    : in out Connection_Listener;
      Error   : Network.Errors.Error;
      Context : in out Listeners.Context)
   is abstract
   with Global => null;

   procedure Disconnected
     (Self    : in out Connection_Listener;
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

   procedure Accepted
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
| Accepted for [192, 0, 2, 2], port 50000 | Transfer a fresh listener per acceptance. The factory stays registered. | Returning null violates the postcondition. A stream-only product fails type checking. |
| Connected with both directions open and State | Transfer a fresh, distinct stream listener before readiness | A null result violates the postcondition. A connection-only result fails type checking. |
| `Managers.Shutdown (Service, State);` | Service closes and holds no listeners | Pending setup ends with Rejected (Other, 0). Calling on a closed Manager violates Pre. |

## Migration · US-05

Use one instance throughout the application. Two instantiations with the same Context declare distinct listener types.

```ada
package Listeners is new Network.Generic_Listeners (My_Context);

package Managers is new Network.Generic_Managers (Listeners);
```

Under [ADR-0008](../adr/0008-separate-listener-interfaces-and-own-two-objects-per-connection.md), replace Create_Listener with Accepted. Move the five stream callbacks to a separate object returned by Connected. Keep Rejected on the connection object and implement both directional diagnostics and Disconnected there. Remove Last_Error and Current_Error lookups. There is no standalone Failed or Stopped event.

Implement all primitives of each role, including Rejected for incoming-only implementations. Omitting any required primitive prevents a concrete implementation from compiling. Update the proof instance with Arbitrary_Context, build both examples and run the testsuite without adapters.

The following existing operations retain their behavior during migration.

| Call | Example | Limit |
|---|---|---|
| Free | `Managers.Free (Client);` releases a retained client after startup failure | Never free a Manager-owned object. |
| Process_Events | `Managers.Process_Events (Service, State, 0.0);` polls without waiting | A negative timeout violates Pre. |
| Accept_Failed | The factory receives the original Error when acceptance fails | Successful acceptance uses Accepted. No connection listener receives this factory callback. |
