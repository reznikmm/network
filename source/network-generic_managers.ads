--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

with Ada.Unchecked_Deallocation;

with Network.Errors;
with Network.Generic_Listeners;
with Network.Streams;

private with Network.Connections;
private with Network.Polls;
private with Network.Listening_Sockets;

generic
   with package Listeners is new Network.Generic_Listeners (<>);
package Network.Generic_Managers with SPARK_Mode is
   pragma Preelaborate;

   use type Network.Errors.Error_Kind;
   use type Network.Errors.Operating_System_Code;

   ----------------
   --  Listener  --
   ----------------

   type Connection_Listener is limited interface;

   type Stream_Listener_Access is access Listeners.Stream_Listener'Class;

   type Connection_Listener_Access is access Connection_Listener'Class;
   --  Owning access: Connect moves it into the Manager (ADR-0001).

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
   --  Transfer a fresh stream listener before returning normally.

   procedure Rejected
     (Self    : in out Connection_Listener;
      Error   : Network.Errors.Error;
      Context : in out Listeners.Context)
   is abstract
   with Global => null;
   --  Terminal: no other event follows; the Manager then frees the Listener.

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
     (Self : in out Connection_Listener; Context : in out Listeners.Context)
   is abstract
   with Global => null;
   --  Runs after Closed returns, before either listener is released.

   procedure Free is new
     Ada.Unchecked_Deallocation
       (Connection_Listener'Class,
        Connection_Listener_Access);
   --  For a Listener that Connect handed back with an error. Declared after
   --  every primitive because the instantiation freezes the type.

   ---------------
   --  Manager  --
   ---------------

   type Manager (Capacity : Positive) is limited private
   with
     Preelaborable_Initialization,
     Default_Initial_Condition =>
       not Is_Open (Manager) and then not Holds_Listeners (Manager);
   --  Capacity is the number of slots, one per socket (ADR-0001).
   --  A new Manager is closed and holds no Listener. A Manager object may
   --  be declared in a preelaborated unit.

   function Is_Open (Self : Manager) return Boolean
   with Global => null;

   function Holds_Listeners (Self : Manager) return Boolean
   with Global => null;
   --  True while a slot owns a server or connection listener.

   subtype Open_Manager is Manager
   with Dynamic_Predicate => Is_Open (Open_Manager);
   --  A Manager between a successful Initialize and Shutdown. Operations
   --  that need an open Manager take this subtype, so the predicate is both
   --  their precondition and their postcondition on Self.

   Maximum_Timeout : constant Duration := 2_147_483.647;
   --  The largest wait epoll_wait accepts: (2 ** 31 - 1) milliseconds.

   procedure Initialize
     (Self : in out Manager; Error : out Network.Errors.Optional_Error)
   with
     Global => null,
     Pre    =>
       not Is_Open (Self)
       and not Holds_Listeners (Self)
       and not Error'Constrained,
     Post   =>
       (Is_Open (Self) = not Error.Is_Error) and not Holds_Listeners (Self);
   --  Creates the epoll set (ADR-0006). On failure no descriptor of this
   --  Manager stays open and Initialize may be called again (sad.md flow 8).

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
   --  Starts a non-blocking connect to Address and returns at once. Without
   --  error, the Listener now belongs to the Manager (Listener = null) and
   --  later receives Connected or Rejected. With an error, the caller keeps
   --  the Listener, no slot is taken, no descriptor stays open, and the
   --  Listener receives no event (spec AC-02, AC-02b, AC-03).

   type Octet is range 0 .. 255;

   type IPv4_Octets is array (1 .. 4) of Octet;

   type Port_Number is range 1 .. 65_535;

   type Server_Listener is limited interface;
   --  Each registration owns one server. Its callbacks run serially
   --  during Process_Events, sharing Context with connection callbacks.

   type Server_Listener_Access is access Server_Listener'Class;

   procedure Accepted
     (Self           : in out Server_Listener;
      Remote_Address : IPv4_Octets;
      Remote_Port    : Port_Number;
      Context        : in out Listeners.Context;
      Listener       : out Connection_Listener_Access)
   is abstract
   with Global => null, Post'Class => Listener /= null;
   --  After successful registration, return normally and transfer ownership
   --  of a fresh listener to the manager. Provide sufficient storage for the
   --  configured capacity. An escaping exception can leak the accepted socket
   --  descriptor. Remote_Address is in written order. Connected follows with
   --  both directions open.

   procedure Accept_Failed
     (Self    : in out Server_Listener;
      Error   : Network.Errors.Error;
      Context : in out Listeners.Context)
   is abstract
   with Global => null;

   --  Free a server retained by the caller after a failed Listen.
   procedure Free is new
     Ada.Unchecked_Deallocation
       (Server_Listener'Class,
        Server_Listener_Access);

   procedure Listen
     (Self    : in out Open_Manager;
      Address : String;
      Server  : in out Server_Listener_Access;
      Error   : out Network.Errors.Optional_Error)
   with
     Global => null,
     Pre    => Server /= null and not Error'Constrained,
     Post   =>
       (if Error.Is_Error then Server /= null else Server = null)
       and (if Error.Is_Error
              and then Error.Value.Kind = Network.Errors.Invalid_Address
            then Error.Value.Code = 0);
   --  Register a numeric IPv4 endpoint. Only success transfers Server.
   --  Each listening socket occupies one slot until Shutdown.

   procedure Process_Events
     (Self    : in out Open_Manager;
      Context : in out Listeners.Context;
      Timeout : Duration)
   with Global => null, Pre => Timeout in 0.0 .. Maximum_Timeout;
   --  Waits once for kernel events, no longer than Timeout (zero: does not
   --  wait; also zero when an event is already pending), then delivers
   --  pending events one at a time until none remain (spec AC-17). May
   --  return before Timeout when a signal interrupts the wait.

   procedure Shutdown
     (Self : in out Manager; Context : in out Listeners.Context)
   with
     Global => null,
     Pre    => Is_Open (Self),
     Post   => not Is_Open (Self) and not Holds_Listeners (Self);
   --  Ends connections, frees servers and listeners, closes each descriptor
   --  and the epoll set; the Manager may be opened again (spec AC-18).

private

   type Slot_Kind is (Available, Listening, Connecting, Connected);

   type Slot (Kind : Slot_Kind := Available) is record
      case Kind is
         when Available =>
            null;

         when Listening =>
            Server : Server_Listener_Access;
            Socket : Network.Listening_Sockets.Socket;

         when Connecting | Connected =>
            Listener       : Connection_Listener_Access;
            Stream_Handler : Stream_Listener_Access;
            Connection     : Network.Connections.Connection;
      end case;
   end record
   with
     Predicate =>
       (case Slot.Kind is
          when Available              => True,
          when Listening              =>
            Slot.Server /= null
            and Network.Listening_Sockets.Is_Open (Slot.Socket),
          when Connecting | Connected => Slot.Listener /= null);

   type Slot_Array is array (Positive range <>) of Slot;

   type Manager (Capacity : Positive) is limited record
      Poll   : Network.Polls.Poll_Set;
      Slots  : Slot_Array (1 .. Capacity) := [others => (Kind => Available)];
      Events : Network.Polls.Poll_Event_Array (1 .. Capacity) :=
        [others => (Slot => 1, others => False)];
      --  The buffer of one wait
   end record;

   function Is_Open (Self : Manager) return Boolean
   is (Network.Polls.Is_Open (Self.Poll));

   function Holds_Listeners (Self : Manager) return Boolean
   is (for some Index in Self.Slots'Range =>
         Self.Slots (Index).Kind /= Available);

end Network.Generic_Managers;
