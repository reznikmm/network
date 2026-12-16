--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

with Ada.Unchecked_Deallocation;

with Network.Errors;
with Network.Streams;

private with Network.Connections;
private with Network.Polls;
private with Network.Listening_Sockets;

generic
   type Context (<>) is limited private;
   --  The Application developer's state; no formal subprograms (spec §1).
package Network.Generic_Managers with SPARK_Mode is
   pragma Preelaborate;

   use type Network.Errors.Error_Kind;
   use type Network.Errors.Operating_System_Code;

   ----------------
   --  Listener  --
   ----------------

   type Listener is limited interface;
   --  Every callback is abstract: a Listener overrides all seven (an
   --  overriding may be "is null"). Callbacks are called only from
   --  Process_Events and Shutdown, one at a time (spec AC-16, AC-17).

   type Listener_Access is access Listener'Class;
   --  Owning access: Connect moves it into the Manager (ADR-0001).

   procedure Connected
     (Self    : in out Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Generic_Managers.Context)
   is abstract
   with
     Global    => null,
     Pre'Class => not Stream.Is_Input_Closed and not Stream.Is_Output_Closed;

   procedure Rejected
     (Self    : in out Listener;
      Error   : Network.Errors.Error;
      Context : in out Generic_Managers.Context)
   is abstract
   with Global => null;
   --  Terminal: no other event follows; the Manager then frees the Listener.

   procedure Can_Read
     (Self    : in out Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Generic_Managers.Context)
   is abstract
   with Global => null, Pre'Class => not Stream.Is_Input_Closed;

   procedure Can_Write
     (Self    : in out Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Generic_Managers.Context)
   is abstract
   with Global => null, Pre'Class => not Stream.Is_Output_Closed;

   procedure Input_Closed
     (Self    : in out Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Network.Errors.Optional_Error;
      Context : in out Generic_Managers.Context)
   is abstract
   with Global => null, Pre'Class => Stream.Is_Input_Closed;

   procedure Output_Closed
     (Self    : in out Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Network.Errors.Optional_Error;
      Context : in out Generic_Managers.Context)
   is abstract
   with Global => null, Pre'Class => Stream.Is_Output_Closed;

   procedure Closed
     (Self : in out Listener; Context : in out Generic_Managers.Context)
   is abstract
   with Global => null;
   --  Terminal: the last event of a connected Stream; the Manager then
   --  frees the Listener.

   procedure Free is new
     Ada.Unchecked_Deallocation (Listener'Class, Listener_Access);
   --  For a Listener that Connect handed back with an error. Declared after
   --  every Listener primitive: the instantiation freezes Listener.

   ---------------
   --  Manager  --
   ---------------

   type Manager (Capacity : Positive) is limited private
   with
     Preelaborable_Initialization,
     Default_Initial_Condition =>
       not Is_Open (Manager) and not Holds_Listeners (Manager);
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
      Listener : in out Listener_Access;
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

   procedure Create_Listener
     (Self           : in out Server_Listener;
      Remote_Address : IPv4_Octets;
      Remote_Port    : Port_Number;
      Context        : in out Generic_Managers.Context;
      Listener       : out Listener_Access)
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
      Context : in out Generic_Managers.Context)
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
      Context : in out Generic_Managers.Context;
      Timeout : Duration)
   with Global => null, Pre => Timeout in 0.0 .. Maximum_Timeout;
   --  Waits once for kernel events, no longer than Timeout (zero: does not
   --  wait; also zero when an event is already pending), then delivers
   --  pending events one at a time until none remain (spec AC-17). May
   --  return before Timeout when a signal interrupts the wait.

   procedure Shutdown
     (Self : in out Manager; Context : in out Generic_Managers.Context)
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
            Listener   : Listener_Access;
            Connection : Network.Connections.Connection;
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
