--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

--  One outgoing TCP connection, its Stream and its state machine (sad.md
--  §5): kernel edges and Stream operations become readiness and pending
--  events, delivered one at a time in the order of ADR-0004 and
--  public-api.md §7.

with Ada.Streams;

with Network.Addresses;
with Network.Errors;
with Network.Linux;
with Network.Polls;
with Network.TCP;

private package Network.Connections
  with SPARK_Mode
is
   pragma Preelaborate;
   pragma Elaborate_Body;
   --  Required by SPARK elaboration rules: the record aggregate in the body
   --  freezes the tagged type Connection after the body of a primitive

   use type Network.Errors.Error_Kind;
   use type Network.Linux.Descriptor;

   type Connection_State is (Closed, Connecting, Connected, Released);
   --  Closed: no descriptor is held and no event is due. Connecting: the
   --  kernel's connect is in progress (or already done) on a held
   --  descriptor. Connected: the connected event is due or delivered.
   --  Released: the descriptor is closed and the terminal event (rejected
   --  or closed) is due.

   type Event_Kind is
     (No_Event,
      Connected,
      Rejected,
      Can_Read,
      Can_Write,
      Input_Closed,
      Output_Closed,
      Closed);
   --  The events of a connection in their delivery order (ADR-0004)

   subtype Pending_Event is Event_Kind range Connected .. Closed;

   type Connection is new Network.TCP.Stream with private
   with Preelaborable_Initialization;
   --  Closed by default. A connection that is not Connected reports both
   --  directions closed, so no Stream operation can be applied to it.

   function State (Self : Connection'Class) return Connection_State;
   --  Class-wide, so that it is not a primitive and may appear in the
   --  default initial condition

   function Socket (Self : Connection) return Network.Linux.Descriptor;
   --  The held descriptor, No_Descriptor when Closed or Released

   overriding
   function Is_Input_Closed (Self : Connection) return Boolean
   with Global => null;
   --  Not Connected, or the input direction is closed: input closed has
   --  been delivered, or Close was called

   overriding
   function Is_Output_Closed (Self : Connection) return Boolean
   with Global => null;
   --  Not Connected, or the output direction is closed: output closed has
   --  been delivered, or Close_Output or Close was called

   function Is_Input_Ended (Self : Connection) return Boolean;
   --  Input closed has been delivered

   function Is_Output_Ended (Self : Connection) return Boolean;
   --  Output closed has been delivered

   function Is_Pending
     (Self : Connection; Event : Pending_Event) return Boolean;
   --  Event is due for delivery

   function Next_Event (Self : Connection) return Event_Kind
   is (if Is_Pending (Self, Connected)
       then Connected
       elsif Is_Pending (Self, Rejected)
       then Rejected
       elsif Is_Pending (Self, Can_Read)
       then Can_Read
       elsif Is_Pending (Self, Can_Write)
       then Can_Write
       elsif Is_Pending (Self, Input_Closed)
       then Input_Closed
       elsif Is_Pending (Self, Output_Closed)
       then Output_Closed
       elsif Is_Pending (Self, Closed)
       then Closed
       else No_Event);
   --  The first pending event in delivery order

   overriding
   function Last_Error (Self : Connection) return Network.Errors.Optional_Error
   with Global => null;

   use type Network.Errors.Optional_Error;

   procedure Publish
     (Self : in out Connection; Error : Network.Errors.Optional_Error)
   with
     Global => null,
     Post   => Last_Error (Self) = Error and State (Self) = State (Self)'Old;

   procedure Clear (Self : in out Connection)
   with
     Global => null,
     Post   =>
       not Last_Error (Self).Is_Error and State (Self) = State (Self)'Old;

   function Empty return Connection
   with Global => null, Post => State (Empty'Result) = Closed;

   procedure Adopt
     (Self   : in out Connection;
      Socket : in out Network.Linux.Descriptor;
      Set    : Network.Polls.Poll_Set;
      Slot   : Network.Polls.Slot_Number;
      Error  : out Network.Errors.Optional_Error)
   with
     Global    => null,
     Pre'Class =>
       State (Self) = Closed
       and Socket in Network.Linux.Open_Descriptor
       and Network.Polls.Is_Open (Set)
       and not Error'Constrained,
     Post      =>
       Socket = Network.Linux.No_Descriptor
       and (if Error.Is_Error
            then State (Self) = Closed
            else
              State (Self) = Connected
              and Next_Event (Self) = Connected
              and not Self.Is_Input_Closed
              and not Self.Is_Output_Closed);
   --  Consume the accepted descriptor even if registration fails.

   procedure Open
     (Self    : in out Connection;
      Address : Network.Addresses.Address;
      Error   : out Network.Errors.Optional_Error)
   with
     Global    => null,
     Pre'Class => State (Self) = Closed and not Error'Constrained,
     Post      =>
       (if Error.Is_Error
        then State (Self) = Closed
        else
          State (Self) = Connecting
          and Socket (Self) in Network.Linux.Open_Descriptor)
       and Next_Event (Self) = No_Event
       and (if Error.Is_Error
            then Error.Value.Kind /= Network.Errors.Invalid_Address);
   --  Open a non-blocking socket and start the connect. A failure reported
   --  at once (no free descriptor, refused, unreachable, ...) closes the
   --  socket, if one was created, and returns the Error kind with the
   --  kernel's code; no descriptor is held then.

   procedure Watch
     (Self  : in out Connection;
      Set   : Network.Polls.Poll_Set;
      Slot  : Network.Polls.Slot_Number;
      Error : out Network.Errors.Optional_Error)
   with
     Global    => null,
     Pre'Class =>
       State (Self) = Connecting
       and Network.Polls.Is_Open (Set)
       and not Error'Constrained,
     Post      =>
       State (Self) = Connecting
       and Socket (Self) = Socket (Self'Old)
       and Next_Event (Self) = No_Event
       and (if Error.Is_Error
            then Error.Value.Kind /= Network.Errors.Invalid_Address);
   --  Register the held descriptor in Set for edge events reported with
   --  Slot, and remember Set, so that the descriptor is removed from it
   --  before it is closed. On failure nothing is remembered.

   procedure Handle_Edge
     (Self : in out Connection; Edge : Network.Polls.Poll_Event)
   with Global => null;
   --  Turn an edge event of the kernel into readiness and pending events.
   --  While connecting, an output, error or hang-up edge reads the socket
   --  error: none means connected and can write; a failure closes the
   --  descriptor and makes rejected due with its Error kind. While
   --  connected, input and output edges make can read and can write due
   --  for a direction not closed; an error or hang-up edge with a socket
   --  error makes the outstanding end events due with its Error kind.

   procedure Take_Event
     (Self  : in out Connection;
      Event : out Event_Kind;
      Error : out Network.Errors.Optional_Error)
   with
     Global    => null,
     Pre'Class => not Error'Constrained,
     Post      =>
       Event = Next_Event (Self'Old)
       and (if Event /= No_Event then not Is_Pending (Self, Event))
       and (if Event = Connected
            then
              State (Self) = Connected
              and not Is_Input_Closed (Self)
              and not Is_Output_Closed (Self))
       and (if Event = Can_Read
            then not Is_Input_Closed (Self) and not Is_Input_Ended (Self))
       and (if Event = Can_Write
            then not Is_Output_Closed (Self) and not Is_Output_Ended (Self))
       and (if Event = Input_Closed
            then
              not Is_Input_Ended (Self'Old)
              and Is_Input_Ended (Self)
              and Is_Input_Closed (Self))
       and (if Event = Output_Closed
            then
              not Is_Output_Ended (Self'Old)
              and Is_Output_Ended (Self)
              and Is_Output_Closed (Self))
       and (if Event = Closed
            then
              Is_Input_Ended (Self'Old)
              and Is_Output_Ended (Self'Old)
              and State (Self) = Closed)
       and (if Event = Rejected then State (Self) = Closed and Error.Is_Error)
       and (if Is_Input_Ended (Self'Old) then Is_Input_Ended (Self))
       and (if Is_Output_Ended (Self'Old) then Is_Output_Ended (Self))
       and (if State (Self) = Closed then Next_Event (Self) = No_Event);
   --  Take the next pending event for delivery (No_Event if none) with the
   --  error it carries: always one for rejected; for input closed and output
   --  closed the failure that ended the direction, if any. The closed flag
   --  of a direction is set here, right before its end event is delivered,
   --  unless the Listener closed it already; once both end events are
   --  delivered the descriptor is closed and closed becomes due as the last
   --  event (spec AC-06).

   overriding
   procedure Read
     (Self : in out Connection;
      Data : in out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset)
   with Global => null;
   --  recv(2) into Data. Zero bytes: "try again" changes nothing; the end of
   --  input makes input closed due without error; a failure makes every
   --  outstanding end event due with its Error kind. After Close_Input, the
   --  end of input and "try again" make input closed due without error
   --  (ADR-0007), and a failure still ends both directions (spec AC-07).

   overriding
   procedure Write
     (Self : in out Connection;
      Data : Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset)
   with Global => null;
   --  send(2) with MSG_NOSIGNAL of Data. Zero bytes: "try again" changes
   --  nothing; a failure makes every outstanding end event due with its
   --  Error kind.

   overriding
   procedure Close_Input (Self : in out Connection)
   with Global => null;
   --  shutdown(2) for reading, once; input close requested, and can read
   --  becomes due unless input closed is due already, so that a read after
   --  the callback can end the input (ADR-0007). Events are delivered only
   --  after the callback returns, so this is the "can read after the
   --  callback that called close input" of ADR-0007.

   overriding
   procedure Close_Output (Self : in out Connection)
   with Global => null;
   --  shutdown(2) for writing, once; output closed becomes due without
   --  error unless an end event of the output is already due. A close
   --  drops a connected not yet delivered, so that connected never comes
   --  with a closed direction; this does not happen in practice, since the
   --  Stream reaches the Listener only in callbacks after connected.

   overriding
   procedure Close (Self : in out Connection)
   with
     Global => null,
     Post   =>
       Self.Is_Input_Closed
       and Self.Is_Output_Closed
       and State (Self) = State (Self'Old);
   --  shutdown(2) for both directions, discarding unread data; the
   --  outstanding end events become due without error, and no can read or
   --  can write follows; drops a connected not yet delivered, as Close_Output

   procedure Finish (Self : in out Connection)
   with
     Global => null,
     Post   =>
       State (Self) /= Connecting
       and (if State (Self'Old) = Closed then State (Self) = Closed);
   --  End the connection for the Manager's Shutdown (sad.md flow 7): a
   --  connecting connection releases its descriptor and makes rejected due
   --  with kind Other and code 0; a connected one is closed as by Close

   procedure Abandon (Self : in out Connection)
   with Global => null, Post => State (Self) = Closed;
   --  Remove the held descriptor, if any, from the remembered epoll set and
   --  close it, without any event

private

   type Pending_Events is array (Pending_Event) of Boolean;

   --  Default values are aggregates, not constants: a constant of a
   --  composite type as a default value prevents preelaborable
   --  initialization

   type Connection_Data is record
      State                 : Connection_State := Closed;
      Socket                : Network.Linux.Descriptor :=
        Network.Linux.No_Descriptor;
      Input_Is_Closed       : Boolean := False;
      --  The Listener sees the input closed
      Output_Is_Closed      : Boolean := False;
      --  The Listener sees the output closed
      Input_End_Due         : Boolean := False;
      --  Input closed is due or delivered
      Output_End_Due        : Boolean := False;
      --  Output closed is due or delivered
      Input_Close_Requested : Boolean := False;
      Poll                  : Network.Polls.Poll_Set;
      --  The epoll set that watches Socket, closed when none does
      Pending               : Pending_Events := [others => False];
      Rejection             : Network.Errors.Error :=
        (Kind => Network.Errors.Other, Code => 0);
      Input_End             : Network.Errors.Optional_Error :=
        (Is_Error => False);
      Output_End            : Network.Errors.Optional_Error :=
        (Is_Error => False);
   end record
   with
     Predicate =>
       (Connection_Data.Socket = Network.Linux.No_Descriptor)
       = (Connection_Data.State in Closed | Released)
       and (if Connection_Data.State in Closed | Connecting
            then
              (for all Event in Pending_Event =>
                 not Connection_Data.Pending (Event)))
       and (if Connection_Data.State = Connecting
            then
              not Connection_Data.Input_End_Due
              and not Connection_Data.Output_End_Due)
       and (if Connection_Data.Pending (Connected)
              or Connection_Data.Pending (Can_Read)
              or Connection_Data.Pending (Can_Write)
              or Connection_Data.Pending (Input_Closed)
              or Connection_Data.Pending (Output_Closed)
            then Connection_Data.State = Connected)
       and (if Connection_Data.Pending (Can_Read)
            then not Connection_Data.Input_End_Due)
       and (if Connection_Data.Pending (Can_Write)
            then not Connection_Data.Output_End_Due)
       and (if Connection_Data.Pending (Input_Closed)
            then Connection_Data.Input_End_Due)
       and (if Connection_Data.Pending (Output_Closed)
            then Connection_Data.Output_End_Due)
       and (if Connection_Data.Input_Is_Closed
            then Connection_Data.Input_End_Due)
       and (if Connection_Data.Output_Is_Closed
            then Connection_Data.Output_End_Due)
       and (if Connection_Data.State = Connected
            then
              not (Connection_Data.Input_End_Due
                   and not Connection_Data.Pending (Input_Closed)
                   and Connection_Data.Output_End_Due
                   and not Connection_Data.Pending (Output_Closed)))
       and (if Connection_Data.State = Released
            then
              Connection_Data.Pending (Rejected)
              /= Connection_Data.Pending (Closed))
       and (if Connection_Data.Pending (Rejected)
              or Connection_Data.Pending (Closed)
            then Connection_Data.State = Released)
       and (if Connection_Data.Pending (Closed)
            then
              Connection_Data.Input_End_Due and Connection_Data.Output_End_Due)
       and (if Connection_Data.Pending (Connected)
            then
              not Connection_Data.Input_Is_Closed
              and not Connection_Data.Output_Is_Closed);
   --  The invariants of spec AC-06 that every connection keeps. They are
   --  the predicate of a component, not of Connection: GNATprove then keeps
   --  them across a callback that receives the connection as a class-wide
   --  Stream, since only this package writes the component.

   type Connection is new Network.TCP.Stream with record
      Data : Connection_Data;

      Current_Error : Network.Errors.Optional_Error := (Is_Error => False);
   end record;

   function Last_Error (Self : Connection) return Network.Errors.Optional_Error
   is (Self.Current_Error);

   function Empty return Connection
   is (Connection'(others => <>));

   function State (Self : Connection'Class) return Connection_State
   is (Self.Data.State);

   function Socket (Self : Connection) return Network.Linux.Descriptor
   is (Self.Data.Socket);

   function Is_Input_Closed (Self : Connection) return Boolean
   is (Self.Data.State /= Connected or Self.Data.Input_Is_Closed);

   function Is_Output_Closed (Self : Connection) return Boolean
   is (Self.Data.State /= Connected or Self.Data.Output_Is_Closed);

   function Is_Input_Ended (Self : Connection) return Boolean
   is (Self.Data.Input_End_Due and not Self.Data.Pending (Input_Closed));

   function Is_Output_Ended (Self : Connection) return Boolean
   is (Self.Data.Output_End_Due and not Self.Data.Pending (Output_Closed));

   function Is_Pending
     (Self : Connection; Event : Pending_Event) return Boolean
   is (Self.Data.Pending (Event));

end Network.Connections;
