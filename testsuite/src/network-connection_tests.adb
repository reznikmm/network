--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Ada.Streams;
with Interfaces.C;

with Descriptor_Counters;
with Loopback_Peers;
with Network.Addresses;
with Network.Connections;
with Network.Connections.Queue_End;
with Network.Linux;
with Network.Polls;

package body Network.Connection_Tests is

   use type Ada.Streams.Stream_Element_Array;
   use type Ada.Streams.Stream_Element_Offset;
   use type Network.Connections.Connection_State;
   use type Network.Connections.Event_Kind;
   use type Network.Errors.Error_Kind;
   use type Network.Errors.Operating_System_Code;
   use type Interfaces.C.int;

   function Duplicate (Descriptor : Interfaces.C.int) return Interfaces.C.int
   with Import, Convention => C, External_Name => "dup";

   function Close_Descriptor
     (Descriptor : Interfaces.C.int) return Interfaces.C.int
   with Import, Convention => C, External_Name => "close";

   function Loopback
     (Port : Network.Addresses.Port_Number) return Network.Addresses.Address
   is ((Host => [127, 0, 0, 1], Port => Port));

   procedure Open_Watched
     (Op         : in out Trendy_Test.Operation'Class;
      Connection : in out Network.Connections.Connection;
      Set        : in out Network.Polls.Poll_Set;
      Port       : Network.Addresses.Port_Number);
   --  Create Set, open Connection to 127.0.0.1:Port and register it as
   --  slot 1

   procedure Next_Event
     (Connection : in out Network.Connections.Connection;
      Set        : Network.Polls.Poll_Set;
      Event      : out Network.Connections.Event_Kind;
      Error      : out Network.Errors.Optional_Error);
   --  The next event of Connection, handling edges from Set while none is
   --  pending; No_Event after five seconds without one

   procedure Expect
     (Op         : in out Trendy_Test.Operation'Class;
      Connection : in out Network.Connections.Connection;
      Set        : Network.Polls.Poll_Set;
      Expected   : Network.Connections.Event_Kind;
      Error_Kind : Network.Errors.Error_Kind := Network.Errors.Other;
      Is_Error   : Boolean := False);
   --  Take events, skipping can read and can write unless Expected is one
   --  of them, and check that the next other event is Expected with the
   --  given error

   ------------
   -- Expect --
   ------------

   procedure Expect
     (Op         : in out Trendy_Test.Operation'Class;
      Connection : in out Network.Connections.Connection;
      Set        : Network.Polls.Poll_Set;
      Expected   : Network.Connections.Event_Kind;
      Error_Kind : Network.Errors.Error_Kind := Network.Errors.Other;
      Is_Error   : Boolean := False)
   is
      Event : Network.Connections.Event_Kind;
      Error : Network.Errors.Optional_Error;
   begin
      loop
         Next_Event (Connection, Set, Event, Error);

         exit when
           Event = Expected
           or else Event
                   not in Network.Connections.Can_Read
                        | Network.Connections.Can_Write;
      end loop;

      Op.Assert (Event = Expected);
      Op.Assert (Error.Is_Error = Is_Error);

      if Error.Is_Error and Is_Error then
         Op.Assert (Error.Value.Kind = Error_Kind);
         Op.Assert (Error.Value.Code /= 0);
      end if;
   end Expect;

   ----------------
   -- Next_Event --
   ----------------

   procedure Next_Event
     (Connection : in out Network.Connections.Connection;
      Set        : Network.Polls.Poll_Set;
      Event      : out Network.Connections.Event_Kind;
      Error      : out Network.Errors.Optional_Error)
   is
      Edges : Network.Polls.Poll_Event_Array (1 .. 4) :=
        [others =>
           (Slot    => 1,
            Input   => False,
            Output  => False,
            Error   => False,
            Hang_Up => False)];
      Count : Natural;
   begin
      for Attempt in 1 .. 100 loop
         Network.Connections.Take_Event (Connection, Event, Error);

         exit when Event /= Network.Connections.No_Event;

         Network.Polls.Wait (Set, 0.05, Edges, Count);

         for Index in 1 .. Count loop
            Network.Connections.Handle_Edge (Connection, Edges (Index));
         end loop;
      end loop;
   end Next_Event;

   ------------------
   -- Open_Watched --
   ------------------

   procedure Open_Watched
     (Op         : in out Trendy_Test.Operation'Class;
      Connection : in out Network.Connections.Connection;
      Set        : in out Network.Polls.Poll_Set;
      Port       : Network.Addresses.Port_Number)
   is
      Error : Network.Errors.Optional_Error;
   begin
      Network.Polls.Create (Set, Error);
      Op.Assert (not Error.Is_Error);
      Network.Connections.Open (Connection, Loopback (Port), Error);
      Op.Assert (not Error.Is_Error);
      Network.Connections.Watch (Connection, Set, 1, Error);
      Op.Assert (not Error.Is_Error);
   end Open_Watched;

   --------------------
   -- Test_Connected --
   --------------------

   procedure Test_Connected (Op : in out Trendy_Test.Operation'Class) is
      Before     : constant Natural := Descriptor_Counters.Count;
      Peer       : Loopback_Peers.Peer;
      Connection : Network.Connections.Connection;
      Set        : Network.Polls.Poll_Set;
      Event      : Network.Connections.Event_Kind;
      Error      : Network.Errors.Optional_Error;
   begin
      Op.Register (Parallelize => False);
      declare
         Socket : Network.Linux.Descriptor;
         Code   : Network.Errors.Operating_System_Code;
      begin
         Network.Polls.Create (Set, Error);
         for Duplicate_Watch in Boolean loop
            Network.Linux.Open_Socket (Socket, Code);
            Op.Assert (Code = 0);

            if Duplicate_Watch then
               Network.Polls.Register (Set, Socket, 1, Error);
               Op.Assert (not Error.Is_Error);
            end if;

            Connection.Adopt (Socket, Set, 1, Error);
            Op.Assert (Error.Is_Error = Duplicate_Watch);
            if not Duplicate_Watch then
               Connection.Take_Event (Event, Error);
               Op.Assert (Event = Network.Connections.Connected);
               Op.Assert (not Connection.Is_Input_Closed);
               Op.Assert (not Connection.Is_Output_Closed);
               Connection.Abandon;
            end if;
         end loop;
         Network.Polls.Close (Set);
         Op.Assert (Descriptor_Counters.Count = Before);
      end;

      Loopback_Peers.Start (Peer, Loopback_Peers.Sink);
      Open_Watched
        (Op,
         Connection,
         Set,
         Network.Addresses.Port_Number (Loopback_Peers.Port (Peer)));

      Next_Event (Connection, Set, Event, Error);
      Op.Assert (Event = Network.Connections.Connected);
      Op.Assert (not Error.Is_Error);
      Next_Event (Connection, Set, Event, Error);
      Op.Assert (Event = Network.Connections.Can_Write);
      Op.Assert
        (Network.Connections.State (Connection)
         = Network.Connections.Connected);

      Network.Connections.Abandon (Connection);
      Network.Polls.Close (Set);
      Loopback_Peers.Wait (Peer);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Connected;

   -----------------------
   -- Test_Open_Abandon --
   -----------------------

   procedure Test_Open_Abandon (Op : in out Trendy_Test.Operation'Class) is
      Before     : constant Natural := Descriptor_Counters.Count;
      Peer       : Loopback_Peers.Peer;
      Connection : Network.Connections.Connection;
      Error      : Network.Errors.Optional_Error;
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start (Peer, Loopback_Peers.Sink);
      Op.Assert
        (Network.Connections.State (Connection) = Network.Connections.Closed);

      Network.Connections.Open
        (Connection,
         Loopback (Network.Addresses.Port_Number (Loopback_Peers.Port (Peer))),
         Error);
      Op.Assert (not Error.Is_Error);
      Op.Assert
        (Network.Connections.State (Connection)
         = Network.Connections.Connecting);

      Network.Connections.Abandon (Connection);
      Op.Assert
        (Network.Connections.State (Connection) = Network.Connections.Closed);

      Loopback_Peers.Wait (Peer);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Open_Abandon;

   -----------------------
   -- Test_Open_Refused --
   -----------------------

   procedure Test_Open_Refused (Op : in out Trendy_Test.Operation'Class) is
      Before     : constant Natural := Descriptor_Counters.Count;
      Connection : Network.Connections.Connection;
      Error      : Network.Errors.Optional_Error;
   begin
      Op.Register (Parallelize => False);

      Network.Connections.Open
        (Connection,
         Loopback (Network.Addresses.Port_Number (Loopback_Peers.Unused_Port)),
         Error);

      if Error.Is_Error then
         Op.Assert (Error.Value.Kind = Network.Errors.Refused);
         Op.Assert (Error.Value.Code /= 0);
         Op.Assert
           (Network.Connections.State (Connection)
            = Network.Connections.Closed);
      else
         Op.Assert
           (Network.Connections.State (Connection)
            = Network.Connections.Connecting);
         Network.Connections.Abandon (Connection);
      end if;

      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Open_Refused;

   -------------------
   -- Test_Rejected --
   -------------------

   procedure Test_Rejected (Op : in out Trendy_Test.Operation'Class) is
      Before     : constant Natural := Descriptor_Counters.Count;
      Connection : Network.Connections.Connection;
      Set        : Network.Polls.Poll_Set;
      Event      : Network.Connections.Event_Kind;
      Error      : Network.Errors.Optional_Error;
   begin
      Op.Register (Parallelize => False);

      Open_Watched
        (Op,
         Connection,
         Set,
         Network.Addresses.Port_Number (Loopback_Peers.Unused_Port));

      Next_Event (Connection, Set, Event, Error);
      Op.Assert (Event = Network.Connections.Rejected);
      Op.Assert (Error.Is_Error);

      if Error.Is_Error then
         Op.Assert (Error.Value.Kind = Network.Errors.Refused);
         Op.Assert (Error.Value.Code /= 0);
      end if;

      Op.Assert
        (Network.Connections.State (Connection) = Network.Connections.Closed);
      Network.Connections.Take_Event (Connection, Event, Error);
      Op.Assert (Event = Network.Connections.No_Event);

      Network.Polls.Close (Set);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Rejected;

   ----------------
   -- Test_Reset --
   ----------------

   procedure Test_Reset (Op : in out Trendy_Test.Operation'Class) is
      Before        : constant Natural := Descriptor_Counters.Count;
      Peer          : Loopback_Peers.Peer;
      Connection    : Network.Connections.Connection;
      Set           : Network.Polls.Poll_Set;
      Event         : Network.Connections.Event_Kind;
      Error         : Network.Errors.Optional_Error;
      Control       : Network.Connections.Connection;
      Healthy       : Loopback_Peers.Peer;
      Control_Set   : Network.Polls.Poll_Set;
      Control_Event : Network.Connections.Event_Kind;
      Control_Error : Network.Errors.Optional_Error;
      Input_Closed  : Natural := 0;
      Output_Closed : Natural := 0;
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start (Healthy, Loopback_Peers.Sink);
      Open_Watched
        (Op,
         Control,
         Control_Set,
         Network.Addresses.Port_Number (Loopback_Peers.Port (Healthy)));
      Next_Event (Control, Control_Set, Event, Error);
      Op.Assert (Event = Network.Connections.Connected);

      Loopback_Peers.Start (Peer, Loopback_Peers.Reset);
      Open_Watched
        (Op,
         Connection,
         Set,
         Network.Addresses.Port_Number (Loopback_Peers.Port (Peer)));

      Next_Event (Connection, Set, Event, Error);
      Op.Assert (Event = Network.Connections.Connected);
      Loopback_Peers.Release (Peer);

      loop
         Next_Event (Connection, Set, Event, Error);

         exit when
           Event in Network.Connections.No_Event | Network.Connections.Closed;

         Network.Connections.Take_Event
           (Control, Control_Event, Control_Error);
         Op.Assert (Control.State = Network.Connections.Connected);
         Op.Assert (not Control_Error.Is_Error);
         Op.Assert
           (Control_Event
            in Network.Connections.No_Event | Network.Connections.Can_Write);

         case Event is
            when Network.Connections.Input_Closed  =>
               Input_Closed := Input_Closed + 1;
               Op.Assert
                 (Error.Is_Error
                  and then Error.Value.Kind = Network.Errors.Reset);

            when Network.Connections.Output_Closed =>
               Output_Closed := Output_Closed + 1;
               Op.Assert
                 (Error.Is_Error
                  and then Error.Value.Kind = Network.Errors.Reset);

            when Network.Connections.Can_Read      =>
               Op.Assert (Input_Closed = 0);

            when Network.Connections.Can_Write     =>
               Op.Assert (Output_Closed = 0);

            when others                            =>
               Op.Assert (False);
         end case;
      end loop;

      Op.Assert (Event = Network.Connections.Closed);
      Op.Assert (Input_Closed = 1);
      Op.Assert (Output_Closed = 1);
      Network.Connections.Take_Event (Connection, Event, Error);
      Op.Assert (Event = Network.Connections.No_Event);
      Op.Assert
        (Network.Connections.State (Connection) = Network.Connections.Closed);

      Control.Close;
      Expect (Op, Control, Control_Set, Network.Connections.Input_Closed);
      Expect (Op, Control, Control_Set, Network.Connections.Output_Closed);
      Expect (Op, Control, Control_Set, Network.Connections.Closed);
      Network.Polls.Close (Control_Set);
      Loopback_Peers.Stop (Healthy);
      Network.Polls.Close (Set);
      Loopback_Peers.Wait (Peer);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Reset;

   ----------------
   -- Test_Close --
   ----------------

   procedure Test_Close (Op : in out Trendy_Test.Operation'Class) is
      Before     : constant Natural := Descriptor_Counters.Count;
      Peer       : Loopback_Peers.Peer;
      Connection : Network.Connections.Connection;
      Set        : Network.Polls.Poll_Set;
      Event      : Network.Connections.Event_Kind;
      Error      : Network.Errors.Optional_Error;
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start (Peer, Loopback_Peers.Sink);
      Open_Watched
        (Op,
         Connection,
         Set,
         Network.Addresses.Port_Number (Loopback_Peers.Port (Peer)));
      Expect (Op, Connection, Set, Network.Connections.Connected);

      Connection.Close;
      Op.Assert (Connection.Is_Input_Closed);
      Op.Assert (Connection.Is_Output_Closed);

      Next_Event (Connection, Set, Event, Error);

      while Event = Network.Connections.Can_Write loop
         Next_Event (Connection, Set, Event, Error);
      end loop;

      Op.Assert (Event = Network.Connections.Input_Closed);
      Op.Assert (not Error.Is_Error);
      Next_Event (Connection, Set, Event, Error);
      Op.Assert (Event = Network.Connections.Output_Closed);
      Op.Assert (not Error.Is_Error);
      Next_Event (Connection, Set, Event, Error);
      Op.Assert (Event = Network.Connections.Closed);

      Network.Polls.Close (Set);
      Loopback_Peers.Wait (Peer);
      Op.Assert (Descriptor_Counters.Count = Before);
      --  Shutdown calls Finish before taking any outstanding events.
      for Input in Boolean loop
         declare
            use type Network.Errors.Optional_Error;

            Cause : constant Network.Errors.Optional_Error :=
              (True, (Network.Errors.Reset, 104));

            Pending : Loopback_Peers.Peer;
         begin
            Loopback_Peers.Start (Pending, Loopback_Peers.Sink);
            Open_Watched
              (Op,
               Connection,
               Set,
               Network.Addresses.Port_Number (Loopback_Peers.Port (Pending)));
            Expect (Op, Connection, Set, Network.Connections.Connected);
            Network.Connections.Queue_End (Connection, Input, Cause);
            Connection.Finish;
            Network.Connections.Take_Event (Connection, Event, Error);
            Op.Assert (Event = Network.Connections.Input_Closed);
            Op.Assert
              (Error = (if Input then Cause else Network.Errors.No_Error));
            Network.Connections.Take_Event (Connection, Event, Error);
            Op.Assert (Event = Network.Connections.Output_Closed);
            Op.Assert
              (Error = (if Input then Network.Errors.No_Error else Cause));
            Op.Assert (Connection.State = Network.Connections.Released);
            Expect (Op, Connection, Set, Network.Connections.Closed);
            Network.Polls.Close (Set);
            Loopback_Peers.Wait (Pending);
            Op.Assert (Descriptor_Counters.Count = Before);
         end;
      end loop;
   end Test_Close;

   ----------------------
   -- Test_Close_Input --
   ----------------------

   procedure Test_Close_Input (Op : in out Trendy_Test.Operation'Class) is
      Before     : constant Natural := Descriptor_Counters.Count;
      Peer       : Loopback_Peers.Peer;
      Connection : Network.Connections.Connection;
      Set        : Network.Polls.Poll_Set;
      Data       : Ada.Streams.Stream_Element_Array (1 .. 16) := [others => 0];
      Last       : Ada.Streams.Stream_Element_Offset;
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start (Peer, Loopback_Peers.Sink);
      Open_Watched
        (Op,
         Connection,
         Set,
         Network.Addresses.Port_Number (Loopback_Peers.Port (Peer)));
      Expect (Op, Connection, Set, Network.Connections.Connected);

      Connection.Close_Input;
      Op.Assert (not Connection.Is_Input_Closed);

      Expect (Op, Connection, Set, Network.Connections.Can_Read);
      Connection.Read (Data, Last);
      Op.Assert (Last = Data'First - 1);
      Op.Assert (not Connection.Is_Input_Closed);
      Expect (Op, Connection, Set, Network.Connections.Input_Closed);
      Op.Assert (Connection.Is_Input_Closed);

      Connection.Close_Output;
      Expect (Op, Connection, Set, Network.Connections.Output_Closed);
      Expect (Op, Connection, Set, Network.Connections.Closed);

      Network.Polls.Close (Set);
      Loopback_Peers.Wait (Peer);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Close_Input;

   ------------------------
   -- Test_Partial_Write --
   ------------------------

   procedure Test_Partial_Write (Op : in out Trendy_Test.Operation'Class) is
      Peer       : Loopback_Peers.Peer;
      Connection : Network.Connections.Connection;
      Set        : Network.Polls.Poll_Set;
      Data       : constant Ada.Streams.Stream_Element_Array (1 .. 65_536) :=
        [others => 42];
      Last       : Ada.Streams.Stream_Element_Offset;
      Partial    : Boolean := False;
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start (Peer, Loopback_Peers.Slow_Reader);
      Open_Watched
        (Op,
         Connection,
         Set,
         Network.Addresses.Port_Number (Loopback_Peers.Port (Peer)));
      Expect (Op, Connection, Set, Network.Connections.Connected);

      for Attempt in 1 .. 1_000 loop
         Connection.Write (Data, Last);

         if Last < Data'Last then
            Partial := True;
            exit;
         end if;
      end loop;

      Op.Assert (Partial);
      Op.Assert (not Connection.Is_Output_Closed);

      Network.Connections.Abandon (Connection);
      Network.Polls.Close (Set);
      Loopback_Peers.Stop (Peer);
   end Test_Partial_Write;

   -------------------------
   -- Test_Read_Until_End --
   -------------------------

   procedure Test_Read_Until_End (Op : in out Trendy_Test.Operation'Class) is
      Before     : constant Natural := Descriptor_Counters.Count;
      Peer       : Loopback_Peers.Peer;
      Connection : Network.Connections.Connection;
      Set        : Network.Polls.Poll_Set;
      Request    : constant Ada.Streams.Stream_Element_Array (1 .. 3) :=
        [1, 2, 3];
      Reply      : Ada.Streams.Stream_Element_Array (1 .. 16) := [others => 0];
      Received   : Ada.Streams.Stream_Element_Offset := 0;
      Last       : Ada.Streams.Stream_Element_Offset;
      Event      : Network.Connections.Event_Kind;
      Error      : Network.Errors.Optional_Error;
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start
        (Peer,
         Loopback_Peers.Echo_Then_End,
         Expected => 3,
         Reply    => [7, 8, 9]);
      Open_Watched
        (Op,
         Connection,
         Set,
         Network.Addresses.Port_Number (Loopback_Peers.Port (Peer)));
      Expect (Op, Connection, Set, Network.Connections.Connected);

      Connection.Write (Request, Last);
      Op.Assert (Last = Request'Last);

      loop
         Next_Event (Connection, Set, Event, Error);

         exit when
           Event /= Network.Connections.Can_Read
           and then Event /= Network.Connections.Can_Write;

         if Event = Network.Connections.Can_Read then
            loop
               Connection.Read (Reply (Received + 1 .. Reply'Last), Last);

               exit when Last = Received;

               Received := Last;
            end loop;
         end if;
      end loop;

      Op.Assert (Event = Network.Connections.Input_Closed);
      Op.Assert (not Error.Is_Error);
      Op.Assert (Reply (1 .. Received) = [7, 8, 9]);

      Connection.Close_Output;
      Expect (Op, Connection, Set, Network.Connections.Output_Closed);
      Expect (Op, Connection, Set, Network.Connections.Closed);

      Network.Polls.Close (Set);
      Loopback_Peers.Wait (Peer);
      Op.Assert (Loopback_Peers.Received (Peer) = Request);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Read_Until_End;

   -----------------------------------
   -- Test_Close_Input_After_Peer_End --
   -----------------------------------

   procedure Test_Close_Input_After_Peer_End
     (Op : in out Trendy_Test.Operation'Class)
   is
      Before     : constant Natural := Descriptor_Counters.Count;
      Peer       : Loopback_Peers.Peer;
      Connection : Network.Connections.Connection;
      Set        : Network.Polls.Poll_Set;
      Reply      : Ada.Streams.Stream_Element_Array (1 .. 16) := [others => 0];
      Received   : Ada.Streams.Stream_Element_Offset := 0;
      Last       : Ada.Streams.Stream_Element_Offset;
      Event      : Network.Connections.Event_Kind;
      Error      : Network.Errors.Optional_Error;
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start
        (Peer,
         Loopback_Peers.Echo_Then_End,
         Expected => 0,
         Reply    => [7, 8, 9]);
      Open_Watched
        (Op,
         Connection,
         Set,
         Network.Addresses.Port_Number (Loopback_Peers.Port (Peer)));
      Expect (Op, Connection, Set, Network.Connections.Connected);

      Connection.Close_Output;
      Expect (Op, Connection, Set, Network.Connections.Output_Closed);

      --  Let the reply and the peer's end of output arrive and our end of
      --  output be acknowledged, so that the kernel closes the socket while
      --  the reply is still unread

      Loopback_Peers.Wait (Peer);
      delay 0.2;

      Connection.Close_Input;
      Op.Assert (not Connection.Is_Input_Closed);

      loop
         Next_Event (Connection, Set, Event, Error);

         exit when Event /= Network.Connections.Can_Read;

         loop
            Connection.Read (Reply (Received + 1 .. Reply'Last), Last);

            exit when Last = Received;

            Received := Last;
         end loop;
      end loop;

      Op.Assert (Event = Network.Connections.Input_Closed);
      Op.Assert (not Error.Is_Error);
      Op.Assert (Reply (1 .. Received) = [7, 8, 9]);
      Expect (Op, Connection, Set, Network.Connections.Closed);

      Network.Polls.Close (Set);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Close_Input_After_Peer_End;

   ----------------------------------
   -- Test_Reset_After_Close_Input --
   ----------------------------------

   procedure Test_Reset_After_Close_Input
     (Op : in out Trendy_Test.Operation'Class)
   is
      Before     : constant Natural := Descriptor_Counters.Count;
      Peer       : Loopback_Peers.Peer;
      Connection : Network.Connections.Connection;
      Set        : Network.Polls.Poll_Set;
      Data       : Ada.Streams.Stream_Element_Array (1 .. 16) := [others => 0];
      Last       : Ada.Streams.Stream_Element_Offset;
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start (Peer, Loopback_Peers.Reset);
      Open_Watched
        (Op,
         Connection,
         Set,
         Network.Addresses.Port_Number (Loopback_Peers.Port (Peer)));
      Expect (Op, Connection, Set, Network.Connections.Connected);

      Connection.Close_Input;
      Loopback_Peers.Release (Peer);
      Loopback_Peers.Wait (Peer);
      delay 0.2;

      --  The reset has arrived, but no edge has been handled: the read finds
      --  it first and clears the socket error

      Connection.Read (Data, Last);
      Op.Assert (Last = Data'First - 1);

      Expect
        (Op,
         Connection,
         Set,
         Network.Connections.Input_Closed,
         Network.Errors.Reset,
         Is_Error => True);
      Expect
        (Op,
         Connection,
         Set,
         Network.Connections.Output_Closed,
         Network.Errors.Reset,
         Is_Error => True);
      Expect (Op, Connection, Set, Network.Connections.Closed);

      Network.Polls.Close (Set);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Reset_After_Close_Input;

   -----------------------
   -- Test_Close_Drains --
   -----------------------

   procedure Test_Close_Drains (Op : in out Trendy_Test.Operation'Class) is
      Before     : constant Natural := Descriptor_Counters.Count;
      Peer       : Loopback_Peers.Peer;
      Connection : Network.Connections.Connection;
      Set        : Network.Polls.Poll_Set;
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start
        (Peer,
         Loopback_Peers.Half_Reply_Then_Read,
         Reply => [1, 2, 3, 4, 5, 6, 7, 8]);
      Open_Watched
        (Op,
         Connection,
         Set,
         Network.Addresses.Port_Number (Loopback_Peers.Port (Peer)));
      Expect (Op, Connection, Set, Network.Connections.Connected);
      Expect (Op, Connection, Set, Network.Connections.Can_Read);

      --  Half of the reply has arrived unread, and the peer keeps its output
      --  open, so the kernel has not closed the socket by itself

      delay 0.1;

      Connection.Close;
      Expect (Op, Connection, Set, Network.Connections.Input_Closed);
      Expect (Op, Connection, Set, Network.Connections.Output_Closed);
      Expect (Op, Connection, Set, Network.Connections.Closed);

      Network.Polls.Close (Set);
      Loopback_Peers.Wait (Peer);
      Op.Assert (not Loopback_Peers.Was_Reset (Peer));
      Op.Assert (not Loopback_Peers.Has_Failed (Peer));
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Close_Drains;

   --------------------------------
   -- Test_Release_Removes_Watch --
   --------------------------------

   procedure Test_Release_Removes_Watch
     (Op : in out Trendy_Test.Operation'Class)
   is
      Before     : constant Natural := Descriptor_Counters.Count;
      Watched    : constant Natural := Descriptor_Counters.Watch_Count;
      Peer       : Loopback_Peers.Peer;
      Connection : Network.Connections.Connection;
      Set        : Network.Polls.Poll_Set;
      Copy       : Interfaces.C.int;
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start (Peer, Loopback_Peers.Sink);
      Open_Watched
        (Op,
         Connection,
         Set,
         Network.Addresses.Port_Number (Loopback_Peers.Port (Peer)));
      Expect (Op, Connection, Set, Network.Connections.Connected);
      Op.Assert (Descriptor_Counters.Watch_Count = Watched + 1);

      --  A second descriptor of the same socket, as a forked child holds
      --  one: close(2) alone then leaves the socket in the epoll set

      Copy := Duplicate (Network.Connections.Socket (Connection));
      Op.Assert (Copy >= 0);

      Connection.Close;
      Expect (Op, Connection, Set, Network.Connections.Input_Closed);
      Expect (Op, Connection, Set, Network.Connections.Output_Closed);
      Expect (Op, Connection, Set, Network.Connections.Closed);
      Op.Assert (Descriptor_Counters.Watch_Count = Watched);

      Op.Assert (Close_Descriptor (Copy) = 0);
      Network.Polls.Close (Set);
      Loopback_Peers.Wait (Peer);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Release_Removes_Watch;

   ----------------------------
   -- Test_Write_After_Reset --
   ----------------------------

   procedure Test_Write_After_Reset (Op : in out Trendy_Test.Operation'Class)
   is
      Before     : constant Natural := Descriptor_Counters.Count;
      Peer       : Loopback_Peers.Peer;
      Connection : Network.Connections.Connection;
      Set        : Network.Polls.Poll_Set;
      Data       : constant Ada.Streams.Stream_Element_Array (1 .. 3) :=
        [1, 2, 3];
      Last       : Ada.Streams.Stream_Element_Offset;
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start (Peer, Loopback_Peers.Reset);
      Open_Watched
        (Op,
         Connection,
         Set,
         Network.Addresses.Port_Number (Loopback_Peers.Port (Peer)));
      Expect (Op, Connection, Set, Network.Connections.Connected);
      Loopback_Peers.Release (Peer);
      Loopback_Peers.Wait (Peer);
      delay 0.1;

      Connection.Write (Data, Last);
      Op.Assert (Last = Data'First - 1);
      Op.Assert (not Connection.Is_Output_Closed);

      Expect
        (Op,
         Connection,
         Set,
         Network.Connections.Input_Closed,
         Network.Errors.Reset,
         Is_Error => True);
      Expect
        (Op,
         Connection,
         Set,
         Network.Connections.Output_Closed,
         Network.Errors.Reset,
         Is_Error => True);
      Expect (Op, Connection, Set, Network.Connections.Closed);

      Network.Polls.Close (Set);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Write_After_Reset;

   procedure Queue_End
     (Stream : in out Network.Streams.Stream'Class;
      Input  : Boolean;
      Cause  : Network.Errors.Optional_Error) is
   begin
      Network.Connections.Queue_End
        (Network.Connections.Connection (Stream), Input, Cause);
   end Queue_End;

end Network.Connection_Tests;
