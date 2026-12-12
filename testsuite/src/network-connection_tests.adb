--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Descriptor_Counters;
with Loopback_Peers;
with Network.Addresses;
with Network.Connections;
with Network.Errors;
with Network.Polls;

package body Network.Connection_Tests is

   use type Network.Connections.Connection_State;
   use type Network.Connections.Event_Kind;
   use type Network.Errors.Error_Kind;
   use type Network.Errors.Operating_System_Code;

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
      Network.Polls.Register
        (Set, Network.Connections.Socket (Connection), 1, Error);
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
      Input_Closed  : Natural := 0;
      Output_Closed : Natural := 0;
   begin
      Op.Register (Parallelize => False);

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

      Network.Polls.Close (Set);
      Loopback_Peers.Wait (Peer);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Reset;

end Network.Connection_Tests;
