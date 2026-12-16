--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Ada.Real_Time;

with Descriptor_Counters;
with Loopback_Peers;
with Network.Addresses;
with Network.Errors;
with Network.Linux;
with Network.Polls;

package body Network.Poll_Tests is

   use type Ada.Real_Time.Time;
   use type Ada.Real_Time.Time_Span;
   use type Network.Errors.Operating_System_Code;
   use type Network.Linux.Milliseconds;

   No_Event : constant Network.Polls.Poll_Event :=
     (Slot    => 1,
      Input   => False,
      Output  => False,
      Error   => False,
      Hang_Up => False);

   -----------------------
   -- Test_Create_Close --
   -----------------------

   procedure Test_Create_Close (Op : in out Trendy_Test.Operation'Class) is
      Before : constant Natural := Descriptor_Counters.Count;
      Set    : Network.Polls.Poll_Set;
      Error  : Network.Errors.Optional_Error;
   begin
      Op.Register (Parallelize => False);

      Op.Assert (not Network.Polls.Is_Open (Set));
      Network.Polls.Create (Set, Error);
      Op.Assert (not Error.Is_Error);
      Op.Assert (Network.Polls.Is_Open (Set));
      Op.Assert (Descriptor_Counters.Count = Before + 1);
      declare
         Address : constant Network.Addresses.Address :=
           (Host => [127, 0, 0, 1],
            Port =>
              Network.Addresses.Port_Number (Loopback_Peers.Unused_Port));

         Socket, Incoming : Network.Linux.Descriptor;
         Clients          : array (1 .. 2) of Network.Linux.Descriptor;
         Remote           : Network.Addresses.Address;
         Code             : Network.Errors.Operating_System_Code;

         Events : Network.Polls.Poll_Event_Array (1 .. 1) := [No_Event];

         Count : Natural;
      begin
         Network.Linux.Open_Socket (Socket, Code);
         Network.Linux.Bind (Socket, Address, Code);
         Network.Linux.Listen (Socket, Code);
         Network.Polls.Register (Set, Socket, 1, Error, Listening => True);
         Op.Assert (not Error.Is_Error);
         for Client of Clients loop
            Network.Linux.Open_Socket (Client, Code);
            Network.Linux.Connect (Client, Address, Code);
         end loop;
         for Client of Clients loop
            Network.Polls.Wait (Set, 0.2, Events, Count);
            Op.Assert (Count = 1 and Events (1).Input);
            Network.Linux.Accept_Peer (Socket, Incoming, Remote, Code);
            Op.Assert (Code = 0);
            Network.Linux.Close (Incoming, Code);
            Network.Linux.Close (Client, Code);
         end loop;
         Network.Polls.Release (Set, Socket, Drain => False);
      end;

      Network.Polls.Close (Set);
      Op.Assert (not Network.Polls.Is_Open (Set));
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Create_Close;

   ----------------------
   -- Test_Output_Edge --
   ----------------------

   procedure Test_Output_Edge (Op : in out Trendy_Test.Operation'Class) is
      Peer   : Loopback_Peers.Peer;
      Set    : Network.Polls.Poll_Set;
      Socket : Network.Linux.Descriptor;
      Events : Network.Polls.Poll_Event_Array (1 .. 4) := [others => No_Event];
      Count  : Natural;
      Error  : Network.Errors.Optional_Error;
      Code   : Network.Errors.Operating_System_Code;
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start (Peer, Loopback_Peers.Sink);
      Network.Polls.Create (Set, Error);
      Op.Assert (not Error.Is_Error);

      Network.Linux.Open_Socket (Socket, Code);
      Op.Assert (Code = 0);
      Network.Linux.Connect
        (Socket,
         (Host => [127, 0, 0, 1],
          Port => Network.Addresses.Port_Number (Loopback_Peers.Port (Peer))),
         Code);
      Op.Assert (Code in 0 | Network.Linux.In_Progress);

      Network.Polls.Register (Set, Socket, 5, Error);
      Op.Assert (not Error.Is_Error);

      Network.Polls.Wait (Set, 5.0, Events, Count);
      Op.Assert (Count = 1);
      Op.Assert (Events (1).Slot = 5);
      Op.Assert (Events (1).Output);
      Op.Assert (not Events (1).Error);

      Network.Polls.Remove (Set, Socket, Error);
      Op.Assert (not Error.Is_Error);
      Network.Linux.Close (Socket, Code);
      Network.Polls.Close (Set);
      Loopback_Peers.Wait (Peer);
   end Test_Output_Edge;

   -----------------------------
   -- Test_Timeout_Conversion --
   -----------------------------

   procedure Test_Timeout_Conversion (Op : in out Trendy_Test.Operation'Class)
   is
   begin
      Op.Register (Parallelize => False);

      Op.Assert (Network.Polls.To_Milliseconds (0.0) = 0);
      Op.Assert (Network.Polls.To_Milliseconds (0.000_000_001) = 1);
      Op.Assert (Network.Polls.To_Milliseconds (0.000_5) = 1);
      Op.Assert (Network.Polls.To_Milliseconds (0.001) = 1);
      Op.Assert (Network.Polls.To_Milliseconds (0.001_1) = 2);
      Op.Assert (Network.Polls.To_Milliseconds (0.2) = 200);
      Op.Assert
        (Network.Polls.To_Milliseconds (Network.Polls.Maximum_Timeout)
         = 2_147_483_647);
   end Test_Timeout_Conversion;

   -----------------------
   -- Test_Wait_Timeout --
   -----------------------

   procedure Test_Wait_Timeout (Op : in out Trendy_Test.Operation'Class) is
      Set    : Network.Polls.Poll_Set;
      Events : Network.Polls.Poll_Event_Array (1 .. 4) := [others => No_Event];
      Count  : Natural;
      Error  : Network.Errors.Optional_Error;
      Start  : Ada.Real_Time.Time;
   begin
      Op.Register (Parallelize => False);

      Network.Polls.Create (Set, Error);
      Op.Assert (not Error.Is_Error);

      Start := Ada.Real_Time.Clock;
      Network.Polls.Wait (Set, 0.0, Events, Count);
      Op.Assert (Count = 0);
      Op.Assert
        (Ada.Real_Time.Clock - Start < Ada.Real_Time.Milliseconds (100));

      Start := Ada.Real_Time.Clock;
      Network.Polls.Wait (Set, 0.2, Events, Count);
      Op.Assert (Count = 0);
      Op.Assert
        (Ada.Real_Time.Clock - Start >= Ada.Real_Time.Milliseconds (200));

      Network.Polls.Close (Set);
   end Test_Wait_Timeout;

end Network.Poll_Tests;
