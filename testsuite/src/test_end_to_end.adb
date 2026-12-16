--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Ada.Streams;

with GNAT.Sockets;

with Descriptor_Counters;
with Example_Clients;
with Loopback_Peers;
with Server_Scenarios;

package body Test_End_To_End is

   use type Ada.Streams.Stream_Element_Array;
   use type Ada.Streams.Stream_Element_Offset;
   use type Example_Clients.Event_Kind;

   Reply_Length : constant Ada.Streams.Stream_Element_Count := 2_000;

   Reply : constant Ada.Streams.Stream_Element_Array (1 .. Reply_Length) :=
     [for Index in 1 .. Reply_Length =>
        Ada.Streams.Stream_Element (Index mod 253)];

   function Text (Port : GNAT.Sockets.Port_Type) return String;
   --  "127.0.0.1:Port"

   ----------
   -- Text --
   ----------

   function Text (Port : GNAT.Sockets.Port_Type) return String is
      Image : constant String := GNAT.Sockets.Port_Type'Image (Port);
   begin
      return "127.0.0.1:" & Image (Image'First + 1 .. Image'Last);
   end Text;

   ------------------------
   -- Test_Echo_Then_End --
   ------------------------

   procedure Test_Echo_Then_End (Op : in out Trendy_Test.Operation'Class) is
      Before  : constant Natural := Descriptor_Counters.Count;
      Peer    : Loopback_Peers.Peer;
      Manager : Example_Clients.Managers.Manager (Capacity => 1);
      Context : Example_Clients.Counter_Context;
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start
        (Peer,
         Loopback_Peers.Echo_Then_End,
         Expected => Example_Clients.Payload_Length,
         Reply    => Reply);

      Example_Clients.Run
        (Manager, Context, Text (Loopback_Peers.Port (Peer)));

      Op.Assert (Context.Log_Length > 0);
      Op.Assert (not Context.Log_Dropped);
      Op.Assert (Context.Log (1) = Example_Clients.Connected);
      Op.Assert (Context.Counts (Example_Clients.Connected) = 1);
      Op.Assert (Context.Counts (Example_Clients.Rejected) = 0);
      Op.Assert (Context.Counts (Example_Clients.Input_Closed) = 1);
      Op.Assert (Context.Counts (Example_Clients.Output_Closed) = 1);
      Op.Assert (Context.Closed_Before_Shutdown);
      Op.Assert (Context.Counts (Example_Clients.Closed) = 1);
      Op.Assert (Context.Last_Event = Example_Clients.Closed);
      Op.Assert (Context.Log (Context.Log_Length) = Example_Clients.Closed);
      Op.Assert (not Context.Reply_Lost);
      Op.Assert (Context.Reply_Length = Reply_Length);
      Op.Assert (Context.Reply (1 .. Context.Reply_Length) = Reply);

      Loopback_Peers.Wait (Peer);
      Op.Assert (not Loopback_Peers.Has_Failed (Peer));
      Op.Assert (Loopback_Peers.Received (Peer) = Example_Clients.Payload);

      Loopback_Peers.Stop (Peer);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Echo_Then_End;

   procedure Test_Shared_Echo (Op : in out Trendy_Test.Operation'Class) is
   begin
      Op.Register (Parallelize => False);
      for Round in 1 .. 100 loop
         Server_Scenarios.Exchange (Op, Size => 257);
      end loop;
      Server_Scenarios.Exchange (Op, Size => 2**24);
   end Test_Shared_Echo;

end Test_End_To_End;
