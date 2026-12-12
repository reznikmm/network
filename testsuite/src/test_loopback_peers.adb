--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Ada.Streams;

with GNAT.Sockets;

with Descriptor_Counters;
with Loopback_Peers;

package body Test_Loopback_Peers is

   use type Ada.Streams.Stream_Element_Array;
   use type Ada.Streams.Stream_Element_Offset;
   use type GNAT.Sockets.Error_Type;

   procedure Connect
     (Client : out GNAT.Sockets.Socket_Type; Port : GNAT.Sockets.Port_Type);
   --  Open a blocking client socket connected to 127.0.0.1:Port

   procedure Receive_To_End
     (Client : GNAT.Sockets.Socket_Type;
      Data   : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset);
   --  Receive into Data until the end of input or until Data is full

   procedure Send_All
     (Client : GNAT.Sockets.Socket_Type;
      Data   : Ada.Streams.Stream_Element_Array);
   --  Send every byte of Data on a blocking socket

   function Payload
     (Length : Ada.Streams.Stream_Element_Count)
      return Ada.Streams.Stream_Element_Array;
   --  A recognisable payload of the given length

   -------------
   -- Connect --
   -------------

   procedure Connect
     (Client : out GNAT.Sockets.Socket_Type; Port : GNAT.Sockets.Port_Type) is
   begin
      GNAT.Sockets.Create_Socket (Client);
      GNAT.Sockets.Connect_Socket
        (Client,
         (Family => GNAT.Sockets.Family_Inet,
          Addr   => GNAT.Sockets.Loopback_Inet_Addr,
          Port   => Port));
   end Connect;

   -------------
   -- Payload --
   -------------

   function Payload
     (Length : Ada.Streams.Stream_Element_Count)
      return Ada.Streams.Stream_Element_Array is
   begin
      return Result : Ada.Streams.Stream_Element_Array (1 .. Length) do
         for Index in Result'Range loop
            Result (Index) := Ada.Streams.Stream_Element'Mod (Index * 7);
         end loop;
      end return;
   end Payload;

   --------------------
   -- Receive_To_End --
   --------------------

   procedure Receive_To_End
     (Client : GNAT.Sockets.Socket_Type;
      Data   : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   is
      Next : Ada.Streams.Stream_Element_Offset;
   begin
      Last := Data'First - 1;

      while Last < Data'Last loop
         GNAT.Sockets.Receive_Socket
           (Client, Data (Last + 1 .. Data'Last), Next);
         exit when Next <= Last;

         Last := Next;
      end loop;
   end Receive_To_End;

   --------------
   -- Send_All --
   --------------

   procedure Send_All
     (Client : GNAT.Sockets.Socket_Type;
      Data   : Ada.Streams.Stream_Element_Array)
   is
      First : Ada.Streams.Stream_Element_Offset := Data'First;
      Last  : Ada.Streams.Stream_Element_Offset;
   begin
      while First <= Data'Last loop
         GNAT.Sockets.Send_Socket (Client, Data (First .. Data'Last), Last);
         First := Last + 1;
      end loop;
   end Send_All;

   ---------------------------
   -- Test_Descriptor_Count --
   ---------------------------

   procedure Test_Descriptor_Count (Op : in out Trendy_Test.Operation'Class) is
      Before : Natural;
   begin
      Op.Register (Parallelize => False);

      Before := Descriptor_Counters.Count;
      Op.Assert (Descriptor_Counters.Count = Before);

      for Cycle in 1 .. 100 loop
         declare
            Peer   : Loopback_Peers.Peer;
            Client : GNAT.Sockets.Socket_Type;
            Reply  : Ada.Streams.Stream_Element_Array (1 .. 4);
            Last   : Ada.Streams.Stream_Element_Offset;
            Unused : constant GNAT.Sockets.Port_Type :=
              Loopback_Peers.Unused_Port;
            pragma Unreferenced (Unused);
         begin
            Loopback_Peers.Start
              (Peer,
               Loopback_Peers.Echo_Then_End,
               Expected => 1,
               Reply    => [9]);
            Connect (Client, Loopback_Peers.Port (Peer));
            Send_All (Client, [1]);
            Receive_To_End (Client, Reply, Last);
            GNAT.Sockets.Close_Socket (Client);
            Loopback_Peers.Wait (Peer);
            Op.Assert (Reply (1 .. Last) = [9]);
         end;
      end loop;

      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Descriptor_Count;

   ---------------
   -- Test_Echo --
   ---------------

   procedure Test_Echo (Op : in out Trendy_Test.Operation'Class) is
      Peer   : Loopback_Peers.Peer;
      Client : GNAT.Sockets.Socket_Type;
      Reply  : Ada.Streams.Stream_Element_Array (1 .. 100);
      Last   : Ada.Streams.Stream_Element_Offset;
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start
        (Peer,
         Loopback_Peers.Echo_Then_End,
         Expected => 5,
         Reply    => [6, 7, 8]);
      Connect (Client, Loopback_Peers.Port (Peer));
      Send_All (Client, [1, 2, 3, 4, 5]);
      Receive_To_End (Client, Reply, Last);
      GNAT.Sockets.Close_Socket (Client);
      Loopback_Peers.Wait (Peer);

      Op.Assert (Reply (1 .. Last) = [6, 7, 8]);
      Op.Assert (Loopback_Peers.Received (Peer) = [1, 2, 3, 4, 5]);
      Op.Assert (not Loopback_Peers.Has_Failed (Peer));
   end Test_Echo;

   ------------------
   -- Test_Refused --
   ------------------

   procedure Test_Refused (Op : in out Trendy_Test.Operation'Class) is
      Client  : GNAT.Sockets.Socket_Type;
      Refused : Boolean := False;
   begin
      Op.Register (Parallelize => False);

      GNAT.Sockets.Create_Socket (Client);

      begin
         GNAT.Sockets.Connect_Socket
           (Client,
            (Family => GNAT.Sockets.Family_Inet,
             Addr   => GNAT.Sockets.Loopback_Inet_Addr,
             Port   => Loopback_Peers.Unused_Port));
      exception
         when Error : GNAT.Sockets.Socket_Error =>
            Refused :=
              GNAT.Sockets.Resolve_Exception (Error)
              = GNAT.Sockets.Connection_Refused;
      end;

      GNAT.Sockets.Close_Socket (Client);
      Op.Assert (Refused);
   end Test_Refused;

   ----------------
   -- Test_Reset --
   ----------------

   procedure Test_Reset (Op : in out Trendy_Test.Operation'Class) is
      Peer   : Loopback_Peers.Peer;
      Client : GNAT.Sockets.Socket_Type;
      Reply  : Ada.Streams.Stream_Element_Array (1 .. 10);
      Last   : Ada.Streams.Stream_Element_Offset;
      Reset  : Boolean := False;
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start (Peer, Loopback_Peers.Reset);
      Connect (Client, Loopback_Peers.Port (Peer));
      Loopback_Peers.Release (Peer);

      begin
         Receive_To_End (Client, Reply, Last);
      exception
         when Error : GNAT.Sockets.Socket_Error =>
            Reset :=
              GNAT.Sockets.Resolve_Exception (Error)
              = GNAT.Sockets.Connection_Reset_By_Peer;
      end;

      GNAT.Sockets.Close_Socket (Client);
      Loopback_Peers.Wait (Peer);
      Op.Assert (Reset);
   end Test_Reset;

   ---------------
   -- Test_Sink --
   ---------------

   procedure Test_Sink (Op : in out Trendy_Test.Operation'Class) is
      Peer   : Loopback_Peers.Peer;
      Client : GNAT.Sockets.Socket_Type;
      Data   : constant Ada.Streams.Stream_Element_Array := Payload (100_000);
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start (Peer, Loopback_Peers.Sink);
      Connect (Client, Loopback_Peers.Port (Peer));
      Send_All (Client, Data);
      GNAT.Sockets.Close_Socket (Client);
      Loopback_Peers.Wait (Peer);

      Op.Assert (Loopback_Peers.Received (Peer) = Data);
      Op.Assert (not Loopback_Peers.Has_Failed (Peer));
   end Test_Sink;

   ----------------------
   -- Test_Slow_Reader --
   ----------------------

   procedure Test_Slow_Reader (Op : in out Trendy_Test.Operation'Class) is
      Peer    : Loopback_Peers.Peer;
      Client  : GNAT.Sockets.Socket_Type;
      Data    : constant Ada.Streams.Stream_Element_Array :=
        Payload (1_048_576);
      Last    : Ada.Streams.Stream_Element_Offset;
      Request : GNAT.Sockets.Request_Type :=
        (Name => GNAT.Sockets.Non_Blocking_IO, Enabled => True);
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start (Peer, Loopback_Peers.Slow_Reader);
      GNAT.Sockets.Create_Socket (Client);
      GNAT.Sockets.Set_Socket_Option
        (Client,
         GNAT.Sockets.Socket_Level,
         (Name => GNAT.Sockets.Send_Buffer, Size => 4_096));
      GNAT.Sockets.Connect_Socket
        (Client,
         (Family => GNAT.Sockets.Family_Inet,
          Addr   => GNAT.Sockets.Loopback_Inet_Addr,
          Port   => Loopback_Peers.Port (Peer)));
      GNAT.Sockets.Control_Socket (Client, Request);
      GNAT.Sockets.Send_Socket (Client, Data, Last);
      Op.Assert (Last < Data'Last);

      Loopback_Peers.Release (Peer);
      Request.Enabled := False;
      GNAT.Sockets.Control_Socket (Client, Request);
      Send_All (Client, Data (Last + 1 .. Data'Last));
      GNAT.Sockets.Close_Socket (Client);
      Loopback_Peers.Wait (Peer);

      Op.Assert (Loopback_Peers.Received (Peer) = Data);
      Op.Assert (not Loopback_Peers.Has_Failed (Peer));
   end Test_Slow_Reader;

end Test_Loopback_Peers;
