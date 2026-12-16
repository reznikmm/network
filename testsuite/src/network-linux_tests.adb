--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Ada.Streams;
with Interfaces.C;

with Descriptor_Counters;
with Loopback_Peers;
with Network.Addresses;
with Network.Errors;
with Network.Linux;
with Network.Listening_Sockets;
with Network.Polls;

package body Network.Linux_Tests is

   use type Ada.Streams.Stream_Element_Array;
   use type Ada.Streams.Stream_Element_Offset;
   use type Interfaces.C.int;
   use type Network.Errors.Error_Kind;
   use type Network.Errors.Operating_System_Code;
   use type Network.Linux.Event_Flags;
   use type Network.Linux.Event_Key;

   Attempts : constant := 500;
   --  How many times a test retries a call that has to try again, with a
   --  pause of 0.01 s between the attempts

   function Loopback
     (Port : Network.Addresses.Port_Number) return Network.Addresses.Address
   is ((Host => [127, 0, 0, 1], Port => Port));

   function Control
     (Descriptor : Interfaces.C.int;
      Command    : Interfaces.C.int;
      Argument   : Interfaces.C.int := 0) return Interfaces.C.int
   with Import, Convention => C_Variadic_2, External_Name => "fcntl";

   F_GETFD    : constant := 1;
   F_GETFL    : constant := 3;
   FD_CLOEXEC : constant := 1;
   O_NONBLOCK : constant := 8#4000#;
   --  fcntl(2) commands and flags (Linux fcntl.h)

   procedure Open_And_Connect
     (Op     : in out Trendy_Test.Operation'Class;
      Socket : out Network.Linux.Descriptor;
      Port   : Network.Addresses.Port_Number);
   --  Open a socket and start a connect to 127.0.0.1:Port

   procedure Send_All
     (Op     : in out Trendy_Test.Operation'Class;
      Socket : Network.Linux.Open_Descriptor;
      Data   : Ada.Streams.Stream_Element_Array);
   --  Send every byte of Data, trying again while the kernel asks to

   procedure Receive_To_End
     (Op     : in out Trendy_Test.Operation'Class;
      Socket : Network.Linux.Open_Descriptor;
      Data   : in out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset);
   --  Receive into Data until the end of input, trying again while the
   --  kernel asks to

   ----------------------
   -- Open_And_Connect --
   ----------------------

   procedure Open_And_Connect
     (Op     : in out Trendy_Test.Operation'Class;
      Socket : out Network.Linux.Descriptor;
      Port   : Network.Addresses.Port_Number)
   is
      Code : Network.Errors.Operating_System_Code;
   begin
      Network.Linux.Open_Socket (Socket, Code);
      Op.Assert (Code = 0);
      Network.Linux.Connect (Socket, Loopback (Port), Code);
      Op.Assert (Code in 0 | Network.Linux.In_Progress);
   end Open_And_Connect;

   --------------------
   -- Receive_To_End --
   --------------------

   procedure Receive_To_End
     (Op     : in out Trendy_Test.Operation'Class;
      Socket : Network.Linux.Open_Descriptor;
      Data   : in out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   is
      Next : Ada.Streams.Stream_Element_Offset;
      Code : Network.Errors.Operating_System_Code;
   begin
      Last := Data'First - 1;

      for Attempt in 1 .. Attempts loop
         Network.Linux.Receive
           (Socket, Data (Last + 1 .. Data'Last), Next, Code);

         if Code = Network.Linux.Try_Again then
            delay 0.01;
         else
            Op.Assert (Code = 0);

            exit when Next = Last;

            Last := Next;
         end if;
      end loop;
   end Receive_To_End;

   --------------
   -- Send_All --
   --------------

   procedure Send_All
     (Op     : in out Trendy_Test.Operation'Class;
      Socket : Network.Linux.Open_Descriptor;
      Data   : Ada.Streams.Stream_Element_Array)
   is
      First : Ada.Streams.Stream_Element_Offset := Data'First;
      Last  : Ada.Streams.Stream_Element_Offset;
      Code  : Network.Errors.Operating_System_Code;
   begin
      for Attempt in 1 .. Attempts loop
         exit when First > Data'Last;

         Network.Linux.Send (Socket, Data (First .. Data'Last), Last, Code);

         if Code = Network.Linux.Try_Again then
            delay 0.01;
         else
            Op.Assert (Code = 0);
            First := Last + 1;
         end if;
      end loop;

      Op.Assert (First > Data'Last);
   end Send_All;

   --------------------------
   -- Test_Connect_Refused --
   --------------------------

   procedure Test_Connect_Refused (Op : in out Trendy_Test.Operation'Class) is
      Before  : constant Natural := Descriptor_Counters.Count;
      Socket  : Network.Linux.Descriptor;
      Code    : Network.Errors.Operating_System_Code;
      Pending : Network.Errors.Operating_System_Code := 0;
   begin
      Op.Register (Parallelize => False);

      Network.Linux.Open_Socket (Socket, Code);
      Op.Assert (Code = 0);

      Network.Linux.Connect
        (Socket,
         Loopback (Network.Addresses.Port_Number (Loopback_Peers.Unused_Port)),
         Code);
      Op.Assert (Code in Network.Linux.In_Progress | 111);
      --  ECONNREFUSED from Linux errno.h

      if Code = Network.Linux.In_Progress then
         for Attempt in 1 .. Attempts loop
            Network.Linux.Get_Pending_Error (Socket, Pending, Code);
            Op.Assert (Code = 0);

            exit when Pending /= 0;

            delay 0.01;
         end loop;

         Code := Pending;
      end if;

      Op.Assert (Network.Linux.To_Error (Code).Kind = Network.Errors.Refused);
      Network.Linux.Close (Socket, Code);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Connect_Refused;

   ------------------------
   -- Test_Error_Mapping --
   ------------------------

   procedure Test_Error_Mapping (Op : in out Trendy_Test.Operation'Class) is

      procedure Check
        (Code : Network.Errors.Operating_System_Code;
         Kind : Network.Errors.Error_Kind);
      --  Check that Code maps to Kind and is kept

      -----------
      -- Check --
      -----------

      procedure Check
        (Code : Network.Errors.Operating_System_Code;
         Kind : Network.Errors.Error_Kind)
      is
         Error : constant Network.Errors.Error :=
           Network.Linux.To_Error (Code);
      begin
         Op.Assert (Error.Kind = Kind);
         Op.Assert (Error.Code = Code);
      end Check;

   begin
      Op.Register (Parallelize => False);

      --  Codes from Linux errno.h

      Check (98, Network.Errors.Address_In_Use);
      Check (111, Network.Errors.Refused);
      Check (101, Network.Errors.Unreachable);
      Check (113, Network.Errors.Unreachable);
      Check (100, Network.Errors.Unreachable);
      Check (112, Network.Errors.Unreachable);
      Check (110, Network.Errors.Timed_Out);
      Check (104, Network.Errors.Reset);
      Check (32, Network.Errors.Reset);
      Check (103, Network.Errors.Reset);
      Check (24, Network.Errors.Resources_Exhausted);
      Check (23, Network.Errors.Resources_Exhausted);
      Check (105, Network.Errors.Resources_Exhausted);
      Check (12, Network.Errors.Resources_Exhausted);
      Check (28, Network.Errors.Resources_Exhausted);
      Check (4, Network.Errors.Other);
      Check (22, Network.Errors.Other);
      Check (9_999, Network.Errors.Other);
   end Test_Error_Mapping;

   -------------------
   -- Test_Exchange --
   -------------------

   procedure Test_Exchange (Op : in out Trendy_Test.Operation'Class) is
      Before : constant Natural := Descriptor_Counters.Count;
      Peer   : Loopback_Peers.Peer;
      Socket : Network.Linux.Descriptor;
      Reply  : Ada.Streams.Stream_Element_Array (1 .. 100) := [others => 0];
      Last   : Ada.Streams.Stream_Element_Offset;
      Code   : Network.Errors.Operating_System_Code;

      Request : constant Ada.Streams.Stream_Element_Array (1 .. 5) :=
        [1, 2, 3, 4, 5];
      --  Explicit bounds: a positional aggregate of the unconstrained type
      --  starts at Stream_Element_Offset'First, which Send excludes
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start
        (Peer,
         Loopback_Peers.Echo_Then_End,
         Expected => 5,
         Reply    => [6, 7, 8]);
      Open_And_Connect
        (Op,
         Socket,
         Network.Addresses.Port_Number (Loopback_Peers.Port (Peer)));
      Send_All (Op, Socket, Request);
      Receive_To_End (Op, Socket, Reply, Last);
      Network.Linux.Shutdown (Socket, Network.Linux.Writing, Code);
      Op.Assert (Code = 0);
      Network.Linux.Close (Socket, Code);
      Op.Assert (Code = 0);
      Loopback_Peers.Wait (Peer);

      Op.Assert (Reply (1 .. Last) = [6, 7, 8]);
      Op.Assert (Loopback_Peers.Received (Peer) = [1, 2, 3, 4, 5]);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Exchange;

   ---------------------
   -- Test_Open_Close --
   ---------------------

   procedure Test_Open_Close (Op : in out Trendy_Test.Operation'Class) is
      Before : constant Natural := Descriptor_Counters.Count;
      Socket : Network.Linux.Descriptor;
      Code   : Network.Errors.Operating_System_Code;
   begin
      Op.Register (Parallelize => False);
      declare
         Address : constant Network.Addresses.Address :=
           Loopback
             (Network.Addresses.Port_Number (Loopback_Peers.Unused_Port));

         First, Other     : Network.Listening_Sockets.Socket;
         Set              : Network.Polls.Poll_Set;
         Error            : Network.Errors.Optional_Error;
         Remote           : Network.Addresses.Address;
         Client, Incoming : Network.Linux.Descriptor;
      begin
         Network.Polls.Create (Set, Error);
         Network.Listening_Sockets.Open (First, Address, Set, 1, Error);
         Op.Assert (not Error.Is_Error);
         Network.Listening_Sockets.Open (Other, Address, Set, 2, Error);
         Op.Assert (Error.Is_Error and then Error.Value.Code = 98);
         Op.Assert (Descriptor_Counters.Count = Before + 2);
         Network.Listening_Sockets.Accept_Peer
           (First, Incoming, Remote, Error);
         Op.Assert (not Error.Is_Error and Incoming = -1);
         Open_And_Connect (Op, Client, Address.Port);
         Network.Listening_Sockets.Accept_Peer
           (First, Incoming, Remote, Error);
         Op.Assert (not Error.Is_Error and Incoming >= 0);
         Network.Linux.Close (Incoming, Code);
         Network.Linux.Close (Client, Code);
         Network.Listening_Sockets.Close (First, Set);
         Network.Polls.Close (Set);
         Op.Assert (Descriptor_Counters.Count = Before);
      end;

      declare
         Address : constant Network.Addresses.Address :=
           Loopback
             (Network.Addresses.Port_Number (Loopback_Peers.Unused_Port));

         Client, Incoming : Network.Linux.Descriptor;
         Remote           : Network.Addresses.Address;
         use type Network.Addresses.IPv4_Octets;
         use type Network.Addresses.Address_Number;
      begin
         Network.Linux.Open_Socket (Socket, Code);
         Network.Linux.Accept_Peer (Socket, Incoming, Remote, Code);
         Op.Assert (Code = 22);
         Network.Linux.Bind (Socket, Address, Code);
         Op.Assert (Code = 0);
         Network.Linux.Listen (Socket, Code);
         Op.Assert (Code = 0);
         Network.Linux.Open_Socket (Client, Code);
         Network.Linux.Bind (Client, Address, Code);
         Op.Assert (Code = 98);
         Network.Linux.Close (Client, Code);
         Network.Linux.Accept_Peer (Socket, Incoming, Remote, Code);
         Op.Assert (Code = Network.Linux.Try_Again);
         Open_And_Connect (Op, Client, Address.Port);
         for Attempt in 1 .. Attempts loop
            Network.Linux.Accept_Peer (Socket, Incoming, Remote, Code);
            exit when Code /= Network.Linux.Try_Again;
            delay 0.001;
         end loop;
         Op.Assert (Code = 0 and Remote.Host = Address.Host);
         Op.Assert (Remote.Port /= Address.Port);
         Op.Assert (Control (Incoming, F_GETFD) mod 2 = FD_CLOEXEC);
         Op.Assert (Control (Incoming, F_GETFL) / O_NONBLOCK mod 2 = 1);
         Network.Linux.Close (Incoming, Code);
         Network.Linux.Close (Client, Code);
         Network.Linux.Close (Socket, Code);
         Op.Assert (Descriptor_Counters.Count = Before);
      end;

      Network.Linux.Open_Socket (Socket, Code);
      Op.Assert (Code = 0);
      Op.Assert (Socket in Network.Linux.Open_Descriptor);
      Op.Assert (Descriptor_Counters.Count = Before + 1);
      Op.Assert ((Control (Socket, F_GETFD) / FD_CLOEXEC) mod 2 = 1);
      Op.Assert ((Control (Socket, F_GETFL) / O_NONBLOCK) mod 2 = 1);

      Network.Linux.Close (Socket, Code);
      Op.Assert (Code = 0);
      Op.Assert (Socket = Network.Linux.No_Descriptor);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Open_Close;

   ----------------------------
   -- Test_Poll_Create_Close --
   ----------------------------

   procedure Test_Poll_Create_Close (Op : in out Trendy_Test.Operation'Class)
   is
      Before : constant Natural := Descriptor_Counters.Count;
      Poll   : Network.Linux.Descriptor;
      Code   : Network.Errors.Operating_System_Code;
   begin
      Op.Register (Parallelize => False);

      Network.Linux.Create_Poll (Poll, Code);
      Op.Assert (Code = 0);
      Op.Assert (Poll in Network.Linux.Open_Descriptor);
      Op.Assert (Descriptor_Counters.Count = Before + 1);

      Network.Linux.Close (Poll, Code);
      Op.Assert (Code = 0);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Poll_Create_Close;

   ---------------------
   -- Test_Poll_Ready --
   ---------------------

   procedure Test_Poll_Ready (Op : in out Trendy_Test.Operation'Class) is
      Peer   : Loopback_Peers.Peer;
      Poll   : Network.Linux.Descriptor;
      Socket : Network.Linux.Descriptor;

      Events : Network.Linux.Event_Array (1 .. 4) :=
        [others => (Flags => 0, Key => 0)];

      Last : Natural;
      Code : Network.Errors.Operating_System_Code;
   begin
      Op.Register (Parallelize => False);

      Network.Linux.Create_Poll (Poll, Code);
      Op.Assert (Code = 0);

      --  Nothing registered yet: a zero timeout returns at once

      Network.Linux.Wait (Poll, Events, 0, Last, Code);
      Op.Assert (Code = 0);
      Op.Assert (Last = 0);

      Loopback_Peers.Start (Peer, Loopback_Peers.Sink);
      Open_And_Connect
        (Op,
         Socket,
         Network.Addresses.Port_Number (Loopback_Peers.Port (Peer)));
      Network.Linux.Add_Watch (Poll, Socket, 7, Code);
      Op.Assert (Code = 0);

      Network.Linux.Wait (Poll, Events, 5_000, Last, Code);
      Op.Assert (Code = 0);
      Op.Assert (Last = 1);
      Op.Assert (Events (1).Key = 7);
      Op.Assert
        ((Events (1).Flags and Network.Linux.Output_Ready)
         = Network.Linux.Output_Ready);

      --  Edge-triggered: no new edge, so no event again

      Network.Linux.Wait (Poll, Events, 0, Last, Code);
      Op.Assert (Code = 0);
      Op.Assert (Last = 0);

      Network.Linux.Remove_Watch (Poll, Socket, Code);
      Op.Assert (Code = 0);
      Network.Linux.Close (Socket, Code);
      Network.Linux.Close (Poll, Code);
      Loopback_Peers.Wait (Peer);
   end Test_Poll_Ready;

   -----------------------
   -- Test_Poll_Refused --
   -----------------------

   procedure Test_Poll_Refused (Op : in out Trendy_Test.Operation'Class) is
      Poll   : Network.Linux.Descriptor;
      Socket : Network.Linux.Descriptor;

      Events : Network.Linux.Event_Array (1 .. 4) :=
        [others => (Flags => 0, Key => 0)];

      Last    : Natural;
      Code    : Network.Errors.Operating_System_Code;
      Pending : Network.Errors.Operating_System_Code;
   begin
      Op.Register (Parallelize => False);

      Network.Linux.Create_Poll (Poll, Code);
      Op.Assert (Code = 0);

      Network.Linux.Open_Socket (Socket, Code);
      Op.Assert (Code = 0);
      Network.Linux.Connect
        (Socket,
         Loopback (Network.Addresses.Port_Number (Loopback_Peers.Unused_Port)),
         Code);
      Op.Assert (Code = Network.Linux.In_Progress);
      Network.Linux.Add_Watch (Poll, Socket, 3, Code);
      Op.Assert (Code = 0);

      Network.Linux.Wait (Poll, Events, 5_000, Last, Code);
      Op.Assert (Code = 0);
      Op.Assert (Last = 1);
      Op.Assert (Events (1).Key = 3);
      Op.Assert
        ((Events (1).Flags and Network.Linux.Error_Condition)
         = Network.Linux.Error_Condition);
      Op.Assert
        ((Events (1).Flags and Network.Linux.Hang_Up) = Network.Linux.Hang_Up);

      Network.Linux.Get_Pending_Error (Socket, Pending, Code);
      Op.Assert
        (Network.Linux.To_Error (Pending).Kind = Network.Errors.Refused);

      Network.Linux.Close (Socket, Code);
      Network.Linux.Close (Poll, Code);
   end Test_Poll_Refused;

   ---------------------------
   -- Test_Send_After_Reset --
   ---------------------------

   procedure Test_Send_After_Reset (Op : in out Trendy_Test.Operation'Class) is
      Peer   : Loopback_Peers.Peer;
      Socket : Network.Linux.Descriptor;
      Last   : Ada.Streams.Stream_Element_Offset;
      Code   : Network.Errors.Operating_System_Code := 0;

      Data : constant Ada.Streams.Stream_Element_Array (1 .. 3) := [1, 2, 3];
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start (Peer, Loopback_Peers.Reset);
      Open_And_Connect
        (Op,
         Socket,
         Network.Addresses.Port_Number (Loopback_Peers.Port (Peer)));
      Loopback_Peers.Release (Peer);
      Loopback_Peers.Wait (Peer);

      for Attempt in 1 .. Attempts loop
         Network.Linux.Send (Socket, Data, Last, Code);

         exit when Code not in 0 | Network.Linux.Try_Again;

         delay 0.01;
      end loop;

      Op.Assert (Network.Linux.To_Error (Code).Kind = Network.Errors.Reset);
      Network.Linux.Close (Socket, Code);
   end Test_Send_After_Reset;

end Network.Linux_Tests;
