--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Ada.Streams;
with Ada.Text_IO;

with GNAT.Sockets;

with Descriptor_Counters;
with Loopback_Peers;
with Server_Scenarios;
with Network.Errors;
with Network.Generic_Listeners;
with Network.Generic_Managers;
with Network.Streams;

package body Test_Stress is

   use type Ada.Streams.Stream_Element_Array;
   use type Ada.Streams.Stream_Element_Offset;
   use type Network.Errors.Error_Kind;

   Size : constant Ada.Streams.Stream_Element_Count := 2**24;
   --  16 MiB, larger than the largest send buffer Linux grows to by default
   --  (net.ipv4.tcp_wmem maximum 4 MiB), so the kernel cannot accept the
   --  whole upload at once (spec AC-04, N4)

   Download_Size : constant Ada.Streams.Stream_Element_Count := 2**20;
   --  1 MiB from the peer to the client (spec N4)

   Payload : constant Ada.Streams.Stream_Element_Array (1 .. Size) :=
     [for Index in 1 .. Size => Ada.Streams.Stream_Element (Index mod 251)];
   --  The bytes written to the peer; its first Download_Size bytes are the
   --  reply read from the peer

   Inbound : Ada.Streams.Stream_Element_Array (1 .. Download_Size);
   --  The bytes the Listener has read

   Small_Reply : constant Ada.Streams.Stream_Element_Array (1 .. 8) :=
     [11, 12, 13, 14, 15, 16, 17, 18];

   type Callback_Kind is
     (Connected,
      Rejected,
      Can_Read,
      Can_Write,
      Input_Closed,
      Output_Closed,
      Closed);

   type Callback_Counts is array (Callback_Kind) of Natural;

   type Scenario_Kind is (Upload, Download, Plain);
   --  * Upload - write Payload from can write, then close output;
   --  * Download - read until the peer ends;
   --  * Plain - read what comes, close output on input closed

   type Test_Context is record
      Counts          : Callback_Counts := [others => 0];
      Misplaced       : Boolean := False;
      --  A callback came after closed, or can read after input closed, or
      --  can write after output closed
      Written         : Ada.Streams.Stream_Element_Count := 0;
      Short_Writes    : Natural := 0;
      --  Writes that accepted fewer bytes than given, or none
      Received_Length : Ada.Streams.Stream_Element_Count := 0;
      Excess          : Boolean := False;
      --  More bytes arrived than expected
      Input_Error     : Network.Errors.Optional_Error;
      Output_Error    : Network.Errors.Optional_Error;
      Rejection       : Network.Errors.Optional_Error;
   end record;

   package Listeners is new Network.Generic_Listeners (Test_Context);

   package Managers is new Network.Generic_Managers (Listeners);

   type Recording_Listener is new Managers.Connection_Listener with record
      Scenario : Scenario_Kind;
   end record;

   type Stream_Handler is new Listeners.Stream_Listener with record
      Scenario : Scenario_Kind;
   end record;

   type Cycle_Kind is (Graceful, Reset_By_Peer, Refused);

   procedure Enter (Context : in out Test_Context; Kind : Callback_Kind);
   --  Record a callback

   procedure Read_Until_Zero
     (Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context);
   --  Read until a read returns zero bytes, keep the bytes in Inbound

   overriding
   procedure Input_Failed
     (Self    : in out Recording_Listener;
      Error   : Network.Errors.Error;
      Context : in out Test_Context);

   overriding
   procedure Output_Failed
     (Self    : in out Recording_Listener;
      Error   : Network.Errors.Error;
      Context : in out Test_Context);

   overriding
   procedure Disconnected
     (Self : in out Recording_Listener; Context : in out Test_Context)
   is null;

   overriding
   procedure Connected
     (Self     : in out Recording_Listener;
      Stream   : in out Network.Streams.Stream'Class;
      Context  : in out Test_Context;
      Listener : out Managers.Stream_Listener_Access);

   overriding
   procedure Rejected
     (Self    : in out Recording_Listener;
      Error   : Network.Errors.Error;
      Context : in out Test_Context);

   overriding
   procedure Can_Read
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context);

   overriding
   procedure Can_Write
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context);

   overriding
   procedure Input_Closed
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out Test_Context);

   overriding
   procedure Output_Closed
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out Test_Context);

   overriding
   procedure Closed
     (Self : in out Stream_Handler; Context : in out Test_Context);

   function Text (Port : GNAT.Sockets.Port_Type) return String;
   --  "127.0.0.1:Port"

   function Process_Until
     (Manager : in out Managers.Manager;
      Context : in out Test_Context;
      Kind    : Callback_Kind) return Boolean;
   --  Process events until a Kind callback is called, at most 5 seconds.
   --  Return True if it was called.

   procedure Run_Transfer
     (Op       : in out Trendy_Test.Operation'Class;
      Scenario : Scenario_Kind;
      Context  : in out Test_Context);
   --  Move Payload in the direction of the Scenario against a loopback peer,
   --  until closed, and check the common rules

   procedure Run_Cycle
     (Manager : in out Managers.Manager;
      Kind    : Cycle_Kind;
      Success : out Boolean);
   --  One connect/close cycle of the Kind; Success is True when it ended as
   --  expected

   --------------
   -- Can_Read --
   --------------

   overriding
   procedure Can_Read
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context)
   is
      pragma Unreferenced (Self);

   begin
      Enter (Context, Can_Read);
      Read_Until_Zero (Stream, Context);
   end Can_Read;

   ---------------
   -- Can_Write --
   ---------------

   overriding
   procedure Can_Write
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context)
   is
      Last : Ada.Streams.Stream_Element_Offset;

   begin
      Enter (Context, Can_Write);

      if Self.Scenario = Upload and not Stream.Is_Output_Closed then
         if Context.Written < Size then
            Stream.Write (Payload (Context.Written + 1 .. Size), Last);

            Context.Written := Last;

            if Last < Size then
               Context.Short_Writes := Context.Short_Writes + 1;
            end if;
         end if;

         if Context.Written = Size then
            Stream.Close_Output;
         end if;
      end if;
   end Can_Write;

   ------------
   -- Closed --
   ------------

   overriding
   procedure Closed
     (Self : in out Stream_Handler; Context : in out Test_Context)
   is
      pragma Unreferenced (Self);

   begin
      Enter (Context, Closed);
   end Closed;

   ---------------
   -- Connected --
   ---------------

   overriding
   procedure Connected
     (Self     : in out Recording_Listener;
      Stream   : in out Network.Streams.Stream'Class;
      Context  : in out Test_Context;
      Listener : out Managers.Stream_Listener_Access)
   is
      pragma Unreferenced (Stream);

   begin
      Listener := new Stream_Handler'(Scenario => Self.Scenario);
      Enter (Context, Connected);
   end Connected;

   overriding
   procedure Input_Failed
     (Self    : in out Recording_Listener;
      Error   : Network.Errors.Error;
      Context : in out Test_Context)
   is
      pragma Unreferenced (Self);

   begin
      pragma Assert (not Context.Input_Error.Is_Error);
      Context.Input_Error := (True, Error);
   end Input_Failed;

   overriding
   procedure Output_Failed
     (Self    : in out Recording_Listener;
      Error   : Network.Errors.Error;
      Context : in out Test_Context)
   is
      pragma Unreferenced (Self);

   begin
      pragma Assert (not Context.Output_Error.Is_Error);
      Context.Output_Error := (True, Error);
   end Output_Failed;

   -----------
   -- Enter --
   -----------

   procedure Enter (Context : in out Test_Context; Kind : Callback_Kind) is
   begin
      if Context.Counts (Closed) > 0
        or (Kind = Can_Read and Context.Counts (Input_Closed) > 0)
        or (Kind = Can_Write and Context.Counts (Output_Closed) > 0)
      then
         Context.Misplaced := True;
      end if;

      Context.Counts (Kind) := Context.Counts (Kind) + 1;
   end Enter;

   ------------------
   -- Input_Closed --
   ------------------

   overriding
   procedure Input_Closed
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out Test_Context)
   is
      pragma Unreferenced (Self);

   begin
      Enter (Context, Input_Closed);
      pragma Assert (Context.Input_Error.Is_Error = Error);

      if not Stream.Is_Output_Closed then
         Stream.Close_Output;
      end if;
   end Input_Closed;

   -------------------
   -- Output_Closed --
   -------------------

   overriding
   procedure Output_Closed
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out Test_Context)
   is
      pragma Unreferenced (Self);

   begin
      Enter (Context, Output_Closed);
      pragma Assert (Context.Output_Error.Is_Error = Error);
   end Output_Closed;

   -------------------
   -- Process_Until --
   -------------------

   function Process_Until
     (Manager : in out Managers.Manager;
      Context : in out Test_Context;
      Kind    : Callback_Kind) return Boolean is
   begin
      for Attempt in 1 .. 50 loop
         Managers.Process_Events (Manager, Context, 0.1);

         exit when Context.Counts (Kind) > 0;
      end loop;

      return Context.Counts (Kind) > 0;
   end Process_Until;

   ---------------------
   -- Read_Until_Zero --
   ---------------------

   procedure Read_Until_Zero
     (Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context)
   is
      Buffer : Ada.Streams.Stream_Element_Array (1 .. 4096);
      Last   : Ada.Streams.Stream_Element_Offset;

   begin
      loop
         Stream.Read (Buffer, Last);

         exit when Last < Buffer'First;

         for Index in Buffer'First .. Last loop
            if Context.Received_Length < Download_Size then
               Context.Received_Length := Context.Received_Length + 1;
               Inbound (Context.Received_Length) := Buffer (Index);
            else
               Context.Excess := True;
            end if;
         end loop;
      end loop;
   end Read_Until_Zero;

   --------------
   -- Rejected --
   --------------

   overriding
   procedure Rejected
     (Self    : in out Recording_Listener;
      Error   : Network.Errors.Error;
      Context : in out Test_Context)
   is
      pragma Unreferenced (Self);

   begin
      Enter (Context, Rejected);
      Context.Rejection := (Is_Error => True, Value => Error);
   end Rejected;

   ---------------
   -- Run_Cycle --
   ---------------

   procedure Run_Cycle
     (Manager : in out Managers.Manager;
      Kind    : Cycle_Kind;
      Success : out Boolean)
   is
      Peer : Loopback_Peers.Peer;

      Listener : Managers.Connection_Listener_Access :=
        new Recording_Listener'
          (Managers.Connection_Listener with Scenario => Plain);

      Context : Test_Context;
      Error   : Network.Errors.Optional_Error;

   begin
      case Kind is
         when Graceful      =>
            Loopback_Peers.Start
              (Peer,
               Loopback_Peers.Echo_Then_End,
               Expected => 0,
               Reply    => Small_Reply);

            Managers.Connect
              (Manager, Text (Loopback_Peers.Port (Peer)), Listener, Error);

            Success :=
              not Error.Is_Error
              and then Process_Until (Manager, Context, Closed)
              and then not Context.Input_Error.Is_Error
              and then not Context.Output_Error.Is_Error;

         when Reset_By_Peer =>
            Loopback_Peers.Start (Peer, Loopback_Peers.Reset);

            Managers.Connect
              (Manager, Text (Loopback_Peers.Port (Peer)), Listener, Error);

            Success :=
              not Error.Is_Error
              and then Process_Until (Manager, Context, Can_Write);

            if Success then
               Loopback_Peers.Release (Peer);

               Success :=
                 Process_Until (Manager, Context, Closed)
                 and then Context.Input_Error.Is_Error
                 and then Context.Input_Error.Value.Kind = Network.Errors.Reset
                 and then Context.Output_Error.Is_Error
                 and then Context.Output_Error.Value.Kind
                          = Network.Errors.Reset;
            end if;

         when Refused       =>
            Managers.Connect
              (Manager, Text (Loopback_Peers.Unused_Port), Listener, Error);

            if Error.Is_Error then
               --  Connect itself reported the refusal
               Managers.Free (Listener);

               Success := Error.Value.Kind = Network.Errors.Refused;
            else
               Success :=
                 Process_Until (Manager, Context, Rejected)
                 and then Context.Rejection.Is_Error
                 and then Context.Rejection.Value.Kind
                          = Network.Errors.Refused;
            end if;
      end case;

      Loopback_Peers.Stop (Peer);

      Success :=
        Success
        and not Context.Misplaced
        and not Loopback_Peers.Has_Failed (Peer);
   end Run_Cycle;

   ------------------
   -- Run_Transfer --
   ------------------

   procedure Run_Transfer
     (Op       : in out Trendy_Test.Operation'Class;
      Scenario : Scenario_Kind;
      Context  : in out Test_Context)
   is
      Before  : constant Natural := Descriptor_Counters.Count;
      Peer    : Loopback_Peers.Peer;
      Manager : Managers.Manager (Capacity => 2);

      Listener : Managers.Connection_Listener_Access :=
        new Recording_Listener'
          (Managers.Connection_Listener with Scenario => Scenario);

      Error    : Network.Errors.Optional_Error;
      Released : Boolean := False;

   begin
      case Scenario is
         when Upload =>
            Loopback_Peers.Start (Peer, Loopback_Peers.Slow_Reader);

         when others =>
            Loopback_Peers.Start
              (Peer,
               Loopback_Peers.Echo_Then_End,
               Expected => 0,
               Reply    => Payload (1 .. Download_Size));
      end case;

      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);

      Managers.Connect
        (Manager, Text (Loopback_Peers.Port (Peer)), Listener, Error);
      Op.Assert (not Error.Is_Error);

      for Attempt in 1 .. 100 loop
         if Scenario = Upload and not Released and Context.Short_Writes > 0
         then
            Loopback_Peers.Release (Peer);
            Released := True;
         end if;

         Managers.Process_Events (Manager, Context, 0.1);

         exit when Context.Counts (Closed) > 0;
      end loop;

      --  The end events were delivered by Process_Events, not by Shutdown
      Op.Assert (Context.Counts (Input_Closed) = 1);
      Op.Assert (Context.Counts (Output_Closed) = 1);
      Op.Assert (Context.Counts (Closed) = 1);

      Managers.Shutdown (Manager, Context);
      Loopback_Peers.Stop (Peer);

      Op.Assert (not Loopback_Peers.Has_Failed (Peer));
      Op.Assert (Context.Counts (Connected) = 1);
      Op.Assert (Context.Counts (Rejected) = 0);
      Op.Assert (Context.Counts (Input_Closed) = 1);
      Op.Assert (Context.Counts (Output_Closed) = 1);
      Op.Assert (Context.Counts (Closed) = 1);
      Op.Assert (not Context.Misplaced);
      Op.Assert (not Context.Input_Error.Is_Error);
      Op.Assert (not Context.Output_Error.Is_Error);
      Op.Assert (not Context.Excess);
      Op.Assert (not Managers.Holds_Listeners (Manager));
      Op.Assert (Descriptor_Counters.Count = Before);

      if Scenario = Upload then
         Ada.Text_IO.Put_Line
           ("short or zero-byte writes:" & Context.Short_Writes'Image);

         Op.Assert (Released);
         Op.Assert (Context.Written = Size);
         Op.Assert (Context.Received_Length = 0);
         Op.Assert (Loopback_Peers.Received (Peer) = Payload);
      else
         Op.Assert (Context.Received_Length = Download_Size);
         Op.Assert (Inbound = Payload (1 .. Download_Size));
      end if;
   end Run_Transfer;

   ------------------------
   -- Test_Large_Payload --
   ------------------------

   procedure Test_Large_Payload (Op : in out Trendy_Test.Operation'Class) is
      Upload_Context   : Test_Context;
      Download_Context : Test_Context;

   begin
      Op.Register (Parallelize => False);

      Run_Transfer (Op, Upload, Upload_Context);

      --  The scenario fails if the kernel took every write at once
      Op.Assert (Upload_Context.Short_Writes > 0);

      Run_Transfer (Op, Download, Download_Context);
   end Test_Large_Payload;

   ------------------
   -- Test_No_Leak --
   ------------------

   procedure Test_No_Leak (Op : in out Trendy_Test.Operation'Class) is
      Initial : constant Natural := Descriptor_Counters.Count;
      Manager : Managers.Manager (Capacity => 2);
      Context : Test_Context;
      Error   : Network.Errors.Optional_Error;
      Success : Boolean;
      Before  : Natural;

   begin
      Op.Register (Parallelize => False);

      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);

      Before := Descriptor_Counters.Count;

      for Cycle in 1 .. 1000 loop
         Run_Cycle (Manager, Cycle_Kind'Val (Cycle mod 3), Success);

         if not Success then
            Ada.Text_IO.Put_Line ("cycle" & Cycle'Image & " failed");
            Op.Assert (False);

            exit;
         end if;
      end loop;

      Op.Assert (not Managers.Holds_Listeners (Manager));
      Op.Assert (Descriptor_Counters.Count = Before);

      Managers.Shutdown (Manager, Context);
      Op.Assert (Descriptor_Counters.Count = Initial);
   end Test_No_Leak;

   ----------
   -- Text --
   ----------

   function Text (Port : GNAT.Sockets.Port_Type) return String is
      Image : constant String := GNAT.Sockets.Port_Type'Image (Port);
   begin
      return "127.0.0.1:" & Image (Image'First + 1 .. Image'Last);
   end Text;

   procedure Test_Server_Recovery (Op : in out Trendy_Test.Operation'Class) is
   begin
      Op.Register (Parallelize => False);
      Server_Scenarios.Recover (Op, Cycles => 1_000, Overloads => 100);
   end Test_Server_Recovery;

end Test_Stress;
