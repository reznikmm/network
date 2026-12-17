--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Ada.Streams;

with GNAT.Sockets;

with Descriptor_Counters;
with Loopback_Peers;
with Network.Connection_Tests;
with Network.Errors;
with Network.Generic_Listeners;
with Network.Generic_Managers;
with Network.Streams;
with Server_Scenarios;

package body Test_Closes is

   use type Ada.Streams.Stream_Element_Array;
   use type Ada.Streams.Stream_Element_Offset;

   type Callback_Kind is
     (None,
      Connected,
      Rejected,
      Can_Read,
      Can_Write,
      Input_Closed,
      Output_Closed,
      Closed);

   type Callback_Counts is array (Callback_Kind) of Natural;

   type Callback_Log is array (1 .. 64) of Callback_Kind;

   Reply : constant Ada.Streams.Stream_Element_Array (1 .. 8) :=
     [11, 12, 13, 14, 15, 16, 17, 18];

   type Scenario_Kind is
     (Close_Output_On_Input_Closed,
      Close_Input_After_Partial_Read,
      Close_Input_And_Idle,
      Close_Output_On_First_Write,
      Close_On_First_Read);

   use type Network.Errors.Optional_Error;

   Failure : constant Network.Errors.Optional_Error :=
     (True, (Network.Errors.Reset, 104));

   Other_Failure : constant Network.Errors.Optional_Error :=
     (True, (Network.Errors.Other, 32));

   type Test_Context is record
      Both, Disconnected_Returned   : Boolean := False;
      Input_Returns, Output_Returns : Natural := 0;
      Inject                        : Boolean := False;
      Input_First                   : Boolean := False;
      Fail_Input                    : Boolean := False;
      Counts                        : Callback_Counts := [others => 0];
      Log                           : Callback_Log := [others => None];
      Log_Length                    : Natural := 0;
      Input_Error                   : Network.Errors.Optional_Error;
      Output_Error                  : Network.Errors.Optional_Error;
      Received                      :
        Ada.Streams.Stream_Element_Array (1 .. 64);
      Received_Length               : Ada.Streams.Stream_Element_Count := 0;
      Done_Once                     : Boolean := False;
      --  The scenario action has been done
      Hold_Reads                    : Boolean := False;
      --  A can read after Close_Input does not read yet
      Flags_Wrong                   : Boolean := False;
      --  Is_Input_Closed or Is_Output_Closed had an unexpected value
      Misplaced                     : Boolean := False;
      --  A callback came after closed, or can read after input closed, or
      --  can write after output closed
   end record;

   package Listeners is new Network.Generic_Listeners (Test_Context);

   package Managers is new Network.Generic_Managers (Listeners);

   type Recording_Listener is new Managers.Connection_Listener with record
      Scenario : Scenario_Kind;
   end record;

   type Stream_Handler is new Listeners.Stream_Listener with record
      Scenario : Scenario_Kind;
   end record;

   procedure Enter (Context : in out Test_Context; Kind : Callback_Kind);
   --  Record a callback

   procedure Read_Some
     (Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context;
      Limit   : Ada.Streams.Stream_Element_Count);
   --  Read at most Limit bytes once and keep them

   procedure Read_Until_Zero
     (Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context);
   --  Read until a read returns zero bytes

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
     (Self : in out Recording_Listener; Context : in out Test_Context);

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

   procedure Process_Until
     (Op      : in out Trendy_Test.Operation'Class;
      Manager : in out Managers.Manager;
      Context : in out Test_Context;
      Kind    : Callback_Kind);
   --  Process events until a Kind callback is called, at most 5 seconds

   procedure Run_Scenario
     (Op       : in out Trendy_Test.Operation'Class;
      Scenario : Scenario_Kind;
      Context  : in out Test_Context);
   --  Connect to an Echo_Then_End peer that sends Reply at once and ends
   --  its output, run the Scenario until closed and check the common rules.
   --  Close_Input_After_Partial_Read uses a Hold_Output peer instead: the
   --  second half of Reply is sent only after Close_Input was called, and
   --  the peer never ends its output before the client does.

   --------------
   -- Can_Read --
   --------------

   overriding
   procedure Can_Read
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context) is
   begin
      Enter (Context, Can_Read);

      case Self.Scenario is
         when Close_Output_On_Input_Closed | Close_Output_On_First_Write =>
            Read_Until_Zero (Stream, Context);

         when Close_Input_And_Idle                                       =>
            --  Neither read nor close
            Context.Done_Once := True;

         when Close_Input_After_Partial_Read                             =>
            if Context.Done_Once then
               if not Context.Hold_Reads then
                  Read_Until_Zero (Stream, Context);
               end if;
            else
               Read_Some (Stream, Context, 2);
               Stream.Close_Input;
               Context.Done_Once := True;

               if Stream.Is_Input_Closed then
                  Context.Flags_Wrong := True;
               end if;
            end if;

         when Close_On_First_Read                                        =>
            if not Context.Done_Once then
               Stream.Close;
               Context.Done_Once := True;

               if not Stream.Is_Input_Closed or not Stream.Is_Output_Closed
               then
                  Context.Flags_Wrong := True;
               end if;
            end if;
      end case;
   end Can_Read;

   ---------------
   -- Can_Write --
   ---------------

   overriding
   procedure Can_Write
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context) is
   begin
      Enter (Context, Can_Write);

      if not Context.Done_Once then
         case Self.Scenario is
            when Close_Output_On_First_Write =>
               Stream.Close_Output;
               Context.Done_Once := True;

               if not Stream.Is_Output_Closed or Stream.Is_Input_Closed then
                  Context.Flags_Wrong := True;
               end if;

            when Close_Input_And_Idle        =>
               Stream.Close_Input;
               Context.Done_Once := True;

               if Stream.Is_Input_Closed then
                  Context.Flags_Wrong := True;
               end if;

            when others                      =>
               null;
         end case;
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
      Listener : out Managers.Stream_Listener_Access) is
   begin
      Listener := new Stream_Handler'(Scenario => Self.Scenario);
      Enter (Context, Connected);
      if Context.Inject then
         Network.Connection_Tests.Queue_End
           (Stream,
            Context.Input_First,
            (if Context.Both
             then (if Context.Input_First then Failure else Other_Failure)
             elsif Context.Input_First = Context.Fail_Input
             then Failure
             else Network.Errors.No_Error));
      end if;
   end Connected;

   overriding
   procedure Disconnected
     (Self : in out Recording_Listener; Context : in out Test_Context)
   is
      pragma Unreferenced (Self);

   begin
      pragma Assert (Context.Counts (Closed) = 1);
      pragma Assert (not Context.Disconnected_Returned);
      Context.Disconnected_Returned := True;
   end Disconnected;

   overriding
   procedure Input_Failed
     (Self    : in out Recording_Listener;
      Error   : Network.Errors.Error;
      Context : in out Test_Context)
   is
      pragma Unreferenced (Self);

   begin
      pragma Assert (not Context.Input_Error.Is_Error);
      pragma Assert (Context.Counts (Input_Closed) = 0);
      Context.Input_Error := (True, Error);
      Context.Input_Returns := Context.Input_Returns + 1;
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
      pragma Assert (Context.Counts (Output_Closed) = 0);
      Context.Output_Error := (True, Error);
      Context.Output_Returns := Context.Output_Returns + 1;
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

      if Context.Log_Length < Context.Log'Last then
         Context.Log_Length := Context.Log_Length + 1;
         Context.Log (Context.Log_Length) := Kind;
      end if;
   end Enter;

   ------------------
   -- Input_Closed --
   ------------------

   overriding
   procedure Input_Closed
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out Test_Context) is
   begin
      Enter (Context, Input_Closed);
      pragma Assert (Context.Input_Returns = Boolean'Pos (Error));
      pragma Assert (Context.Input_Error.Is_Error = Error);

      if Context.Inject then
         if Context.Counts (Output_Closed) = 0 then
            Network.Connection_Tests.Queue_End
              (Stream,
               not Context.Input_First,
               (if Context.Both
                then Other_Failure
                elsif Error
                then Network.Errors.No_Error
                else Failure));
         end if;

         Stream.Close_Input;
         pragma Assert (Context.Input_Error.Is_Error = Error);
         return;
      end if;

      if not Stream.Is_Input_Closed then
         Context.Flags_Wrong := True;
      end if;

      if Self.Scenario = Close_Output_On_Input_Closed
        or Self.Scenario = Close_Input_After_Partial_Read
      then
         Stream.Close_Output;

         if not Stream.Is_Output_Closed then
            Context.Flags_Wrong := True;
         end if;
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
      pragma Assert (Context.Output_Returns = Boolean'Pos (Error));
      pragma Assert (Context.Output_Error.Is_Error = Error);

      if Context.Inject then
         if Context.Counts (Input_Closed) = 0 then
            Network.Connection_Tests.Queue_End
              (Stream,
               not Context.Input_First,
               (if Context.Both
                then Failure
                elsif Error
                then Network.Errors.No_Error
                else Failure));
         end if;

         Stream.Close_Output;
         pragma Assert (Context.Output_Error.Is_Error = Error);
         return;
      end if;

      if not Stream.Is_Output_Closed then
         Context.Flags_Wrong := True;
      end if;
   end Output_Closed;

   -------------------
   -- Process_Until --
   -------------------

   procedure Process_Until
     (Op      : in out Trendy_Test.Operation'Class;
      Manager : in out Managers.Manager;
      Context : in out Test_Context;
      Kind    : Callback_Kind) is
   begin
      for Attempt in 1 .. 50 loop
         Managers.Process_Events (Manager, Context, 0.1);

         exit when Context.Counts (Kind) > 0;
      end loop;

      Op.Assert (Context.Counts (Kind) > 0);
   end Process_Until;

   ---------------------
   -- Read_Some --
   ---------------------

   procedure Read_Some
     (Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context;
      Limit   : Ada.Streams.Stream_Element_Count)
   is
      Buffer : Ada.Streams.Stream_Element_Array (1 .. Limit);
      Last   : Ada.Streams.Stream_Element_Offset;
   begin
      Stream.Read (Buffer, Last);

      for Index in Buffer'First .. Last loop
         Context.Received_Length := Context.Received_Length + 1;
         Context.Received (Context.Received_Length) := Buffer (Index);
      end loop;
   end Read_Some;

   ---------------------
   -- Read_Until_Zero --
   ---------------------

   procedure Read_Until_Zero
     (Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context)
   is
      Buffer : Ada.Streams.Stream_Element_Array (1 .. 3);
      Last   : Ada.Streams.Stream_Element_Offset;
   begin
      loop
         Stream.Read (Buffer, Last);

         exit when Last < Buffer'First;

         for Index in Buffer'First .. Last loop
            Context.Received_Length := Context.Received_Length + 1;
            Context.Received (Context.Received_Length) := Buffer (Index);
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
   end Rejected;

   ------------------
   -- Run_Scenario --
   ------------------

   procedure Run_Scenario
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

      Error : Network.Errors.Optional_Error;
   begin
      if Context.Inject then
         Loopback_Peers.Start (Peer, Loopback_Peers.Sink);
      elsif Scenario = Close_Input_After_Partial_Read then
         Loopback_Peers.Start
           (Peer, Loopback_Peers.Hold_Output, Expected => 0, Reply => Reply);
         Context.Hold_Reads := True;
      else
         Loopback_Peers.Start
           (Peer, Loopback_Peers.Echo_Then_End, Expected => 0, Reply => Reply);
      end if;

      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);

      Managers.Connect
        (Manager, Text (Loopback_Peers.Port (Peer)), Listener, Error);
      Op.Assert (not Error.Is_Error);

      if Scenario = Close_Input_And_Idle then
         Process_Until (Op, Manager, Context, Can_Write);

         --  Without a read nor a close there is no closed
         for Attempt in 1 .. 3 loop
            Managers.Process_Events (Manager, Context, 0.1);
         end loop;

         Op.Assert (Context.Counts (Closed) = 0);
         Op.Assert (Context.Counts (Input_Closed) = 0);
         Op.Assert (Managers.Holds_Listeners (Manager));
         Op.Assert (Context.Counts (Can_Read) > 0);
      elsif Scenario = Close_Input_After_Partial_Read then
         --  The first half arrives and Close_Input is called in can read
         Process_Until (Op, Manager, Context, Can_Read);
         Op.Assert (Context.Done_Once);

         --  The peer has not ended its output and the second half is not
         --  sent yet, so there is no input closed
         for Attempt in 1 .. 3 loop
            Managers.Process_Events (Manager, Context, 0.1);
         end loop;

         Op.Assert (Context.Counts (Input_Closed) = 0);
         Op.Assert (Context.Counts (Closed) = 0);

         --  The second half is sent after Close_Input and must be read
         Loopback_Peers.Release (Peer);
         Context.Hold_Reads := False;
         Process_Until (Op, Manager, Context, Closed);
         Managers.Process_Events (Manager, Context, 0.2);
      else
         Process_Until (Op, Manager, Context, Closed);

         --  Nothing more arrives
         Managers.Process_Events (Manager, Context, 0.2);
      end if;

      Managers.Shutdown (Manager, Context);
      Loopback_Peers.Stop (Peer);

      Op.Assert (not Loopback_Peers.Has_Failed (Peer));
      Op.Assert (Context.Counts (Connected) = 1);
      Op.Assert (Context.Counts (Rejected) = 0);
      Op.Assert (Context.Counts (Input_Closed) = 1);
      Op.Assert (Context.Counts (Output_Closed) = 1);
      Op.Assert (Context.Counts (Closed) = 1);
      Op.Assert (Context.Log (Context.Log_Length) = Closed);
      Op.Assert (not Context.Misplaced);
      Op.Assert (not Context.Flags_Wrong);
      Op.Assert (not Managers.Holds_Listeners (Manager));
      Op.Assert (Descriptor_Counters.Count = Before);
   end Run_Scenario;

   -----------------------
   -- Test_Close --
   -----------------------

   procedure Test_Close (Op : in out Trendy_Test.Operation'Class) is
      Context : Test_Context;
   begin
      Op.Register (Parallelize => False);

      Run_Scenario (Op, Close_On_First_Read, Context);

      Op.Assert (Context.Counts (Can_Read) = 1);
      Op.Assert (Context.Received_Length = 0);
      Op.Assert (not Context.Input_Error.Is_Error);
      Op.Assert (not Context.Output_Error.Is_Error);
   end Test_Close;

   -------------------
   -- Test_Close_Input --
   -------------------

   procedure Test_Close_Input (Op : in out Trendy_Test.Operation'Class) is
      Context : Test_Context;
   begin
      Op.Register (Parallelize => False);

      Run_Scenario (Op, Close_Input_After_Partial_Read, Context);

      --  The first can read, then at least one more after Close_Input
      Op.Assert (Context.Counts (Can_Read) >= 2);
      Op.Assert (Context.Received (1 .. Context.Received_Length) = Reply);
      Op.Assert (not Context.Input_Error.Is_Error);
      Op.Assert (not Context.Output_Error.Is_Error);
   end Test_Close_Input;

   --------------------------------
   -- Test_Close_Input_Abandoned --
   --------------------------------

   procedure Test_Close_Input_Abandoned
     (Op : in out Trendy_Test.Operation'Class)
   is
      Context : Test_Context;
   begin
      Op.Register (Parallelize => False);

      Run_Scenario (Op, Close_Input_And_Idle, Context);

      --  Shutdown delivered the end events and closed
      Op.Assert (Context.Received_Length = 0);
   end Test_Close_Input_Abandoned;

   -----------------------
   -- Test_Close_Output --
   -----------------------

   procedure Test_Close_Output (Op : in out Trendy_Test.Operation'Class) is
      Context : Test_Context;
   begin
      Op.Register (Parallelize => False);

      Run_Scenario (Op, Close_Output_On_First_Write, Context);
      Server_Scenarios.Half_Close (Op);

      Op.Assert (not Context.Output_Error.Is_Error);
      Op.Assert (not Context.Input_Error.Is_Error);
      Op.Assert (Context.Received (1 .. Context.Received_Length) = Reply);
   end Test_Close_Output;

   -------------------
   -- Test_Diagnostic_Orders --
   -------------------

   procedure Test_Diagnostic_Orders (Op : in out Trendy_Test.Operation'Class)
   is
   begin
      Op.Register (Parallelize => False);

      for Input_First in Boolean loop
         for Fail_Input in Boolean loop
            for Both in Boolean loop
               declare
                  Context : Test_Context :=
                    (Inject      => True,
                     Input_First => Input_First,
                     Fail_Input  => Fail_Input,
                     Both        => Both,
                     others      => <>);
               begin
                  Run_Scenario (Op, Close_On_First_Read, Context);
                  Op.Assert (Context.Disconnected_Returned);
                  Op.Assert
                    (Context.Log (2)
                     = (if Input_First then Input_Closed else Output_Closed));
                  Op.Assert
                    (Context.Input_Returns = Boolean'Pos (Both or Fail_Input));
                  Op.Assert
                    (Context.Output_Returns
                     = Boolean'Pos (Both or not Fail_Input));
                  Op.Assert
                    (Context.Input_Error
                     = (if Both or Fail_Input
                        then Failure
                        else Network.Errors.No_Error));
                  Op.Assert
                    (Context.Output_Error
                     = (if Both
                        then Other_Failure
                        elsif Fail_Input
                        then Network.Errors.No_Error
                        else Failure));
               end;
            end loop;
         end loop;
      end loop;
   end Test_Diagnostic_Orders;

   procedure Test_Graceful (Op : in out Trendy_Test.Operation'Class) is
      Context : Test_Context;
   begin
      Op.Register (Parallelize => False);

      Run_Scenario (Op, Close_Output_On_Input_Closed, Context);

      Op.Assert (Context.Received (1 .. Context.Received_Length) = Reply);
      Op.Assert (not Context.Input_Error.Is_Error);
      Op.Assert (not Context.Output_Error.Is_Error);

      declare
         Input_At  : Natural := 0;
         Output_At : Natural := 0;
      begin
         for Index in 1 .. Context.Log_Length loop
            if Context.Log (Index) = Input_Closed then
               Input_At := Index;
            elsif Context.Log (Index) = Output_Closed then
               Output_At := Index;
            end if;
         end loop;

         Op.Assert (Input_At > 0);
         Op.Assert (Output_At > Input_At);
         Op.Assert (Context.Log_Length = Output_At + 1);
      end;
   end Test_Graceful;

   ----------
   -- Text --
   ----------

   function Text (Port : GNAT.Sockets.Port_Type) return String is
      Image : constant String := GNAT.Sockets.Port_Type'Image (Port);
   begin
      return "127.0.0.1:" & Image (Image'First + 1 .. Image'Last);
   end Text;

end Test_Closes;
