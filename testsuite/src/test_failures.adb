--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Ada.Streams;

with GNAT.Sockets;

with Descriptor_Counters;
with Loopback_Peers;
with Network.Errors;
with Network.Generic_Listeners;
with Network.Generic_Managers;
with Network.Streams;

package body Test_Failures is

   use type Network.Errors.Optional_Error;
   use type Network.Errors.Error_Kind;
   use type Network.Errors.Operating_System_Code;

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

   type Test_Context is record
      Connection_Identity, Stream_Identity : Natural := 0;
      Disconnections                       : Natural := 0;
      Counts                               : Callback_Counts := [others => 0];
      Last                                 : Callback_Kind := None;
      --  The last callback called
      Rejection                            : Network.Errors.Optional_Error;
      --  The error of rejected
      Input_Error                          : Network.Errors.Optional_Error;
      --  The error of input closed
      Output_Error                         : Network.Errors.Optional_Error;
      --  The error of output closed
      Misplaced                            : Boolean := False;
      --  A callback came after the terminal event, or can read came after
      --  input closed, or can write came after output closed
   end record;

   package Listeners is new Network.Generic_Listeners (Test_Context);

   package Managers is new Network.Generic_Managers (Listeners);

   use type Managers.Connection_Listener_Access;

   Next_Identity : Natural := 0;

   type Recording_Listener is new Managers.Connection_Listener with record
      Identity : Natural := 0;
      Writes   : Boolean := False;
      --  Write a byte on every can write
   end record;

   type Stream_Handler is new Listeners.Stream_Listener with record
      Identity : Natural := 0;
      Writes   : Boolean := False;
      --  Write a byte on every can write
   end record;
   --  Counts its callbacks in the Context

   procedure Enter (Context : in out Test_Context; Kind : Callback_Kind);
   --  Record a callback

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

   procedure Process_Until_Connected
     (Op      : in out Trendy_Test.Operation'Class;
      Manager : in out Managers.Manager;
      Context : in out Test_Context);
   --  Process events until Connected or Rejected is called, at most 5
   --  seconds

   procedure Run_Reset
     (Op : in out Trendy_Test.Operation'Class; Writes : Boolean);
   --  A peer reset, with a Listener that writes on every can write or not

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
      pragma
        Assert
          (not Context.Input_Error.Is_Error
             and not Context.Output_Error.Is_Error);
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
      pragma
        Assert
          (not Context.Input_Error.Is_Error
             and not Context.Output_Error.Is_Error);

      if Self.Writes and not Stream.Is_Output_Closed then
         Stream.Write ([1 .. 16 => 42], Last);
      end if;
   end Can_Write;

   ------------
   -- Closed --
   ------------

   overriding
   procedure Closed
     (Self : in out Stream_Handler; Context : in out Test_Context) is
   begin
      Context.Stream_Identity := Self.Identity;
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
      Next_Identity := Next_Identity + 2;
      Self.Identity := Next_Identity - 1;
      Context.Connection_Identity := Self.Identity;
      Listener :=
        new Stream_Handler'(Identity => Next_Identity, Writes => Self.Writes);
      Enter (Context, Connected);
      pragma
        Assert
          (not Context.Input_Error.Is_Error
             and not Context.Output_Error.Is_Error);
   end Connected;

   overriding
   procedure Disconnected
     (Self : in out Recording_Listener; Context : in out Test_Context) is
   begin
      pragma Assert (Context.Last = Closed);
      pragma Assert (Self.Identity = Context.Connection_Identity);
      pragma Assert (Self.Identity + 1 = Context.Stream_Identity);
      Context.Disconnections := Context.Disconnections + 1;
   end Disconnected;

   overriding
   procedure Input_Failed
     (Self    : in out Recording_Listener;
      Error   : Network.Errors.Error;
      Context : in out Test_Context) is
   begin
      pragma Assert (Self.Identity = Context.Connection_Identity);
      pragma Assert (not Context.Input_Error.Is_Error);
      Context.Input_Error := (True, Error);
   end Input_Failed;

   overriding
   procedure Output_Failed
     (Self    : in out Recording_Listener;
      Error   : Network.Errors.Error;
      Context : in out Test_Context) is
   begin
      pragma Assert (Self.Identity = Context.Connection_Identity);
      pragma Assert (not Context.Output_Error.Is_Error);
      Context.Output_Error := (True, Error);
   end Output_Failed;

   -----------
   -- Enter --
   -----------

   procedure Enter (Context : in out Test_Context; Kind : Callback_Kind) is
   begin
      if Context.Last in Rejected | Closed
        or (Kind = Can_Read and Context.Counts (Input_Closed) > 0)
        or (Kind = Can_Write and Context.Counts (Output_Closed) > 0)
      then
         Context.Misplaced := True;
      end if;

      Context.Last := Kind;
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
      Context : in out Test_Context) is
   begin
      Enter (Context, Input_Closed);
      pragma Assert (Context.Input_Error.Is_Error = Error);
   end Input_Closed;

   -------------------
   -- Output_Closed --
   -------------------

   overriding
   procedure Output_Closed
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out Test_Context) is
   begin
      Enter (Context, Output_Closed);
      pragma Assert (Context.Output_Error.Is_Error = Error);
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

   -----------------------------
   -- Process_Until_Connected --
   -----------------------------

   procedure Process_Until_Connected
     (Op      : in out Trendy_Test.Operation'Class;
      Manager : in out Managers.Manager;
      Context : in out Test_Context) is
   begin
      for Attempt in 1 .. 50 loop
         Managers.Process_Events (Manager, Context, 0.1);

         exit when Context.Counts (Connected) + Context.Counts (Rejected) > 0;
      end loop;

      Op.Assert (Context.Counts (Connected) + Context.Counts (Rejected) > 0);
   end Process_Until_Connected;

   --------------
   -- Rejected --
   --------------

   overriding
   procedure Rejected
     (Self    : in out Recording_Listener;
      Error   : Network.Errors.Error;
      Context : in out Test_Context) is
   begin
      Enter (Context, Rejected);
      Context.Rejection := (Is_Error => True, Value => Error);
   end Rejected;

   ------------------
   -- Test_Refused --
   ------------------

   procedure Test_Refused (Op : in out Trendy_Test.Operation'Class) is
      Before   : constant Natural := Descriptor_Counters.Count;
      Manager  : Managers.Manager (Capacity => 2);
      Listener : Managers.Connection_Listener_Access := new Recording_Listener;
      Context  : Test_Context;
      Error    : Network.Errors.Optional_Error;
   begin
      Op.Register (Parallelize => False);

      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);

      Managers.Connect
        (Manager, Text (Loopback_Peers.Unused_Port), Listener, Error);

      if Error.Is_Error then
         --  Connect itself reported the refusal
         Op.Assert (Error.Value.Kind = Network.Errors.Refused);
         Op.Assert (Error.Value.Code /= 0);
         Op.Assert (Listener /= null);
         Op.Assert (not Managers.Holds_Listeners (Manager));

         Managers.Free (Listener);
         Managers.Process_Events (Manager, Context, 0.1);
         Op.Assert (Context.Counts = [Callback_Kind => 0]);
      else
         Op.Assert (Listener = null);
         Op.Assert (Managers.Holds_Listeners (Manager));

         Process_Until_Connected (Op, Manager, Context);
         Op.Assert (Context.Counts (Rejected) = 1);
         Op.Assert (Context.Counts (Connected) = 0);
         Op.Assert (Context.Rejection.Is_Error);

         if Context.Rejection.Is_Error then
            Op.Assert (Context.Rejection.Value.Kind = Network.Errors.Refused);
            Op.Assert (Context.Rejection.Value.Code /= 0);
         end if;

         Op.Assert (not Managers.Holds_Listeners (Manager));

         --  Nothing more arrives
         Managers.Process_Events (Manager, Context, 0.2);
         Op.Assert (Context.Counts (Rejected) = 1);
         Op.Assert (Context.Counts (Connected) = 0);
         Op.Assert (Context.Counts (Closed) = 0);
         Op.Assert (Context.Counts (Input_Closed) = 0);
         Op.Assert (Context.Counts (Output_Closed) = 0);
         Op.Assert (Context.Counts (Can_Read) = 0);
         Op.Assert (Context.Counts (Can_Write) = 0);
         Op.Assert (not Context.Misplaced);
      end if;

      Managers.Shutdown (Manager, Context);
      Op.Assert (not Managers.Holds_Listeners (Manager));
      Op.Assert (Context.Counts (Closed) = 0);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Refused;

   ---------------
   -- Run_Reset --
   ---------------

   procedure Run_Reset
     (Op : in out Trendy_Test.Operation'Class; Writes : Boolean)
   is
      Before  : constant Natural := Descriptor_Counters.Count;
      Peer    : Loopback_Peers.Peer;
      Manager : Managers.Manager (Capacity => 2);

      Listener : Managers.Connection_Listener_Access :=
        new Recording_Listener'
          (Managers.Connection_Listener with Writes => Writes, others => <>);

      Context : Test_Context;
      Error   : Network.Errors.Optional_Error;
      Open    : Natural;

   begin
      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);

      Open := Descriptor_Counters.Count;

      Loopback_Peers.Start (Peer, Loopback_Peers.Reset);

      Managers.Connect
        (Manager, Text (Loopback_Peers.Port (Peer)), Listener, Error);
      Op.Assert (not Error.Is_Error);

      Process_Until (Op, Manager, Context, Can_Write);
      Op.Assert (Context.Counts (Connected) = 1);
      Op.Assert (Context.Counts (Closed) = 0);

      Loopback_Peers.Release (Peer);
      Process_Until (Op, Manager, Context, Closed);

      --  The connection descriptor is closed with the closed event, before
      --  Shutdown; once the peer has closed its own sockets, only the
      --  Manager descriptors are open

      Loopback_Peers.Wait (Peer);
      Op.Assert (Descriptor_Counters.Count = Open);

      --  Nothing more arrives
      Managers.Process_Events (Manager, Context, 0.2);

      Op.Assert (Context.Counts (Connected) = 1);
      Op.Assert (Context.Counts (Rejected) = 0);
      Op.Assert (Context.Counts (Input_Closed) = 1);
      Op.Assert (Context.Counts (Output_Closed) = 1);
      Op.Assert (Context.Counts (Closed) = 1);
      Op.Assert (Context.Last = Closed);
      Op.Assert (not Context.Misplaced);

      Op.Assert (Context.Input_Error.Is_Error);

      if Context.Input_Error.Is_Error then
         Op.Assert (Context.Input_Error.Value.Kind = Network.Errors.Reset);
         Op.Assert (Context.Input_Error.Value.Code /= 0);
      end if;

      Op.Assert (Context.Output_Error.Is_Error);
      Op.Assert (Context.Output_Error = Context.Input_Error);

      if Context.Output_Error.Is_Error then
         Op.Assert (Context.Output_Error.Value.Kind = Network.Errors.Reset);
         Op.Assert (Context.Output_Error.Value.Code /= 0);
      end if;

      Op.Assert (not Managers.Holds_Listeners (Manager));

      --  Connect chooses the first free slot again.
      declare
         Healthy : Loopback_Peers.Peer;
         Fresh   : Test_Context;

         Saved : constant Network.Errors.Optional_Error := Context.Input_Error;
      begin
         Loopback_Peers.Start (Healthy, Loopback_Peers.Sink);
         Listener := new Recording_Listener;
         Managers.Connect
           (Manager, Text (Loopback_Peers.Port (Healthy)), Listener, Error);
         Op.Assert (not Error.Is_Error and Listener = null);
         Process_Until (Op, Manager, Fresh, Can_Write);
         Managers.Shutdown (Manager, Fresh);
         Op.Assert (Fresh.Counts (Closed) = 1);
         Op.Assert (Fresh.Disconnections = 1 and Context.Disconnections = 1);
         Op.Assert (Context.Connection_Identity /= Fresh.Connection_Identity);
         Op.Assert (Context.Stream_Identity /= Fresh.Stream_Identity);
         Op.Assert
           (Context.Input_Error = Saved and Context.Output_Error = Saved);
         Op.Assert (not Fresh.Input_Error.Is_Error);
         Op.Assert (not Fresh.Output_Error.Is_Error);
         Loopback_Peers.Stop (Healthy);
      end;
      Loopback_Peers.Stop (Peer);
      Op.Assert (Context.Counts (Closed) = 1);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Run_Reset;

   ----------------
   -- Test_Reset --
   ----------------

   procedure Test_Reset (Op : in out Trendy_Test.Operation'Class) is
   begin
      Op.Register (Parallelize => False);

      Run_Reset (Op, Writes => False);
   end Test_Reset;

   ------------------------
   -- Test_Reset_On_Write --
   ------------------------

   procedure Test_Reset_On_Write (Op : in out Trendy_Test.Operation'Class) is
   begin
      Op.Register (Parallelize => False);

      Run_Reset (Op, Writes => True);
   end Test_Reset_On_Write;

   ----------
   -- Text --
   ----------

   function Text (Port : GNAT.Sockets.Port_Type) return String is
      Image : constant String := GNAT.Sockets.Port_Type'Image (Port);
   begin
      return "127.0.0.1:" & Image (Image'First + 1 .. Image'Last);
   end Text;

end Test_Failures;
