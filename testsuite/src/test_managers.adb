--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Ada.Calendar;
with Ada.Finalization;
with Ada.Streams;

with GNAT.Sockets;
with Interfaces.C;

with Descriptor_Counters;
with Loopback_Peers;
with Network.Errors;
with Network.Generic_Listeners;
with Network.Generic_Managers;
with Network.Streams;

package body Test_Managers is

   Finalizations     : Natural := 0;
   Terminal_Releases : Natural := 0;

   Next_Identity, Closed_Identity, Disconnected_Identity : Natural := 0;
   Released_Stream                                       : Natural := 0;

   type Stream_Lifetime is new Ada.Finalization.Limited_Controlled with record
      Identity : Natural := 0;
   end record;

   overriding
   procedure Finalize (Self : in out Stream_Lifetime);

   procedure Finalize (Self : in out Stream_Lifetime) is
   begin
      pragma Assert (Disconnected_Identity = Self.Identity);
      Released_Stream := Self.Identity;
   end Finalize;

   type Lifetime is new Ada.Finalization.Limited_Controlled with record
      Identity          : Natural := 0;
      Terminal_Returned : Boolean := False;
   end record;

   overriding
   procedure Finalize (Self : in out Lifetime);

   procedure Finalize (Self : in out Lifetime) is
   begin
      if Self.Identity /= 0 then
         pragma Assert (Released_Stream = Self.Identity);
      end if;

      Finalizations := Finalizations + 1;
      if Self.Terminal_Returned then
         Terminal_Releases := Terminal_Releases + 1;
      end if;
   end Finalize;

   function Close_Count return Interfaces.C.int
   with Import, Convention => C, External_Name => "close_count";

   procedure Fail_Next (Operation : Interfaces.C.int)
   with Import, Convention => C, External_Name => "fail_next";

   use type Network.Errors.Error_Kind;
   use type Network.Errors.Operating_System_Code;

   type Callback_Kind is
     (None,
      Created,
      Failed,
      Connected,
      Rejected,
      Can_Read,
      Can_Write,
      Input_Closed,
      Output_Closed,
      Closed);

   type Callback_Counts is array (Callback_Kind) of Natural;

   type Factory_Counts is array (1 .. 2) of Natural;

   type Test_Context is record
      Disconnections   : Natural := 0;
      Factories        : Factory_Counts := [others => 0];
      Loopback         : Boolean := False;
      Port             : Natural := 0;
      Closed_At_Create : Natural := 0;
      Owner            : Natural := 0;
      Received         : Ada.Streams.Stream_Element := 0;
      Callbacks        : Natural := 0;
      --  The number of Listener callbacks called
      Counts           : Callback_Counts := [others => 0];
      First            : Callback_Kind := None;
      --  The first callback called
      Depth, Peak      : Natural := 0;
      --  A callback is running now
      Nested           : Boolean := False;
      --  A callback was called while another was running
      Rejection        : Network.Errors.Optional_Error;
      --  The error of the last rejected
      End_Error        : Boolean := False;
      --  An input closed or output closed came with an error
   end record;

   package Listeners is new Network.Generic_Listeners (Test_Context);

   package Managers is new Network.Generic_Managers (Listeners);

   use type Managers.Connection_Listener_Access;

   type Recording_Listener is limited new Managers.Connection_Listener
   with record
      Marker         : Lifetime;
      Close_On_Write : Boolean := False;
      --  On can write, write a few bytes and close the Stream
   end record;

   type Stream_Handler is limited new Listeners.Stream_Listener with record
      Marker         : Stream_Lifetime;
      Close_On_Write : Boolean := False;
      --  On can write, write a few bytes and close the Stream
   end record;
   --  Counts its callbacks in the Context

   Total_Callbacks : Natural := 0;
   --  Every callback of every Recording_Listener, counted apart from the
   --  Context

   procedure Enter (Context : in out Test_Context; Kind : Callback_Kind);
   --  Record the start of a callback

   procedure Leave (Context : in out Test_Context);
   --  Record the end of a callback

   overriding
   procedure Input_Failed
     (Self    : in out Recording_Listener;
      Error   : Network.Errors.Error;
      Context : in out Test_Context)
   is null;

   overriding
   procedure Output_Failed
     (Self    : in out Recording_Listener;
      Error   : Network.Errors.Error;
      Context : in out Test_Context)
   is null;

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

   use type Managers.Server_Listener_Access;
   use type Managers.IPv4_Octets;

   type Recording_Server is limited new Managers.Server_Listener with record
      Marker   : Lifetime;
      Identity : Positive := 1;
   end record;

   overriding
   procedure Accepted
     (Self           : in out Recording_Server;
      Remote_Address : Managers.IPv4_Octets;
      Remote_Port    : Managers.Port_Number;
      Context        : in out Test_Context;
      Listener       : out Managers.Connection_Listener_Access);

   overriding
   procedure Accept_Failed
     (Self    : in out Recording_Server;
      Error   : Network.Errors.Error;
      Context : in out Test_Context);

   procedure Accepted
     (Self           : in out Recording_Server;
      Remote_Address : Managers.IPv4_Octets;
      Remote_Port    : Managers.Port_Number;
      Context        : in out Test_Context;
      Listener       : out Managers.Connection_Listener_Access) is
   begin
      Enter (Context, Created);
      Context.Factories (Self.Identity) :=
        Context.Factories (Self.Identity) + 1;
      Context.Closed_At_Create := Context.Counts (Closed);
      Context.Owner := Self.Identity;
      Context.Loopback := Remote_Address = [127, 0, 0, 1];
      Context.Port := Positive (Remote_Port);
      Listener := new Recording_Listener;
      Leave (Context);
   end Accepted;

   procedure Accept_Failed
     (Self    : in out Recording_Server;
      Error   : Network.Errors.Error;
      Context : in out Test_Context) is
   begin
      Enter (Context, Failed);
      Context.Owner := Self.Identity;
      Context.Rejection := (True, Error);
      Leave (Context);
   end Accept_Failed;

   procedure Process_Until
     (Op      : in out Trendy_Test.Operation'Class;
      Manager : in out Managers.Manager;
      Context : in out Test_Context;
      Kind    : Callback_Kind);
   --  Process events until a Kind callback is called, at most 5 seconds;
   --  after each call the Context counter equals the callbacks called
   --  (AC-11)

   --------------
   -- Can_Read --
   --------------

   overriding
   procedure Can_Read
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context)
   is
      use Ada.Streams;

      Data : Stream_Element_Array (1 .. 1);
      Last : Stream_Element_Offset;
   begin
      Enter (Context, Can_Read);
      Stream.Read (Data, Last);
      if Last = 1 then
         Context.Received := Data (1);
      end if;
      Leave (Context);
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
      Data : constant Ada.Streams.Stream_Element_Array (1 .. 3) := [1, 2, 3];
      Last : Ada.Streams.Stream_Element_Offset;
   begin
      Enter (Context, Can_Write);

      if Self.Close_On_Write then
         Stream.Write (Data, Last);
         Stream.Close;
      end if;

      Leave (Context);
   end Can_Write;

   ------------
   -- Closed --
   ------------

   overriding
   procedure Closed
     (Self : in out Stream_Handler; Context : in out Test_Context) is
   begin
      Enter (Context, Closed);
      Leave (Context);
      Closed_Identity := Self.Marker.Identity;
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
      Next_Identity := Next_Identity + 1;
      Self.Marker.Identity := Next_Identity;
      Listener :=
        new Stream_Handler'
          (Marker         =>
             (Ada.Finalization.Limited_Controlled with Next_Identity),
           Close_On_Write => Self.Close_On_Write);
      Enter (Context, Connected);
      pragma
        Assert (not Stream.Is_Input_Closed and not Stream.Is_Output_Closed);
      Leave (Context);
   end Connected;

   overriding
   procedure Disconnected
     (Self : in out Recording_Listener; Context : in out Test_Context) is
   begin
      pragma Assert (Context.Depth = 0);
      pragma Assert (Closed_Identity = Self.Marker.Identity);
      Disconnected_Identity := Self.Marker.Identity;
      Context.Disconnections := Context.Disconnections + 1;
      Self.Marker.Terminal_Returned := True;
   end Disconnected;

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
      Context.End_Error := Context.End_Error or Error;
      Leave (Context);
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
      Context.End_Error := Context.End_Error or Error;
      Leave (Context);
   end Output_Closed;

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
      Leave (Context);
      Self.Marker.Terminal_Returned := True;
   end Rejected;

   -----------
   -- Enter --
   -----------

   procedure Enter (Context : in out Test_Context; Kind : Callback_Kind) is
   begin
      if Context.Depth > 0 then
         Context.Nested := True;
      end if;

      if Context.First = None then
         Context.First := Kind;
      end if;

      Context.Depth := Context.Depth + 1;
      Context.Peak := Natural'Max (Context.Peak, Context.Depth);
      Context.Callbacks := Context.Callbacks + 1;
      Context.Counts (Kind) := Context.Counts (Kind) + 1;
      Total_Callbacks := Total_Callbacks + 1;
   end Enter;

   -----------
   -- Leave --
   -----------

   procedure Leave (Context : in out Test_Context) is
   begin
      Context.Depth := Context.Depth - 1;
   end Leave;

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
         Op.Assert (Context.Callbacks = Total_Callbacks);

         exit when Context.Counts (Kind) > 0;
      end loop;

      Op.Assert (Context.Counts (Kind) > 0);
   end Process_Until;

   --------------------
   -- Test_Refusal   --
   --------------------

   procedure Test_Refusal (Op : in out Trendy_Test.Operation'Class) is
      Previous : constant Natural := Next_Identity;
      Initial  : constant Natural := Terminal_Releases;

      Manager  : Managers.Manager (1);
      Listener : Managers.Connection_Listener_Access := new Recording_Listener;
      Error    : Network.Errors.Optional_Error;
      Context  : Test_Context;
   begin
      Op.Register (Parallelize => False);
      Total_Callbacks := 0;
      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);
      Managers.Connect
        (Manager, Text (Loopback_Peers.Unused_Port), Listener, Error);
      Op.Assert (not Error.Is_Error and Listener = null);
      Process_Until (Op, Manager, Context, Rejected);
      Op.Assert (Context.First = Rejected and Context.Callbacks = 1);
      Op.Assert
        (Context.Rejection.Is_Error
         and then Context.Rejection.Value.Kind = Network.Errors.Refused
         and then Context.Rejection.Value.Code /= 0);
      Op.Assert (Terminal_Releases = Initial + 1);
      Managers.Shutdown (Manager, Context);
      Op.Assert (Context.Disconnections = 0 and Next_Identity = Previous);
      Op.Assert (Context.Peak = 1 and Context.Depth = 0);
      Op.Assert (Context.Callbacks = 1);
   end Test_Refusal;

   procedure Test_Connected (Op : in out Trendy_Test.Operation'Class) is
      Initial : constant Natural := Terminal_Releases;

      Peer     : Loopback_Peers.Peer;
      Manager  : Managers.Manager (Capacity => 2);
      Listener : Managers.Connection_Listener_Access := new Recording_Listener;
      Context  : Test_Context;
      Error    : Network.Errors.Optional_Error;
   begin
      Op.Register (Parallelize => False);
      Total_Callbacks := 0;

      Loopback_Peers.Start (Peer, Loopback_Peers.Sink);
      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);

      Managers.Connect
        (Manager, Text (Loopback_Peers.Port (Peer)), Listener, Error);
      Op.Assert (not Error.Is_Error);
      Op.Assert (Context.Callbacks = 0 and Listener = null);

      Process_Until (Op, Manager, Context, Can_Write);
      Op.Assert (Context.First = Connected);
      Op.Assert (Context.Counts (Connected) = 1);
      Op.Assert (Context.Counts (Rejected) = 0);

      Managers.Process_Events (Manager, Context, 0.0);
      Op.Assert (Context.Counts (Connected) = 1);
      Op.Assert (Context.Callbacks = Total_Callbacks);
      Managers.Shutdown (Manager, Context);
      Loopback_Peers.Stop (Peer);
      Op.Assert (Context.Counts (Closed) = 1);
      Op.Assert (Terminal_Releases = Initial + 1);
   end Test_Connected;

   -------------------------
   -- Test_Close_In_Write --
   -------------------------

   procedure Test_Close_In_Write (Op : in out Trendy_Test.Operation'Class) is
      Peer    : Loopback_Peers.Peer;
      Manager : Managers.Manager (Capacity => 2);

      Listener : Managers.Connection_Listener_Access :=
        new Recording_Listener'(Close_On_Write => True, others => <>);

      Context : Test_Context;
      Error   : Network.Errors.Optional_Error;
   begin
      Op.Register (Parallelize => False);
      Total_Callbacks := 0;

      Loopback_Peers.Start (Peer, Loopback_Peers.Sink);
      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);

      Managers.Connect
        (Manager, Text (Loopback_Peers.Port (Peer)), Listener, Error);
      Op.Assert (not Error.Is_Error);

      for Attempt in 1 .. 50 loop
         Managers.Process_Events (Manager, Context, 0.1);
         Op.Assert (Context.Callbacks = Total_Callbacks);

         if Context.Counts (Can_Write) > 0 then
            --  The ends and closed come in the same call as can write
            Op.Assert (Context.Counts (Output_Closed) = 1);
            Op.Assert (Context.Counts (Closed) = 1);

            exit;
         end if;
      end loop;

      Op.Assert (Context.Counts (Can_Write) = 1);
      Op.Assert (not Context.Nested);
      Op.Assert (Context.Counts (Input_Closed) = 1);
      Op.Assert (Context.Counts (Output_Closed) = 1);
      Op.Assert (Context.Counts (Closed) = 1);
      Op.Assert (not Managers.Holds_Listeners (Manager));
      Managers.Shutdown (Manager, Context);
      Loopback_Peers.Stop (Peer);
   end Test_Close_In_Write;

   -------------------
   -- Test_Shutdown --
   -------------------

   procedure Test_Shutdown (Op : in out Trendy_Test.Operation'Class) is
      Before  : constant Natural := Descriptor_Counters.Count;
      Initial : constant Natural := Terminal_Releases;

      Peer     : Loopback_Peers.Peer;
      Manager  : Managers.Manager (Capacity => 3);
      Previous : constant Natural := Next_Identity;

      Pending    : Managers.Connection_Listener_Access :=
        new Recording_Listener;
      Connecting : Managers.Connection_Listener_Access :=
        new Recording_Listener;
      Connected  : Managers.Connection_Listener_Access :=
        new Recording_Listener;
      Context    : Test_Context;
      Error      : Network.Errors.Optional_Error;
   begin
      Op.Register (Parallelize => False);
      Total_Callbacks := 0;

      Loopback_Peers.Start (Peer, Loopback_Peers.Sink);
      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);

      Managers.Connect
        (Manager, Text (Loopback_Peers.Port (Peer)), Connected, Error);
      Op.Assert (not Error.Is_Error);
      Process_Until (Op, Manager, Context, Can_Write);

      --  No event processing after this Connect: the connection is still
      --  connecting for the library.
      Managers.Connect
        (Manager, Text (Loopback_Peers.Port (Peer)), Connecting, Error);
      Op.Assert (not Error.Is_Error);

      Managers.Connect
        (Manager, Text (Loopback_Peers.Port (Peer)), Pending, Error);
      Op.Assert (not Error.Is_Error and Pending = null);
      Op.Assert (Connecting = null and Connected = null);
      Context.Counts := [others => 0];
      Managers.Shutdown (Manager, Context);
      Op.Assert (Terminal_Releases = Initial + 3);
      Op.Assert (Context.Counts (Test_Managers.Connected) = 0);
      Op.Assert (not Context.Nested);
      Op.Assert (Context.Peak = 1 and Context.Depth = 0);
      Op.Assert (Next_Identity = Previous + 1);
      Op.Assert (Context.Disconnections = 1);
      Op.Assert (not Managers.Is_Open (Manager));
      Op.Assert (not Managers.Holds_Listeners (Manager));
      Op.Assert (Context.Counts (Rejected) = 2);
      Op.Assert (Context.Rejection.Is_Error);

      if Context.Rejection.Is_Error then
         Op.Assert (Context.Rejection.Value.Kind = Network.Errors.Other);
         Op.Assert (Context.Rejection.Value.Code = 0);
      end if;

      Op.Assert (Context.Counts (Input_Closed) = 1);
      Op.Assert (Context.Counts (Output_Closed) = 1);
      Op.Assert (Context.Counts (Closed) = 1);
      Op.Assert (Context.Counts (Can_Read) = 0);
      Op.Assert (Context.Counts (Can_Write) = 0);
      Op.Assert (not Context.End_Error);

      Loopback_Peers.Stop (Peer);
      Op.Assert (Descriptor_Counters.Count = Before);

      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);
      Op.Assert (Managers.Is_Open (Manager));
      Managers.Shutdown (Manager, Context);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Shutdown;

   ------------------
   -- Test_Timeout --
   ------------------

   procedure Test_Timeout (Op : in out Trendy_Test.Operation'Class) is
      use type Ada.Calendar.Time;

      Manager : Managers.Manager (Capacity => 1);
      Context : Test_Context;
      Error   : Network.Errors.Optional_Error;
      Start   : Ada.Calendar.Time;
      Elapsed : Duration;
   begin
      Op.Register (Parallelize => False);

      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);

      Start := Ada.Calendar.Clock;
      Managers.Process_Events (Manager, Context, 0.0);
      Elapsed := Ada.Calendar.Clock - Start;
      Op.Assert (Elapsed < 0.05);

      Start := Ada.Calendar.Clock;
      Managers.Process_Events (Manager, Context, 0.2);
      Elapsed := Ada.Calendar.Clock - Start;
      Op.Assert (Elapsed >= 0.2);
      Op.Assert (Elapsed < 0.5);
      Op.Assert (Context.Callbacks = 0);
      Managers.Shutdown (Manager, Context);
   end Test_Timeout;

   ---------------------
   -- Test_Initialize --
   ---------------------

   procedure Test_Initialize (Op : in out Trendy_Test.Operation'Class) is
      Server  : Managers.Server_Listener_Access := new Recording_Server;
      Manager : Managers.Manager (Capacity => 2);
      Error   : Network.Errors.Optional_Error;
      Context : Test_Context;
   begin
      Op.Register (Parallelize => False);
      Managers.Free (Server);
      Op.Assert (Server = null);

      Op.Assert (not Managers.Is_Open (Manager));
      Op.Assert (not Managers.Holds_Listeners (Manager));

      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);
      Op.Assert (Managers.Is_Open (Manager));
      Op.Assert (not Managers.Holds_Listeners (Manager));
      Managers.Shutdown (Manager, Context);
   end Test_Initialize;

   --------------------------
   -- Test_Invalid_Address --
   --------------------------

   procedure Test_Invalid_Address (Op : in out Trendy_Test.Operation'Class) is
      Manager  : Managers.Manager (Capacity => 2);
      Listener : Managers.Connection_Listener_Access := new Recording_Listener;
      Original : constant Managers.Connection_Listener_Access := Listener;
      Initial  : constant Natural := Finalizations;

      Error   : Network.Errors.Optional_Error;
      Context : Test_Context;

      procedure Check (Address : String);
      --  Connect to Address gives Invalid_Address with code 0

      -----------
      -- Check --
      -----------

      procedure Check (Address : String) is
      begin
         Managers.Connect (Manager, Address, Listener, Error);
         Op.Assert (Error.Is_Error);
         Op.Assert (Listener = Original and Finalizations = Initial);

         if Error.Is_Error then
            Op.Assert (Error.Value.Kind = Network.Errors.Invalid_Address);
            Op.Assert (Error.Value.Code = 0);
         end if;
      end Check;

   begin
      Op.Register (Parallelize => False);

      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);

      Fail_Next (6);
      Managers.Connect
        (Manager, Text (Loopback_Peers.Unused_Port), Listener, Error);
      Op.Assert (Error.Is_Error and then Error.Value.Code = 9);
      Op.Assert (Interfaces.C."=" (Close_Count, 1));
      Op.Assert (Listener = Original and Finalizations = Initial);
      Op.Assert (not Managers.Holds_Listeners (Manager));

      Check ("localhost:80");
      Check ("300.1.1.1:80");
      Check ("127.0.0.1");
      Check ("127.0.0.1:0");
      Check ("127.0.0.01:80");
      Check (" 127.0.0.1:80");
      Check ("127.0.0.1 :80");

      Op.Assert (not Managers.Holds_Listeners (Manager));
      Managers.Free (Listener);
      Op.Assert (Finalizations = Initial + 1);

      Managers.Process_Events (Manager, Context, 0.0);
      Op.Assert (Context.Callbacks = 0);

      Managers.Shutdown (Manager, Context);
   end Test_Invalid_Address;

   -----------------------
   -- Test_No_Free_Slot --
   -----------------------

   procedure Test_No_Free_Slot (Op : in out Trendy_Test.Operation'Class) is
      Peer    : Loopback_Peers.Peer;
      Manager : Managers.Manager (Capacity => 1);
      First   : Managers.Connection_Listener_Access := new Recording_Listener;
      Second  : Managers.Connection_Listener_Access := new Recording_Listener;
      Error   : Network.Errors.Optional_Error;
      Context : Test_Context;
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start (Peer, Loopback_Peers.Sink);
      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);

      Managers.Connect
        (Manager, Text (Loopback_Peers.Port (Peer)), First, Error);
      Op.Assert (not Error.Is_Error);
      Op.Assert (First = null);
      Op.Assert (Managers.Holds_Listeners (Manager));

      Managers.Connect
        (Manager, Text (Loopback_Peers.Port (Peer)), Second, Error);
      Op.Assert (Error.Is_Error);
      Op.Assert (Second /= null);

      if Error.Is_Error then
         Op.Assert (Error.Value.Kind = Network.Errors.Resources_Exhausted);
         Op.Assert (Error.Value.Code = 0);
      end if;

      Managers.Free (Second);
      Managers.Shutdown (Manager, Context);
      Op.Assert (Context.Counts (Rejected) = 1);
      Loopback_Peers.Stop (Peer);
   end Test_No_Free_Slot;

   ----------
   -- Text --
   ----------

   function Text (Port : GNAT.Sockets.Port_Type) return String is
      Image : constant String := GNAT.Sockets.Port_Type'Image (Port);
   begin
      return "127.0.0.1:" & Image (Image'First + 1 .. Image'Last);
   end Text;

   procedure Test_Listen (Op : in out Trendy_Test.Operation'Class) is
      Before  : constant Natural := Descriptor_Counters.Count;
      Address : constant String := Text (Loopback_Peers.Unused_Port);

      Manager : Managers.Manager (2);
      Context : Test_Context;
      Error   : Network.Errors.Optional_Error;
      Server  : Managers.Server_Listener_Access := new Recording_Server;

      procedure Expect_Error
        (Endpoint : String;
         Kind     : Network.Errors.Error_Kind;
         Code     : Network.Errors.Operating_System_Code;
         Fault    : Interfaces.C.int := 0);

      procedure Expect_Error
        (Endpoint : String;
         Kind     : Network.Errors.Error_Kind;
         Code     : Network.Errors.Operating_System_Code;
         Fault    : Interfaces.C.int := 0)
      is
         Original : constant Managers.Server_Listener_Access := Server;
         Count    : constant Natural := Descriptor_Counters.Count;
      begin
         Fail_Next (Fault);
         Managers.Listen (Manager, Endpoint, Server, Error);
         Op.Assert (Error.Is_Error and then Error.Value.Kind = Kind);
         Op.Assert (Error.Value.Code = Code and Server = Original);
         Op.Assert (Descriptor_Counters.Count = Count);
         Op.Assert (Context.Callbacks = 0);
      end Expect_Error;
   begin
      Op.Register (Parallelize => False);
      Managers.Initialize (Manager, Error);
      for Fault in Interfaces.C.int range 1 .. 3 loop
         Expect_Error (Address, Network.Errors.Resources_Exhausted, 24, Fault);
         Op.Assert (not Managers.Holds_Listeners (Manager));
      end loop;
      Managers.Listen (Manager, Address, Server, Error);
      Op.Assert (not Error.Is_Error and Server = null);
      Op.Assert (Managers.Holds_Listeners (Manager));
      Server := new Recording_Server;
      Expect_Error (Address, Network.Errors.Address_In_Use, 98);
      Managers.Listen
        (Manager, Text (Loopback_Peers.Unused_Port), Server, Error);
      Op.Assert (not Error.Is_Error and Server = null);
      Server := new Recording_Server;
      Expect_Error ("127.0.0.1:0", Network.Errors.Invalid_Address, 0);
      Expect_Error (Address, Network.Errors.Resources_Exhausted, 0);
      Managers.Shutdown (Manager, Context);
      Op.Assert (not Managers.Holds_Listeners (Manager));
      Managers.Initialize (Manager, Error);
      Managers.Listen (Manager, Address, Server, Error);
      Op.Assert (not Error.Is_Error and Server = null);
      Managers.Shutdown (Manager, Context);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Listen;

   procedure Test_Admission (Op : in out Trendy_Test.Operation'Class) is
      use GNAT.Sockets;

      Manager : Managers.Manager (2);
      Context : Test_Context;
      Error   : Network.Errors.Optional_Error;
      Server  : Managers.Server_Listener_Access := new Recording_Server;

      Client : Managers.Connection_Listener_Access :=
        new Recording_Listener'(Close_On_Write => True, others => <>);

      Port             : constant Port_Type := Loopback_Peers.Unused_Port;
      Peer             : Loopback_Peers.Peer;
      Incoming, Excess : Socket_Type;
   begin
      Op.Register (Parallelize => False);
      Managers.Initialize (Manager, Error);
      Managers.Listen (Manager, Text (Port), Server, Error);
      Op.Assert (not Error.Is_Error);
      Loopback_Peers.Start (Peer, Loopback_Peers.Sink);
      Managers.Connect
        (Manager, Text (Loopback_Peers.Port (Peer)), Client, Error);
      Create_Socket (Incoming);
      Connect_Socket (Incoming, (Family_Inet, Loopback_Inet_Addr, Port));
      Managers.Process_Events (Manager, Context, 0.2);
      Op.Assert (Context.Counts (Created) = 1);
      Op.Assert (Context.Closed_At_Create = 1);
      Op.Assert (Context.Counts (Connected) = 2);
      Op.Assert (Context.Counts (Can_Write) = 1);
      Op.Assert (Context.Loopback);
      Op.Assert (Context.Port = Positive (Get_Socket_Name (Incoming).Port));
      Create_Socket (Excess);
      Connect_Socket (Excess, (Family_Inet, Loopback_Inet_Addr, Port));
      Managers.Process_Events (Manager, Context, 0.2);
      Op.Assert (Context.Counts (Created) = 1 and Context.Counts (Failed) = 1);
      Op.Assert (Context.Rejection.Value.Code = 0);
      Op.Assert
        (Context.Rejection.Value.Kind = Network.Errors.Resources_Exhausted);
      Managers.Shutdown (Manager, Context);
      Op.Assert (not Context.Nested and Context.Counts (Closed) = 2);
      Close_Socket (Excess);
      Close_Socket (Incoming);
      Loopback_Peers.Stop (Peer);
   end Test_Admission;

   procedure Test_Mixed_Shutdown (Op : in out Trendy_Test.Operation'Class) is
      Before   : constant Natural := Descriptor_Counters.Count;
      Manager  : Managers.Manager (4);
      Error    : Network.Errors.Optional_Error;
      Peers    : array (Boolean) of Loopback_Peers.Peer;
      Server   : Managers.Server_Listener_Access;
      Client   : Managers.Connection_Listener_Access;
      Context  : Test_Context;
      Released : Natural;
   begin
      Op.Register (Parallelize => False);
      for Server_First in Boolean loop
         Context := (others => <>);
         Released := Finalizations;
         Managers.Initialize (Manager, Error);
         Loopback_Peers.Start (Peers (Server_First), Loopback_Peers.Sink);
         for First in reverse Boolean loop
            if First = Server_First then
               Server := new Recording_Server;
               Managers.Listen
                 (Manager, Text (Loopback_Peers.Unused_Port), Server, Error);
            else
               Client := new Recording_Listener;
               Managers.Connect
                 (Manager,
                  Text (Loopback_Peers.Port (Peers (Server_First))),
                  Client,
                  Error);
            end if;
            Op.Assert (not Error.Is_Error);
         end loop;
         Managers.Process_Events (Manager, Context, 0.2);
         Op.Assert (Context.Counts (Connected) = 1);
         Client := new Recording_Listener;
         Managers.Connect
           (Manager, Text (Loopback_Peers.Unused_Port), Client, Error);
         Op.Assert (not Error.Is_Error);
         Managers.Shutdown (Manager, Context);
         Op.Assert (not Context.Nested and Context.Counts (Closed) = 1);
         Op.Assert (Context.Counts (Rejected) = 1);
         Op.Assert (Context.Counts (Input_Closed) = 1);
         Op.Assert (Context.Counts (Output_Closed) = 1);
         Op.Assert (Finalizations = Released + 3);
         Op.Assert (Context.Depth = 0 and Context.Peak = 1);
         Loopback_Peers.Stop (Peers (Server_First));
         Op.Assert (Descriptor_Counters.Count = Before);
      end loop;
   end Test_Mixed_Shutdown;

   procedure Test_Server_Failures (Op : in out Trendy_Test.Operation'Class) is
      use GNAT.Sockets;
      use Ada.Streams;

      Expected_Failures : Natural := 4;
      Pending           : Socket_Type;
      Last              : Stream_Element_Offset;

      Before   : constant Natural := Descriptor_Counters.Count;
      Manager  : Managers.Manager (6);
      Error    : Network.Errors.Optional_Error;
      Server   : Managers.Server_Listener_Access;
      Context  : Test_Context;
      Ports    : array (1 .. 2) of Port_Type;
      Clients  : array (1 .. 4) of Socket_Type;
      Baseline : Natural;
   begin
      Op.Register (Parallelize => False);
      Managers.Initialize (Manager, Error);
      for Index in Ports'Range loop
         Ports (Index) := Loopback_Peers.Unused_Port;
         Server := new Recording_Server'(Identity => Index, others => <>);
         Managers.Listen (Manager, Text (Ports (Index)), Server, Error);
         Op.Assert (not Error.Is_Error);
      end loop;
      Baseline := Descriptor_Counters.Count;
      Create_Socket (Clients (1));
      Connect_Socket
        (Clients (1), (Family_Inet, Loopback_Inet_Addr, Ports (2)));
      for Attempt in 1 .. 2 loop
         Fail_Next (5);
         Managers.Process_Events (Manager, Context, 0.1);
         Op.Assert (Context.Counts (Failed) = Attempt);
         Op.Assert (Context.Owner = 2 and Context.Rejection.Value.Code = 9);
         Op.Assert (Context.Counts (Created) = 0);
      end loop;
      Fail_Next (4);
      Managers.Process_Events (Manager, Context, 0.1);
      Op.Assert (Context.Counts (Failed) = 3 and Context.Owner = 2);
      Op.Assert (Context.Rejection.Value.Code = 24);
      Op.Assert (Context.Counts (Created) = 0);
      Fail_Next (6);
      Managers.Process_Events (Manager, Context, 0.1);
      Op.Assert (Context.Counts (Failed) = 4 and Context.Owner = 2);
      Op.Assert (Context.Rejection.Value.Code = 9);
      Op.Assert (Interfaces.C."=" (Close_Count, 1));
      Op.Assert (Descriptor_Counters.Count = Baseline + 1);
      Close_Socket (Clients (1));

      for Index in Clients'Range loop
         Create_Socket (Clients (Index));
         Connect_Socket
           (Clients (Index),
            (Family_Inet, Loopback_Inet_Addr, Ports (1 + Index mod 2)));
      end loop;
      for Round in 1 .. 2 loop
         Managers.Process_Events (Manager, Context, 0.1);
         Op.Assert (Context.Counts (Created) = 2 * Round);
         Op.Assert (Context.Factories = [Round, Round]);
         Op.Assert (Context.Counts (Connected) = 2 * Round);
      end loop;

      Create_Socket (Pending);
      Connect_Socket (Pending, (Family_Inet, Loopback_Inet_Addr, Ports (1)));
      for Value in Stream_Element range 1 .. 2 loop
         Send_Socket (Clients (1), [1 => Value], Last);
         Op.Assert (Last = 1);
         Fail_Next (5);
         Managers.Process_Events (Manager, Context, 0.1);
         Expected_Failures := Expected_Failures + 1;
         Op.Assert (Context.Counts (Failed) = Expected_Failures);
         Op.Assert (Context.Owner = 1 and Context.Rejection.Value.Code = 9);
         Op.Assert (Context.Received = Value);
      end loop;
      Close_Socket (Pending);
      Managers.Shutdown (Manager, Context);
      Op.Assert (not Context.Nested and Context.Counts (Closed) = 4);
      for Client of Clients loop
         Close_Socket (Client);
      end loop;
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Server_Failures;

end Test_Managers;
