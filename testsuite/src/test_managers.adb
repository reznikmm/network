--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with GNAT.Sockets;

with Loopback_Peers;
with Network.Errors;
with Network.Generic_Managers;
with Network.Streams;

package body Test_Managers is

   use type Network.Errors.Error_Kind;
   use type Network.Errors.Operating_System_Code;

   type Test_Context is record
      Callbacks : Natural := 0;
      --  The number of Listener callbacks called
   end record;

   package Managers is new Network.Generic_Managers (Test_Context);

   use type Managers.Listener_Access;

   type Recording_Listener is new Managers.Listener with null record;
   --  Counts its callbacks in the Context

   overriding
   procedure Connected
     (Self    : in out Recording_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context);

   overriding
   procedure Rejected
     (Self    : in out Recording_Listener;
      Error   : Network.Errors.Error;
      Context : in out Test_Context);

   overriding
   procedure Can_Read
     (Self    : in out Recording_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context);

   overriding
   procedure Can_Write
     (Self    : in out Recording_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context);

   overriding
   procedure Input_Closed
     (Self    : in out Recording_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Network.Errors.Optional_Error;
      Context : in out Test_Context);

   overriding
   procedure Output_Closed
     (Self    : in out Recording_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Network.Errors.Optional_Error;
      Context : in out Test_Context);

   overriding
   procedure Closed
     (Self : in out Recording_Listener; Context : in out Test_Context);

   function Text (Port : GNAT.Sockets.Port_Type) return String;
   --  "127.0.0.1:Port"

   --------------
   -- Can_Read --
   --------------

   overriding
   procedure Can_Read
     (Self    : in out Recording_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context) is
   begin
      Context.Callbacks := Context.Callbacks + 1;
   end Can_Read;

   ---------------
   -- Can_Write --
   ---------------

   overriding
   procedure Can_Write
     (Self    : in out Recording_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context) is
   begin
      Context.Callbacks := Context.Callbacks + 1;
   end Can_Write;

   ------------
   -- Closed --
   ------------

   overriding
   procedure Closed
     (Self : in out Recording_Listener; Context : in out Test_Context) is
   begin
      Context.Callbacks := Context.Callbacks + 1;
   end Closed;

   ---------------
   -- Connected --
   ---------------

   overriding
   procedure Connected
     (Self    : in out Recording_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Test_Context) is
   begin
      Context.Callbacks := Context.Callbacks + 1;
   end Connected;

   ------------------
   -- Input_Closed --
   ------------------

   overriding
   procedure Input_Closed
     (Self    : in out Recording_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Network.Errors.Optional_Error;
      Context : in out Test_Context) is
   begin
      Context.Callbacks := Context.Callbacks + 1;
   end Input_Closed;

   -------------------
   -- Output_Closed --
   -------------------

   overriding
   procedure Output_Closed
     (Self    : in out Recording_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Network.Errors.Optional_Error;
      Context : in out Test_Context) is
   begin
      Context.Callbacks := Context.Callbacks + 1;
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
      Context.Callbacks := Context.Callbacks + 1;
   end Rejected;

   ---------------------
   -- Test_Initialize --
   ---------------------

   procedure Test_Initialize (Op : in out Trendy_Test.Operation'Class) is
      Manager : Managers.Manager (Capacity => 2);
      Error   : Network.Errors.Optional_Error;
   begin
      Op.Register (Parallelize => False);

      Op.Assert (not Managers.Is_Open (Manager));
      Op.Assert (not Managers.Holds_Listeners (Manager));

      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);
      Op.Assert (Managers.Is_Open (Manager));
      Op.Assert (not Managers.Holds_Listeners (Manager));
   end Test_Initialize;

   --------------------------
   -- Test_Invalid_Address --
   --------------------------

   procedure Test_Invalid_Address (Op : in out Trendy_Test.Operation'Class) is
      Manager  : Managers.Manager (Capacity => 2);
      Listener : Managers.Listener_Access := new Recording_Listener;
      Error    : Network.Errors.Optional_Error;

      procedure Check (Address : String);
      --  Connect to Address gives Invalid_Address with code 0

      -----------
      -- Check --
      -----------

      procedure Check (Address : String) is
      begin
         Managers.Connect (Manager, Address, Listener, Error);
         Op.Assert (Error.Is_Error);
         Op.Assert (Listener /= null);

         if Error.Is_Error then
            Op.Assert (Error.Value.Kind = Network.Errors.Invalid_Address);
            Op.Assert (Error.Value.Code = 0);
         end if;
      end Check;

   begin
      Op.Register (Parallelize => False);

      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);

      Check ("localhost:80");
      Check ("300.1.1.1:80");
      Check ("127.0.0.1");
      Check ("127.0.0.1:0");
      Check ("127.0.0.01:80");
      Check (" 127.0.0.1:80");
      Check ("127.0.0.1 :80");

      Op.Assert (not Managers.Holds_Listeners (Manager));
      Managers.Free (Listener);
   end Test_Invalid_Address;

   -----------------------
   -- Test_No_Free_Slot --
   -----------------------

   procedure Test_No_Free_Slot (Op : in out Trendy_Test.Operation'Class) is
      Peer    : Loopback_Peers.Peer;
      Manager : Managers.Manager (Capacity => 1);
      First   : Managers.Listener_Access := new Recording_Listener;
      Second  : Managers.Listener_Access := new Recording_Listener;
      Error   : Network.Errors.Optional_Error;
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

end Test_Managers;
