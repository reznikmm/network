--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

--  A Listener that sends one request, half-closes its output and collects
--  the reply until the peer ends its output. Callbacks have Global => null,
--  so they cannot print: they leave the reply and the outcome in the
--  Context, and the main program prints them after each Process_Events.

with Ada.Streams;

with Network.Errors;
with Network.Generic_Listeners;
with Network.Generic_Managers;
with Network.Streams;

package Simple_Clients
  with SPARK_Mode
is
   pragma Elaborate_Body;

   use type Ada.Streams.Stream_Element_Offset;

   Request_Capacity : constant Ada.Streams.Stream_Element_Count := 1_024;

   Reply_Capacity : constant Ada.Streams.Stream_Element_Count := 4_096;

   subtype Request_Count is
     Ada.Streams.Stream_Element_Count range 0 .. Request_Capacity;

   subtype Reply_Count is
     Ada.Streams.Stream_Element_Count range 0 .. Reply_Capacity;

   type Client_Context is record
      Request        :
        Ada.Streams.Stream_Element_Array (1 .. Request_Capacity) :=
          [others => 0];
      Request_Length : Request_Count := 0;
      --  The bytes to send: Request (1 .. Request_Length)
      Sent           : Request_Count := 0;
      --  The number of Request bytes the kernel has accepted
      Reply          :
        Ada.Streams.Stream_Element_Array (1 .. Reply_Capacity) :=
          [others => 0];
      Reply_Length   : Reply_Count := 0;
      --  The bytes received and not yet printed: Reply (1 .. Reply_Length)
      Reply_Lost     : Boolean := False;
      --  A received byte did not fit into Reply
      Connected      : Boolean := False;
      Error          : Network.Errors.Optional_Error;
      --  The first failure reported by the Manager
      Done           : Boolean := False;
      --  Rejected or Closed has been delivered
   end record;

   package Listeners is new Network.Generic_Listeners (Client_Context);

   package Managers is new Network.Generic_Managers (Listeners);

   type Simple_Listener is new Managers.Connection_Listener with null record;

   type Stream_Handler is new Listeners.Stream_Listener with null record;

   overriding
   procedure Input_Failed
     (Self    : in out Simple_Listener;
      Error   : Network.Errors.Error;
      Context : in out Client_Context);

   overriding
   procedure Output_Failed
     (Self    : in out Simple_Listener;
      Error   : Network.Errors.Error;
      Context : in out Client_Context);

   overriding
   procedure Disconnected
     (Self : in out Simple_Listener; Context : in out Client_Context)
   is null;

   overriding
   procedure Connected
     (Self     : in out Simple_Listener;
      Stream   : in out Network.Streams.Stream'Class;
      Context  : in out Client_Context;
      Listener : out Managers.Stream_Listener_Access);

   overriding
   procedure Rejected
     (Self    : in out Simple_Listener;
      Error   : Network.Errors.Error;
      Context : in out Client_Context);

   overriding
   procedure Can_Read
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Client_Context);

   overriding
   procedure Can_Write
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Client_Context);

   overriding
   procedure Input_Closed
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out Client_Context);

   overriding
   procedure Output_Closed
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out Client_Context);

   overriding
   procedure Closed
     (Self : in out Stream_Handler; Context : in out Client_Context);

end Simple_Clients;
