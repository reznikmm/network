--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Network.Errors;
with Network.Streams;

package body Example_Clients
  with SPARK_Mode
is

   use type Managers.Connection_Listener_Access;

   type Echo_Listener is new Managers.Connection_Listener with null record;

   type Stream_Handler is new Listeners.Stream_Listener with record
      Sent       :
        Ada.Streams.Stream_Element_Count range 0 .. Payload_Length := 0;
      --  The number of Payload bytes the kernel has accepted
      Peer_Ended : Boolean := False;
   end record;

   procedure Record_Event
     (Context : in out Counter_Context; Kind : Event_Kind);

   overriding
   procedure Input_Failed
     (Self    : in out Echo_Listener;
      Error   : Network.Errors.Error;
      Context : in out Counter_Context)
   is null;

   overriding
   procedure Output_Failed
     (Self    : in out Echo_Listener;
      Error   : Network.Errors.Error;
      Context : in out Counter_Context)
   is null;

   overriding
   procedure Disconnected
     (Self : in out Echo_Listener; Context : in out Counter_Context)
   is null;

   overriding
   procedure Connected
     (Self     : in out Echo_Listener;
      Stream   : in out Network.Streams.Stream'Class;
      Context  : in out Counter_Context;
      Listener : out Managers.Stream_Listener_Access);

   overriding
   procedure Rejected
     (Self    : in out Echo_Listener;
      Error   : Network.Errors.Error;
      Context : in out Counter_Context);

   overriding
   procedure Can_Read
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Counter_Context);

   overriding
   procedure Can_Write
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Counter_Context);

   overriding
   procedure Input_Closed
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out Counter_Context);

   overriding
   procedure Output_Closed
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out Counter_Context);

   overriding
   procedure Closed
     (Self : in out Stream_Handler; Context : in out Counter_Context);

   ------------------
   -- Record_Event --
   ------------------

   procedure Record_Event (Context : in out Counter_Context; Kind : Event_Kind)
   is
   begin
      if Context.Counts (Kind) < Natural'Last then
         Context.Counts (Kind) := Context.Counts (Kind) + 1;
      end if;

      if not Context.Seen_Any or else Context.Last_Event /= Kind then
         if Context.Log_Length < Log_Capacity then
            Context.Log_Length := Context.Log_Length + 1;
            Context.Log (Context.Log_Length) := Kind;
         else
            Context.Log_Dropped := True;
         end if;
      end if;

      Context.Seen_Any := True;
      Context.Last_Event := Kind;
   end Record_Event;

   ---------------
   -- Connected --
   ---------------

   overriding
   procedure Connected
     (Self     : in out Echo_Listener;
      Stream   : in out Network.Streams.Stream'Class;
      Context  : in out Counter_Context;
      Listener : out Managers.Stream_Listener_Access)
   is
      pragma Unreferenced (Self, Stream);

   begin
      Listener := new Stream_Handler;
      Record_Event (Context, Connected);
   end Connected;

   --------------
   -- Rejected --
   --------------

   overriding
   procedure Rejected
     (Self    : in out Echo_Listener;
      Error   : Network.Errors.Error;
      Context : in out Counter_Context)
   is
      pragma Unreferenced (Self, Error);

   begin
      Record_Event (Context, Rejected);
   end Rejected;

   --------------
   -- Can_Read --
   --------------

   overriding
   procedure Can_Read
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Counter_Context)
   is
      Buffer : Ada.Streams.Stream_Element_Array (1 .. 256) := [others => 0];
      Last   : Ada.Streams.Stream_Element_Offset;

      pragma Unreferenced (Self);
   begin
      Record_Event (Context, Can_Read);

      loop
         pragma Loop_Invariant (not Stream.Is_Input_Closed);

         Stream.Read (Buffer, Last);

         exit when Last < Buffer'First;

         for Index in Buffer'First .. Last loop
            if Context.Reply_Length < Reply_Capacity then
               Context.Reply_Length := Context.Reply_Length + 1;
               Context.Reply (Context.Reply_Length) := Buffer (Index);
            else
               Context.Reply_Lost := True;
            end if;
         end loop;
      end loop;
   end Can_Read;

   ---------------
   -- Can_Write --
   ---------------

   overriding
   procedure Can_Write
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Counter_Context)
   is
      Last : Ada.Streams.Stream_Element_Offset;
   begin
      Record_Event (Context, Can_Write);

      if Self.Sent < Payload_Length then
         Stream.Write (Payload (Self.Sent + 1 .. Payload_Length), Last);

         if Last > Self.Sent then
            Self.Sent := Last;
         end if;
      end if;

      if Self.Peer_Ended and then Self.Sent = Payload_Length then
         Stream.Close_Output;
      end if;
   end Can_Write;

   ------------------
   -- Input_Closed --
   ------------------

   overriding
   procedure Input_Closed
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out Counter_Context)
   is
      pragma Unreferenced (Error);

   begin
      Record_Event (Context, Input_Closed);
      Self.Peer_Ended := True;

      if Self.Sent = Payload_Length then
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
      Context : in out Counter_Context)
   is
      pragma Unreferenced (Self, Stream, Error);

   begin
      Record_Event (Context, Output_Closed);
   end Output_Closed;

   ------------
   -- Closed --
   ------------

   overriding
   procedure Closed
     (Self : in out Stream_Handler; Context : in out Counter_Context)
   is
      pragma Unreferenced (Self);

   begin
      Record_Event (Context, Closed);
   end Closed;

   ---------
   -- Run --
   ---------

   procedure Run
     (Manager : in out Managers.Manager;
      Context : in out Counter_Context;
      Address : String)
   is
      Listener : Managers.Connection_Listener_Access := new Echo_Listener;
      Error    : Network.Errors.Optional_Error;
   begin
      Managers.Initialize (Manager, Error);

      if Error.Is_Error then
         Managers.Free (Listener);

         return;
      end if;

      Managers.Connect (Manager, Address, Listener, Error);

      if Error.Is_Error then
         Managers.Free (Listener);
      else
         for Step in 1 .. 100 loop
            pragma Loop_Invariant (Managers.Is_Open (Manager));

            Managers.Process_Events (Manager, Context, Timeout => 0.1);

            exit when
              Context.Counts (Closed) > 0 or Context.Counts (Rejected) > 0;
         end loop;

         Context.Closed_Before_Shutdown := Context.Counts (Closed) > 0;
      end if;

      Managers.Shutdown (Manager, Context);
   end Run;

end Example_Clients;
