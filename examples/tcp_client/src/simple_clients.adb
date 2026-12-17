--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

package body Simple_Clients
  with SPARK_Mode
is

   procedure Remember
     (Context : in out Client_Context; Error : Network.Errors.Optional_Error);
   --  Keep Error in Context unless an earlier failure is kept already

   --------------
   -- Can_Read --
   --------------

   overriding
   procedure Can_Read
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Client_Context)
   is
      Buffer : Ada.Streams.Stream_Element_Array (1 .. 256) := [others => 0];
      Last   : Ada.Streams.Stream_Element_Offset;

      pragma Unreferenced (Self);
   begin
      --  Readiness is edge-triggered: read until a read returns zero bytes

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
      Context : in out Client_Context)
   is
      Last : Ada.Streams.Stream_Element_Offset;

      pragma Unreferenced (Self);
   begin
      if Context.Sent < Context.Request_Length then
         Stream.Write
           (Context.Request (Context.Sent + 1 .. Context.Request_Length),
            Last);

         if Last > Context.Sent then
            Context.Sent := Last;
         end if;
      end if;

      if Context.Sent = Context.Request_Length then
         --  The whole request is sent: tell the peer that no more follows

         Stream.Close_Output;
      end if;
   end Can_Write;

   ------------
   -- Closed --
   ------------

   overriding
   procedure Closed
     (Self : in out Stream_Handler; Context : in out Client_Context)
   is
      pragma Unreferenced (Self);

   begin
      Context.Done := True;
   end Closed;

   ---------------
   -- Connected --
   ---------------

   overriding
   procedure Connected
     (Self     : in out Simple_Listener;
      Stream   : in out Network.Streams.Stream'Class;
      Context  : in out Client_Context;
      Listener : out Managers.Stream_Listener_Access)
   is
      pragma Unreferenced (Self, Stream);

   begin
      Listener := new Stream_Handler;
      Context.Connected := True;
   end Connected;

   overriding
   procedure Input_Failed
     (Self    : in out Simple_Listener;
      Error   : Network.Errors.Error;
      Context : in out Client_Context)
   is
      pragma Unreferenced (Self);

   begin
      Remember (Context, (True, Error));
   end Input_Failed;

   overriding
   procedure Output_Failed
     (Self    : in out Simple_Listener;
      Error   : Network.Errors.Error;
      Context : in out Client_Context)
   is
      pragma Unreferenced (Self);

   begin
      Remember (Context, (True, Error));
   end Output_Failed;

   ------------------
   -- Input_Closed --
   ------------------

   overriding
   procedure Input_Closed
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out Client_Context)
   is
      pragma Unreferenced (Self, Context);

   begin
      if Error then
         Stream.Close;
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
      Context : in out Client_Context)
   is null;
   --  Output_Failed has already saved any diagnostic.

   --------------
   -- Rejected --
   --------------

   overriding
   procedure Rejected
     (Self    : in out Simple_Listener;
      Error   : Network.Errors.Error;
      Context : in out Client_Context)
   is
      pragma Unreferenced (Self);

   begin
      Remember (Context, (Is_Error => True, Value => Error));
      Context.Done := True;
   end Rejected;

   --------------
   -- Remember --
   --------------

   procedure Remember
     (Context : in out Client_Context; Error : Network.Errors.Optional_Error)
   is
   begin
      if Error.Is_Error and not Context.Error.Is_Error then
         Context.Error := Error;
      end if;
   end Remember;

end Simple_Clients;
