--  SPDX-FileCopyrightText: 2021-2023 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
-------------------------------------------------------------
with Interfaces.C;

with Ada.Exceptions;

with Network.Connections.Internal;

package body Network.Managers.TCP_V4_Out is

   procedure Change_Watch
     (Self : in out Out_Socket'Class;
      Set  : Network.Polls.Event_Set);

   use type Network.Polls.Event_Set;

   Write_Event : constant Network.Polls.Event_Set :=
     (Network.Polls.Output => True, others => False);

   Read_Event : constant Network.Polls.Event_Set :=
     (Network.Polls.Input => True, others => False);

   ------------------
   -- Change_Watch --
   ------------------

   procedure Change_Watch
     (Self : in out Out_Socket'Class;
      Set  : Network.Polls.Event_Set)
   is
   begin
      Self.Manager.Poll.Change_Watch
        (Set,
         Interfaces.C.int (GNAT.Sockets.To_C (Self.Internal)),
         Self'Unchecked_Access);

      Self.Events := Set;
   end Change_Watch;

   -----------
   -- Close --
   -----------

   overriding procedure Close_Input (Self : in out Out_Socket) is
   begin
      pragma Assert (not Self.Is_Input_Closed);  --  Precondition
      Self.Change_Watch ((others => False));
      GNAT.Sockets.Close_Socket (Self.Internal);
      Self.Manager.Delete_Connection (Self'Unchecked_Access);
      Self.Is_Closed := True;
   end Close_Input;

   ------------------
   -- Close_Output --
   ------------------

   overriding procedure Close_Output (Self : in out Out_Socket) is
   begin
      pragma Assert (not Self.Is_Output_Closed);  --  Precondition
      Self.Change_Watch ((others => False));
      GNAT.Sockets.Close_Socket (Self.Internal);
      Self.Manager.Delete_Connection (Self'Unchecked_Access);
      Self.Is_Closed := True;
   end Close_Output;

   -----------------
   -- Dereference --
   -----------------

   overriding function Dereference (Self : in out Out_Socket) return Boolean is
   begin
      return Result : constant Boolean :=
        System.Atomic_Counters.Decrement (Self.Counter)
      do
         if Result and then not Self.Is_Input_Closed then
            Self.Close_Input;
         end if;

         if Result and then not Self.Is_Output_Closed then
            Self.Close_Output;
         end if;
      end return;
   end Dereference;

   ------------------------
   -- Has_Input_Listener --
   ------------------------

   overriding function Has_Input_Listener (Self : Out_Socket) return Boolean is
   begin
      return Self.In_Listener.Assigned;
   end Has_Input_Listener;

   -------------------------
   -- Has_Output_Listener --
   -------------------------

   overriding function Has_Output_Listener
     (Self : Out_Socket) return Boolean is
   begin
      return Self.Out_Listener.Assigned;
   end Has_Output_Listener;

   --------------
   -- On_Event --
   --------------

   overriding procedure On_Event
     (Self   : in out Out_Socket;
      Events : Network.Polls.Event_Set)
   is
      use type Network.Streams.Input_Listener_Access;
      use type Network.Streams.Output_Listener_Access;

      function Get_Error return League.Strings.Universal_String;
      procedure Disconnect (Error : League.Strings.Universal_String);

      ----------------
      -- Disconnect --
      ----------------

      procedure Disconnect (Error : League.Strings.Universal_String) is
      begin
         Self.Change_Watch ((others => False));
         GNAT.Sockets.Close_Socket (Self.Internal);
         Self.Is_Closed := True;
         Self.Manager.Delete_Connection (Self'Unchecked_Access);

         if Self.In_Listener.Assigned then

            Self.In_Listener.Input_Closed (Error);

            if Self.Out_Listener.Assigned and then
              (Self.Out_Listener.all not in
                Network.Streams.Input_Listener'Class
              or else
                Network.Streams.Input_Listener_Access (Self.Out_Listener) /=
                  Self.In_Listener)
            then

               Self.Out_Listener.Output_Closed (Error);
            end if;

         elsif Self.Out_Listener.Assigned then

            Self.Out_Listener.Output_Closed (Error);
         end if;
      end Disconnect;

      ---------------
      -- Get_Error --
      ---------------

      function Get_Error return League.Strings.Universal_String is
         use type GNAT.Sockets.Error_Type;

         Option : constant GNAT.Sockets.Option_Type :=
           GNAT.Sockets.Get_Socket_Option
             (Self.Internal,
              GNAT.Sockets.Socket_Level,
              GNAT.Sockets.Error);
      begin
         if Option.Error = GNAT.Sockets.Success then
            return League.Strings.Empty_Universal_String;
         else
            return League.Strings.To_Universal_String
              (GNAT.Sockets.Error_Type'Wide_Wide_Image (Option.Error));
         end if;
      end Get_Error;

      Prev : constant Network.Polls.Event_Set := Self.Events;
      --  Active poll events

      Callback : constant Network.Managers.Connection_Listener_Access :=
        Self.Callback;

      Input    : constant Network.Polls.Event := Network.Polls.Input;
      Output   : constant Network.Polls.Event := Network.Polls.Output;

      In_Listener : Network.Streams.Input_Listener_Access :=
        Self.In_Listener;

      Out_Listener : Network.Streams.Output_Listener_Access :=
        Self.Out_Listener;
--  Listener : array (Input .. Output) of Network.Connections.Listener_Access
      --    := (Input => Self.In_Listener, Output => Self.Out_Listener);

      Again : Boolean := True;

   begin
      Self.In_Event := True;

      if Callback /= null then
         Self.Callback := null;
         Self.Error := Get_Error;

         if Self.Error.Is_Empty then
            Self.Events := (others => False);  --  no events before listener

            declare
               Object : Network.Connections.Connection :=
                 Network.Connections.Internal.Cast (Self'Unchecked_Access);
            begin
               Callback.Connected (Object, Self.Remote);
               --  Must change the listener
            end;

            if not Self.Events (Polls.Output) then
               Self.Events := not Write_Event;  --  We can write now
               Self.Out_Listener.Can_Write;
            else
               Self.Events := (others => True);
            end if;

            if Self.Events /= Prev then
               Self.Change_Watch (Self.Events);
            end if;
         else
            Disconnect (Self.Error);
            Callback.Rejected (Self.Error, Self.Remote);
         end if;
      elsif Self.Is_Closed then
         --  Connection has been closed, but some events arrive after that.
         null;
      else
         pragma Assert (Self.In_Listener.Assigned);
         pragma Assert (Self.Error.Is_Empty);

         Self.Events := Self.Events and not Events;

         --  Report read event to current listener
         if Events (Input) then  --  Have something to read
            Self.In_Listener.Can_Read;
            --  This can change Self.Events, Self.Listener or close
         end if;

         --  Report write event to current listener
         if Events (Output)
           and not Self.Events (Output) --  Have space to write
           and Self.Out_Listener = Out_Listener
           and not Self.Is_Closed
         then
            Self.Out_Listener.Can_Write;
            --  This can change Self.Events, Self.Listener or close
         end if;

         --  Now report to changed listener if any
         while Again loop
            Again := False;

            if not Self.Events (Input)  --  Can read
              and Self.In_Listener /= In_Listener
              and not Self.Is_Closed
            then
               In_Listener := Self.In_Listener;
               Self.In_Listener.Can_Read;
               Again := True;
            end if;

            if not Self.Events (Output)  --  Can write
              and Self.Out_Listener /= Out_Listener
              and not Self.Is_Closed
            then
               Out_Listener := Self.Out_Listener;
               Self.Out_Listener.Can_Write;
               Again := True;
            end if;
         end loop;

         if Self.Is_Closed then
            Disconnect (League.Strings.Empty_Universal_String);
         elsif not Self.Error.Is_Empty then
            Disconnect (Self.Error);
         elsif Events (Network.Polls.Error) then
            Disconnect (Get_Error);
         elsif Events (Network.Polls.Close) then
            Disconnect (League.Strings.Empty_Universal_String);
         elsif Self.Events /= Prev then
            Self.Change_Watch (Self.Events);
         end if;
      end if;

      Self.In_Event := False;
   end On_Event;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Self : in out Out_Socket;
      Data : out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset)
   is
      use type Ada.Streams.Stream_Element_Offset;
      use type GNAT.Sockets.Error_Type;

      Kind : GNAT.Sockets.Error_Type;
   begin
      GNAT.Sockets.Receive_Socket (Self.Internal, Data, Last);

      if Last < Data'First then  --  End of stream
         Self.Is_Closed := True;

         if not Self.In_Event then
            raise Program_Error with "Unimplemented";
         end if;
      end if;

   exception
      when E : GNAT.Sockets.Socket_Error =>
         Last := Data'First - 1;
         Kind := GNAT.Sockets.Resolve_Exception (E);

         if Kind /= GNAT.Sockets.Resource_Temporarily_Unavailable then
            Self.Is_Closed := True;
            Self.Error := League.Strings.From_UTF_8_String
              (Ada.Exceptions.Exception_Message (E));

            if not Self.In_Event then
               raise Program_Error with "Unimplemented";
            end if;

         elsif Self.In_Event then
            Self.Events := Self.Events or Read_Event;

         else
            Self.Change_Watch (Self.Events or Read_Event);
         end if;
   end Read;

   ---------------
   -- Reference --
   ---------------

   overriding procedure Reference (Self : in out Out_Socket) is
   begin
      System.Atomic_Counters.Increment (Self.Counter);
   end Reference;

   ------------------------
   -- Set_Input_Listener --
   ------------------------

   overriding procedure Set_Input_Listener
     (Self  : in out Out_Socket;
      Value : Network.Streams.Input_Listener_Access) is
   begin
      pragma Assert (Self.Callback = null);
      Self.In_Listener := Value;

      if Self.Error.Is_Empty then
         if not Self.In_Event then
            raise Program_Error with "Not implemented";
         end if;
      else
         Self.In_Listener.Input_Closed (Self.Error);
      end if;
   end Set_Input_Listener;

   -------------------------
   -- Set_Output_Listener --
   -------------------------

   overriding procedure Set_Output_Listener
     (Self  : in out Out_Socket;
      Value : Network.Streams.Output_Listener_Access) is
   begin
      pragma Assert (Self.Callback = null);
      Self.Out_Listener := Value;

      if Self.Error.Is_Empty then
         if not Self.In_Event then
            raise Program_Error with "Not implemented";
         end if;
      else
         Self.Out_Listener.Output_Closed (Self.Error);
      end if;
   end Set_Output_Listener;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Self : in out Out_Socket;
      Data : Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset)
   is
      use type Ada.Streams.Stream_Element_Offset;
      use type GNAT.Sockets.Error_Type;

      Kind : GNAT.Sockets.Error_Type;
   begin
      GNAT.Sockets.Send_Socket (Self.Internal, Data, Last);

      if Last < Data'First then  --  End of stream
         Self.Is_Closed := True;

         if not Self.In_Event then
            raise Program_Error with "Unimplemented";
         end if;
      end if;

   exception
      when E : GNAT.Sockets.Socket_Error =>
         Last := Data'First - 1;
         Kind := GNAT.Sockets.Resolve_Exception (E);

         if Kind /= GNAT.Sockets.Resource_Temporarily_Unavailable then
            Self.Is_Closed := True;
            Self.Error := League.Strings.From_UTF_8_String
              (Ada.Exceptions.Exception_Message (E));

            if not Self.In_Event then
               raise Program_Error with "Unimplemented";
            end if;

         elsif Self.In_Event then
            Self.Events := Self.Events or Write_Event;

         else
            Self.Change_Watch (Self.Events or Write_Event);
         end if;
   end Write;

end Network.Managers.TCP_V4_Out;
