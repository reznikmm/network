--  SPDX-FileCopyrightText: 2021-2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
-------------------------------------------------------------

with Ada.Characters.Conversions;

pragma Warnings (Off, "is an internal GNAT unit");
with GNAT.Sockets.Thin;
with System.OS_Constants;
pragma Warnings (On, "is an internal GNAT unit");

package body Network.Managers.TCP_V4_Out is

   use type Network.Streams.Listener_Access;
   use type Network.Polls.Event_Set;

   package SOSC renames System.OS_Constants;

   MSG_DONTWAIT : constant := 64;
   --  0x40, not in System.OS_Constants
   --  Do we need it???

   Write_Event : constant Network.Polls.Event_Set :=
     (Network.Polls.Output => True, others => False);

   Read_Event : constant Network.Polls.Event_Set :=
     (Network.Polls.Input => True, others => False);

   No_Events  : constant Network.Polls.Event_Set := (others => False);

   procedure Change_Watch
     (Self : in out Out_Socket'Class;
      Set  : Network.Polls.Event_Set);

   procedure Notify_Input_Closed
     (Self  : in out Out_Socket;
      Error : Wide_Wide_String);

   procedure Notify_Output_Closed
     (Self  : in out Out_Socket;
      Error : Wide_Wide_String);

   procedure Check_Both_Closed (Self : in out Out_Socket);

   function Get_Error (Fd : Interfaces.C.int) return Wide_Wide_String;

   function Error_As_String (Error : Integer) return Wide_Wide_String is
      (Ada.Characters.Conversions.To_Wide_Wide_String
        (GNAT.Sockets.Thin.Socket_Error_Message (Error)));

   ---------------
   -- Get_Error --
   ---------------

   function Get_Error (Fd : Interfaces.C.int) return Wide_Wide_String is
      Optval : aliased Interfaces.C.int := 0;
      Optlen : aliased Interfaces.C.int :=
        Interfaces.C.int'Size / System.Storage_Unit;
      Result : Interfaces.C.int;
   begin
      Result := GNAT.Sockets.Thin.C_Getsockopt
        (Fd,
         SOSC.SOL_SOCKET,
         SOSC.SO_ERROR,
         Optval'Address,
         Optlen'Access);

      return
         (if Result = -1 then Error_As_String (GNAT.Sockets.Thin.Socket_Errno)
          elsif Optval = 0 then ""
          else Error_As_String (Integer (Optval)));
   end Get_Error;

   ------------------
   -- Change_Watch --
   ------------------

   procedure Change_Watch
     (Self : in out Out_Socket'Class;
      Set  : Network.Polls.Event_Set) is
   begin
      Self.Events := Set;

      if not Self.In_Event then
         Self.Manager.Poll.Change_Watch
           (Set, Self.Internal, Self'Unchecked_Access);
      end if;
   end Change_Watch;

   -------------------------
   -- Notify_Input_Closed --
   -------------------------

   procedure Notify_Input_Closed
     (Self  : in out Out_Socket;
      Error : Wide_Wide_String) is
   begin
      Self.In_Closed := True;

      if Error'Length > 0 and then
        Ada.Strings.Wide_Wide_Unbounded.Length (Self.Error) = 0
      then
         Self.Error :=
           Ada.Strings.Wide_Wide_Unbounded.To_Unbounded_Wide_Wide_String
             (Error);
      end if;

      if Self.In_Listener /= null then
         Self.In_Listener.Input_Closed (Error);
      end if;

      if Self.Listener /= null then
         Self.Listener.Input_Closed (Error);
      end if;
   end Notify_Input_Closed;

   --------------------------
   -- Notify_Output_Closed --
   --------------------------

   procedure Notify_Output_Closed
     (Self  : in out Out_Socket;
      Error : Wide_Wide_String) is
   begin
      Self.Out_Closed := True;

      if Error'Length > 0 and then
        Ada.Strings.Wide_Wide_Unbounded.Length (Self.Error) = 0
      then
         Self.Error :=
           Ada.Strings.Wide_Wide_Unbounded.To_Unbounded_Wide_Wide_String
             (Error);
      end if;

      if Self.Out_Listener /= null then
         Self.Out_Listener.Output_Closed (Error);
      end if;

      if Self.Listener /= null then
         Self.Listener.Output_Closed (Error);
      end if;
   end Notify_Output_Closed;

   -----------------------
   -- Check_Both_Closed --
   -----------------------

   procedure Check_Both_Closed (Self : in out Out_Socket) is
   begin
      --  When called from inside On_Event the end-of-On_Event block
      --  handles Closed and deletion; avoid double-queuing here.
      if Self.In_Event then
         return;
      end if;

      if Self.In_Closed and Self.Out_Closed and Self.Internal /= -1 then
         if Self.Listener /= null then
            Self.Listener.Closed
              (Ada.Strings.Wide_Wide_Unbounded.To_Wide_Wide_String
                 (Self.Error)); -- notify listener when both directions closed
         end if;

         --  Remove from epoll before queuing for deferred deletion
         Change_Watch (Self, (others => False));
         Self.Manager.Delete_Connection (Self'Unchecked_Access);
      end if;
   end Check_Both_Closed;

   -----------------
   -- Close_Input --
   -----------------

   overriding procedure Close_Input (Self : in out Out_Socket) is
      R : Interfaces.C.int;
      pragma Unreferenced (R);
   begin
      if not Self.In_Closed then
         R := GNAT.Sockets.Thin.C_Shutdown
           (Self.Internal,
            SOSC.SHUT_RD);

         Notify_Input_Closed (Self, "");
         Check_Both_Closed (Self);
      end if;
   end Close_Input;

   ------------------
   -- Close_Output --
   ------------------

   overriding procedure Close_Output (Self : in out Out_Socket) is
      R : Interfaces.C.int;
      pragma Unreferenced (R);
   begin
      if not Self.Out_Closed then
         R := GNAT.Sockets.Thin.C_Shutdown
           (Self.Internal,
            SOSC.SHUT_WR);

         Self.Can_Write := False; -- no further writing after shutdown
         Notify_Output_Closed (Self, "");
         Check_Both_Closed (Self);
      end if;
   end Close_Output;

   --------------
   -- On_Event --
   --------------

   overriding procedure On_Event
     (Self   : in out Out_Socket;
      Events : Network.Polls.Event_Set)
   is
      use all type Network.Polls.Event;

      Prev     : constant Network.Polls.Event_Set := Self.Events;

      Callback : constant Network.Managers.Connection_Listener_Access :=
        Self.Callback;
   begin
      Self.In_Event := True;

      if Callback /= null then
         --  Connecting state: EPOLLOUT fired indicating connect() completion
         Self.Callback := null;

         declare
            Error : constant Wide_Wide_String := Get_Error (Self.Internal);
         begin
            if Error = "" then
               --  Connection succeeded
               Self.Events := Read_Event;
               Self.Can_Write := True;

               Callback.Connected (Self'Unchecked_Access, "TBD: Self.Remote");

            else
               --  Connection failed
               Self.In_Closed := True;
               Self.Out_Closed := True;
               Self.Events := No_Events;
               Callback.Rejected
                 (Error,
                  Ada.Strings.Wide_Wide_Unbounded.To_Wide_Wide_String
                    (Self.Remote));
            end if;
         end;

      --  elsif Self.In_Closed and Self.Out_Closed then
         --  Both directions already closed; cleanup is pending, ignore event.
         --  null;

      elsif Events (Network.Polls.Error) or Events (Network.Polls.Close) then
         --  EPOLLERR / EPOLLHUP: close output, let user drain input
         declare
            Error : constant Wide_Wide_String :=
              (if Events (Network.Polls.Error)
               then Get_Error (Self.Internal)
               else "");
         begin
            if not Self.Out_Closed then
               Notify_Output_Closed (Self, Error);
            end if;

            --  Do we need this:
            --  if not Self.In_Closed and then Self.In_Listener /= null then
            --     Self.In_Listener.Can_Read;
            --  end if;
            --  Check_Both_Closed (Self);
         end;

      else
         --  Connected, normal I/O events
         Self.Events := Self.Events and not Events;
         Self.Can_Read := Self.Can_Read or Events (Input);
         Self.Can_Write := Self.Can_Write or Events (Output);

         if Events (Input) then
            if Self.Can_Read and Self.Listener /= null then
               Self.Listener.Can_Read;
            end if;

            if Self.Can_Read and Self.In_Listener /= null then
               Self.In_Listener.Can_Read;
            end if;
         end if;

         if Events (Output) then
            if Self.Can_Write and Self.Listener /= null then
               Self.Listener.Can_Write;
            end if;

            if Self.Can_Write and Self.Out_Listener /= null then
               Self.Out_Listener.Can_Write;
            end if;
         end if;

         Check_Both_Closed (Self);
      end if;

      Self.In_Event := False;

      if Self.In_Closed
        and Self.Out_Closed
        and not Self.Can_Read
        and not Self.Can_Write
      then
         if Self.Listener /= null then
            Self.Listener.Closed
              (Ada.Strings.Wide_Wide_Unbounded.To_Wide_Wide_String
                 (Self.Error));
         end if;

         --  Remove from epoll before queuing for deferred deletion
         Change_Watch (Self, No_Events);
         Self.Manager.Delete_Connection (Self'Unchecked_Access);
      elsif Self.Events /= Prev then
         Self.Change_Watch (Self.Events);
      end if;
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

      Result : constant Interfaces.C.int :=
        GNAT.Sockets.Thin.C_Recv
          (Self.Internal,
           Data'Address,
           Interfaces.C.size_t (Data'Length),
           Interfaces.C.int (MSG_DONTWAIT));

      Errno : constant Integer := GNAT.Sockets.Thin.Socket_Errno;
   begin
      if Result > 0 then
         Last := Data'First
           + Ada.Streams.Stream_Element_Offset (Result) - 1;

      elsif Result = 0 then
         --  Peer closed the connection (EOF)
         Self.Can_Read := False;
         Last := Data'First - 1;
         Notify_Input_Closed (Self, "");

      elsif Errno = SOSC.EAGAIN or else Errno = SOSC.EWOULDBLOCK then
         Self.Can_Read := False;
         Last := Data'First - 1;
         Self.Change_Watch (Self.Events or Read_Event);
      else
         Self.Can_Read := False;
         Last := Data'First - 1;

         Notify_Input_Closed (Self, Error_As_String (Errno));
      end if;
   end Read;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Self : in out Out_Socket) is
      R : constant Interfaces.C.int :=
        GNAT.Sockets.Thin.C_Close (Self.Internal);
   begin
      pragma Assert (Self.Internal /= -1);
      pragma Assert (R = 0);
      Self.Internal := -1;
   end Release;

   ------------------------
   -- Set_Input_Listener --
   ------------------------

   overriding procedure Set_Input_Listener
     (Self  : in out Out_Socket;
      Value : Network.Streams.Input_Listener_Access) is
   begin
      --  pragma Assert (Self.Callback = null);
      Self.In_Listener := Value;

      if Value = null then
         return;
      elsif Self.Can_Read then
         Value.Can_Read;
      elsif Self.In_Closed then
         Value.Input_Closed
           (Ada.Strings.Wide_Wide_Unbounded.To_Wide_Wide_String
              (Self.Error));
      end if;

      if not Self.In_Event
        and Self.Events /= No_Events
        and Self.Listener = null
        and Self.Out_Listener = null
      then
         Self.Change_Watch (Self.Events);
      end if;
   end Set_Input_Listener;

   ------------------
   -- Set_Listener --
   ------------------

   overriding procedure Set_Listener
     (Self  : in out Out_Socket;
      Value : Network.Streams.Listener_Access) is
   begin
      Self.Listener := Value;

      if Value = null then
         return;
      elsif Self.Can_Read then
         Value.Can_Read;
      elsif Self.Can_Write then
         Value.Can_Write;
      elsif Self.Internal = -1 then
         Value.Closed
           (Ada.Strings.Wide_Wide_Unbounded.To_Wide_Wide_String
              (Self.Error));
      elsif Self.In_Closed then
         Value.Input_Closed
           (Ada.Strings.Wide_Wide_Unbounded.To_Wide_Wide_String
              (Self.Error));
      elsif Self.Out_Closed then
         Value.Output_Closed
           (Ada.Strings.Wide_Wide_Unbounded.To_Wide_Wide_String
              (Self.Error));
      end if;

      if not Self.In_Event
        and Self.Events /= No_Events
        and Self.In_Listener = null
        and Self.Out_Listener = null
      then
         Self.Change_Watch (Self.Events);
      end if;
   end Set_Listener;

   -------------------------
   -- Set_Output_Listener --
   -------------------------

   overriding procedure Set_Output_Listener
     (Self  : in out Out_Socket;
      Value : Network.Streams.Output_Listener_Access) is
   begin
      --  pragma Assert (Self.Callback = null);
      Self.Out_Listener := Value;

      if Value = null then
         return;
      elsif Self.Can_Write then
         Value.Can_Write;
      elsif Self.Out_Closed then
         Value.Output_Closed
           (Ada.Strings.Wide_Wide_Unbounded.To_Wide_Wide_String
              (Self.Error));
      end if;

      if not Self.In_Event
        and Self.Events /= No_Events
        and Self.In_Listener = null
        and Self.Listener = null
      then
         Self.Change_Watch (Self.Events);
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

      Flags : constant Interfaces.C.int := SOSC.MSG_NOSIGNAL + MSG_DONTWAIT;

      Result : constant Interfaces.C.int :=
        GNAT.Sockets.Thin.C_Sendto
          (Self.Internal,
           Data'Address,
           Interfaces.C.size_t (Data'Length),
           Flags,
           System.Null_Address,
           0);
   begin
      pragma Assert (Result /= 0 or else Data'Length = 0);
      --  I guess sendto never returns 0 id Data is not empty. Right?

      if Result >= 0 then
         Last := Data'First + Ada.Streams.Stream_Element_Offset (Result) - 1;

      else
         declare
            Errno : constant Integer := GNAT.Sockets.Thin.Socket_Errno;
         begin
            Last := Data'First - 1;
            Self.Can_Write := False;

            if Errno = SOSC.EAGAIN or else Errno = SOSC.EWOULDBLOCK then
               Self.Change_Watch (Self.Events or Write_Event);
            else
               Notify_Output_Closed (Self, Error_As_String (Errno));
               Check_Both_Closed (Self);
            end if;
         end;
      end if;
   end Write;

end Network.Managers.TCP_V4_Out;
