--  SPDX-FileCopyrightText: 2021-2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
-------------------------------------------------------------

with Ada.Characters.Conversions;

with Interfaces.C;

pragma Warnings (Off, "is an internal GNAT unit");
with GNAT.Sockets.Thin;
with GNAT.Sockets.Thin_Common;
with System.OS_Constants;
pragma Warnings (On, "is an internal GNAT unit");

with Network.Managers.TCP_V4_Out;

package body Network.Managers.TCP_V4 is

   package SOSC renames System.OS_Constants;

   type Out_Socket_Access is access all Network.Managers.TCP_V4_Out.Out_Socket;

   Write_Event : constant Network.Polls.Event_Set :=
     (Network.Polls.Output => True, others => False);

   --  sockaddr_in for connect(2); SIZEOF_sockaddr_in = 16
   type Sockaddr_In is record
      Sin_Family : Interfaces.C.unsigned_short;
      Sin_Port   : Interfaces.C.unsigned_short;
      Sin_Addr   : Interfaces.Unsigned_32;
      Sin_Zero   : Interfaces.C.char_array (0 .. 7);
   end record with Convention => C;

   overriding function Can_Connect
     (Self    : TCP_V4_Protocol;
      Address : Wide_Wide_String) return Boolean is (True);

   overriding function Connect
     (Self     : in out TCP_V4_Protocol;
      Address  : Wide_Wide_String;
      Listener : not null Connection_Listener_Access;
      Options  : Wide_Wide_String) return Wide_Wide_String
   is
      pragma Unreferenced (Options);
      use Interfaces.C;

      --  Find the last ':' separator
      Colon : Natural := 0;
   begin
      for J in Address'Range loop
         if Address (J) = ':' then
            Colon := J;
         end if;
      end loop;

      if Colon = 0 then
         return "Invalid address format";
      end if;

      declare
         IP_Str   : constant Wide_Wide_String :=
           Address (Address'First .. Colon - 1);
         Port_Str : constant Wide_Wide_String :=
           Address (Colon + 1 .. Address'Last);

         IP_Narrow   : constant String :=
           Ada.Characters.Conversions.To_String (IP_Str);
         Host        : constant Interfaces.C.char_array :=
           Interfaces.C.To_C (IP_Narrow);

         Fd     : Interfaces.C.int;
         One    : aliased Interfaces.C.int := 1;
         Addr   : aliased Sockaddr_In;
         Result : Interfaces.C.int;
         Port   : Interfaces.C.unsigned_short;
         Socket : Out_Socket_Access;

         IP_Bytes : aliased Interfaces.Unsigned_32 := 0;
      begin
         --  Parse port number
         begin
            Port := Interfaces.C.unsigned_short'Wide_Wide_Value (Port_Str);
         exception
            when Constraint_Error =>
               return "Invalid port number";
         end;

         --  Create TCP socket
         Fd := GNAT.Sockets.Thin.C_Socket (SOSC.AF_INET, SOSC.SOCK_STREAM, 0);

         if Fd = -1 then
            return
              (Ada.Characters.Conversions.To_Wide_Wide_String
                 (GNAT.Sockets.Thin.Socket_Error_Message
                     (GNAT.Sockets.Thin.Socket_Errno)));
         end if;

         --  Set non-blocking via FIONBIO ioctl
         Result := GNAT.Sockets.Thin.Socket_Ioctl
           (Fd,
            SOSC.FIONBIO,
            One'Access);

         if Result = -1 then
            declare
               Err : constant Wide_Wide_String :=
                 (Ada.Characters.Conversions.To_Wide_Wide_String
                    (GNAT.Sockets.Thin.Socket_Error_Message
                         (GNAT.Sockets.Thin.Socket_Errno)));
               R   : Interfaces.C.int;
               pragma Unreferenced (R);
            begin
               R := GNAT.Sockets.Thin.C_Close (Fd);
               return Err;
            end;
         end if;

         --  Convert IP address string to binary
         Result := GNAT.Sockets.Thin_Common.Inet_Pton
           (SOSC.AF_INET,
            Host'Address,
            IP_Bytes'Address);
         --  Result := C_Inet_Pton
         --    (SOSC.AF_INET,
         --     Interfaces.C.To_C (IP_Narrow),
         --     IP_Bytes'Address);

         if Result /= 1 then
            declare
               R : Interfaces.C.int;
               pragma Unreferenced (R);
            begin
               R := GNAT.Sockets.Thin.C_Close (Fd);
               return "Invalid IP address";
            end;
         end if;

         --  Build sockaddr_in structure
         Addr :=
           (Sin_Family => Interfaces.C.unsigned_short (SOSC.AF_INET),
            Sin_Port   => GNAT.Sockets.Thin_Common.Short_To_Network (Port),
            Sin_Addr   => IP_Bytes,
            Sin_Zero   => (others => Interfaces.C.char'Val (0)));

         --  Non-blocking connect: expect -1 / EINPROGRESS
         Result := GNAT.Sockets.Thin.C_Connect
           (Fd,
            Addr'Address,
            SOSC.SIZEOF_sockaddr_in);

         if Result = -1
           and then GNAT.Sockets.Thin.Socket_Errno /= SOSC.EINPROGRESS
         then
            declare
               Err : constant Wide_Wide_String :=
                 (Ada.Characters.Conversions.To_Wide_Wide_String
                    (GNAT.Sockets.Thin.Socket_Error_Message
                         (GNAT.Sockets.Thin.Socket_Errno)));
               R   : Interfaces.C.int;
               pragma Unreferenced (R);
            begin
               R := GNAT.Sockets.Thin.C_Close (Fd);
               return Err;
            end;
         end if;

         --  Allocate and initialise the connection object
         Socket := new TCP_V4_Out.Out_Socket (Manager => Self.Manager);
         Socket.Callback := Listener;
         Socket.Internal := Fd;
         Socket.Events   := Write_Event;

         --  Register with manager
         Self.Manager.New_Connection (Connection_Access (Socket));

         --  Watch for EPOLLOUT (connect completion)
         Self.Manager.Poll.Watch
           (Fd,
            Write_Event,
            Network.Polls.Listener_Access (Socket));

         return "";
      end;
   end Connect;

   type TCP_V4_Protocol_Access is access TCP_V4_Protocol;

   procedure Register (Manager : in out Network.Managers.Manager) is
      Protocol : constant TCP_V4_Protocol_Access :=
        new TCP_V4_Protocol (Manager'Unchecked_Access);
   begin
      Manager.Register (Protocol_Access (Protocol));
   end Register;

end Network.Managers.TCP_V4;
