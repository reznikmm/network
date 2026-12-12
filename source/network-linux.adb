--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

--  The only library body outside SPARK analysis (spec N2, ADR-0003). The
--  libc profiles and the sockaddr_in layout below are written by hand for
--  Linux and are checked only by the testsuite.

with System;

with GNAT.OS_Lib;

package body Network.Linux
  with SPARK_Mode => Off
is

   use type Interfaces.C.long;
   use type Interfaces.C.unsigned;
   use type Network.Addresses.Address_Number;

   subtype Signed_Size is Interfaces.C.long;
   --  ssize_t of Linux

   subtype Socket_Length is Interfaces.C.unsigned;
   --  socklen_t of Linux

   type Byte_Array is array (Positive range <>) of Interfaces.C.unsigned_char
   with Convention => C;

   type IPv4_Socket_Address is record
      Family : Interfaces.C.unsigned_short;
      Port   : Byte_Array (1 .. 2);
      --  In network byte order
      Host   : Byte_Array (1 .. 4);
      --  In network byte order
      Zero   : Byte_Array (1 .. 8);
   end record
   with Convention => C;
   --  struct sockaddr_in

   for IPv4_Socket_Address use
     record
       Family at 0 range 0 .. 15;
       Port at 2 range 0 .. 15;
       Host at 4 range 0 .. 31;
       Zero at 8 range 0 .. 63;
     end record;

   pragma
     Compile_Time_Error
       (IPv4_Socket_Address'Size /= System.OS_Constants.SIZEOF_sockaddr_in * 8,
        "IPv4_Socket_Address does not match struct sockaddr_in");

   function C_Socket
     (Domain   : Interfaces.C.int;
      Kind     : Interfaces.C.int;
      Protocol : Interfaces.C.int) return Interfaces.C.int
   with Import, Convention => C, External_Name => "socket";

   function C_Ioctl
     (Socket   : Interfaces.C.int;
      Request  : Interfaces.C.unsigned_long;
      Argument : access Interfaces.C.int) return Interfaces.C.int
   with Import, Convention => C_Variadic_2, External_Name => "ioctl";

   function C_Connect
     (Socket  : Interfaces.C.int;
      Address : access constant IPv4_Socket_Address;
      Length  : Socket_Length) return Interfaces.C.int
   with Import, Convention => C, External_Name => "connect";

   function C_Get_Socket_Option
     (Socket : Interfaces.C.int;
      Level  : Interfaces.C.int;
      Name   : Interfaces.C.int;
      Value  : access Interfaces.C.int;
      Length : access Socket_Length) return Interfaces.C.int
   with Import, Convention => C, External_Name => "getsockopt";

   function C_Receive
     (Socket : Interfaces.C.int;
      Buffer : System.Address;
      Length : Interfaces.C.size_t;
      Flags  : Interfaces.C.int) return Signed_Size
   with Import, Convention => C, External_Name => "recv";

   function C_Send
     (Socket : Interfaces.C.int;
      Buffer : System.Address;
      Length : Interfaces.C.size_t;
      Flags  : Interfaces.C.int) return Signed_Size
   with Import, Convention => C, External_Name => "send";

   function C_Shutdown
     (Socket : Interfaces.C.int; How : Interfaces.C.int)
      return Interfaces.C.int
   with Import, Convention => C, External_Name => "shutdown";

   function C_Close (Socket : Interfaces.C.int) return Interfaces.C.int
   with Import, Convention => C, External_Name => "close";

   function Last_Error return Network.Errors.Operating_System_Code;
   --  errno of the failed call just made. A failed call always sets a
   --  positive errno; EIO stands in should it not, so that a failure is
   --  never reported as success.

   ----------------
   -- Last_Error --
   ----------------

   function Last_Error return Network.Errors.Operating_System_Code is
      Value : constant Integer := GNAT.OS_Lib.Errno;
   begin
      if Value > 0 then
         return Network.Errors.Operating_System_Code (Value);
      else
         return System.OS_Constants.EIO;
      end if;
   end Last_Error;

   -----------
   -- Close --
   -----------

   procedure Close
     (Socket : in out Descriptor;
      Code   : out Network.Errors.Operating_System_Code) is
   begin
      if C_Close (Socket) = 0 then
         Code := 0;
      else
         Code := Last_Error;
      end if;

      Socket := No_Descriptor;
   end Close;

   -------------
   -- Connect --
   -------------

   procedure Connect
     (Socket  : Open_Descriptor;
      Address : Network.Addresses.Address;
      Code    : out Network.Errors.Operating_System_Code)
   is
      Value : aliased constant IPv4_Socket_Address :=
        (Family => System.OS_Constants.AF_INET,
         Port   =>
           [Interfaces.C.unsigned_char (Address.Port / 256),
            Interfaces.C.unsigned_char (Address.Port mod 256)],
         Host   =>
           [for Index in 1 .. 4 =>
              Interfaces.C.unsigned_char (Address.Host (Index))],
         Zero   => [others => 0]);
   begin
      if C_Connect (Socket, Value'Access, Value'Size / 8) = 0 then
         Code := 0;
      else
         Code := Last_Error;
      end if;
   end Connect;

   -----------------------
   -- Get_Pending_Error --
   -----------------------

   procedure Get_Pending_Error
     (Socket  : Open_Descriptor;
      Pending : out Network.Errors.Operating_System_Code;
      Code    : out Network.Errors.Operating_System_Code)
   is
      Value  : aliased Interfaces.C.int := 0;
      Length : aliased Socket_Length := Interfaces.C.int'Size / 8;
   begin
      if C_Get_Socket_Option
           (Socket,
            System.OS_Constants.SOL_SOCKET,
            System.OS_Constants.SO_ERROR,
            Value'Access,
            Length'Access)
        = 0
      then
         Pending := Network.Errors.Operating_System_Code (Value);
         Code := 0;
      else
         Pending := 0;
         Code := Last_Error;
      end if;
   end Get_Pending_Error;

   -----------------
   -- Open_Socket --
   -----------------

   procedure Open_Socket
     (Socket : out Descriptor; Code : out Network.Errors.Operating_System_Code)
   is
      Enable  : aliased Interfaces.C.int := 1;
      Ignored : Interfaces.C.int;
   begin
      Socket :=
        C_Socket
          (System.OS_Constants.AF_INET, System.OS_Constants.SOCK_STREAM, 0);

      if Socket < 0 then
         Socket := No_Descriptor;
         Code := Last_Error;
      elsif C_Ioctl (Socket, System.OS_Constants.FIONBIO, Enable'Access) /= 0
      then
         Code := Last_Error;
         Ignored := C_Close (Socket);
         Socket := No_Descriptor;
      else
         Code := 0;
      end if;
   end Open_Socket;

   -------------
   -- Receive --
   -------------

   procedure Receive
     (Socket : Open_Descriptor;
      Data   : in out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset;
      Code   : out Network.Errors.Operating_System_Code)
   is
      Result : constant Signed_Size :=
        C_Receive (Socket, Data'Address, Data'Length, 0);
   begin
      if Result < 0 then
         Last := Data'First - 1;
         Code := Last_Error;
      else
         Last := Data'First + Ada.Streams.Stream_Element_Offset (Result) - 1;
         Code := 0;
      end if;
   end Receive;

   ----------
   -- Send --
   ----------

   procedure Send
     (Socket : Open_Descriptor;
      Data   : Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset;
      Code   : out Network.Errors.Operating_System_Code)
   is
      Result : constant Signed_Size :=
        C_Send
          (Socket,
           Data'Address,
           Data'Length,
           System.OS_Constants.MSG_NOSIGNAL);
   begin
      if Result < 0 then
         Last := Data'First - 1;
         Code := Last_Error;
      else
         Last := Data'First + Ada.Streams.Stream_Element_Offset (Result) - 1;
         Code := 0;
      end if;
   end Send;

   --------------
   -- Shutdown --
   --------------

   procedure Shutdown
     (Socket    : Open_Descriptor;
      Direction : Shutdown_Direction;
      Code      : out Network.Errors.Operating_System_Code)
   is
      How : constant Interfaces.C.int :=
        (case Direction is
           when Reading => System.OS_Constants.SHUT_RD,
           when Writing => System.OS_Constants.SHUT_WR,
           when Both    => System.OS_Constants.SHUT_RDWR);
   begin
      if C_Shutdown (Socket, How) = 0 then
         Code := 0;
      else
         Code := Last_Error;
      end if;
   end Shutdown;

end Network.Linux;
