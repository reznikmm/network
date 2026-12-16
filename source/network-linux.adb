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

   type C_Event is record
      Flags : Event_Flags;
      Key   : Event_Key;
   end record
   with Convention => C;
   --  struct epoll_event, packed on x86-64 (sys/epoll.h)

   for C_Event use
     record
       Flags at 0 range 0 .. 31;
       Key at 4 range 0 .. 63;
     end record;

   for C_Event'Size use 96;

   pragma
     Compile_Time_Error
       (Long_Long_Float'Digits /= 18 or System.Word_Size /= 64,
        "C_Event is struct epoll_event of x86-64 only");
   --  sys/epoll.h packs struct epoll_event (12 bytes, data at offset 4) only
   --  for x86-64; other 64-bit targets use 16 bytes with data at offset 8,
   --  and epoll_wait would then write past Buffer.
   --  System.OS_Constants.Target_Name is static, but x86-64 Linux targets
   --  have several names (x86_64-linux-gnu, x86_64-pc-linux-gnu, ...), and
   --  a slice of a string, needed to match a prefix, is not static. So the
   --  target is recognised by its 80-bit extended C long double
   --  (Long_Long_Float'Digits = 18), found among 64-bit Linux targets only
   --  on x86-64.

   type C_Event_Array is array (Positive range <>) of C_Event
   with Convention => C, Component_Size => 96;

   Close_On_Exec : constant := 8#2000000#;
   --  EPOLL_CLOEXEC and SOCK_CLOEXEC, both equal to O_CLOEXEC (sys/epoll.h,
   --  bits/socket_type.h)

   Socket_Non_Blocking : constant := 8#4000#;
   --  SOCK_NONBLOCK, equal to O_NONBLOCK (bits/socket_type.h)

   Control_Add : constant := 1;
   --  EPOLL_CTL_ADD

   Control_Delete : constant := 2;
   --  EPOLL_CTL_DEL

   Edge_Triggered : constant Event_Flags := 2**31;
   --  EPOLLET

   function C_Socket
     (Domain   : Interfaces.C.int;
      Kind     : Interfaces.C.int;
      Protocol : Interfaces.C.int) return Interfaces.C.int
   with Import, Convention => C, External_Name => "socket";

   function C_Bind
     (Socket  : Interfaces.C.int;
      Address : access constant IPv4_Socket_Address;
      Length  : Socket_Length) return Interfaces.C.int
   with Import, Convention => C, External_Name => "bind";

   function C_Listen
     (Socket, Backlog : Interfaces.C.int) return Interfaces.C.int
   with Import, Convention => C, External_Name => "listen";

   function C_Accept
     (Socket  : Interfaces.C.int;
      Address : access IPv4_Socket_Address;
      Length  : access Socket_Length;
      Flags   : Interfaces.C.int) return Interfaces.C.int
   with Import, Convention => C, External_Name => "accept4";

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

   function C_Epoll_Create (Flags : Interfaces.C.int) return Interfaces.C.int
   with Import, Convention => C, External_Name => "epoll_create1";

   function C_Epoll_Control
     (Poll      : Interfaces.C.int;
      Operation : Interfaces.C.int;
      Socket    : Interfaces.C.int;
      Value     : access C_Event) return Interfaces.C.int
   with Import, Convention => C, External_Name => "epoll_ctl";

   function C_Epoll_Wait
     (Poll    : Interfaces.C.int;
      Events  : System.Address;
      Maximum : Interfaces.C.int;
      Timeout : Interfaces.C.int) return Interfaces.C.int
   with Import, Convention => C, External_Name => "epoll_wait";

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

   ----------
   -- Bind --
   ----------

   procedure Bind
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
      if C_Bind (Socket, Value'Access, Value'Size / 8) = 0 then
         Code := 0;
      else
         Code := Last_Error;
      end if;
   end Bind;

   ------------
   -- Listen --
   ------------

   procedure Listen
     (Socket : Open_Descriptor;
      Code   : out Network.Errors.Operating_System_Code) is
   begin
      Code := (if C_Listen (Socket, 4096) = 0 then 0 else Last_Error);
   end Listen;

   -----------------
   -- Accept_Peer --
   -----------------

   procedure Accept_Peer
     (Socket   : Open_Descriptor;
      Incoming : out Descriptor;
      Remote   : out Network.Addresses.Address;
      Code     : out Network.Errors.Operating_System_Code)
   is
      Value  : aliased IPv4_Socket_Address;
      Length : aliased Socket_Length := Value'Size / 8;
      Port   : Network.Addresses.Address_Number;
   begin
      Incoming :=
        C_Accept
          (Socket,
           Value'Access,
           Length'Access,
           Socket_Non_Blocking + Close_On_Exec);

      if Incoming = No_Descriptor then
         Code := Last_Error;
         Remote := (others => <>);
         return;
      end if;

      Port :=
        Network.Addresses.Address_Number (Value.Port (1))
        * 256
        + Network.Addresses.Address_Number (Value.Port (2));
      if Port = 0 then
         Close (Incoming, Code);
         Code := System.OS_Constants.EINVAL;
         Remote := (others => <>);
      else
         Remote :=
           (Host =>
              [for Index in 1 .. 4 =>
                 Network.Addresses.Octet (Value.Host (Index))],
            Port => Port);
         Code := 0;
      end if;
   end Accept_Peer;

   ---------------
   -- Add_Watch --
   ---------------

   procedure Add_Watch
     (Poll      : Open_Descriptor;
      Socket    : Open_Descriptor;
      Key       : Event_Key;
      Code      : out Network.Errors.Operating_System_Code;
      Listening : Boolean := False)
   is
      Value : aliased C_Event :=
        (Flags =>
           (if Listening
            then Input_Ready
            else
              Input_Ready
              or Output_Ready
              or Peer_Closed_Writing
              or Edge_Triggered),
         Key   => Key);
   begin
      if C_Epoll_Control (Poll, Control_Add, Socket, Value'Access) = 0 then
         Code := 0;
      else
         Code := Last_Error;
      end if;
   end Add_Watch;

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

   ------------------
   -- Close_Socket --
   ------------------

   procedure Close_Socket
     (Poll : Descriptor; Socket : in out Descriptor; Drain : Boolean)
   is
      Buffer  : Ada.Streams.Stream_Element_Array (1 .. 4_096);
      Read    : Signed_Size := 0;
      Result  : Signed_Size;
      Ignored : Interfaces.C.int;
   begin
      if Poll /= No_Descriptor then
         Ignored := C_Epoll_Control (Poll, Control_Delete, Socket, null);
      end if;

      if Drain then
         while Read < Drain_Limit loop
            Result := C_Receive (Socket, Buffer'Address, Buffer'Length, 0);

            exit when Result <= 0;

            Read := Read + Result;
         end loop;
      end if;

      Ignored := C_Close (Socket);
      Socket := No_Descriptor;
   end Close_Socket;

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

   -----------------
   -- Create_Poll --
   -----------------

   procedure Create_Poll
     (Poll : out Descriptor; Code : out Network.Errors.Operating_System_Code)
   is
   begin
      Poll := C_Epoll_Create (Close_On_Exec);

      if Poll < 0 then
         Poll := No_Descriptor;
         Code := Last_Error;
      else
         Code := 0;
      end if;
   end Create_Poll;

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
   begin
      Socket :=
        C_Socket
          (System.OS_Constants.AF_INET,
           System.OS_Constants.SOCK_STREAM
           + Socket_Non_Blocking
           + Close_On_Exec,
           0);

      if Socket < 0 then
         Socket := No_Descriptor;
         Code := Last_Error;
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

   ------------------
   -- Remove_Watch --
   ------------------

   procedure Remove_Watch
     (Poll   : Open_Descriptor;
      Socket : Open_Descriptor;
      Code   : out Network.Errors.Operating_System_Code)
   is
      Value : aliased C_Event := (Flags => 0, Key => 0);
      --  Ignored by the kernel, but required before Linux 2.6.9
   begin
      if C_Epoll_Control (Poll, Control_Delete, Socket, Value'Access) = 0 then
         Code := 0;
      else
         Code := Last_Error;
      end if;
   end Remove_Watch;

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

   ----------
   -- Wait --
   ----------

   procedure Wait
     (Poll    : Open_Descriptor;
      Events  : in out Event_Array;
      Timeout : Milliseconds;
      Last    : out Natural;
      Code    : out Network.Errors.Operating_System_Code)
   is
      Buffer : C_Event_Array (Events'Range);
      Result : constant Interfaces.C.int :=
        C_Epoll_Wait
          (Poll, Buffer'Address, Events'Length, Interfaces.C.int (Timeout));
   begin
      if Result < 0 then
         Last := 0;
         Code := Last_Error;
      else
         Last := Natural (Result);
         Code := 0;

         for Index in 1 .. Last loop
            Events (Index) :=
              (Flags => Buffer (Index).Flags, Key => Buffer (Index).Key);
         end loop;
      end if;
   end Wait;

end Network.Linux;
