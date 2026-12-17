--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Ada.Streams;
with Interfaces.C;

with Network.Errors;
with Network.Generic_Listeners;
with Network.Generic_Managers;
with Network.Streams;

procedure Tcp_Echo_Server with SPARK_Mode, No_Return is

   use Ada.Streams;
   use type Interfaces.C.size_t;
   use type Network.Errors.Operating_System_Code;

   type State is record
      Failure_Code : Network.Errors.Operating_System_Code := 0;
   end record;

   package Listeners is new Network.Generic_Listeners (State);

   package Managers is new Network.Generic_Managers (Listeners);

   package Echo is
      type Server is new Managers.Server_Listener with null record;

      Capacity : constant := 16_384;

      type Handler is new Managers.Connection_Listener with null record;

      type Stream_Handler is new Listeners.Stream_Listener with record
         Data  : Stream_Element_Array (1 .. Capacity) := [others => 0];
         First : Stream_Element_Offset range 1 .. Capacity + 1 := 1;
         Last  : Stream_Element_Offset range 0 .. Capacity := 0;
      end record;

      overriding
      procedure Input_Failed
        (Self    : in out Handler;
         Error   : Network.Errors.Error;
         Context : in out State);

      overriding
      procedure Output_Failed
        (Self    : in out Handler;
         Error   : Network.Errors.Error;
         Context : in out State);

      overriding
      procedure Disconnected (Self : in out Handler; Context : in out State);

      overriding
      procedure Connected
        (Self     : in out Handler;
         Stream   : in out Network.Streams.Stream'Class;
         Context  : in out State;
         Listener : out Managers.Stream_Listener_Access);

      overriding
      procedure Rejected
        (Self    : in out Handler;
         Error   : Network.Errors.Error;
         Context : in out State);

      overriding
      procedure Can_Read
        (Self    : in out Stream_Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Context : in out State);

      overriding
      procedure Can_Write
        (Self    : in out Stream_Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Context : in out State);

      overriding
      procedure Input_Closed
        (Self    : in out Stream_Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Error   : Boolean;
         Context : in out State);

      overriding
      procedure Output_Closed
        (Self    : in out Stream_Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Error   : Boolean;
         Context : in out State);

      overriding
      procedure Closed (Self : in out Stream_Handler; Context : in out State);

      overriding
      procedure Accepted
        (Self           : in out Server;
         Remote_Address : Managers.IPv4_Octets;
         Remote_Port    : Managers.Port_Number;
         Context        : in out State;
         Listener       : out Managers.Connection_Listener_Access);

      overriding
      procedure Accept_Failed
        (Self    : in out Server;
         Error   : Network.Errors.Error;
         Context : in out State);

   end Echo;

   package body Echo is

      procedure Input_Failed
        (Self    : in out Handler;
         Error   : Network.Errors.Error;
         Context : in out State)
      is null;

      procedure Output_Failed
        (Self    : in out Handler;
         Error   : Network.Errors.Error;
         Context : in out State)
      is null;

      procedure Disconnected (Self : in out Handler; Context : in out State)
      is null;

      procedure Closed (Self : in out Stream_Handler; Context : in out State)
      is null;

      procedure Rejected
        (Self    : in out Handler;
         Error   : Network.Errors.Error;
         Context : in out State)
      is null;

      procedure Connected
        (Self     : in out Handler;
         Stream   : in out Network.Streams.Stream'Class;
         Context  : in out State;
         Listener : out Managers.Stream_Listener_Access) is
      begin
         Listener := new Stream_Handler;
      end Connected;

      procedure Pump
        (Self   : in out Stream_Handler;
         Stream : in out Network.Streams.Stream'Class);

      --  Drain both edges. When a write stalls, retain the suffix and
      --  resume reading on the next writable edge after flushing it.
      procedure Pump
        (Self   : in out Stream_Handler;
         Stream : in out Network.Streams.Stream'Class)
      is
         Last : Stream_Element_Offset;
      begin
         while not Stream.Is_Output_Closed loop
            if Self.First <= Self.Last then
               Stream.Write (Self.Data (Self.First .. Self.Last), Last);
               exit when Last < Self.First;
               Self.First := Last + 1;
            elsif Stream.Is_Input_Closed then
               Stream.Close_Output;
               exit;
            else
               Stream.Read (Self.Data, Last);
               exit when Last = 0;
               Self.First := 1;
               Self.Last := Last;
            end if;
         end loop;
      end Pump;

      procedure Accepted
        (Self           : in out Server;
         Remote_Address : Managers.IPv4_Octets;
         Remote_Port    : Managers.Port_Number;
         Context        : in out State;
         Listener       : out Managers.Connection_Listener_Access)
      is
         pragma Unreferenced (Self, Remote_Address, Remote_Port, Context);
      begin
         Listener := new Handler;
      end Accepted;

      procedure Accept_Failed
        (Self    : in out Server;
         Error   : Network.Errors.Error;
         Context : in out State)
      is
         pragma Unreferenced (Self);
      begin
         if Error.Code /= 0 then
            Context.Failure_Code := Error.Code;
         end if;
      end Accept_Failed;

      procedure Can_Read
        (Self    : in out Stream_Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Context : in out State)
      is
         pragma Unreferenced (Context);
      begin
         Pump (Self, Stream);
      end Can_Read;

      procedure Can_Write
        (Self    : in out Stream_Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Context : in out State)
      is
         pragma Unreferenced (Context);
      begin
         Pump (Self, Stream);
      end Can_Write;

      procedure Input_Closed
        (Self    : in out Stream_Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Error   : Boolean;
         Context : in out State)
      is
         pragma Unreferenced (Context);
      begin
         if Error then
            Stream.Close;
         else
            Pump (Self, Stream);
         end if;
      end Input_Closed;

      procedure Output_Closed
        (Self    : in out Stream_Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Error   : Boolean;
         Context : in out State)
      is
         pragma Unreferenced (Self, Context);
      begin
         if Error then
            Stream.Close;
         end if;
      end Output_Closed;

   end Echo;

   --  Linux write(2) reads at most Count bytes from Data.
   --  Only the external descriptor is affected. Diagnostics are best effort.
   function Write
     (Descriptor : Interfaces.C.int;
      Data       : String;
      Count      : Interfaces.C.size_t) return Interfaces.C.long
   with
     Import,
     Convention    => C,
     External_Name => "write",
     Global        => null,
     Side_Effects,
     Always_Terminates,
     Pre           => Count = Data'Length;

   --  Linux _exit(2) terminates the process without returning to Ada.
   procedure Terminate_Process (Status : Interfaces.C.int)
   with
     Import,
     Convention    => C,
     External_Name => "_exit",
     Global        => null,
     No_Return;

   procedure Report
     (Operation : String; Code : Network.Errors.Operating_System_Code)
   with No_Return, Pre => Operation'First = 1 and Operation'Length <= 10;

   procedure Report
     (Operation : String; Code : Network.Errors.Operating_System_Code)
   is
      Message : constant String :=
        Operation & " failed with code" & Code'Image & ASCII.LF;

      Written : Interfaces.C.long;

      pragma Unreferenced (Written);
   begin
      Written := Write (2, Message, Message'Length);
      Terminate_Process (1);
   end Report;

   Manager : Managers.Manager (33);
   Context : State;
   Error   : Network.Errors.Optional_Error;
   Server  : Managers.Server_Listener_Access;
begin
   Managers.Initialize (Manager, Error);
   if Error.Is_Error then
      Report ("Initialize", Error.Value.Code);
   end if;

   Server := new Echo.Server;
   Managers.Listen (Manager, "127.0.0.1:8080", Server, Error);
   if Error.Is_Error then
      Managers.Free (Server);
      Managers.Shutdown (Manager, Context);
      Report ("Listen", Error.Value.Code);
   end if;

   while Context.Failure_Code = 0 loop
      pragma Loop_Invariant (Managers.Is_Open (Manager));

      Managers.Process_Events (Manager, Context, 1.0);
   end loop;

   declare
      Code : constant Network.Errors.Operating_System_Code :=
        Context.Failure_Code;
   begin
      Managers.Shutdown (Manager, Context);
      Report ("Accept", Code);
   end;
end Tcp_Echo_Server;
