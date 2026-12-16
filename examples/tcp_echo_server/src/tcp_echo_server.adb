--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Ada.Streams;

with Network.Errors;
with Network.Generic_Managers;
with Network.Streams;

procedure Tcp_Echo_Server with SPARK_Mode is

   use Ada.Streams;
   use type Network.Errors.Operating_System_Code;

   type State is record
      Stop : Boolean := False;
   end record;

   package Managers is new Network.Generic_Managers (State);

   package Echo is
      type Server is new Managers.Server_Listener with null record;

      Capacity : constant := 16_384;

      type Handler is new Managers.Listener with record
         Data : Stream_Element_Array (1 .. Capacity) := [others => 0];
         First : Stream_Element_Offset range 1 .. Capacity + 1 := 1;
         Last : Stream_Element_Offset range 0 .. Capacity := 0;
      end record;

      overriding
      procedure Connected
        (Self    : in out Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Context : in out State);

      overriding
      procedure Rejected
        (Self    : in out Handler;
         Error   : Network.Errors.Error;
         Context : in out State);

      overriding
      procedure Can_Read
        (Self    : in out Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Context : in out State);

      overriding
      procedure Can_Write
        (Self    : in out Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Context : in out State);

      overriding
      procedure Input_Closed
        (Self    : in out Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Error   : Network.Errors.Optional_Error;
         Context : in out State);

      overriding
      procedure Output_Closed
        (Self    : in out Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Error   : Network.Errors.Optional_Error;
         Context : in out State);

      overriding
      procedure Closed
        (Self    : in out Handler;
         Context : in out State);

      overriding
      procedure Create_Listener
        (Self           : in out Server;
         Remote_Address : Managers.IPv4_Octets;
         Remote_Port    : Managers.Port_Number;
         Context        : in out State;
         Listener       : out Managers.Listener_Access);

      overriding
      procedure Accept_Failed
        (Self    : in out Server;
         Error   : Network.Errors.Error;
         Context : in out State);

   end Echo;

   package body Echo is

      procedure Closed
        (Self    : in out Handler;
         Context : in out State) is null;

      procedure Rejected
        (Self    : in out Handler;
         Error   : Network.Errors.Error;
         Context : in out State) is null;

      procedure Connected
        (Self    : in out Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Context : in out State) is null;

      procedure Pump
        (Self : in out Handler; Stream : in out Network.Streams.Stream'Class);

      --  Drain both edges. When a write stalls, retain the suffix and
      --  resume reading on the next writable edge after flushing it.
      procedure Pump
        (Self : in out Handler; Stream : in out Network.Streams.Stream'Class)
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

      procedure Create_Listener
        (Self           : in out Server;
         Remote_Address : Managers.IPv4_Octets;
         Remote_Port    : Managers.Port_Number;
         Context        : in out State;
         Listener       : out Managers.Listener_Access)
      is
         pragma Unreferenced (Self, Remote_Address, Remote_Port, Context);
      begin
         Listener := new Handler;
      end Create_Listener;

      procedure Accept_Failed
        (Self    : in out Server;
         Error   : Network.Errors.Error;
         Context : in out State)
      is
         pragma Unreferenced (Self);
      begin
         if Error.Code /= 0 then
            Context.Stop := True;
         end if;
      end Accept_Failed;

      procedure Can_Read
        (Self    : in out Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Context : in out State)
      is
         pragma Unreferenced (Context);
      begin
         Pump (Self, Stream);
      end Can_Read;

      procedure Can_Write
        (Self    : in out Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Context : in out State)
      is
         pragma Unreferenced (Context);
      begin
         Pump (Self, Stream);
      end Can_Write;

      procedure Input_Closed
        (Self    : in out Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Error   : Network.Errors.Optional_Error;
         Context : in out State)
      is
         pragma Unreferenced (Context);
      begin
         if Error.Is_Error then
            Stream.Close;
         else
            Pump (Self, Stream);
         end if;
      end Input_Closed;

      procedure Output_Closed
        (Self    : in out Handler;
         Stream  : in out Network.Streams.Stream'Class;
         Error   : Network.Errors.Optional_Error;
         Context : in out State)
      is
         pragma Unreferenced (Self, Context);
      begin
         if Error.Is_Error then
            Stream.Close;
         end if;
      end Output_Closed;

   end Echo;

   Manager : Managers.Manager (33);
   Context : State;
   Error   : Network.Errors.Optional_Error;
   Server  : Managers.Server_Listener_Access;
begin
   Managers.Initialize (Manager, Error);
   if not Error.Is_Error then
      Server := new Echo.Server;
      Managers.Listen (Manager, "127.0.0.1:8080", Server, Error);
      if Error.Is_Error then
         Managers.Free (Server);
      else
         while not Context.Stop loop
            pragma Loop_Invariant (Managers.Is_Open (Manager));


            Managers.Process_Events (Manager, Context, 1.0);
         end loop;
      end if;
      Managers.Shutdown (Manager, Context);
   end if;
end Tcp_Echo_Server;
