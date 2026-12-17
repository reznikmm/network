--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

--  The example client of the library (AC-13): an echo Listener, its Context
--  and the instantiation of Network.Generic_Managers, written as an
--  Application developer would, in SPARK and without an exception handler.
--  The testsuite runs it against a loopback peer (AC-15).

with Ada.Streams;

with Network.Generic_Listeners;
with Network.Generic_Managers;

package Example_Clients
  with SPARK_Mode
is

   use type Ada.Streams.Stream_Element_Offset;

   Payload_Length : constant Ada.Streams.Stream_Element_Count := 3_000;

   Payload : constant Ada.Streams.Stream_Element_Array (1 .. Payload_Length) :=
     [for Index in 1 .. Payload_Length =>
        Ada.Streams.Stream_Element (Index mod 251)];
   --  The bytes the client writes

   Reply_Capacity : constant Ada.Streams.Stream_Element_Count := 8_192;

   subtype Reply_Count is
     Ada.Streams.Stream_Element_Count range 0 .. Reply_Capacity;

   Log_Capacity : constant := 256;

   type Event_Kind is
     (Connected,
      Rejected,
      Can_Read,
      Can_Write,
      Input_Closed,
      Output_Closed,
      Closed);

   type Event_Counts is array (Event_Kind) of Natural;

   type Event_Log is array (1 .. Log_Capacity) of Event_Kind;

   type Counter_Context is record
      Log                    : Event_Log := [others => Connected];
      --  The events in order; an event equal to the previous one is not
      --  logged again
      Log_Length             : Natural range 0 .. Log_Capacity := 0;
      Log_Dropped            : Boolean := False;
      --  An event did not fit into the log
      Counts                 : Event_Counts := [others => 0];
      --  The number of events of each kind, repeats included
      Seen_Any               : Boolean := False;
      Last_Event             : Event_Kind := Connected;
      --  The last event, whether logged or not
      Reply                  :
        Ada.Streams.Stream_Element_Array (1 .. Reply_Capacity) :=
          [others => 0];
      Reply_Length           : Reply_Count := 0;
      --  The bytes read from the peer, in order
      Reply_Lost             : Boolean := False;
      --  A byte did not fit into Reply
      Closed_Before_Shutdown : Boolean := False;
      --  Closed was delivered by Process_Events, before Shutdown
   end record;

   package Listeners is new Network.Generic_Listeners (Counter_Context);

   package Managers is new Network.Generic_Managers (Listeners);

   procedure Run
     (Manager : in out Managers.Manager;
      Context : in out Counter_Context;
      Address : String)
   with
     Pre  =>
       not Managers.Is_Open (Manager)
       and not Managers.Holds_Listeners (Manager),
     Post =>
       not Managers.Is_Open (Manager)
       and not Managers.Holds_Listeners (Manager);
   --  Connect to Address, write Payload, read the reply until the peer ends
   --  its output, close, and shut the Manager down. At most about 10 seconds.

end Example_Clients;
