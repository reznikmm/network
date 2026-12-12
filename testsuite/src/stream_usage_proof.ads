--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

--  Proof-only unit: the Stream contracts let a Listener read until zero
--  bytes and write without a proof failure (AC-04, AC-05). It is proved by
--  gnatprove and never called.

with Ada.Streams;

with Network.Streams;

package Stream_Usage_Proof with SPARK_Mode is

   use type Ada.Streams.Stream_Element_Offset;

   procedure Read_All
     (Stream : in out Network.Streams.Stream'Class;
      Total  : out Ada.Streams.Stream_Element_Count)
   with
     Pre  => not Stream.Is_Input_Closed,
     Post =>
       not Stream.Is_Input_Closed
       and (Stream.Is_Output_Closed = Stream.Is_Output_Closed'Old);
   --  Read until a read returns zero bytes, as a Can_Read callback does

   procedure Close_Input_And_Read_All
     (Stream : in out Network.Streams.Stream'Class;
      Total  : out Ada.Streams.Stream_Element_Count)
   with
     Pre  => not Stream.Is_Input_Closed,
     Post =>
       not Stream.Is_Input_Closed
       and (Stream.Is_Output_Closed = Stream.Is_Output_Closed'Old);
   --  Close_Input keeps the input readable in the same callback

   procedure Write_If_Open
     (Stream : in out Network.Streams.Stream'Class;
      Data   : Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   with
     Pre  =>
       Data'Length > 0
       and Data'First > Ada.Streams.Stream_Element_Offset'First,
     Post =>
       Last <= Data'Last
       and (Stream.Is_Input_Closed = Stream.Is_Input_Closed'Old);
   --  Write after a check of Is_Output_Closed, as a Can_Write callback does

   procedure Write_And_Close
     (Stream : in out Network.Streams.Stream'Class;
      Data   : Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   with
     Pre  =>
       not Stream.Is_Output_Closed
       and Data'Length > 0
       and Data'First > Ada.Streams.Stream_Element_Offset'First,
     Post => Stream.Is_Input_Closed and Stream.Is_Output_Closed;
   --  Write once, then close both directions

end Stream_Usage_Proof;
