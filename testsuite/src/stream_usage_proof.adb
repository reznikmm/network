--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

package body Stream_Usage_Proof with SPARK_Mode is

   ------------------------------
   -- Close_Input_And_Read_All --
   ------------------------------

   procedure Close_Input_And_Read_All
     (Stream : in out Network.Streams.Stream'Class;
      Total  : out Ada.Streams.Stream_Element_Count) is
   begin
      Stream.Close_Input;
      Read_All (Stream, Total);
   end Close_Input_And_Read_All;

   --------------
   -- Read_All --
   --------------

   procedure Read_All
     (Stream : in out Network.Streams.Stream'Class;
      Total  : out Ada.Streams.Stream_Element_Count)
   is
      Output_Closed : constant Boolean := Stream.Is_Output_Closed;
      Buffer        : Ada.Streams.Stream_Element_Array (1 .. 1024) :=
        [others => 0];
      Last          : Ada.Streams.Stream_Element_Offset;
   begin
      Total := 0;

      loop
         pragma Loop_Invariant (not Stream.Is_Input_Closed);
         pragma Loop_Invariant (Stream.Is_Output_Closed = Output_Closed);

         Stream.Read (Buffer, Last);

         exit when Last < Buffer'First;

         if Total <= Ada.Streams.Stream_Element_Count'Last - Last then
            Total := Total + Last;
         end if;
      end loop;
   end Read_All;

   ---------------------
   -- Write_And_Close --
   ---------------------

   procedure Write_And_Close
     (Stream : in out Network.Streams.Stream'Class;
      Data   : Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset) is
   begin
      Stream.Write (Data, Last);
      Stream.Close;
   end Write_And_Close;

   -------------------
   -- Write_If_Open --
   -------------------

   procedure Write_If_Open
     (Stream : in out Network.Streams.Stream'Class;
      Data   : Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset) is
   begin
      if Stream.Is_Output_Closed then
         Last := Data'First - 1;
      else
         Stream.Write (Data, Last);
      end if;
   end Write_If_Open;

end Stream_Usage_Proof;
