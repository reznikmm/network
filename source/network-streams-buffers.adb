--  SPDX-FileCopyrightText: 2023 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
----------------------------------------------------------------

with Ada.Unchecked_Deallocation;

package body Network.Streams.Buffers is

   procedure Free is new Ada.Unchecked_Deallocation
     (Ada.Streams.Stream_Element_Array, Stream_Element_Array_Access);

   -----------
   -- Close --
   -----------

   overriding procedure Close_Input (Self : in out Buffer_Input_Stream) is
   begin
      Free (Self.Data);
   end Close_Input;

   --------------
   -- Finalize --
   --------------

   overriding procedure Finalize (Self : in out Buffer_Input_Stream) is
   begin
      Free (Self.Data);
   end Finalize;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
     (Self : in out Buffer_Input_Stream'Class;
      Data : Ada.Streams.Stream_Element_Array) is
   begin
      Self.Data := new Ada.Streams.Stream_Element_Array'(Data);
      Self.First := Data'First;
   end Initialize;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Self : in out Buffer_Input_Stream;
      Data : out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset)
   is
      Left : constant Ada.Streams.Stream_Element_Count :=
        (if Self.Data = null then 0
         else Self.Data'Last - Self.First + 1);

      Limit : constant Ada.Streams.Stream_Element_Count :=
        Ada.Streams.Stream_Element_Count'Min (Data'Length, Left);
   begin
      Last := Data'First + Limit - 1;

      if Limit > 0 then
         Data (Data'First .. Last) :=
           Self.Data (Self.First .. Self.First + Limit - 1);

         Self.First := Self.First + Limit;
      else
         Free (Self.Data);
         Self.Down.Input_Closed (League.Strings.Empty_Universal_String);
      end if;
   end Read;

   ------------------------
   -- Set_Input_Listener --
   ------------------------

   overriding procedure Set_Input_Listener
     (Self     : in out Buffer_Input_Stream;
      Listener : Network.Streams.Input_Listener_Access) is
   begin
      Self.Down := Listener;

      if Listener.Assigned and then not Self.Is_Input_Closed then
         Listener.Can_Read;
      end if;
   end Set_Input_Listener;

end Network.Streams.Buffers;
