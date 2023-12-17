--  SPDX-FileCopyrightText: 2023 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
----------------------------------------------------------------

package body Network.Streams.Concatenations is

   --------------
   -- Can_Read --
   --------------

   overriding procedure Can_Read
     (Self : in out Concatenation_Input_Listener)
   is
      Parent : Concatenation_Input_Stream renames Self.Parent.all;
      Me     : constant Concatenation_Input_Listener_Access :=
        Self'Unchecked_Access;

   begin
      Self.Can_Read := True;

      if Parent.Pair (Parent.Active)'Access = Me
        and then Parent.Down.Assigned
      then
         Parent.Down.Can_Read;
      end if;
   end Can_Read;

   -----------
   -- Close --
   -----------

   overriding procedure Close_Input
     (Self : in out Concatenation_Input_Stream) is
   begin
      Self.Is_Closed := True;

      for X of Self.Pair loop
         if not X.Stream.Is_Input_Closed then
            X.Stream.Close_Input;
         end if;
      end loop;
   end Close_Input;

   ------------
   -- Closed --
   ------------

   overriding procedure Input_Closed
     (Self  : in out Concatenation_Input_Listener;
      Error : League.Strings.Universal_String)
   is
      Parent : Concatenation_Input_Stream renames Self.Parent.all;
      Me     : constant Concatenation_Input_Listener_Access :=
        Self'Unchecked_Access;

      procedure Close_All (Error : League.Strings.Universal_String);

      ---------------
      -- Close_All --
      ---------------

      procedure Close_All (Error : League.Strings.Universal_String) is
      begin
         Parent.Is_Closed := True;

         for X of Parent.Pair loop
            if not X.Stream.Is_Input_Closed then
               X.Stream.Close_Input;
            end if;
         end loop;

         if Parent.Down.Assigned then
            Parent.Down.Input_Closed (Error);
         else
            Parent.Error := Error;
         end if;
      end Close_All;

   begin
      if Parent.Is_Closed then
         null;  --  Nothing to do if we are closed
      elsif Parent.Pair (Parent.Active)'Access /= Me then
         Self.Error := Error;
      elsif Parent.Active = Parent.Pair'Last or not Error.Is_Empty then
         Close_All (Error);
      else
         Parent.Active := Parent.Active + 1;

         if Parent.Pair (Parent.Active).Stream.Is_Input_Closed or else
           not Parent.Pair (Parent.Active).Error.Is_Empty
         then
            Close_All (Parent.Pair (Parent.Active).Error);
         end if;
      end if;
   end Input_Closed;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
     (Self  : in out Concatenation_Input_Stream'Class;
      Left  : in out Network.Streams.Input_Stream'Class;
      Right : in out Network.Streams.Input_Stream'Class) is
   begin
      Self.Pair (1).Stream := Left'Unchecked_Access;
      Self.Pair (2).Stream := Right'Unchecked_Access;
      Self.Active := 1;
      Self.Down := null;
      Self.Is_Closed := Left.Is_Input_Closed and then Right.Is_Input_Closed;

      for X of Self.Pair loop
         X.Parent := Self'Unchecked_Access;
         X.Can_Read := False;

         X.Stream.Set_Input_Listener (X'Unchecked_Access);
      end loop;
   end Initialize;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Self : in out Concatenation_Input_Stream;
      Data : out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset)
   is
      use type Ada.Streams.Stream_Element_Offset;
   begin
      while Self.Pair (Self.Active).Can_Read loop
         declare
            Active : constant Positive := Self.Active;
         begin
            Self.Pair (Active).Stream.Read (Data, Last);
            --  Read could close Active and increment Self.Active

            if Last < Data'First then
               Self.Pair (Active).Can_Read := False;
            else
               exit;
            end if;
         end;
      end loop;
   end Read;

   ------------------------
   -- Set_Input_Listener --
   ------------------------

   overriding procedure Set_Input_Listener
     (Self     : in out Concatenation_Input_Stream;
      Listener : Network.Streams.Input_Listener_Access) is
   begin
      Self.Down := Listener;

      if Self.Is_Closed then
         Listener.Input_Closed (Self.Error);
      elsif Self.Pair (Self.Active).Can_Read then
         Listener.Can_Read;
      end if;
   end Set_Input_Listener;

end Network.Streams.Concatenations;
