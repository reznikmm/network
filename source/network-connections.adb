--  SPDX-FileCopyrightText: 2021-2023 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
-------------------------------------------------------------

with Ada.Unchecked_Deallocation;
with System.Storage_Elements;

with League.Strings;

package body Network.Connections is

   ------------
   -- Adjust --
   ------------

   overriding procedure Adjust (Self : in out Connection) is
   begin
      if Self.Object /= null then
         Self.Object.Reference;
      end if;
   end Adjust;

   -----------
   -- Close --
   -----------

   overriding procedure Close_Input (Self : in out Connection) is
   begin
      if Self.Object /= null and then not Self.Object.Is_Input_Closed then
         Self.Object.Close_Input;
      end if;
   end Close_Input;

   ------------------
   -- Close_Output --
   ------------------

   overriding procedure Close_Output (Self : in out Connection) is
   begin
      if Self.Object /= null and then not Self.Object.Is_Output_Closed then
         Self.Object.Close_Output;
      end if;
   end Close_Output;

   --------------
   -- Finalize --
   --------------

   overriding procedure Finalize (Self : in out Connection) is

      procedure Free is new Ada.Unchecked_Deallocation
        (Network.Abstract_Connections.Abstract_Connection'Class,
         Connection_Access);

   begin
      if Self.Object /= null and then Self.Object.Dereference then
         Self.Close_Input;
         Self.Close_Output;
         Free (Self.Object);
      end if;

      Self.Object := null;
   end Finalize;

   ----------
   -- Hash --
   ----------

   function Hash (Self : Connection) return Ada.Containers.Hash_Type is
   begin
      if Self.Object = null then
         return 0;
      else
         return Ada.Containers.Hash_Type'Mod
           (System.Storage_Elements.To_Integer (Self.Object.all'Address));
      end if;
   end Hash;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Self : in out Connection;
      Data : out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset) is
   begin
      if Self.Object = null then
         Last := Ada.Streams.Stream_Element_Offset'Pred (Data'First);
      else
         Self.Object.Read (Data, Last);
      end if;
   end Read;

   ------------
   -- Remote --
   ------------

   not overriding function Remote (Self : Connection)
      return Network.Addresses.Address is (Self.Object.Remote);

   ------------------------
   -- Set_Input_Listener --
   ------------------------

   overriding procedure Set_Input_Listener
     (Self     : in out Connection;
      Listener : Network.Streams.Input_Listener_Access) is
   begin
      if Self.Object /= null then
         Self.Object.Set_Input_Listener (Listener);
      elsif Listener.Assigned then
         Listener.Input_Closed (League.Strings.Empty_Universal_String);
      end if;
   end Set_Input_Listener;

   ------------------
   -- Set_Listener --
   ------------------

   procedure Set_Listener
     (Self  : in out Connection'Class;
      Value : Listener_Access) is
   begin
      Self.Set_Input_Listener
        (Network.Streams.Input_Listener_Access (Value));

      Self.Set_Output_Listener
        (Network.Streams.Output_Listener_Access (Value));
   end Set_Listener;

   -------------------------
   -- Set_Output_Listener --
   -------------------------

   overriding procedure Set_Output_Listener
     (Self     : in out Connection;
      Listener : Network.Streams.Output_Listener_Access) is
   begin
      if Self.Object /= null then
         Self.Object.Set_Output_Listener (Listener);
      elsif Listener.Assigned then
         Listener.Output_Closed (League.Strings.Empty_Universal_String);
      end if;
   end Set_Output_Listener;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Self : in out Connection;
      Data : Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset) is
   begin
      if Self.Object = null then
         Last := Ada.Streams.Stream_Element_Offset'Pred (Data'First);
      else
         Self.Object.Write (Data, Last);
      end if;
   end Write;

end Network.Connections;
