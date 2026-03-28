--  SPDX-FileCopyrightText: 2021-2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
-------------------------------------------------------------

pragma Ada_2022;

with Ada.Unchecked_Deallocation;

package body Network.Managers is

   procedure Free is new Ada.Unchecked_Deallocation
     (Abstract_Connection'Class, Connection_Access);

   -------------
   -- Connect --
   -------------

   function Connect
     (Self     : in out Manager'Class;
      Address  : Wide_Wide_String;
      Listener : not null Connection_Listener_Access;
      Options  : Wide_Wide_String := "") return Wide_Wide_String is
   begin
      for Item of Self.Proto when Item.Can_Connect (Address)  loop
         return Item.Connect (Address, Listener, Options);
      end loop;

      return "Unknown protocol";
   end Connect;

   ------------
   -- Delete --
   ------------

   procedure Delete
     (Self   : in out Manager;
      Stream : not null Network.Streams.Stream_Access)
   is
      use type Network.Streams.Stream_Access;
   begin
      for Item of Self.Active when Item.Get_Stream = Stream loop
         Self.Deleted.Append (Item);
         exit;
      end loop;
   end Delete;

   -----------------------
   -- Delete_Connection --
   -----------------------

   procedure Delete_Connection
     (Self       : in out Manager'Class;
      Connection : not null Connection_Access) is
   begin
      Self.Deleted.Append (Connection);
   end Delete_Connection;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize (Self : in out Manager'Class) is
   begin
      Self.Poll.Initialize;
   end Initialize;

   ------------
   -- Listen --
   ------------

   function Listen
     (Self     : in out Manager'Class;
      Address  : Wide_Wide_String;
      Listener : not null Connection_Listener_Access;
      Options  : Wide_Wide_String := "") return Wide_Wide_String is
   begin
      for Item of Self.Proto when Item.Can_Listen (Address)  loop
         return Item.Listen (Address, Listener, Options);
      end loop;

      return "Unknown protocol";
   end Listen;

   --------------------
   -- New_Connection --
   --------------------

   procedure New_Connection
     (Self       : in out Manager'Class;
      Connection : not null Connection_Access) is
   begin
      Self.Active.Append (Connection);
   end New_Connection;

   --------------------
   -- Process_Events --
   --------------------

   procedure Process_Events
     (Self    : in out Manager'Class;
      Timeout : Duration)
   is
      Deleted : Connection_Vectors.Vector;
   begin
      Self.Poll.Wait (Timeout);

      Deleted.Move (Source => Self.Deleted);

      for J of Deleted loop
         J.Release;
         Free (J);
      end loop;
   end Process_Events;

   --------------
   -- Register --
   --------------

   procedure Register
     (Self     : in out Manager;
      Protocol : not null Protocol_Access) is
   begin
      Self.Proto.Append (Protocol);
   end Register;

end Network.Managers;
