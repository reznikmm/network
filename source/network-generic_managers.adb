--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

with Network.Addresses;

package body Network.Generic_Managers
  with SPARK_Mode
is

   -------------
   -- Connect --
   -------------

   procedure Connect
     (Self     : in out Open_Manager;
      Address  : String;
      Listener : in out Listener_Access;
      Error    : out Network.Errors.Optional_Error)
   is
      Value : Network.Addresses.Address;
      Valid : Boolean;
      Free  : Natural := 0;
   begin
      Network.Addresses.Parse (Address, Value, Valid);

      if not Valid then
         Error :=
           (Is_Error => True,
            Value    => (Kind => Network.Errors.Invalid_Address, Code => 0));
         return;
      end if;

      for Index in Self.Slots'Range loop
         pragma Loop_Invariant (Free = 0);

         if Self.Slots (Index).Listener = null then
            Free := Index;
            exit;
         end if;
      end loop;

      if Free = 0 then
         Error :=
           (Is_Error => True,
            Value    =>
              (Kind => Network.Errors.Resources_Exhausted, Code => 0));
         return;
      end if;

      declare
         Connection : Network.Connections.Connection :=
           Self.Slots (Free).Connection;
         --  The closed connection of the free slot, opened apart and moved
         --  back together with the Listener, so that a free slot always
         --  holds a closed connection
      begin
         Network.Connections.Open (Connection, Value, Error);

         if Error.Is_Error then
            return;
         end if;

         Network.Polls.Register
           (Self.Poll,
            Network.Connections.Socket (Connection),
            Network.Polls.Slot_Number (Free),
            Error);

         if Error.Is_Error then
            Network.Connections.Abandon (Connection);
            Self.Slots (Free).Connection := Connection;
            return;
         end if;

         Self.Slots (Free) := (Listener => Listener, Connection => Connection);
         Listener := null;
      end;
   end Connect;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
     (Self : in out Manager; Error : out Network.Errors.Optional_Error) is
   begin
      Network.Polls.Create (Self.Poll, Error);
   end Initialize;

end Network.Generic_Managers;
