--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

with Network.Addresses;

package body Network.Generic_Managers
  with SPARK_Mode
is

   use type Network.Connections.Event_Kind;

   function Has_Pending_Events (Self : Manager) return Boolean
   is (for some Index in Self.Slots'Range =>
         Network.Connections.Next_Event (Self.Slots (Index).Connection)
         /= Network.Connections.No_Event);
   --  Some slot has an event due for delivery

   procedure Deliver
     (Self          : in out Slot;
      Context       : in out Generic_Managers.Context;
      Terminal_Only : Boolean)
   with Global => null;
   --  Deliver the pending events of the slot one at a time, including those
   --  caused by operations inside callbacks, and free the Listener after its
   --  terminal callback. Only the slot's own Stream is passed to a callback,
   --  so a callback changes no other slot. With Terminal_Only (Shutdown),
   --  can read and can write are dropped, not delivered.

   procedure End_Slot
     (Self : in out Slot; Context : in out Generic_Managers.Context)
   with Global => null, Post => Self.Listener = null;
   --  Shutdown of one slot (sad.md flow 7): rejected for a connecting
   --  connection, the outstanding end events and closed for a connected
   --  one, then the Listener is freed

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

   -------------
   -- Deliver --
   -------------

   procedure Deliver
     (Self          : in out Slot;
      Context       : in out Generic_Managers.Context;
      Terminal_Only : Boolean)
   is
      use all type Network.Connections.Event_Kind;

      Event : Network.Connections.Event_Kind;
      Error : Network.Errors.Optional_Error;
   begin
      while Self.Listener /= null loop
         Network.Connections.Take_Event (Self.Connection, Event, Error);

         case Event is
            when No_Event      =>
               exit;

            when Connected     =>
               Self.Listener.Connected (Self.Connection, Context);

            when Rejected      =>
               Self.Listener.Rejected (Error.Value, Context);
               Free (Self.Listener);

            when Can_Read      =>
               if not Terminal_Only then
                  Self.Listener.Can_Read (Self.Connection, Context);
               end if;

            when Can_Write     =>
               if not Terminal_Only then
                  Self.Listener.Can_Write (Self.Connection, Context);
               end if;

            when Input_Closed  =>
               Self.Listener.Input_Closed (Self.Connection, Error, Context);

            when Output_Closed =>
               Self.Listener.Output_Closed (Self.Connection, Error, Context);

            when Closed        =>
               Self.Listener.Closed (Context);
               Free (Self.Listener);
         end case;
      end loop;
   end Deliver;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
     (Self : in out Manager; Error : out Network.Errors.Optional_Error) is
   begin
      Network.Polls.Create (Self.Poll, Error);
   end Initialize;

   --------------------
   -- Process_Events --
   --------------------

   procedure Process_Events
     (Self    : in out Open_Manager;
      Context : in out Generic_Managers.Context;
      Timeout : Duration)
   is
      Count : Natural;
   begin
      Network.Polls.Wait
        (Self.Poll,
         (if Has_Pending_Events (Self) then 0.0 else Timeout),
         Self.Events,
         Count);

      for Position in 1 .. Count loop
         declare
            Edge  : constant Network.Polls.Poll_Event :=
              Self.Events (Position);
            Index : constant Positive := Positive (Edge.Slot);
         begin
            if Index <= Self.Capacity
              and then Self.Slots (Index).Listener /= null
            then
               Network.Connections.Handle_Edge
                 (Self.Slots (Index).Connection, Edge);
            end if;
         end;
      end loop;

      for Index in Self.Slots'Range loop
         Deliver (Self.Slots (Index), Context, Terminal_Only => False);
      end loop;
   end Process_Events;

   --------------
   -- End_Slot --
   --------------

   procedure End_Slot
     (Self : in out Slot; Context : in out Generic_Managers.Context) is
   begin
      if Self.Listener /= null then
         Network.Connections.Finish (Self.Connection);
         Deliver (Self, Context, Terminal_Only => True);

         if Self.Listener /= null then
            --  Not reached: Finish makes the terminal event due, and Deliver
            --  frees the Listener after it. The proof cannot follow the
            --  callbacks, so release what remains here.
            Network.Connections.Abandon (Self.Connection);
            Free (Self.Listener);
         end if;
      end if;
   end End_Slot;

   --------------
   -- Shutdown --
   --------------

   procedure Shutdown
     (Self : in out Manager; Context : in out Generic_Managers.Context) is
   begin
      for Index in Self.Slots'Range loop
         End_Slot (Self.Slots (Index), Context);

         pragma
           Loop_Invariant
             (for all Done in Self.Slots'First .. Index =>
                Self.Slots (Done).Listener = null);
         pragma Loop_Invariant (Is_Open (Self));
      end loop;

      Network.Polls.Close (Self.Poll);
   end Shutdown;

end Network.Generic_Managers;
