--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

with Network.Addresses;
with Network.Linux;

package body Network.Generic_Managers
  with SPARK_Mode
is

   use type Network.Connections.Event_Kind;
   use type Network.Connections.Connection_State;

   procedure Free_Stream is new
     Ada.Unchecked_Deallocation
       (Listeners.Stream_Listener'Class,
        Stream_Listener_Access);

   procedure Release (Self : in out Slot)
   with
     Pre  => not Self'Constrained and Self.Kind in Connecting | Connected,
     Post => Self.Kind = Available;

   -------------
   -- Release --
   -------------

   procedure Release (Self : in out Slot) is
      Listener : Connection_Listener_Access := Self.Listener;
      Handler  : Stream_Listener_Access := Self.Stream_Handler;
   begin
      Self := (Kind => Available);
      Free_Stream (Handler);
      Free (Listener);
   end Release;

   function Has_Pending_Events (Self : Manager) return Boolean
   is (for some Index in Self.Slots'Range =>
         Self.Slots (Index).Kind in Connecting | Connected
         and then Network.Connections.Next_Event
                    (Self.Slots (Index).Connection)
                  /= Network.Connections.No_Event);
   --  Some slot has an event due for delivery

   procedure Deliver
     (Self          : in out Slot;
      Context       : in out Listeners.Context;
      Terminal_Only : Boolean)
   with
     Global => null,
     Pre    => not Self'Constrained,
     Post   => (if Self.Kind'Old /= Listening then Self.Kind /= Listening);
   --  Deliver the pending events of the slot one at a time, including those
   --  caused by operations inside callbacks, and free the Listener after its
   --  terminal callback. Only the slot's own Stream is passed to a callback,
   --  so a callback changes no other slot. With Terminal_Only (Shutdown),
   --  can read and can write are dropped, not delivered.

   procedure End_Slot
     (Self    : in out Slot;
      Poll    : Network.Polls.Poll_Set;
      Context : in out Listeners.Context)
   with
     Global => null,
     Pre    => not Self'Constrained and Network.Polls.Is_Open (Poll),
     Post   => Self.Kind = Available;
   --  Shutdown of one slot (sad.md flow 7): rejected for a connecting
   --  connection, the outstanding end events and closed for a connected
   --  one, then the Listener is freed

   procedure Prepare
     (Self      : Manager;
      Address   : String;
      Value     : out Network.Addresses.Address;
      Free_Slot : out Natural;
      Error     : out Network.Errors.Optional_Error)
   with
     Pre  => not Error'Constrained,
     Post =>
       (if Error.Is_Error
        then Error.Value.Code = 0
        else
          Free_Slot in Self.Slots'Range
          and then Self.Slots (Free_Slot).Kind = Available);

   -------------
   -- Prepare --
   -------------

   procedure Prepare
     (Self      : Manager;
      Address   : String;
      Value     : out Network.Addresses.Address;
      Free_Slot : out Natural;
      Error     : out Network.Errors.Optional_Error)
   is
      Valid : Boolean;
   begin
      Free_Slot := 0;
      Network.Addresses.Parse (Address, Value, Valid);

      if not Valid then
         Error :=
           (Is_Error => True,
            Value    => (Kind => Network.Errors.Invalid_Address, Code => 0));
         return;
      end if;

      for Index in Self.Slots'Range loop
         pragma Loop_Invariant (Free_Slot = 0);

         if Self.Slots (Index).Kind = Available then
            Free_Slot := Index;
            exit;
         end if;
      end loop;

      if Free_Slot = 0 then
         Error :=
           (Is_Error => True,
            Value    =>
              (Kind => Network.Errors.Resources_Exhausted, Code => 0));
         return;
      end if;

      Error := Network.Errors.No_Error;
   end Prepare;

   ------------
   -- Listen --
   ------------

   procedure Listen
     (Self    : in out Open_Manager;
      Address : String;
      Server  : in out Server_Listener_Access;
      Error   : out Network.Errors.Optional_Error)
   is
      Value     : Network.Addresses.Address;
      Free_Slot : Natural;
      Socket    : Network.Listening_Sockets.Socket;
   begin
      Prepare (Self, Address, Value, Free_Slot, Error);
      if not Error.Is_Error then
         Network.Listening_Sockets.Open
           (Socket, Value, Self.Poll, Free_Slot, Error);
         if not Error.Is_Error then
            Self.Slots (Free_Slot) := (Listening, Server, Socket);
            Server := null;
         end if;
      end if;
   end Listen;

   -------------
   -- Connect --
   -------------

   procedure Connect
     (Self     : in out Open_Manager;
      Address  : String;
      Listener : in out Connection_Listener_Access;
      Error    : out Network.Errors.Optional_Error)
   is
      Value     : Network.Addresses.Address;
      Free_Slot : Natural;
   begin
      Prepare (Self, Address, Value, Free_Slot, Error);
      if Error.Is_Error then
         return;
      end if;

      declare
         Connection : Network.Connections.Connection :=
           Network.Connections.Empty;
      begin
         Network.Connections.Open (Connection, Value, Error);

         if Error.Is_Error then
            return;
         end if;

         Network.Connections.Watch (Connection, Self.Poll, Free_Slot, Error);

         if Error.Is_Error then
            Network.Connections.Abandon (Connection);

            pragma Assert (Connection.State = Network.Connections.Closed);

            return;
         end if;

         Self.Slots (Free_Slot) := (Connecting, Listener, null, Connection);
         Listener := null;
      end;
   end Connect;

   -------------
   -- Deliver --
   -------------

   procedure Deliver
     (Self          : in out Slot;
      Context       : in out Listeners.Context;
      Terminal_Only : Boolean)
   is
      use all type Network.Connections.Event_Kind;

      Event : Network.Connections.Event_Kind;
      Error : Network.Errors.Optional_Error;
   begin
      while Self.Kind in Connecting | Slot_Kind'(Connected) loop
         Network.Connections.Take_Event (Self.Connection, Event, Error);

         --  Protect ownership if the transport violates startup ordering.
         if (Event = Network.Connections.Connected
             and then Self.Stream_Handler /= null)
           or else (Event
                    not in No_Event | Network.Connections.Connected | Rejected
                    and then Self.Stream_Handler = null)
         then
            Network.Connections.Abandon (Self.Connection);
            Release (Self);
            exit;
         end if;

         case Event is
            when No_Event                      =>
               exit;

            when Network.Connections.Connected =>
               Self :=
                 (Kind           => Slot_Kind'(Connected),
                  Listener       => Self.Listener,
                  Stream_Handler => null,
                  Connection     => Self.Connection);
               Self.Listener.Connected
                 (Self.Connection, Context, Self.Stream_Handler);

            when Rejected                      =>
               Self.Listener.Rejected (Error.Value, Context);
               Release (Self);

            when Can_Read                      =>
               if not Terminal_Only then
                  Self.Stream_Handler.Can_Read (Self.Connection, Context);
               end if;

            when Can_Write                     =>
               if not Terminal_Only then
                  Self.Stream_Handler.Can_Write (Self.Connection, Context);
               end if;

            when Input_Closed                  =>
               if Error.Is_Error then
                  Self.Listener.Input_Failed (Error.Value, Context);
               end if;

               Self.Stream_Handler.Input_Closed
                 (Self.Connection, Error.Is_Error, Context);

            when Output_Closed                 =>
               if Error.Is_Error then
                  Self.Listener.Output_Failed (Error.Value, Context);
               end if;

               Self.Stream_Handler.Output_Closed
                 (Self.Connection, Error.Is_Error, Context);

            when Closed                        =>
               Self.Stream_Handler.Closed (Context);
               Self.Listener.Disconnected (Context);
               Release (Self);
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

   procedure Admit
     (Self    : in out Open_Manager;
      Index   : Positive;
      Context : in out Listeners.Context)
   with
     Global => null,
     Pre    =>
       Index <= Self.Capacity and then Self.Slots (Index).Kind = Listening;

   -----------
   -- Admit --
   -----------

   procedure Admit
     (Self    : in out Open_Manager;
      Index   : Positive;
      Context : in out Listeners.Context)
   is
      use type Network.Linux.Descriptor;

      Socket  : Network.Linux.Descriptor;
      Remote  : Network.Addresses.Address;
      Error   : Network.Errors.Optional_Error;
      Ignored : Network.Errors.Operating_System_Code;
   begin
      Network.Listening_Sockets.Accept_Peer
        (Self.Slots (Index).Socket, Socket, Remote, Error);

      if Error.Is_Error then
         Self.Slots (Index).Server.Accept_Failed (Error.Value, Context);
         return;
      elsif Socket = Network.Linux.No_Descriptor then
         return;
      end if;

      for Target in Self.Slots'Range loop
         if Self.Slots (Target).Kind = Available then
            declare
               Connection : Network.Connections.Connection :=
                 Network.Connections.Empty;

               Listener : Connection_Listener_Access;
            begin
               Connection.Adopt (Socket, Self.Poll, Target, Error);

               pragma Assert (Socket = Network.Linux.No_Descriptor);

               if Error.Is_Error then
                  Self.Slots (Index).Server.Accept_Failed
                    (Error.Value, Context);
               else
                  Self.Slots (Index).Server.Accepted
                    ([for Position in 1 .. 4 =>
                        Octet (Remote.Host (Position))],
                     Port_Number (Remote.Port),
                     Context,
                     Listener);
                  Self.Slots (Target) :=
                    (Connected, Listener, null, Connection);
               end if;
            end;
            return;
         end if;
      end loop;

      Network.Linux.Close (Socket, Ignored);

      pragma Assert (Socket = Network.Linux.No_Descriptor);

      Self.Slots (Index).Server.Accept_Failed
        ((Network.Errors.Resources_Exhausted, 0), Context);
   end Admit;

   procedure Drain
     (Self : in out Open_Manager; Context : in out Listeners.Context)
   with Global => null;

   -----------
   -- Drain --
   -----------

   procedure Drain
     (Self : in out Open_Manager; Context : in out Listeners.Context) is
   begin
      for Index in Self.Slots'Range loop
         Deliver (Self.Slots (Index), Context, Terminal_Only => False);
      end loop;
   end Drain;

   --------------------
   -- Process_Events --
   --------------------

   procedure Process_Events
     (Self    : in out Open_Manager;
      Context : in out Listeners.Context;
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
            Index : constant Positive := Edge.Slot;
         begin
            if Index <= Self.Capacity
              and then Self.Slots (Index).Kind in Connecting | Connected
            then
               Network.Connections.Handle_Edge
                 (Self.Slots (Index).Connection, Edge);
            end if;
         end;
      end loop;

      --  Reclaim terminal slots before admitting peers. Only listening
      --  registrations survive both passes with the same readiness.
      Drain (Self, Context);

      for Position in 1 .. Count loop
         declare
            Index : constant Positive := Self.Events (Position).Slot;
         begin
            if Index <= Self.Capacity
              and then Self.Slots (Index).Kind = Listening
            then
               Admit (Self, Index, Context);
            end if;
         end;
      end loop;

      Drain (Self, Context);
   end Process_Events;

   --------------
   -- End_Slot --
   --------------

   procedure End_Slot
     (Self    : in out Slot;
      Poll    : Network.Polls.Poll_Set;
      Context : in out Listeners.Context) is
   begin
      if Self.Kind = Listening then
         declare
            Server : Server_Listener_Access := Self.Server;

            Socket : Network.Listening_Sockets.Socket := Self.Socket;
         begin
            Self := (Kind => Available);
            Network.Listening_Sockets.Close (Socket, Poll);

            pragma Assert (not Network.Listening_Sockets.Is_Open (Socket));

            Free (Server);
         end;
      elsif Self.Kind in Connecting | Connected then
         Network.Connections.Finish (Self.Connection);
         Deliver (Self, Context, Terminal_Only => True);

         if Self.Kind in Connecting | Connected then
            --  Not reached: Finish makes the terminal event due, and Deliver
            --  frees the Listener after it. The proof cannot follow the
            --  callbacks, so release what remains here.
            Network.Connections.Abandon (Self.Connection);
            pragma Assert (Self.Connection.State = Network.Connections.Closed);

            Release (Self);
         end if;
      end if;
   end End_Slot;

   --------------
   -- Shutdown --
   --------------

   procedure Shutdown
     (Self : in out Manager; Context : in out Listeners.Context) is
   begin
      for Index in Self.Slots'Range loop
         End_Slot (Self.Slots (Index), Self.Poll, Context);

         pragma
           Loop_Invariant
             (for all Done in Self.Slots'First .. Index =>
                Self.Slots (Done).Kind = Available);
         pragma Loop_Invariant (Is_Open (Self));
      end loop;

      Network.Polls.Close (Self.Poll);
   end Shutdown;

end Network.Generic_Managers;
