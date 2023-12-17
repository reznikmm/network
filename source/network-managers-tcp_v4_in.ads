--  SPDX-FileCopyrightText: 2022-2023 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
-------------------------------------------------------------

with Ada.Streams;
with GNAT.Sockets;
with System.Atomic_Counters;

with Network.Abstract_Connections;
with Network.Streams;

private
package Network.Managers.TCP_V4_In is

   type In_Socket (Manager : not null Manager_Access) is
     limited new Network.Polls.Listener
       and Network.Abstract_Connections.Abstract_Connection with
   record
      Counter      : System.Atomic_Counters.Atomic_Counter;
      Error        : League.Strings.Universal_String;
      Internal     : GNAT.Sockets.Socket_Type;
      Events       : Network.Polls.Event_Set := (others => False);
      --  When In_Event, desired events to watch in Poll, otherwise active
      --  watching events.
      Is_Closed    : Boolean := False;  --  Has been closed already
      In_Event     : Boolean := False;  --  Inside On_Event
      Remote       : Network.Addresses.Address;
      In_Listener  : Network.Streams.Input_Listener_Access;
      Out_Listener : Network.Streams.Output_Listener_Access;
   end record;

   type In_Socket_Access is access all In_Socket;

   overriding procedure Reference (Self : in out In_Socket);
   overriding function Dereference (Self : in out In_Socket) return Boolean;

   overriding function Is_Input_Closed (Self : In_Socket) return Boolean is
     (Self.Is_Closed);

   overriding function Is_Output_Closed (Self : In_Socket) return Boolean is
     (Self.Is_Closed);

   overriding procedure Set_Input_Listener
     (Self  : in out In_Socket;
      Value : Network.Streams.Input_Listener_Access);

   overriding procedure Set_Output_Listener
     (Self  : in out In_Socket;
      Value : Network.Streams.Output_Listener_Access);

   overriding function Has_Input_Listener (Self : In_Socket) return Boolean;
   overriding function Has_Output_Listener (Self : In_Socket) return Boolean;

   overriding procedure On_Event
     (Self   : in out In_Socket;
      Events : Network.Polls.Event_Set);

   overriding procedure Read
     (Self : in out In_Socket;
      Data : out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Write
     (Self : in out In_Socket;
      Data : Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Close_Input (Self : in out In_Socket);
   overriding procedure Close_Output (Self : in out In_Socket);

   overriding function Remote (Self : In_Socket)
     return Network.Addresses.Address is (Self.Remote);

end Network.Managers.TCP_V4_In;
