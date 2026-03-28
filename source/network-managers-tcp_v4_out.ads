--  SPDX-FileCopyrightText: 2021-2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
-------------------------------------------------------------

with Ada.Streams;
with Ada.Strings.Wide_Wide_Unbounded;
with Interfaces.C;

with Network.Streams;

private
package Network.Managers.TCP_V4_Out is

   use type Interfaces.C.int;
   use type Network.Streams.Input_Listener_Access;
   use type Network.Streams.Output_Listener_Access;

   type Out_Socket (Manager : not null Manager_Access) is
   limited new Network.Polls.Listener
     and Network.Streams.Stream
     and Abstract_Connection with
   record
      Callback   : Network.Managers.Connection_Listener_Access := null;
      Error      : Ada.Strings.Wide_Wide_Unbounded.Unbounded_Wide_Wide_String;
      Remote     : Ada.Strings.Wide_Wide_Unbounded.Unbounded_Wide_Wide_String;
      Internal   : Interfaces.C.int := -1;
      Events     : Network.Polls.Event_Set := (others => False);
      --  When In_Event, desired events to watch in Poll, otherwise active
      --  watching events.
      In_Closed  : Boolean := False;
      Out_Closed : Boolean := False;
      In_Event   : Boolean := False;  --  Inside On_Event
      Can_Read   : Boolean := False;
      Can_Write  : Boolean := False;
      In_Listener  : Network.Streams.Input_Listener_Access := null;
      Out_Listener : Network.Streams.Output_Listener_Access := null;
      Listener     : Network.Streams.Listener_Access := null;
   end record;

   type Out_Socket_Access is access all Out_Socket;

   overriding function Is_Input_Closed (Self : Out_Socket) return Boolean is
     (Self.In_Closed);

   overriding function Is_Output_Closed (Self : Out_Socket) return Boolean is
     (Self.Out_Closed);

   overriding procedure Set_Input_Listener
     (Self  : in out Out_Socket;
      Value : Network.Streams.Input_Listener_Access);

   overriding procedure Set_Output_Listener
     (Self  : in out Out_Socket;
      Value : Network.Streams.Output_Listener_Access);

   overriding procedure Set_Listener
     (Self  : in out Out_Socket;
      Value : Network.Streams.Listener_Access);

   overriding function Has_Input_Listener
     (Self : Out_Socket) return Boolean is
       (Self.In_Listener /= null);

   overriding function Has_Output_Listener
     (Self : Out_Socket) return Boolean is
       (Self.Out_Listener /= null);

   overriding procedure On_Event
     (Self   : in out Out_Socket;
      Events : Network.Polls.Event_Set);

   overriding procedure Read
     (Self : in out Out_Socket;
      Data : out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Write
     (Self : in out Out_Socket;
      Data : Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Close_Input (Self : in out Out_Socket);
   overriding procedure Close_Output (Self : in out Out_Socket);

   overriding procedure Release (Self : in out Out_Socket);

   overriding function Can_Write (Self : Out_Socket) return Boolean is
     (Self.Can_Write);

   overriding function Can_Read (Self : Out_Socket) return Boolean is
     (Self.Can_Read);

   overriding function Get_Stream (Self : in out Out_Socket)
     return Network.Streams.Stream_Access is (Self'Unchecked_Access);

end Network.Managers.TCP_V4_Out;
