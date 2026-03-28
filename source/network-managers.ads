--  SPDX-FileCopyrightText: 2021-2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
-------------------------------------------------------------

with Ada.Containers.Vectors;

with Network.Polls;
with Network.Streams;

package Network.Managers is
   pragma Preelaborate;

   type Manager is tagged limited private;
   --  Network connection manager

   type Connection_Listener is limited interface;
   --  The interface for receiving connection establishment/acceptance
   --  notifications.

   type Connection_Listener_Access is access all Connection_Listener'Class
     with Storage_Size => 0;

   not overriding procedure Connected
     (Self       : in out Connection_Listener;
      Connection : not null Network.Streams.Stream_Access;
      Remote     : Wide_Wide_String) is abstract;
   --  This procedure is called when the connection manager has accepted an
   --  incoming connection or established an outgoing connection.

   not overriding procedure Rejected
     (Self   : in out Connection_Listener;
      Error  : Wide_Wide_String;
      Remote : Wide_Wide_String) is null;
   --  This procedure is called when the connection manager has failed to
   --  establish an outgoing connection.

   procedure Initialize (Self : in out Manager'Class);
   --  Call Initialize before use

   function Connect
     (Self     : in out Manager'Class;
      Address  : Wide_Wide_String;
      Listener : not null Connection_Listener_Access;
      Options  : Wide_Wide_String := "") return Wide_Wide_String;
   --  Try to connect to given address asynchronously. Notify the listener
   --  when connection established or rejected. Once notified, the listener is
   --  no longer in use and can be deleted. Options are protocol dependent.

   function Listen
     (Self     : in out Manager'Class;
      Address  : Wide_Wide_String;
      Listener : not null Connection_Listener_Access;
      Options  : Wide_Wide_String := "") return Wide_Wide_String;
   --  Make manager to listen given network addresses and call listener on
   --  new incoming connection. Return Error if some address isn't supported.
   --  Options are protocol dependent.

   procedure Delete
     (Self   : in out Manager;
      Stream : not null Network.Streams.Stream_Access)
     with Pre => Stream.Is_Input_Closed and Stream.Is_Output_Closed;

   procedure Process_Events
     (Self    : in out Manager'Class;
      Timeout : Duration);
   --  Run manager for specified time or till some event occurs.

private

   type Abstract_Connection is limited interface;

   not overriding function Get_Stream
     (Self : in out Abstract_Connection)
      return Network.Streams.Stream_Access is abstract;

   not overriding procedure Release
     (Self : in out Abstract_Connection) is null;

   type Connection_Access is access all Abstract_Connection'Class;
   type Protocol is limited interface;
   type Protocol_Access is access all Protocol'Class with Storage_Size => 0;

   not overriding function Can_Listen
     (Self    : Protocol;
      Address : Wide_Wide_String) return Boolean is abstract;

   not overriding function Can_Connect
     (Self    : Protocol;
      Address : Wide_Wide_String) return Boolean is abstract;

   not overriding function Listen
     (Self     : in out Protocol;
      Address  : Wide_Wide_String;
      Listener : not null Connection_Listener_Access;
      Options  : Wide_Wide_String)
      return Wide_Wide_String is abstract;

   not overriding function Connect
     (Self     : in out Protocol;
      Address  : Wide_Wide_String;
      Listener : not null Connection_Listener_Access;
      Options  : Wide_Wide_String) return Wide_Wide_String is abstract;

   procedure Register
     (Self     : in out Manager;
      Protocol : not null Protocol_Access);

   package Protocol_Vectors is new Ada.Containers.Vectors
     (Positive, Protocol_Access);

   package Connection_Vectors is new Ada.Containers.Vectors
     (Positive, Connection_Access);

   type Manager is tagged limited record
      Poll    : Network.Polls.Poll;
      Proto   : Protocol_Vectors.Vector;
      Active  : Connection_Vectors.Vector;
      Deleted : Connection_Vectors.Vector;
   end record;

   procedure New_Connection
     (Self       : in out Manager'Class;
      Connection : not null Connection_Access);

   procedure Delete_Connection
     (Self       : in out Manager'Class;
      Connection : not null Connection_Access);

   type Manager_Access is access all Network.Managers.Manager;

end Network.Managers;
