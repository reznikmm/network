with Ada.Characters.Conversions;
with Ada.Containers.Doubly_Linked_Lists;
with Ada.Streams;

with GNAT.Sockets;

with Network.Managers;
with Network.Managers.TCP_V4;
with Network.Streams;

package body Tests.Connect is

   package Listeners is

      type Event_Kind is
        (Can_Write, Can_Read, In_Closed, Out_Closed, Closed);

      type Event (Kind : Event_Kind := Event_Kind'First) is null record;

      package Event_Lists is
        new Ada.Containers.Doubly_Linked_Lists (Event);

      type Listener is new Network.Streams.Listener with record
         Stream : Network.Streams.Stream_Access; -- associated network stream
         Events : Event_Lists.List;              -- history of received events
      end record;

      overriding procedure Input_Closed
        (Self  : in out Listener;
         Error : Wide_Wide_String);

      overriding procedure Can_Read
        (Self : in out Listener);

      overriding procedure Output_Closed
        (Self  : in out Listener;
         Error : Wide_Wide_String);

      overriding procedure Can_Write
        (Self : in out Listener);

      overriding procedure Closed
        (Self  : in out Listener;
         Error : Wide_Wide_String);

      type Connection_Listener is
        new Network.Managers.Connection_Listener with record
         Listener : aliased Listeners.Listener; -- stream event listener
         Rejected : Boolean := False; -- set True when connection refused
      end record;

      overriding procedure Connected
        (Self       : in out Connection_Listener;
         Connection : not null Network.Streams.Stream_Access;
         Remote     : Wide_Wide_String);

      overriding procedure Rejected
        (Self   : in out Connection_Listener;
         Error  : Wide_Wide_String;
         Remote : Wide_Wide_String);

   end Listeners;

   package body Listeners is

      overriding procedure Can_Read (Self : in out Listener) is
         use type Ada.Streams.Stream_Element_Offset;
         Data : Ada.Streams.Stream_Element_Array (1 .. 16);
         Last : Ada.Streams.Stream_Element_Offset;
      begin
         Self.Events.Append (Event'(Kind => Can_Read)); -- record first
         loop
            Self.Stream.Read (Data, Last); -- zero return fires Input_Closed
            exit when Last < Data'First; -- EAGAIN or EOF
         end loop;
      end Can_Read;

      overriding procedure Can_Write (Self : in out Listener) is
         use type Ada.Streams.Stream_Element_Offset;
         Data : constant Ada.Streams.Stream_Element_Array :=
           (Character'Pos ('a'),
            Character'Pos ('b'),
            Character'Pos ('d'));
         Last : Ada.Streams.Stream_Element_Offset;
      begin
         Self.Stream.Write (Data, Last); -- send three bytes to server
         pragma Assert (Last = Data'Last);
         Self.Events.Append (Event'(Kind => Can_Write)); -- record after write
      end Can_Write;

      overriding procedure Closed
        (Self  : in out Listener;
         Error : Wide_Wide_String) is
      begin
         Self.Events.Append (Event'(Kind => Closed)); -- both closed
      end Closed;

      overriding procedure Connected
        (Self       : in out Connection_Listener;
         Connection : not null Network.Streams.Stream_Access;
         Remote     : Wide_Wide_String) is
      begin
         Self.Listener.Stream := Connection;
         Connection.Set_Listener
           (Self.Listener'Unchecked_Access); -- fires Can_Write if ready
      end Connected;

      overriding procedure Input_Closed
        (Self  : in out Listener;
         Error : Wide_Wide_String) is
      begin
         Self.Events.Append (Event'(Kind => In_Closed)); -- input closed
         Self.Stream.Close_Output; -- close write in response to server close
      end Input_Closed;

      overriding procedure Output_Closed
        (Self  : in out Listener;
         Error : Wide_Wide_String) is
      begin
         Self.Events.Append (Event'(Kind => Out_Closed)); -- output closed
      end Output_Closed;

      overriding procedure Rejected
        (Self   : in out Connection_Listener;
         Error  : Wide_Wide_String;
         Remote : Wide_Wide_String) is
      begin
         Self.Rejected := True; -- outgoing connection was refused
      end Rejected;

   end Listeners;

   -----------
   -- First --
   -----------

   procedure First (T : in out Trendy_Test.Operation'Class) is
      use type Ada.Containers.Count_Type;
      use type Listeners.Event_Lists.List;

      Expected         : Listeners.Event_Lists.List; -- expected sequence
      Listening_Socket : GNAT.Sockets.Socket_Type;    -- server socket
      Client_Socket    : GNAT.Sockets.Socket_Type;    -- accepted connection
      Server_Address   : GNAT.Sockets.Sock_Addr_Type; -- bound address
      Client_Address   : GNAT.Sockets.Sock_Addr_Type; -- remote address
      Manager          : Network.Managers.Manager;
      Connection       : aliased Listeners.Connection_Listener;
   begin
      T.Register (Parallelize => False);

      --  Expected sequence: client writes, then reads server reply until EOF,
      --  closes its output in response, and the connection closes fully.
      Expected.Append (Listeners.Event'(Kind => Listeners.Can_Write));
      Expected.Append (Listeners.Event'(Kind => Listeners.Can_Read));
      Expected.Append (Listeners.Event'(Kind => Listeners.In_Closed));
      Expected.Append (Listeners.Event'(Kind => Listeners.Out_Closed));
      Expected.Append (Listeners.Event'(Kind => Listeners.Closed));

      --  Create a server socket and bind it to an ephemeral port on loopback
      GNAT.Sockets.Create_Socket (Listening_Socket);
      GNAT.Sockets.Set_Socket_Option
        (Listening_Socket,
         GNAT.Sockets.Socket_Level,
         (Name => GNAT.Sockets.Reuse_Address, Enabled => True));
      Server_Address.Addr := GNAT.Sockets.Loopback_Inet_Addr;
      Server_Address.Port := GNAT.Sockets.No_Port; -- OS assigns a free port
      GNAT.Sockets.Bind_Socket (Listening_Socket, Server_Address);
      GNAT.Sockets.Listen_Socket (Listening_Socket);
      Server_Address :=
        GNAT.Sockets.Get_Socket_Name (Listening_Socket); -- actual port

      Manager.Initialize;
      Network.Managers.TCP_V4.Register (Manager);

      declare
         Port_Image : constant String :=
           GNAT.Sockets.Port_Type'Image (Server_Address.Port);
         Address : constant Wide_Wide_String :=
           "127.0.0.1:" &
           Ada.Characters.Conversions.To_Wide_Wide_String
             (Port_Image (Port_Image'First + 1 .. Port_Image'Last));
         Error : constant Wide_Wide_String :=
           Manager.Connect
             (Address  => Address,
              Listener => Connection'Unchecked_Access);
      begin
         T.Assert (Error = ""); -- no immediate error
      end;

      --  Run the event loop until Can_Write fires (connection established,
      --  three bytes sent to server).
      for Iteration in 1 .. 20 loop
         Manager.Process_Events (0.1);
         exit when Connection.Listener.Events.Length >= 1;
      end loop;
      T.Assert (not Connection.Rejected);
      T.Assert (Connection.Listener.Events.Length >= 1);

      --  Server side: accept the connection, receive the three bytes, send
      --  a reply, then shut down the write direction.  The server's FIN
      --  arrives at the client while it is in CLOSE_WAIT (not yet sent its
      --  own FIN), so epoll reports only EPOLLIN, not EPOLLHUP.
      GNAT.Sockets.Accept_Socket
        (Listening_Socket, Client_Socket, Client_Address);

      declare
         Receive_Buffer : Ada.Streams.Stream_Element_Array (1 .. 16);
         Last           : Ada.Streams.Stream_Element_Offset;
      begin
         GNAT.Sockets.Receive_Socket
           (Client_Socket, Receive_Buffer, Last); -- receive bytes from client
      end;

      declare
         use type Ada.Streams.Stream_Element_Offset;
         Response : constant Ada.Streams.Stream_Element_Array :=
           (Character'Pos ('x'),
            Character'Pos ('y'),
            Character'Pos ('z'));
         Last : Ada.Streams.Stream_Element_Offset;
      begin
         GNAT.Sockets.Send_Socket
           (Client_Socket, Response, Last); -- send three bytes back to client
         pragma Assert (Last = Response'Last);
      end;

      GNAT.Sockets.Shutdown_Socket
        (Client_Socket,
         GNAT.Sockets.Shut_Write); -- FIN placed in client receive buffer

      --  Continue the event loop.  The client reads the reply, detects EOF,
      --  closes its output (fires Out_Closed), and the connection fully closes.
      for Iteration in 1 .. 20 loop
         Manager.Process_Events (0.1);
         exit when Connection.Listener.Events.Length >= 5;
      end loop;

      GNAT.Sockets.Close_Socket (Client_Socket);
      GNAT.Sockets.Close_Socket (Listening_Socket);

      T.Assert (Connection.Listener.Events = Expected);
   end First;

end Tests.Connect;
