with Ada.Containers.Doubly_Linked_Lists;

with Ada.Streams;
with Network.Managers;
with Network.Managers.TCP_V4;
with Network.Streams;

package body Tests.Connect is

   package Listeners is

      type Event_Kind is (Can_Write, Can_Read, In_Closed, Out_Closed, Closed);

      type Event (Kind : Event_Kind := Event_Kind'First) is null record;

      package Event_Lists is new Ada.Containers.Doubly_Linked_Lists (Event);

      type Listener is new Network.Streams.Listener with record
         Stream : Network.Streams.Stream_Access;
         Events : Event_Lists.List;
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

      type Connection_Listener is new Network.Managers.Connection_Listener with
      record
         Listener : aliased Listeners.Listener;
         Rejected : Boolean := False;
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
         Data : Ada.Streams.Stream_Element_Array (1 .. 16);
         Last : Ada.Streams.Stream_Element_Offset;
      begin
         Self.Stream.Read (Data, Last);
         Self.Events.Append (Event'(Kind => Can_Read));
      end Can_Read;

      overriding procedure Can_Write (Self : in out Listener) is
         use type Ada.Streams.Stream_Element_Offset;
         Data : constant Ada.Streams.Stream_Element_Array :=
           (Character'Pos ('a'), Character'Pos ('b'), Character'Pos ('d'));
         Last : Ada.Streams.Stream_Element_Offset;
      begin
         Self.Stream.Write (Data, Last);
         pragma Assert (Last = Data'Last);
         Self.Events.Append (Event'(Kind => Can_Write));
      end Can_Write;

      overriding procedure Closed
        (Self  : in out Listener;
         Error : Wide_Wide_String) is
      begin
         Self.Events.Append (Event'(Kind => Closed));
      end Closed;

      overriding procedure Connected
        (Self       : in out Connection_Listener;
         Connection : not null Network.Streams.Stream_Access;
         Remote     : Wide_Wide_String) is
      begin
         Self.Listener.Stream := Connection;
         Connection.Set_Listener (Self.Listener'Unchecked_Access);
      end Connected;

      overriding procedure Input_Closed
        (Self  : in out Listener;
         Error : Wide_Wide_String) is
      begin
         Self.Events.Append (Event'(Kind => In_Closed));
      end Input_Closed;

      overriding procedure Output_Closed
        (Self  : in out Listener;
         Error : Wide_Wide_String) is
      begin
         Self.Events.Append (Event'(Kind => Out_Closed));
      end Output_Closed;

      overriding procedure Rejected
        (Self   : in out Connection_Listener;
         Error  : Wide_Wide_String;
         Remote : Wide_Wide_String) is
      begin
         Self.Rejected := True;
      end Rejected;

   end Listeners;

   -----------
   -- First --
   -----------

   procedure First (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register (Parallelize => False);

      declare
         M  : Network.Managers.Manager;
         CL : aliased Listeners.Connection_Listener;
      begin
         M.Initialize;
         Network.Managers.TCP_V4.Register (M);

         declare
            Error : constant Wide_Wide_String := M.Connect
              (Address  => "127.0.0.1:12345",
               Listener => CL'Unchecked_Access);
         begin
            T.Assert (Error = "");
            for J in 1 .. 100 loop
               M.Process_Events (0.1);
            end loop;
         end;
      end;
   end First;

end Tests.Connect;
