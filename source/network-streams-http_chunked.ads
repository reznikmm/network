--  SPDX-FileCopyrightText: 2023 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
----------------------------------------------------------------

package Network.Streams.HTTP_Chunked is

   type HTTP_Chunked_Input_Stream is limited new Network.Streams.Input_Stream
     with private;

   procedure Initialize
     (Self : in out HTTP_Chunked_Input_Stream'Class;
      Up   : not null Network.Streams.Input_Stream_Access);

private

   type HTTP_Chunked_Input_Listener
     (Parent : not null access HTTP_Chunked_Input_Stream) is
       limited new Network.Streams.Input_Listener with null record;

   overriding procedure Input_Closed
     (Self  : in out HTTP_Chunked_Input_Listener;
      Error : League.Strings.Universal_String);

   overriding procedure Can_Read (Self : in out HTTP_Chunked_Input_Listener);

   type Chunk_State is
     (Chunk_Size,
      Chunk_Ext,
      Chunk_Carriage_Return,
      Data_Bytes,
      End_Of_Data,
      Data_Carriage_Return,
      Trailer,
      Trailer_Carriage_Return,
      Bad_Stream,
      End_Of_Stream);

   type HTTP_Chunked_Input_Stream is limited new Network.Streams.Input_Stream
   with record
      Listener   : aliased HTTP_Chunked_Input_Listener
        (HTTP_Chunked_Input_Stream'Unchecked_Access);
      Up         : Network.Streams.Input_Stream_Access;
      Down       : Network.Streams.Input_Listener_Access;
      Chunk_Size : Ada.Streams.Stream_Element_Offset := 0;
      State      : Chunk_State := HTTP_Chunked.Chunk_Size;
      Is_Closed  : Boolean := False;
      Can_Read   : Boolean := False;
   end record;

   overriding function Has_Input_Listener
     (Self : HTTP_Chunked_Input_Stream) return Boolean is (Self.Down /= null);

   overriding function Is_Input_Closed
     (Self : HTTP_Chunked_Input_Stream) return Boolean is (Self.Is_Closed);

   overriding procedure Set_Input_Listener
     (Self     : in out HTTP_Chunked_Input_Stream;
      Listener : Network.Streams.Input_Listener_Access);

   overriding procedure Read
     (Self : in out HTTP_Chunked_Input_Stream;
      Data : out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Close_Input (Self : in out HTTP_Chunked_Input_Stream);

end Network.Streams.HTTP_Chunked;
