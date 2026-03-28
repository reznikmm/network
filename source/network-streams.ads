--  SPDX-FileCopyrightText: 2021-2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
---------------------------------------------------------------------

with Ada.Streams;

package Network.Streams is
   pragma Preelaborate;

   ------------------
   -- Input Stream --
   ------------------

   type Input_Listener is limited interface;
   --  Input stream event listener

   type Input_Listener_Access is access all Input_Listener'Class
     with Storage_Size => 0;

   not overriding procedure Input_Closed
     (Self  : in out Input_Listener;
      Error : Wide_Wide_String) is null;
   --  Called once a Stream is closed.

   not overriding procedure Can_Read
     (Self : in out Input_Listener) is null;
   --  Called once when it's possible to read data again.

   type Input_Stream is limited interface;
   --  A stream of Stream_Elements (bytes). Initially the stream doesn't have a
   --  listener.

   type Input_Stream_Access is access all Input_Stream'Class
     with Storage_Size => 0;

   not overriding function Has_Input_Listener
     (Self : Input_Stream) return Boolean is abstract;
   --  Return True if Set_Listener was called with not null value.

   not overriding function Is_Input_Closed
     (Self : Input_Stream) return Boolean is abstract;
   --  The Stream isn't open yet or already closed.

   not overriding function Can_Read
     (Self : Input_Stream) return Boolean is abstract;
   --  Check if it's possible to read data from the stream

   not overriding procedure Set_Input_Listener
     (Self     : in out Input_Stream;
      Listener : Input_Listener_Access) is abstract;
   --  Assign event listener

   not overriding procedure Read
     (Self : in out Input_Stream;
      Data : out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset) is abstract;
   --  Read data from the stream.
   --  Set Last to index of the last read element. If Last < Data'First it
   --  means an incomplete operation, Can_Read notification will be called once
   --  operation can be continued.

   not overriding procedure Close_Input
     (Self : in out Input_Stream) is abstract
       with Post'Class => Is_Input_Closed (Self);
   --  Close the Stream

   -------------------
   -- Output Stream --
   -------------------

   type Output_Listener is limited interface;
   --  Output Stream event listener

   type Output_Listener_Access is access all Output_Listener'Class
     with Storage_Size => 0;

   not overriding procedure Output_Closed
     (Self  : in out Output_Listener;
      Error : Wide_Wide_String) is null;
   --  Called once a Stream is closed.

   not overriding procedure Can_Write
     (Self : in out Output_Listener) is null;
   --  Called once when it's possible to write data again.

   type Output_Stream is limited interface;
   --  A stream of Stream_Elements (bytes). Initially the stream doesn't have a
   --  listener. It's possible to write data after setting a listener to it
   --  until the stream is closed.

   type Output_Stream_Access is access all Output_Stream'Class
     with Storage_Size => 0;

   not overriding function Has_Output_Listener
     (Self : Output_Stream) return Boolean is abstract;
   --  Return True if Set_Listener was called with not null value.

   not overriding function Is_Output_Closed
     (Self : Output_Stream) return Boolean is abstract;
   --  The Stream isn't open yet or already closed.

   not overriding function Can_Write
     (Self : Output_Stream) return Boolean is abstract;
   --  Check if it's possible to write data to the stream now.

   not overriding procedure Set_Output_Listener
     (Self     : in out Output_Stream;
      Listener : Output_Listener_Access) is abstract;
   --  Assign event listener

   not overriding procedure Write
     (Self : in out Output_Stream;
      Data : Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset) is abstract;
   --  Write Data to the stream.
   --  Last is set to index of the last element to be written. If Last <
   --  Data'Last it means an incomplete operation, Can_Write notification will
   --  be called once operation can be continued. Application is responsible
   --  to call this subprogram again for remaining data.

   not overriding procedure Close_Output
     (Self : in out Output_Stream) is abstract
       with Post'Class => Is_Output_Closed (Self);
   --  Close the Stream

   type Stream is limited interface
     and Input_Stream
     and Output_Stream;
   --  A network connection is a bidirectional stream

   type Stream_Access is access all Stream'Class with Storage_Size => 0;

   type Listener is limited interface
     and Input_Listener
     and Output_Listener;

   not overriding procedure Closed
     (Self  : in out Listener;
      Error : Wide_Wide_String) is null;
   --  Called once both input and output directions od Stream are closed.

   type Listener_Access is access all Listener'Class with Storage_Size => 0;

   not overriding procedure Set_Listener
     (Self  : in out Stream;
      Value : Listener_Access) is abstract;
   --  Assign a listener to the connection

end Network.Streams;
