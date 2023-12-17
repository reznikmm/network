--  SPDX-FileCopyrightText: 2023 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
----------------------------------------------------------------

with Ada.Finalization;
with Ada.Streams;

package Network.Streams.Buffers is

   type Buffer_Input_Stream is limited new Network.Streams.Input_Stream
     with private;

   procedure Initialize
     (Self : in out Buffer_Input_Stream'Class;
      Data : Ada.Streams.Stream_Element_Array);

private

   use type Ada.Streams.Stream_Element_Offset;

   type Stream_Element_Array_Access is access Ada.Streams.Stream_Element_Array;

   type Buffer_Input_Stream is limited new Ada.Finalization.Limited_Controlled
     and Network.Streams.Input_Stream
   with record
      Down      : Network.Streams.Input_Listener_Access;
      Data      : Stream_Element_Array_Access;
      First     : Ada.Streams.Stream_Element_Offset;
   end record;

   overriding procedure Finalize (Self : in out Buffer_Input_Stream);

   overriding function Has_Input_Listener
     (Self : Buffer_Input_Stream) return Boolean is (Self.Down /= null);

   overriding function Is_Input_Closed
     (Self : Buffer_Input_Stream) return Boolean is (Self.Data = null);

   overriding procedure Set_Input_Listener
     (Self     : in out Buffer_Input_Stream;
      Listener : Network.Streams.Input_Listener_Access);

   overriding procedure Read
     (Self : in out Buffer_Input_Stream;
      Data : out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Close_Input (Self : in out Buffer_Input_Stream);

end Network.Streams.Buffers;
