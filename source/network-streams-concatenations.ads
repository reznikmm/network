--  SPDX-FileCopyrightText: 2023 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
----------------------------------------------------------------

with Ada.Finalization;

package Network.Streams.Concatenations is

   type Concatenation_Input_Stream is limited new Network.Streams.Input_Stream
     with private;
   --  This stream return all data from the first stream then from the second
   --  unless the first stream is closed with an error.

   procedure Initialize
     (Self  : in out Concatenation_Input_Stream'Class;
      Left  : in out Network.Streams.Input_Stream'Class;
      Right : in out Network.Streams.Input_Stream'Class);

   --  procedure Append
   --    (Self  : in out Concatenation_Input_Stream'Class;
   --     Next  : aliased Network.Streams.Input_Stream'Class);

private

   type Concatenation_Input_Listener is limited
     new Network.Streams.Input_Listener with
   record
      Parent   : access Concatenation_Input_Stream;
      Stream   : Network.Streams.Input_Stream_Access;
      Error    : League.Strings.Universal_String;
      Can_Read : Boolean := False;
   end record;

   type Concatenation_Input_Listener_Access is access
     all Concatenation_Input_Listener;

   overriding procedure Input_Closed
     (Self  : in out Concatenation_Input_Listener;
      Error : League.Strings.Universal_String);

   overriding procedure Can_Read (Self : in out Concatenation_Input_Listener);

   type Concatenation_Input_Listener_Array is array (1 .. 2) of aliased
     Concatenation_Input_Listener;

   type Concatenation_Input_Stream is limited
     new Ada.Finalization.Limited_Controlled
       and Network.Streams.Input_Stream
   with record
      Pair          : Concatenation_Input_Listener_Array;
      Active        : Positive;
      --  Keep a couple of children inline to avoid a few memory allocations
      --  List          : Concatenation_Input_Listener_Access;
      Down          : Network.Streams.Input_Listener_Access;
      Error         : League.Strings.Universal_String;
      Is_Closed     : Boolean := False;
   end record;

   overriding procedure Finalize
     (Self : in out Concatenation_Input_Stream) is null;

   overriding function Has_Input_Listener
     (Self : Concatenation_Input_Stream) return Boolean is (Self.Down /= null);

   overriding function Is_Input_Closed
     (Self : Concatenation_Input_Stream) return Boolean is (Self.Is_Closed);

   overriding procedure Set_Input_Listener
     (Self     : in out Concatenation_Input_Stream;
      Listener : Network.Streams.Input_Listener_Access);

   overriding procedure Read
     (Self : in out Concatenation_Input_Stream;
      Data : out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Close_Input (Self : in out Concatenation_Input_Stream);

end Network.Streams.Concatenations;
