--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

with Network.Streams;

generic
   type Context (<>) is limited private;
package Network.Generic_Listeners with SPARK_Mode is
   pragma Preelaborate;

   type Stream_Listener is limited interface;

   procedure Can_Read
     (Self    : in out Stream_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Generic_Listeners.Context)
   is abstract
   with Global => null, Pre'Class => not Stream.Is_Input_Closed;

   procedure Can_Write
     (Self    : in out Stream_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Generic_Listeners.Context)
   is abstract
   with Global => null, Pre'Class => not Stream.Is_Output_Closed;

   procedure Input_Closed
     (Self    : in out Stream_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out Generic_Listeners.Context)
   is abstract
   with Global => null, Pre'Class => Stream.Is_Input_Closed;

   procedure Output_Closed
     (Self    : in out Stream_Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out Generic_Listeners.Context)
   is abstract
   with Global => null, Pre'Class => Stream.Is_Output_Closed;

   procedure Closed
     (Self    : in out Stream_Listener;
      Context : in out Generic_Listeners.Context)
   is abstract
   with Global => null;
end Network.Generic_Listeners;
