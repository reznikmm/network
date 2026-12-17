--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

with Network.Generic_Listeners;
with Network.Streams;

package Protocol is
   type State is limited null record;

   package Listeners is new Network.Generic_Listeners (State);

   type Handler is new Listeners.Stream_Listener with null record;

   overriding procedure Can_Read
     (Self    : in out Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out State)
   is null;

   overriding procedure Can_Write
     (Self    : in out Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out State)
   is null;

   overriding procedure Input_Closed
     (Self    : in out Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out State)
   is null;

   overriding procedure Output_Closed
     (Self    : in out Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out State)
   is null;

   overriding procedure Closed
     (Self : in out Handler; Context : in out State)
   is null;

   procedure Message (Self : in out Handler) is null;
end Protocol;
