--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

--  The epoll set of a Manager: register sockets by slot, wait for their
--  readiness events (ADR-0004).

with Network.Errors;
with Network.Linux;

private package Network.Polls
  with SPARK_Mode
is
   pragma Preelaborate;

   use type Network.Errors.Error_Kind;
   use type Network.Linux.Descriptor;
   use type Network.Linux.Milliseconds;

   Maximum_Timeout : constant Duration := 2_147_483.647;
   --  The largest wait epoll_wait accepts: (2 ** 31 - 1) milliseconds

   subtype Slot_Number is Positive;
   --  The slot a registered socket belongs to

   type Poll_Event is record
      Slot    : Slot_Number;
      Input   : Boolean;
      --  Input ready, or the peer has ended its output
      Output  : Boolean;
      --  Output ready
      Error   : Boolean;
      --  An error is pending on the socket
      Hang_Up : Boolean;
      --  Both directions are shut down
   end record;
   --  One readiness event of a registered socket

   type Poll_Event_Array is array (Positive range <>) of Poll_Event;

   type Poll_Set is private
   with
     Preelaborable_Initialization,
     Default_Initial_Condition => not Is_Open (Poll_Set);
   --  An epoll set, closed by default

   function Is_Open (Set : Poll_Set) return Boolean;

   function To_Milliseconds
     (Timeout : Duration) return Network.Linux.Milliseconds
   with
     Pre  => Timeout in 0.0 .. Maximum_Timeout,
     Post =>
       (if Timeout = 0.0
        then To_Milliseconds'Result = 0
        else To_Milliseconds'Result > 0);
   --  Timeout in whole milliseconds, rounded up, so that a positive timeout
   --  below one millisecond still waits

   procedure Create
     (Set : in out Poll_Set; Error : out Network.Errors.Optional_Error)
   with
     Global => null,
     Pre    => not Is_Open (Set) and not Error'Constrained,
     Post   => Is_Open (Set) = not Error.Is_Error;
   --  Create the epoll set. On failure Error carries the Error kind of the
   --  kernel's code (Resources_Exhausted for EMFILE, ENFILE, ENOMEM) and no
   --  descriptor stays open.

   procedure Register
     (Set       : Poll_Set;
      Socket    : Network.Linux.Open_Descriptor;
      Slot      : Slot_Number;
      Error     : out Network.Errors.Optional_Error;
      Listening : Boolean := False)
   with
     Global => null,
     Pre    => Is_Open (Set) and not Error'Constrained,
     Post   =>
       (if Error.Is_Error
        then Error.Value.Kind /= Network.Errors.Invalid_Address);
   --  Listen for level-triggered input when Listening is true. Otherwise
   --  watch both directions for edge events. On failure Error
   --  carries the Error kind of the kernel's code (Resources_Exhausted for
   --  ENOSPC, the watch limit).

   procedure Remove
     (Set    : Poll_Set;
      Socket : Network.Linux.Open_Descriptor;
      Error  : out Network.Errors.Optional_Error)
   with Global => null, Pre => Is_Open (Set) and not Error'Constrained;
   --  Stop watching Socket

   procedure Release
     (Set    : Poll_Set;
      Socket : in out Network.Linux.Descriptor;
      Drain  : Boolean)
   with
     Global => null,
     Pre    => Socket in Network.Linux.Open_Descriptor,
     Post   => Socket = Network.Linux.No_Descriptor;
   --  Network.Linux.Close_Socket of Socket: stop watching it if Set is open,
   --  drain it when Drain, and close it

   procedure Wait
     (Set     : Poll_Set;
      Timeout : Duration;
      Events  : in out Poll_Event_Array;
      Count   : out Natural)
   with
     Global => null,
     Pre    =>
       Is_Open (Set)
       and Timeout in 0.0 .. Maximum_Timeout
       and Events'First = 1
       and Events'Length > 0,
     Post   => Count <= Events'Last;
   --  Wait at most Timeout for edge events; Events (1 .. Count) are the
   --  events received. Every failure of the wait (in practice EINTR after
   --  a signal) counts as a wait with no events: Count = 0.

   procedure Close (Set : in out Poll_Set)
   with Global => null, Pre => Is_Open (Set), Post => not Is_Open (Set);
   --  Close the epoll set. A failure of close(2) is not reported: the
   --  descriptor is released in every case.

private

   type Poll_Set is record
      Poll : Network.Linux.Descriptor := Network.Linux.No_Descriptor;
   end record;

   function Is_Open (Set : Poll_Set) return Boolean
   is (Set.Poll /= Network.Linux.No_Descriptor);

end Network.Polls;
