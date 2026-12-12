--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

--  One outgoing TCP connection and its state machine (sad.md §5).

with Network.Addresses;
with Network.Errors;
with Network.Linux;

private package Network.Connections
  with SPARK_Mode
is
   pragma Preelaborate;

   type Connection_State is (Closed, Connecting);
   --  Closed: no descriptor is held. Connecting: the kernel's connect is in
   --  progress (or already done) on a held descriptor.

   type Connection is private;
   --  Closed by default

   function State (Self : Connection) return Connection_State;

   function Socket (Self : Connection) return Network.Linux.Descriptor;
   --  The held descriptor, No_Descriptor when Closed

   procedure Open
     (Self    : in out Connection;
      Address : Network.Addresses.Address;
      Error   : out Network.Errors.Optional_Error)
   with
     Global => null,
     Pre    => State (Self) = Closed and not Error'Constrained,
     Post   =>
       (if Error.Is_Error
        then State (Self) = Closed
        else State (Self) = Connecting);
   --  Open a non-blocking socket and start the connect. A failure reported
   --  at once (no free descriptor, refused, unreachable, ...) closes the
   --  socket, if one was created, and returns the Error kind with the
   --  kernel's code; no descriptor is held then.

   procedure Abandon (Self : in out Connection)
   with Global => null, Post => State (Self) = Closed;
   --  Close the held descriptor, if any, without any event

private

   use type Network.Linux.Descriptor;

   type Connection is record
      State  : Connection_State := Closed;
      Socket : Network.Linux.Descriptor := Network.Linux.No_Descriptor;
   end record
   with
     Predicate =>
       (Connection.State = Closed)
       = (Connection.Socket = Network.Linux.No_Descriptor);

   function State (Self : Connection) return Connection_State
   is (Self.State);

   function Socket (Self : Connection) return Network.Linux.Descriptor
   is (Self.Socket);

end Network.Connections;
