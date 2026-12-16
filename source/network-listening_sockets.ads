--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

with Network.Addresses;
with Network.Errors;
with Network.Linux;
with Network.Polls;

private package Network.Listening_Sockets
  with SPARK_Mode
is
   pragma Preelaborate;

   use type Network.Errors.Error_Kind;
   use type Network.Linux.Descriptor;

   type Socket is private with Preelaborable_Initialization;

   function Is_Open (Self : Socket) return Boolean;

   procedure Open
     (Self    : out Socket;
      Address : Network.Addresses.Address;
      Set     : Network.Polls.Poll_Set;
      Slot    : Network.Polls.Slot_Number;
      Error   : out Network.Errors.Optional_Error)
   with
     Global => null,
     Pre    => Network.Polls.Is_Open (Set) and not Error'Constrained,
     Post   =>
       (Is_Open (Self) = not Error.Is_Error)
       and (if Error.Is_Error
            then Error.Value.Kind /= Network.Errors.Invalid_Address);

   procedure Accept_Peer
     (Self     : Socket;
      Incoming : out Network.Linux.Descriptor;
      Remote   : out Network.Addresses.Address;
      Error    : out Network.Errors.Optional_Error)
   with
     Global => null,
     Pre    => Is_Open (Self) and not Error'Constrained,
     Post   => (if Error.Is_Error then Incoming = Network.Linux.No_Descriptor);
   --  No descriptor and no error means the queue was empty.

   procedure Close (Self : in out Socket; Set : Network.Polls.Poll_Set)
   with
     Global => null,
     Pre    => Is_Open (Self) and Network.Polls.Is_Open (Set),
     Post   => not Is_Open (Self);

private

   type Socket is record
      Handle : Network.Linux.Descriptor := Network.Linux.No_Descriptor;
   end record;

   function Is_Open (Self : Socket) return Boolean
   is (Self.Handle in Network.Linux.Open_Descriptor);

end Network.Listening_Sockets;
