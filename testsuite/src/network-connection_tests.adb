--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Descriptor_Counters;
with Loopback_Peers;
with Network.Addresses;
with Network.Connections;
with Network.Errors;

package body Network.Connection_Tests is

   use type Network.Connections.Connection_State;
   use type Network.Errors.Error_Kind;
   use type Network.Errors.Operating_System_Code;

   function Loopback
     (Port : Network.Addresses.Port_Number) return Network.Addresses.Address
   is ((Host => [127, 0, 0, 1], Port => Port));

   -----------------------
   -- Test_Open_Abandon --
   -----------------------

   procedure Test_Open_Abandon (Op : in out Trendy_Test.Operation'Class) is
      Before     : constant Natural := Descriptor_Counters.Count;
      Peer       : Loopback_Peers.Peer;
      Connection : Network.Connections.Connection;
      Error      : Network.Errors.Optional_Error;
   begin
      Op.Register (Parallelize => False);

      Loopback_Peers.Start (Peer, Loopback_Peers.Sink);
      Op.Assert
        (Network.Connections.State (Connection) = Network.Connections.Closed);

      Network.Connections.Open
        (Connection,
         Loopback (Network.Addresses.Port_Number (Loopback_Peers.Port (Peer))),
         Error);
      Op.Assert (not Error.Is_Error);
      Op.Assert
        (Network.Connections.State (Connection)
         = Network.Connections.Connecting);

      Network.Connections.Abandon (Connection);
      Op.Assert
        (Network.Connections.State (Connection) = Network.Connections.Closed);

      Loopback_Peers.Wait (Peer);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Open_Abandon;

   -----------------------
   -- Test_Open_Refused --
   -----------------------

   procedure Test_Open_Refused (Op : in out Trendy_Test.Operation'Class) is
      Before     : constant Natural := Descriptor_Counters.Count;
      Connection : Network.Connections.Connection;
      Error      : Network.Errors.Optional_Error;
   begin
      Op.Register (Parallelize => False);

      Network.Connections.Open
        (Connection,
         Loopback (Network.Addresses.Port_Number (Loopback_Peers.Unused_Port)),
         Error);

      if Error.Is_Error then
         Op.Assert (Error.Value.Kind = Network.Errors.Refused);
         Op.Assert (Error.Value.Code /= 0);
         Op.Assert
           (Network.Connections.State (Connection)
            = Network.Connections.Closed);
      else
         Op.Assert
           (Network.Connections.State (Connection)
            = Network.Connections.Connecting);
         Network.Connections.Abandon (Connection);
      end if;

      Op.Assert (Descriptor_Counters.Count = Before);
   end Test_Open_Refused;

end Network.Connection_Tests;
