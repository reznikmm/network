--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

package body Network.Listening_Sockets
  with SPARK_Mode
is

   use type Network.Errors.Operating_System_Code;

   procedure Open
     (Self    : out Socket;
      Address : Network.Addresses.Address;
      Set     : Network.Polls.Poll_Set;
      Slot    : Network.Polls.Slot_Number;
      Error   : out Network.Errors.Optional_Error)
   is
      Code, Ignored : Network.Errors.Operating_System_Code;
   begin
      Network.Linux.Open_Socket (Self.Handle, Code);
      if Code /= 0 then
         Error := Network.Linux.To_Optional_Error (Code);
         return;
      end if;

      Network.Linux.Bind (Self.Handle, Address, Code);
      if Code = 0 then
         Network.Linux.Listen (Self.Handle, Code);
      end if;

      if Code = 0 then
         Network.Polls.Register
           (Set, Self.Handle, Slot, Error, Listening => True);
      else
         Error := Network.Linux.To_Optional_Error (Code);
      end if;

      if Error.Is_Error then
         Network.Linux.Close (Self.Handle, Ignored);
      end if;
   end Open;

   procedure Accept_Peer
     (Self     : Socket;
      Incoming : out Network.Linux.Descriptor;
      Remote   : out Network.Addresses.Address;
      Error    : out Network.Errors.Optional_Error)
   is
      Code : Network.Errors.Operating_System_Code;
   begin
      Network.Linux.Accept_Peer (Self.Handle, Incoming, Remote, Code);
      Error :=
        (if Code = Network.Linux.Try_Again
         then Network.Errors.No_Error
         else Network.Linux.To_Optional_Error (Code));
   end Accept_Peer;

   procedure Close (Self : in out Socket; Set : Network.Polls.Poll_Set) is
   begin
      Network.Polls.Release (Set, Self.Handle, Drain => False);
   end Close;

end Network.Listening_Sockets;
