--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

package body Network.Connections
  with SPARK_Mode
is

   use type Network.Errors.Operating_System_Code;

   -------------
   -- Abandon --
   -------------

   procedure Abandon (Self : in out Connection) is
      Socket : Network.Linux.Descriptor := Self.Socket;
      Code   : Network.Errors.Operating_System_Code;
   begin
      if Socket /= Network.Linux.No_Descriptor then
         Network.Linux.Close (Socket, Code);
         pragma Unreferenced (Code);
      end if;

      Self := (State => Closed, Socket => Socket);
   end Abandon;

   ----------
   -- Open --
   ----------

   procedure Open
     (Self    : in out Connection;
      Address : Network.Addresses.Address;
      Error   : out Network.Errors.Optional_Error)
   is
      Socket : Network.Linux.Descriptor;
      Code   : Network.Errors.Operating_System_Code;
      Ignore : Network.Errors.Operating_System_Code;
   begin
      Network.Linux.Open_Socket (Socket, Code);

      if Code = 0 then
         Network.Linux.Connect (Socket, Address, Code);

         if Code in 0 | Network.Linux.In_Progress then
            Self := (State => Connecting, Socket => Socket);
            Code := 0;
         else
            Network.Linux.Close (Socket, Ignore);
            pragma Unreferenced (Ignore);
            Self := (State => Closed, Socket => Socket);
         end if;
      end if;

      Error := Network.Linux.To_Optional_Error (Code);
   end Open;

end Network.Connections;
