--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

--  Self-tests of the loopback test peer and the descriptor counter, driven
--  by plain GNAT.Sockets clients.

with Trendy_Test;

package Test_Loopback_Peers is

   procedure Test_Echo (Op : in out Trendy_Test.Operation'Class);
   --  An echo peer receives the bytes, replies and ends its output

   procedure Test_Reset (Op : in out Trendy_Test.Operation'Class);
   --  A client of a reset peer sees the connection reset

   procedure Test_Refused (Op : in out Trendy_Test.Operation'Class);
   --  A connect to the unused port is refused

   procedure Test_Slow_Reader (Op : in out Trendy_Test.Operation'Class);
   --  A slow reader accepts only part of a large payload until released

   procedure Test_Sink (Op : in out Trendy_Test.Operation'Class);
   --  A sink keeps every byte until the end of input

   procedure Test_Descriptor_Count (Op : in out Trendy_Test.Operation'Class);
   --  The descriptor count is stable and returns to its start value after
   --  100 open/close cycles

end Test_Loopback_Peers;
