--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Trendy_Test;

package Test_Stress is

   procedure Test_Large_Payload (Op : in out Trendy_Test.Operation'Class);
   --  Write 16 MiB to a slow reader peer from can write, observe at least one
   --  partial or zero-byte write, release the peer and compare the bytes it
   --  got; then read 1 MiB from a peer and compare (AC-04)

   procedure Test_No_Leak (Op : in out Trendy_Test.Operation'Class);
   --  1000 connect/close cycles rotating graceful close, peer reset and
   --  refused connect leave the descriptor count as it was (N3)

   procedure Test_Server_Recovery (Op : in out Trendy_Test.Operation'Class);

end Test_Stress;
