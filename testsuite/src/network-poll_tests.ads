--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Trendy_Test;

package Network.Poll_Tests is

   procedure Test_Create_Close (Op : in out Trendy_Test.Operation'Class);
   --  Create and Close leave the descriptor count unchanged

   procedure Test_Timeout_Conversion (Op : in out Trendy_Test.Operation'Class);
   --  Timeouts round up to whole milliseconds without overflow

   procedure Test_Wait_Timeout (Op : in out Trendy_Test.Operation'Class);
   --  Wait with 0.0 returns at once, with 0.2 and no events after 0.2 s

   procedure Test_Output_Edge (Op : in out Trendy_Test.Operation'Class);
   --  A loopback connection reports an output edge for its slot (AC-17)

end Network.Poll_Tests;
