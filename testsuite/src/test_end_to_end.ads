--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Trendy_Test;

package Test_End_To_End is

   procedure Test_Echo_Then_End (Op : in out Trendy_Test.Operation'Class);
   --  The example client connects to a loopback peer, writes its payload,
   --  reads the reply until the peer ends and closes: connected comes
   --  first, the peer gets every byte, the client reads every reply byte in
   --  order, closed comes once and last, no descriptor leaks (AC-15)

   procedure Test_Shared_Echo (Op : in out Trendy_Test.Operation'Class);

end Test_End_To_End;
