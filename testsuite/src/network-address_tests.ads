--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Trendy_Test;

package Network.Address_Tests is

   procedure Test_Valid (Op : in out Trendy_Test.Operation'Class);
   --  Valid texts are accepted and decoded exactly

   procedure Test_Invalid (Op : in out Trendy_Test.Operation'Class);
   --  Every text outside the address grammar is rejected (AC-02)

end Network.Address_Tests;
