--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Trendy_Test;

package Test_Managers is

   procedure Test_Initialize (Op : in out Trendy_Test.Operation'Class);
   --  A new Manager is closed and holds no Listener; Initialize opens it

   procedure Test_Invalid_Address (Op : in out Trendy_Test.Operation'Class);
   --  Every text outside the address grammar gives Invalid_Address with
   --  code 0, and the caller keeps the Listener (AC-02)

   procedure Test_No_Free_Slot (Op : in out Trendy_Test.Operation'Class);
   --  With every slot used, Connect gives Resources_Exhausted with code 0
   --  and the caller keeps the Listener (AC-02b)

end Test_Managers;
