--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Trendy_Test;

package Test_Errors is

   procedure Test_Description (Op : in out Trendy_Test.Operation'Class);
   --  Every Error kind has a non-empty, fixed description (AC-10)

end Test_Errors;
