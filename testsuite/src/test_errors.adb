--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Network.Errors;

package body Test_Errors is

   ----------------------
   -- Test_Description --
   ----------------------

   procedure Test_Description (Op : in out Trendy_Test.Operation'Class) is
   begin
      Op.Register (Parallelize => False);

      Op.Assert
        (Network.Errors.Description (Network.Errors.Address_In_Use)'Length
         > 0);

      for Kind in Network.Errors.Error_Kind loop
         declare
            Text : constant String := Network.Errors.Description (Kind);
         begin
            Op.Assert (Text'Length > 0);
            Op.Assert (Network.Errors.Description (Kind) = Text);
         end;
      end loop;
   end Test_Description;

end Test_Errors;
