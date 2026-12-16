--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception


with Ada.Streams;
with Trendy_Test;

package Server_Scenarios is

   procedure Exchange
     (Op : in out Trendy_Test.Operation'Class;
      Size : Ada.Streams.Stream_Element_Count);

end Server_Scenarios;
