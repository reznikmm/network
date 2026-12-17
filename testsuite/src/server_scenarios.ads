--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Ada.Streams;
with Trendy_Test;

package Server_Scenarios is

   procedure Exchange
     (Op   : in out Trendy_Test.Operation'Class;
      Size : Ada.Streams.Stream_Element_Count);

   procedure Half_Close (Op : in out Trendy_Test.Operation'Class);

   procedure Recover
     (Op : in out Trendy_Test.Operation'Class; Cycles, Overloads : Positive);

end Server_Scenarios;
