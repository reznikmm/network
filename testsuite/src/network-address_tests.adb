--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Network.Addresses;

package body Network.Address_Tests is

   use type Network.Addresses.Address;

   procedure Check_Valid
     (Op       : in out Trendy_Test.Operation'Class;
      Text     : String;
      Expected : Network.Addresses.Address);
   --  Parse Text and check that it is valid and decoded as Expected

   procedure Check_Invalid
     (Op : in out Trendy_Test.Operation'Class; Text : String);
   --  Parse Text and check that it is not valid

   -------------------
   -- Check_Invalid --
   -------------------

   procedure Check_Invalid
     (Op : in out Trendy_Test.Operation'Class; Text : String)
   is
      Value : Network.Addresses.Address;
      Valid : Boolean;
   begin
      Network.Addresses.Parse (Text, Value, Valid);
      Op.Assert (not Valid);
   end Check_Invalid;

   -----------------
   -- Check_Valid --
   -----------------

   procedure Check_Valid
     (Op       : in out Trendy_Test.Operation'Class;
      Text     : String;
      Expected : Network.Addresses.Address)
   is
      Value : Network.Addresses.Address;
      Valid : Boolean;
   begin
      Network.Addresses.Parse (Text, Value, Valid);
      Op.Assert (Valid);
      Op.Assert (Value = Expected);
   end Check_Valid;

   ------------------
   -- Test_Invalid --
   ------------------

   procedure Test_Invalid (Op : in out Trendy_Test.Operation'Class) is
      Long_Port : constant String (1 .. 10_000) := [others => '9'];
   begin
      Op.Register (Parallelize => False);

      Check_Invalid (Op, "localhost:80");
      Check_Invalid (Op, "300.1.1.1:80");
      Check_Invalid (Op, "127.0.0.1");
      Check_Invalid (Op, "127.0.0.1:0");
      Check_Invalid (Op, "127.0.0.01:80");
      Check_Invalid (Op, " 127.0.0.1:80");
      Check_Invalid (Op, "127.0.0.1:80 ");
      Check_Invalid (Op, "127.0.0.1 :80");
      Check_Invalid (Op, "127.0. 0.1:80");
      Check_Invalid (Op, "127.0.0.1:65536");
      Check_Invalid (Op, "1.2.3:80");
      Check_Invalid (Op, "1.2.3.4.5:80");
      Check_Invalid (Op, "1..2.3:80");
      Check_Invalid (Op, "1.2.3.4:080");
      Check_Invalid (Op, "1.2.3.4:");
      Check_Invalid (Op, ".1.2.3:80");
      Check_Invalid (Op, "1.2.3.4:80:81");
      Check_Invalid (Op, "1.2.3.4:-80");
      Check_Invalid (Op, "");
      Check_Invalid (Op, "1.2.3.4:" & Long_Port);
   end Test_Invalid;

   ----------------
   -- Test_Valid --
   ----------------

   procedure Test_Valid (Op : in out Trendy_Test.Operation'Class) is
      Slice : constant String := "xxxx127.0.0.1:8080";
   begin
      Op.Register (Parallelize => False);

      Check_Valid (Op, "0.0.0.0:1", (Host => [0, 0, 0, 0], Port => 1));
      Check_Valid
        (Op,
         "255.255.255.255:65535",
         (Host => [255, 255, 255, 255], Port => 65_535));
      Check_Valid
        (Op, "127.0.0.1:8080", (Host => [127, 0, 0, 1], Port => 8_080));
      Check_Valid
        (Op, "10.20.30.40:1234", (Host => [10, 20, 30, 40], Port => 1_234));
      Check_Valid
        (Op, Slice (5 .. Slice'Last), (Host => [127, 0, 0, 1], Port => 8_080));
   end Test_Valid;

end Network.Address_Tests;
