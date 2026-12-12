--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

private package Network.Addresses
  with SPARK_Mode
is
   pragma Preelaborate;

   type Address_Number is range 0 .. 65_535;
   --  A decimal number of the address text: an octet or a port

   subtype Octet is Address_Number range 0 .. 255;

   subtype Port_Number is Address_Number range 1 .. 65_535;

   type IPv4_Octets is array (1 .. 4) of Octet;
   --  The four octets of an IPv4 address, the first octet as written first

   type Address is record
      Host : IPv4_Octets := [others => 0];
      Port : Port_Number := Port_Number'First;
   end record;

   procedure Parse (Text : String; Value : out Address; Valid : out Boolean)
   with Global => null;
   --  Decode Text of the form "a.b.c.d:port": exactly four decimal octets
   --  0 .. 255 without leading zeros, separated by dots, then a colon and a
   --  decimal port 1 .. 65535 without leading zeros, with no whitespace
   --  anywhere (spec AC-02). Valid is False for any other text, and Value
   --  is meaningless then.

end Network.Addresses;
