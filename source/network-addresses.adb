--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

package body Network.Addresses
  with SPARK_Mode
is

   -----------
   -- Parse --
   -----------

   procedure Parse (Text : String; Value : out Address; Valid : out Boolean) is
      subtype Field_Index is Positive range 1 .. 5;
      --  1 .. 4 are the octets, 5 is the port

      Field      : Field_Index := 1;
      Number     : Address_Number := 0;
      Has_Digits : Boolean := False;
   begin
      Value := (Host => [others => 0], Port => Port_Number'First);
      Valid := False;

      for Index in Text'Range loop
         pragma Loop_Invariant (Field = 5 or else Number <= 255);

         case Text (Index) is
            when '0' .. '9' =>
               declare
                  Limit : constant Address_Number :=
                    (if Field = 5 then 65_535 else 255);

                  Digit : constant Address_Number :=
                    Character'Pos (Text (Index)) - Character'Pos ('0');
               begin
                  if (Has_Digits and Number = 0)
                    or else Number > (Limit - Digit) / 10
                  then
                     --  A leading zero or a number beyond the limit
                     return;
                  end if;

                  Number := Number * 10 + Digit;
                  Has_Digits := True;
               end;

            when '.' | ':'  =>
               if not Has_Digits
                 or else Field = 5
                 or else (Text (Index) = ':') /= (Field = 4)
               then
                  return;
               end if;

               Value.Host (Field) := Number;
               Field := Field + 1;
               Number := 0;
               Has_Digits := False;

            when others     =>
               return;
         end case;
      end loop;

      if Field = 5 and Has_Digits and Number in Port_Number then
         Value.Port := Number;
         Valid := True;
      end if;
   end Parse;

end Network.Addresses;
