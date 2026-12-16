--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

package Network.Errors
  with SPARK_Mode
is
   pragma Pure;

   type Error_Kind is
     (Invalid_Address,
      Address_In_Use,
      Refused,
      Unreachable,
      Timed_Out,
      Reset,
      Resources_Exhausted,
      Other);
   --  The closed set of v1 (spec AC-09). Which operating-system codes map
   --  to which kind is fixed in sad.md §8 and implemented in Network.Linux.

   type Operating_System_Code is range 0 .. 2**31 - 1;
   --  The errno value reported by the kernel, kept as is (also for Other).
   --  0 when the library itself detected the failure: Invalid_Address, a
   --  full slot table (Resources_Exhausted), Other caused by Shutdown.

   type Error is record
      Kind : Error_Kind;
      Code : Operating_System_Code;
   end record;

   type Optional_Error (Is_Error : Boolean := False) is record
      case Is_Error is
         when True =>
            Value : Error;

         when False =>
            null;
      end case;
   end record;
   --  The result of an operation that may succeed, and the cause carried by
   --  an end event (no error for a graceful end or a local close).

   No_Error : constant Optional_Error := (Is_Error => False);

   function Description (Kind : Error_Kind) return String
   with Post => Description'Result'Length > 0;
   --  A fixed, non-empty, human-readable English text (spec AC-10).

end Network.Errors;
