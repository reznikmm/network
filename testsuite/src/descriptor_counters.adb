--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with GNAT.Directory_Operations;

package body Descriptor_Counters is

   -----------
   -- Count --
   -----------

   function Count return Natural is
      Directory : GNAT.Directory_Operations.Dir_Type;
      Name      : String (1 .. 256);
      Last      : Natural;
      Result    : Natural := 0;
   begin
      GNAT.Directory_Operations.Open (Directory, "/proc/self/fd");

      loop
         GNAT.Directory_Operations.Read (Directory, Name, Last);

         exit when Last = 0;

         if Name (1 .. Last) not in "." | ".." then
            Result := Result + 1;
         end if;
      end loop;

      GNAT.Directory_Operations.Close (Directory);

      --  The directory being read holds one descriptor itself

      return Result - 1;
   exception
      when others =>
         if GNAT.Directory_Operations.Is_Open (Directory) then
            GNAT.Directory_Operations.Close (Directory);
         end if;

         raise;
   end Count;

end Descriptor_Counters;
