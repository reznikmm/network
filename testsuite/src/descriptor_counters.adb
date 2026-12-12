--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Ada.Text_IO;

with GNAT.Directory_Operations;
with GNAT.OS_Lib;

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

   -----------------
   -- Watch_Count --
   -----------------

   function Watch_Count return Natural is
      Directory : GNAT.Directory_Operations.Dir_Type;
      Name      : String (1 .. 256);
      Last      : Natural;
      Result    : Natural := 0;
      File      : Ada.Text_IO.File_Type;
   begin
      GNAT.Directory_Operations.Open (Directory, "/proc/self/fdinfo");

      loop
         GNAT.Directory_Operations.Read (Directory, Name, Last);

         exit when Last = 0;

         --  An entry may be gone already: the descriptor of a file opened and
         --  closed by an earlier iteration of this loop

         if Name (1 .. Last) not in "." | ".."
           and then GNAT.OS_Lib.Is_Readable_File
                      ("/proc/self/fdinfo/" & Name (1 .. Last))
         then
            Ada.Text_IO.Open
              (File,
               Ada.Text_IO.In_File,
               "/proc/self/fdinfo/" & Name (1 .. Last));

            while not Ada.Text_IO.End_Of_File (File) loop
               declare
                  Line : constant String := Ada.Text_IO.Get_Line (File);
               begin
                  if Line'Length >= 4
                    and then Line (Line'First .. Line'First + 3) = "tfd:"
                  then
                     Result := Result + 1;
                  end if;
               end;
            end loop;

            Ada.Text_IO.Close (File);
         end if;
      end loop;

      GNAT.Directory_Operations.Close (Directory);

      return Result;
   exception
      when others =>
         if Ada.Text_IO.Is_Open (File) then
            Ada.Text_IO.Close (File);
         end if;

         if GNAT.Directory_Operations.Is_Open (Directory) then
            GNAT.Directory_Operations.Close (Directory);
         end if;

         raise;
   end Watch_Count;

end Descriptor_Counters;
