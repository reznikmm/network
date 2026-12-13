--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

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
      use type GNAT.OS_Lib.File_Descriptor;

      Directory : GNAT.Directory_Operations.Dir_Type;
      Name      : String (1 .. 256);
      Last      : Natural;
      Result    : Natural := 0;
   begin
      GNAT.Directory_Operations.Open (Directory, "/proc/self/fdinfo");

      loop
         GNAT.Directory_Operations.Read (Directory, Name, Last);

         exit when Last = 0;

         if Name (1 .. Last) not in "." | ".." then
            declare
               --  Another task may close the descriptor at any moment: the
               --  file is then missing or empty, which Open_Read and Read
               --  report as values, so it counts no watch

               File   : constant GNAT.OS_Lib.File_Descriptor :=
                 GNAT.OS_Lib.Open_Read
                   ("/proc/self/fdinfo/" & Name (1 .. Last), GNAT.OS_Lib.Text);
               Buffer : String (1 .. 65_536);
               Length : Natural := 0;
               Count  : Integer;
            begin
               if File /= GNAT.OS_Lib.Invalid_FD then
                  loop
                     Count :=
                       GNAT.OS_Lib.Read
                         (File,
                          Buffer (Length + 1)'Address,
                          Buffer'Length - Length);

                     exit when Count <= 0;

                     Length := Length + Count;

                     exit when Length = Buffer'Length;
                  end loop;

                  GNAT.OS_Lib.Close (File);

                  for Index in 1 .. Length - 3 loop
                     if Buffer (Index .. Index + 3) = "tfd:"
                       and then (Index = 1
                                 or else Buffer (Index - 1) = ASCII.LF)
                     then
                        Result := Result + 1;
                     end if;
                  end loop;
               end if;
            end;
         end if;
      end loop;

      GNAT.Directory_Operations.Close (Directory);

      return Result;
   exception
      when others =>
         if GNAT.Directory_Operations.Is_Open (Directory) then
            GNAT.Directory_Operations.Close (Directory);
         end if;

         raise;
   end Watch_Count;

end Descriptor_Counters;
