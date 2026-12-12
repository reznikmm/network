--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

package Descriptor_Counters is

   function Count return Natural;
   --  Number of open file descriptors of this process, counted as the entries
   --  of /proc/self/fd. The descriptor used to read the directory is not
   --  counted, so two calls in a row agree.

end Descriptor_Counters;
