--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

package body Network.TCP
  with SPARK_Mode
is
   function Last_Error
     (Self : Network.Streams.Stream'Class) return Network.Errors.Optional_Error
   is (if Self in Stream'Class
       then Stream'Class (Self).Last_Error
       else Network.Errors.No_Error);
end Network.TCP;
