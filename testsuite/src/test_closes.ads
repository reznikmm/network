--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Trendy_Test;

package Test_Closes is

   procedure Test_Diagnostic_Orders (Op : in out Trendy_Test.Operation'Class);

   procedure Test_Graceful (Op : in out Trendy_Test.Operation'Class);
   --  The peer ends its output; on input closed the Listener closes output;
   --  output closed then closed follow, no descriptor stays open (AC-08)

   procedure Test_Close_Input (Op : in out Trendy_Test.Operation'Class);
   --  Close input without reading to the end: can read comes again, reads
   --  continue until zero bytes, then input closed without error and no
   --  data is lost (AC-08a)

   procedure Test_Close_Input_Abandoned
     (Op : in out Trendy_Test.Operation'Class);
   --  Close input and then neither read nor close: no closed until Shutdown,
   --  which delivers the end events and closed (AC-08a, AC-18)

   procedure Test_Close_Output (Op : in out Trendy_Test.Operation'Class);
   --  Close output while the peer is sending: output closed without error,
   --  input is still read to the end (AC-08a)

   procedure Test_Close (Op : in out Trendy_Test.Operation'Class);
   --  Close with unread data: input closed and output closed without error,
   --  no further can read, then closed (AC-08a)

end Test_Closes;
