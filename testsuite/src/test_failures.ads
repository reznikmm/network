--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Trendy_Test;

package Test_Failures is

   procedure Test_Refused (Op : in out Trendy_Test.Operation'Class);
   --  Connect to a port with nothing listening ends with exactly one of
   --  two outcomes: Connect returns Refused with a nonzero code and the
   --  caller keeps the Listener; or the Listener gets Rejected once with
   --  Refused and a nonzero code, no other event, and is freed (AC-03)

   procedure Test_Reset (Op : in out Trendy_Test.Operation'Class);
   --  A peer reset gives input closed and output closed, each with Reset
   --  and a nonzero code, then closed last, once each; no can read or can
   --  write after the end of its direction; no descriptor stays open
   --  (AC-07)

   procedure Test_Reset_On_Write (Op : in out Trendy_Test.Operation'Class);
   --  The same when the Listener writes on every can write after the peer
   --  reset: one input closed and one output closed, each with Reset and a
   --  nonzero code, then closed (AC-07)

end Test_Failures;
