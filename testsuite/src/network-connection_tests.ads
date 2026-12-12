--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Trendy_Test;

package Network.Connection_Tests is

   procedure Test_Open_Abandon (Op : in out Trendy_Test.Operation'Class);
   --  Open to a listening peer starts connecting; Abandon releases the
   --  descriptor

   procedure Test_Open_Refused (Op : in out Trendy_Test.Operation'Class);
   --  Open to an unused port is connecting or refused at once (AC-03); no
   --  descriptor stays held after a failure

   procedure Test_Rejected (Op : in out Trendy_Test.Operation'Class);
   --  A later refusal gives rejected with Refused and its code, and then no
   --  event (AC-03)

   procedure Test_Connected (Op : in out Trendy_Test.Operation'Class);
   --  A connect to a listening peer gives connected first, then can write

   procedure Test_Reset (Op : in out Trendy_Test.Operation'Class);
   --  A peer reset gives input closed and output closed with Reset, then
   --  closed last, once each, and releases the descriptor (AC-06, AC-07)

end Network.Connection_Tests;
