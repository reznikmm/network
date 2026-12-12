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

end Network.Connection_Tests;
