--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Trendy_Test;

package Network.Linux_Tests is

   procedure Test_Error_Mapping (Op : in out Trendy_Test.Operation'Class);
   --  Every listed errno maps to its Error kind, an unknown one to Other,
   --  and the code is kept (AC-09)

   procedure Test_Open_Close (Op : in out Trendy_Test.Operation'Class);
   --  A socket is opened and closed without leaking a descriptor

   procedure Test_Connect_Refused (Op : in out Trendy_Test.Operation'Class);
   --  A connect to an unused loopback port is in progress or refused

   procedure Test_Exchange (Op : in out Trendy_Test.Operation'Class);
   --  Connect, send, shut down writing and receive until the end of input
   --  against an echo peer

   procedure Test_Send_After_Reset (Op : in out Trendy_Test.Operation'Class);
   --  A send to a reset peer fails with Reset and raises no SIGPIPE

end Network.Linux_Tests;
