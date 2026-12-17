--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Trendy_Test;

package Test_Managers is

   procedure Test_Initialize (Op : in out Trendy_Test.Operation'Class);
   --  A new Manager is closed and holds no Listener; Initialize opens it

   procedure Test_Invalid_Address (Op : in out Trendy_Test.Operation'Class);
   --  Every text outside the address grammar gives Invalid_Address with
   --  code 0, and the caller keeps the Listener (AC-02)

   procedure Test_No_Free_Slot (Op : in out Trendy_Test.Operation'Class);
   --  With every slot used, Connect gives Resources_Exhausted with code 0
   --  and the caller keeps the Listener (AC-02b)

   procedure Test_Refusal (Op : in out Trendy_Test.Operation'Class);

   procedure Test_Connected (Op : in out Trendy_Test.Operation'Class);
   --  Connected comes once and first, then can write; no callback inside
   --  Connect; the Context counter equals the callbacks called (AC-01,
   --  AC-11, AC-17)

   procedure Test_Close_In_Write (Op : in out Trendy_Test.Operation'Class);
   --  A callback that writes and closes its Stream sees no nested callback;
   --  the end events and closed follow in the same processing, and the
   --  Listener is freed (AC-16, AC-17)

   procedure Test_Timeout (Op : in out Trendy_Test.Operation'Class);
   --  A zero timeout returns at once; 0.2 s waits at least 0.2 s and not
   --  much longer (AC-17)

   procedure Test_Shutdown (Op : in out Trendy_Test.Operation'Class);
   --  Shutdown rejects a connecting connection with Other and code 0, ends
   --  a connected one with input closed, output closed and closed without
   --  error, frees every Listener and closes every descriptor; Initialize
   --  then succeeds again (AC-18)

   procedure Test_Listen (Op : in out Trendy_Test.Operation'Class);

   procedure Test_Admission (Op : in out Trendy_Test.Operation'Class);

   procedure Test_Mixed_Shutdown (Op : in out Trendy_Test.Operation'Class);

   procedure Test_Server_Failures (Op : in out Trendy_Test.Operation'Class);

end Test_Managers;
