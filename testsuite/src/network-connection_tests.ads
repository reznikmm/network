--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Trendy_Test;
with Network.Streams;
with Network.Errors;

package Network.Connection_Tests is
   procedure Queue_End
     (Stream : in out Network.Streams.Stream'Class;
      Input  : Boolean;
      Cause  : Network.Errors.Optional_Error);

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

   procedure Test_Partial_Write (Op : in out Trendy_Test.Operation'Class);
   --  A write to a slow reader accepts fewer bytes than given (AC-04)

   procedure Test_Read_Until_End (Op : in out Trendy_Test.Operation'Class);
   --  Reads until zero bytes return the reply, then input closed without
   --  error; close output gives output closed, then closed (AC-05, AC-08)

   procedure Test_Close_Input (Op : in out Trendy_Test.Operation'Class);
   --  After close input, can read comes without new data and the first
   --  zero-byte read ends the input without error (AC-08a)

   procedure Test_Close (Op : in out Trendy_Test.Operation'Class);
   --  Close gives input closed and output closed without error and no can
   --  read, then closed (AC-08a)

   procedure Test_Write_After_Reset (Op : in out Trendy_Test.Operation'Class);
   --  A write after a peer reset returns zero bytes and the end events carry
   --  Reset (AC-04, AC-07)

   procedure Test_Reset_After_Close_Input
     (Op : in out Trendy_Test.Operation'Class);
   --  A read that fails with a reset after close input ends both directions
   --  with Reset, then closed, without any write (AC-07, AC-08a)

   procedure Test_Close_Input_After_Peer_End
     (Op : in out Trendy_Test.Operation'Class);
   --  Close input after close output and the peer's end of output, with the
   --  reply still unread: the reply stays readable and input closed comes
   --  without error (AC-08a)

   procedure Test_Release_Removes_Watch
     (Op : in out Trendy_Test.Operation'Class);
   --  A released connection is no longer watched by its epoll set, even when
   --  another descriptor still refers to its socket (sad.md §8)

   procedure Test_Close_Drains (Op : in out Trendy_Test.Operation'Class);
   --  Close with unread input discards it before the descriptor is closed,
   --  so the peer sees an orderly end of input, not a reset (sad.md §8, §11)

end Network.Connection_Tests;
