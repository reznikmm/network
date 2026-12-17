--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Network.Address_Tests;
with Network.Connection_Tests;
with Network.Linux_Tests;
with Network.Poll_Tests;
with Test_Closes;
with Test_End_To_End;
with Test_Errors;
with Test_Failures;
with Test_Init;
with Test_Loopback_Peers;
with Test_Managers;
with Test_Stress;
with Trendy_Test.Reports;

procedure Testsuite is
   Tests : constant Trendy_Test.Test_Group :=
     [Test_Init.Test_Basic_Init'Access,
      Test_Errors.Test_Description'Access,
      Network.Address_Tests.Test_Valid'Access,
      Network.Address_Tests.Test_Invalid'Access,
      Test_Loopback_Peers.Test_Echo'Access,
      Test_Loopback_Peers.Test_Reset'Access,
      Test_Loopback_Peers.Test_Refused'Access,
      Test_Loopback_Peers.Test_Slow_Reader'Access,
      Test_Loopback_Peers.Test_Sink'Access,
      Test_Loopback_Peers.Test_Descriptor_Count'Access,
      Network.Linux_Tests.Test_Error_Mapping'Access,
      Network.Linux_Tests.Test_Open_Close'Access,
      Network.Linux_Tests.Test_Connect_Refused'Access,
      Network.Linux_Tests.Test_Exchange'Access,
      Network.Linux_Tests.Test_Send_After_Reset'Access,
      Network.Linux_Tests.Test_Poll_Create_Close'Access,
      Network.Linux_Tests.Test_Poll_Ready'Access,
      Network.Linux_Tests.Test_Poll_Refused'Access,
      Network.Poll_Tests.Test_Create_Close'Access,
      Network.Poll_Tests.Test_Timeout_Conversion'Access,
      Network.Poll_Tests.Test_Wait_Timeout'Access,
      Network.Poll_Tests.Test_Output_Edge'Access,
      Network.Connection_Tests.Test_Open_Abandon'Access,
      Network.Connection_Tests.Test_Open_Refused'Access,
      Network.Connection_Tests.Test_Rejected'Access,
      Network.Connection_Tests.Test_Connected'Access,
      Network.Connection_Tests.Test_Reset'Access,
      Network.Connection_Tests.Test_Partial_Write'Access,
      Network.Connection_Tests.Test_Read_Until_End'Access,
      Network.Connection_Tests.Test_Close_Input'Access,
      Network.Connection_Tests.Test_Close'Access,
      Network.Connection_Tests.Test_Write_After_Reset'Access,
      Network.Connection_Tests.Test_Reset_After_Close_Input'Access,
      Network.Connection_Tests.Test_Close_Input_After_Peer_End'Access,
      Network.Connection_Tests.Test_Release_Removes_Watch'Access,
      Network.Connection_Tests.Test_Close_Drains'Access,
      Test_Managers.Test_Server_Failures'Access,
      Test_Managers.Test_Mixed_Shutdown'Access,
      Test_Managers.Test_Admission'Access,
      Test_Managers.Test_Listen'Access,
      Test_Managers.Test_Initialize'Access,
      Test_Managers.Test_Invalid_Address'Access,
      Test_Managers.Test_No_Free_Slot'Access,
      Test_Managers.Test_Refusal'Access,
      Test_Managers.Test_Connected'Access,
      Test_Managers.Test_Close_In_Write'Access,
      Test_Managers.Test_Timeout'Access,
      Test_Managers.Test_Shutdown'Access,
      Test_End_To_End.Test_Shared_Echo'Access,
      Test_End_To_End.Test_Echo_Then_End'Access,
      Test_Failures.Test_Refused'Access,
      Test_Failures.Test_Reset'Access,
      Test_Failures.Test_Reset_On_Write'Access,
      Test_Closes.Test_Diagnostic_Orders'Access,
      Test_Closes.Test_Graceful'Access,
      Test_Closes.Test_Close_Input'Access,
      Test_Closes.Test_Close_Input_Abandoned'Access,
      Test_Closes.Test_Close_Output'Access,
      Test_Closes.Test_Close'Access,
      Test_Stress.Test_Server_Recovery'Access,
      Test_Stress.Test_Large_Payload'Access,
      Test_Stress.Test_No_Leak'Access];
begin
   Trendy_Test.Register (Tests);
   Trendy_Test.Reports.Print_Basic_Report (Trendy_Test.Run);
end Testsuite;
