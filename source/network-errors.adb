--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

package body Network.Errors
  with SPARK_Mode
is

   -----------------
   -- Description --
   -----------------

   function Description (Kind : Error_Kind) return String
   is (case Kind is
         when Invalid_Address     => "invalid address",
         when Address_In_Use      => "address already in use",
         when Refused             => "connection refused",
         when Unreachable         => "network or host unreachable",
         when Timed_Out           => "connection timed out",
         when Reset               => "connection reset by peer",
         when Resources_Exhausted => "resources exhausted",
         when Other               => "other operating-system error");

end Network.Errors;
