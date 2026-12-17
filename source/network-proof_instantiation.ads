--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

with Network.Generic_Listeners;
with Network.Generic_Managers;

package Network.Proof_Instantiation
  with SPARK_Mode
is
   pragma Preelaborate;

   type Arbitrary_Context is limited private;

private

   type Arbitrary_Context is null record;

   package Listeners is new Network.Generic_Listeners (Arbitrary_Context);

   package Managers is new Network.Generic_Managers (Listeners);

end Network.Proof_Instantiation;
