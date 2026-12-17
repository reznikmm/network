--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

with Network.Streams;
with Network.Errors;

package Network.TCP
  with SPARK_Mode
is
   pragma Preelaborate;

   type Stream is limited interface and Network.Streams.Stream;

   --  Snapshot during a failed directional callback, No_Error otherwise.
   function Last_Error (Self : Stream) return Network.Errors.Optional_Error
   is abstract
   with Global => null;

   function Last_Error
     (Self : Network.Streams.Stream'Class) return Network.Errors.Optional_Error
   with Global => null;
end Network.TCP;
