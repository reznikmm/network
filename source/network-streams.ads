--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

with Ada.Streams;

package Network.Streams
  with SPARK_Mode
is
   pragma Pure;

   use type Ada.Streams.Stream_Element_Offset;

   type Stream is limited interface;
   --  One bidirectional byte connection to a remote peer (ADR-0002).

   function Is_Input_Closed (Self : Stream) return Boolean is abstract
   with Global => null;

   function Is_Output_Closed (Self : Stream) return Boolean is abstract
   with Global => null;

   procedure Read
     (Self : in out Stream;
      Data : in out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset)
   is abstract
   with
     Global     => null,
     Pre'Class  =>
       not Self.Is_Input_Closed
       and then Data'Length > 0
       and then Data'First > Ada.Streams.Stream_Element_Offset'First,
     Post'Class =>
       (Last <= Data'Last
        and then (Last >= Data'First or else Last + 1 = Data'First))
       and not Self.Is_Input_Closed
       and Self.Is_Output_Closed = Self.Is_Output_Closed'Old;
   --  Copies the bytes already available into Data (Data'First .. Last)
   --  and returns at once. Last = Data'First - 1 (zero bytes) means no data
   --  for now, end of input, or a failed connection; the cause arrives later
   --  with input closed (spec AC-05). After Close_Input, the first read that
   --  returns zero bytes ends the input (spec AC-08a, ADR-0007).

   procedure Write
     (Self : in out Stream;
      Data : Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset)
   is abstract
   with
     Global     => null,
     Pre'Class  =>
       not Self.Is_Output_Closed
       and then Data'Length > 0
       and then Data'First > Ada.Streams.Stream_Element_Offset'First,
     Post'Class =>
       (Last <= Data'Last
        and then (Last >= Data'First or else Last + 1 = Data'First))
       and not Self.Is_Output_Closed
       and Self.Is_Input_Closed = Self.Is_Input_Closed'Old;
   --  Hands Data (Data'First .. Last) to the kernel and returns at once,
   --  without waiting for room. Zero bytes means no room for now, output
   --  closed, or a failed connection; the cause arrives later with output
   --  closed (spec AC-04).

   procedure Close_Input (Self : in out Stream) is abstract
   with
     Global     => null,
     Post'Class =>
       Self.Is_Input_Closed = Self.Is_Input_Closed'Old
       and Self.Is_Output_Closed = Self.Is_Output_Closed'Old;
   --  Shuts down reading and discards nothing: the input stays open and
   --  readable until the Manager delivers input closed, which follows the
   --  first read that returns zero bytes (spec AC-08a, ADR-0007).

   procedure Close_Output (Self : in out Stream) is abstract
   with
     Global     => null,
     Post'Class =>
       Self.Is_Output_Closed
       and (Self.Is_Input_Closed = Self.Is_Input_Closed'Old);

   procedure Close (Self : in out Stream) is abstract
   with
     Global     => null,
     Post'Class => Self.Is_Input_Closed and Self.Is_Output_Closed;

end Network.Streams;
