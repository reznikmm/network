--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

package body Network.Polls
  with SPARK_Mode
is

   use type Network.Errors.Operating_System_Code;
   use type Network.Linux.Event_Flags;

   function Has
     (Flags : Network.Linux.Event_Flags; Flag : Network.Linux.Event_Flags)
      return Boolean
   is ((Flags and Flag) /= 0);

   -----------
   -- Close --
   -----------

   procedure Close (Set : in out Poll_Set) is
      Code : Network.Errors.Operating_System_Code;
   begin
      Network.Linux.Close (Set.Poll, Code);
      pragma Unreferenced (Code);
   end Close;

   ------------
   -- Create --
   ------------

   procedure Create
     (Set : in out Poll_Set; Error : out Network.Errors.Optional_Error)
   is
      Code : Network.Errors.Operating_System_Code;
   begin
      Network.Linux.Create_Poll (Set.Poll, Code);
      Error := Network.Linux.To_Optional_Error (Code);
   end Create;

   --------------
   -- Register --
   --------------

   procedure Register
     (Set       : Poll_Set;
      Socket    : Network.Linux.Open_Descriptor;
      Slot      : Slot_Number;
      Error     : out Network.Errors.Optional_Error;
      Listening : Boolean := False)
   is
      Code : Network.Errors.Operating_System_Code;
   begin
      Network.Linux.Add_Watch
        (Set.Poll, Socket, Network.Linux.Event_Key (Slot), Code, Listening);
      Error := Network.Linux.To_Optional_Error (Code);
   end Register;

   ------------
   -- Remove --
   ------------

   procedure Remove
     (Set    : Poll_Set;
      Socket : Network.Linux.Open_Descriptor;
      Error  : out Network.Errors.Optional_Error)
   is
      Code : Network.Errors.Operating_System_Code;
   begin
      Network.Linux.Remove_Watch (Set.Poll, Socket, Code);
      Error := Network.Linux.To_Optional_Error (Code);
   end Remove;

   -------------
   -- Release --
   -------------

   procedure Release
     (Set    : Poll_Set;
      Socket : in out Network.Linux.Descriptor;
      Drain  : Boolean) is
   begin
      Network.Linux.Close_Socket (Set.Poll, Socket, Drain);
   end Release;

   ---------------------
   -- To_Milliseconds --
   ---------------------

   function To_Milliseconds
     (Timeout : Duration) return Network.Linux.Milliseconds
   is
      Scaled : constant Duration := Timeout * 1000;
      Result : Network.Linux.Milliseconds :=
        Network.Linux.Milliseconds (Scaled);
   begin
      if Duration (Result) < Scaled then
         Result := Result + 1;
      end if;

      return Result;
   end To_Milliseconds;

   ----------
   -- Wait --
   ----------

   procedure Wait
     (Set     : Poll_Set;
      Timeout : Duration;
      Events  : in out Poll_Event_Array;
      Count   : out Natural)
   is
      Raw  : Network.Linux.Event_Array (1 .. Events'Last) :=
        [others => (Flags => 0, Key => 0)];
      Last : Natural;
      Code : Network.Errors.Operating_System_Code;
   begin
      Count := 0;
      Network.Linux.Wait
        (Set.Poll, Raw, To_Milliseconds (Timeout), Last, Code);

      if Code = 0 then
         for Index in 1 .. Last loop
            pragma Loop_Invariant (Count < Index);

            --  A key is always a slot given to Register; anything else is
            --  skipped rather than trusted

            if Raw (Index).Key
               in 1 .. Network.Linux.Event_Key (Slot_Number'Last)
            then
               Count := Count + 1;
               Events (Count) :=
                 (Slot    => Slot_Number (Raw (Index).Key),
                  Input   =>
                    Has
                      (Raw (Index).Flags,
                       Network.Linux.Input_Ready
                       or Network.Linux.Peer_Closed_Writing),
                  Output  =>
                    Has (Raw (Index).Flags, Network.Linux.Output_Ready),
                  Error   =>
                    Has (Raw (Index).Flags, Network.Linux.Error_Condition),
                  Hang_Up => Has (Raw (Index).Flags, Network.Linux.Hang_Up));
            end if;
         end loop;
      end if;
   end Wait;

end Network.Polls;
