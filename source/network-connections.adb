--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

package body Network.Connections
  with SPARK_Mode
is

   use type Network.Errors.Operating_System_Code;

   procedure Fail (Self : in out Connection; Error : Network.Errors.Error)
   with Pre => Self.State = Connected, Post => Self.State = Connected;
   --  Keep Error as the cause of every end event not yet due and make them
   --  due; no readiness event is due after a failure

   procedure Release
     (Self : in out Connection; Input_Ended : Boolean; Output_Ended : Boolean)
   with
     Pre  => Self.State in Connecting | Connected,
     Post =>
       Self.State = Released
       and Self.Input_Is_Closed = (Self.Input_Is_Closed'Old or Input_Ended)
       and Self.Output_Is_Closed = (Self.Output_Is_Closed'Old or Output_Ended);
   --  Close the held descriptor (the kernel then removes it from the epoll
   --  set), set the closed flags of the ended directions, and make the
   --  terminal event due: closed once both directions are closed, rejected
   --  otherwise

   -------------
   -- Abandon --
   -------------

   procedure Abandon (Self : in out Connection) is
      Socket : Network.Linux.Descriptor := Self.Socket;
      Code   : Network.Errors.Operating_System_Code;
   begin
      if Socket /= Network.Linux.No_Descriptor then
         Network.Linux.Close (Socket, Code);
         pragma Unreferenced (Code);
      end if;

      Self :=
        (Self
         with delta
           State   => Closed,
           Socket  => Socket,
           Pending => [others => False]);
   end Abandon;

   ----------
   -- Fail --
   ----------

   procedure Fail (Self : in out Connection; Error : Network.Errors.Error) is
      Cause : constant Network.Errors.Optional_Error :=
        (Is_Error => True, Value => Error);

      Input_End : constant Network.Errors.Optional_Error :=
        (if Self.Input_Is_Closed or Self.Pending (Input_Closed)
         then Self.Input_End
         else Cause);

      Output_End : constant Network.Errors.Optional_Error :=
        (if Self.Output_Is_Closed or Self.Pending (Output_Closed)
         then Self.Output_End
         else Cause);
   begin
      Self :=
        (Self
         with delta
           Input_Ready  => False,
           Output_Ready => False,
           Input_End    => Input_End,
           Output_End   => Output_End,
           Pending      =>
             (Self.Pending
              with delta
                Can_Read      => False,
                Can_Write     => False,
                Input_Closed  => not Self.Input_Is_Closed,
                Output_Closed => not Self.Output_Is_Closed));
   end Fail;

   -----------------
   -- Handle_Edge --
   -----------------

   procedure Handle_Edge
     (Self : in out Connection; Edge : Network.Polls.Poll_Event)
   is
      Pending : Network.Errors.Operating_System_Code;
      Code    : Network.Errors.Operating_System_Code;
      Failure : Network.Errors.Operating_System_Code;
   begin
      case Self.State is
         when Closed | Released =>
            null;

         when Connecting        =>
            if Edge.Output or Edge.Error or Edge.Hang_Up then
               Network.Linux.Get_Pending_Error (Self.Socket, Pending, Code);
               Failure := (if Code /= 0 then Code else Pending);

               if Failure /= 0 then
                  Self.Rejection := Network.Linux.To_Error (Failure);
                  Release (Self, Input_Ended => False, Output_Ended => False);
               elsif Edge.Output then
                  Self :=
                    (Self
                     with delta
                       State        => Connected,
                       Input_Ready  => Edge.Input,
                       Output_Ready => True,
                       Pending      =>
                         [Connected => True,
                          Can_Read  => Edge.Input,
                          Can_Write => True,
                          others    => False]);
               end if;
            end if;

         when Connected         =>
            if (Edge.Input or Edge.Hang_Up)
              and not Self.Input_Is_Closed
              and not Self.Pending (Input_Closed)
            then
               Self :=
                 (Self
                  with delta
                    Input_Ready => True,
                    Pending     => (Self.Pending with delta Can_Read => True));
            end if;

            if Edge.Output
              and not Self.Output_Is_Closed
              and not Self.Pending (Output_Closed)
            then
               Self :=
                 (Self
                  with delta
                    Output_Ready => True,
                    Pending      =>
                      (Self.Pending with delta Can_Write => True));
            end if;

            if Edge.Error or Edge.Hang_Up then
               Network.Linux.Get_Pending_Error (Self.Socket, Pending, Code);
               Failure := (if Code /= 0 then Code else Pending);

               if Failure /= 0 then
                  Fail (Self, Network.Linux.To_Error (Failure));
               end if;
            end if;
      end case;
   end Handle_Edge;

   ----------
   -- Open --
   ----------

   procedure Open
     (Self    : in out Connection;
      Address : Network.Addresses.Address;
      Error   : out Network.Errors.Optional_Error)
   is
      Socket : Network.Linux.Descriptor;
      Code   : Network.Errors.Operating_System_Code;
      Ignore : Network.Errors.Operating_System_Code;
   begin
      Network.Linux.Open_Socket (Socket, Code);

      if Code = 0 then
         Network.Linux.Connect (Socket, Address, Code);

         if Code in 0 | Network.Linux.In_Progress then
            Self :=
              (State            => Connecting,
               Socket           => Socket,
               Input_Ready      => False,
               Output_Ready     => False,
               Input_Is_Closed  => False,
               Output_Is_Closed => False,
               Pending          => [others => False],
               Rejection        => (Kind => Network.Errors.Other, Code => 0),
               Input_End        => Network.Errors.No_Error,
               Output_End       => Network.Errors.No_Error);
            Code := 0;
         else
            Network.Linux.Close (Socket, Ignore);
            pragma Unreferenced (Ignore);
            Self := (Self with delta Socket => Socket);
         end if;
      end if;

      Error := Network.Linux.To_Optional_Error (Code);
   end Open;

   -------------
   -- Release --
   -------------

   procedure Release
     (Self : in out Connection; Input_Ended : Boolean; Output_Ended : Boolean)
   is
      Socket : Network.Linux.Descriptor := Self.Socket;
      Code   : Network.Errors.Operating_System_Code;
      Input  : constant Boolean := Self.Input_Is_Closed or Input_Ended;
      Output : constant Boolean := Self.Output_Is_Closed or Output_Ended;
   begin
      Network.Linux.Close (Socket, Code);
      pragma Unreferenced (Code);

      Self :=
        (Self
         with delta
           State            => Released,
           Socket           => Socket,
           Input_Ready      => False,
           Output_Ready     => False,
           Input_Is_Closed  => Input,
           Output_Is_Closed => Output,
           Pending          =>
             [Rejected => not (Input and Output),
              Closed   => Input and Output,
              others   => False]);
   end Release;

   ----------------
   -- Take_Event --
   ----------------

   procedure Take_Event
     (Self  : in out Connection;
      Event : out Event_Kind;
      Error : out Network.Errors.Optional_Error) is
   begin
      Event := Next_Event (Self);
      Error := Network.Errors.No_Error;

      case Event is
         when No_Event                         =>
            null;

         when Connected | Can_Read | Can_Write =>
            Self.Pending (Event) := False;

         when Rejected                         =>
            Error := (Is_Error => True, Value => Self.Rejection);
            Self :=
              (Self with delta State => Closed, Pending => [others => False]);

         when Input_Closed                     =>
            Error := Self.Input_End;

            if Self.Output_Is_Closed then
               Release (Self, Input_Ended => True, Output_Ended => False);
            else
               Self :=
                 (Self
                  with delta
                    Input_Is_Closed => True,
                    Input_Ready     => False,
                    Pending         =>
                      (Self.Pending
                       with delta Can_Read => False, Input_Closed => False));
            end if;

         when Output_Closed                    =>
            Error := Self.Output_End;

            if Self.Input_Is_Closed then
               Release (Self, Input_Ended => False, Output_Ended => True);
            else
               Self :=
                 (Self
                  with delta
                    Output_Is_Closed => True,
                    Output_Ready     => False,
                    Pending          =>
                      (Self.Pending
                       with delta Can_Write => False, Output_Closed => False));
            end if;

         when Closed                           =>
            Self :=
              (Self with delta State => Closed, Pending => [others => False]);
      end case;
   end Take_Event;

end Network.Connections;
