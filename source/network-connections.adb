--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

package body Network.Connections
  with SPARK_Mode
is

   use type Ada.Streams.Stream_Element_Offset;
   use type Network.Errors.Operating_System_Code;

   procedure Fail (Self : in out Connection; Error : Network.Errors.Error)
   with
     Pre  => Self.State = Connected,
     Post =>
       Self.State = Connected
       and Self.Input_Is_Closed = Self.Input_Is_Closed'Old
       and Self.Output_Is_Closed = Self.Output_Is_Closed'Old
       and Self.Input_Close_Requested = Self.Input_Close_Requested'Old;
   --  Keep Error as the cause of every end event not yet due and make them
   --  due; no readiness event is due after a failure

   procedure End_Input
     (Self : in out Connection; Cause : Network.Errors.Optional_Error)
   with
     Pre  => Self.State = Connected,
     Post =>
       Self.State = Connected
       and Self.Input_Is_Closed = Self.Input_Is_Closed'Old
       and Self.Output_Is_Closed = Self.Output_Is_Closed'Old;
   --  Make input closed due with Cause, unless it is due already; no can
   --  read is due after it

   procedure Release
     (Self : in out Connection; Input_Ended : Boolean; Output_Ended : Boolean)
   with
     Pre  =>
       Self.State in Connecting | Connected
       and (if Self.State = Connected
            then Self.Input_End_Due and Self.Output_End_Due
            else not Input_Ended and not Output_Ended),
     Post =>
       Self.State = Released
       and Self.Input_Is_Closed = (Self.Input_Is_Closed'Old or Input_Ended)
       and Self.Output_Is_Closed = (Self.Output_Is_Closed'Old or Output_Ended)
       and Self.Input_End_Due = Self.Input_End_Due'Old
       and Self.Output_End_Due = Self.Output_End_Due'Old
       and Self.Pending (Closed) = (Self.State'Old = Connected)
       and Self.Pending (Rejected) = (Self.State'Old = Connecting)
       and not Self.Pending (Input_Closed)
       and not Self.Pending (Output_Closed);
   --  Close the held descriptor (the kernel then removes it from the epoll
   --  set), set the closed flags of the ended directions, and make the
   --  terminal event due: closed for a Connected connection, whose both end
   --  events are delivered, rejected for a Connecting one

   procedure Shut_Down
     (Self : in out Connection; Direction : Network.Linux.Shutdown_Direction)
   with
     Pre  => Self.State = Connected,
     Post =>
       Self.State = Connected
       and Self.Input_Is_Closed = Self.Input_Is_Closed'Old
       and Self.Output_Is_Closed = Self.Output_Is_Closed'Old
       and Self.Input_Close_Requested = Self.Input_Close_Requested'Old;
   --  shutdown(2) of the held descriptor. If it fails (ENOTCONN after a
   --  reset, for example) the connection fails with its pending socket
   --  error, or with the code of shutdown(2) if none is pending.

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

   --------------------
   -- After_Callback --
   --------------------

   procedure After_Callback (Self : in out Connection) is
   begin
      if Self.State = Connected
        and then Self.Input_Close_Requested
        and then not Self.Input_End_Due
      then
         Self.Pending (Can_Read) := True;
      end if;
   end After_Callback;

   -----------
   -- Close --
   -----------

   procedure Close (Self : in out Connection) is
      Input_End : constant Network.Errors.Optional_Error :=
        (if Self.Input_End_Due
         then Self.Input_End
         else Network.Errors.No_Error);

      Output_End : constant Network.Errors.Optional_Error :=
        (if Self.Output_End_Due
         then Self.Output_End
         else Network.Errors.No_Error);
   begin
      if Self.State = Connected then
         Shut_Down (Self, Network.Linux.Both);

         Self :=
           (Self
            with delta
              Input_Ready      => False,
              Output_Ready     => False,
              Input_Is_Closed  => True,
              Output_Is_Closed => True,
              Input_End_Due    => True,
              Output_End_Due   => True,
              Input_End        => Input_End,
              Output_End       => Output_End,
              Pending          =>
                (Self.Pending
                 with delta
                   Can_Read      => False,
                   Can_Write     => False,
                   Input_Closed  =>
                     Self.Pending (Input_Closed) or not Self.Input_End_Due,
                   Output_Closed =>
                     Self.Pending (Output_Closed) or not Self.Output_End_Due));
      end if;
   end Close;

   -----------------
   -- Close_Input --
   -----------------

   procedure Close_Input (Self : in out Connection) is
   begin
      if Self.State = Connected
        and then not Self.Input_Close_Requested
        and then not Self.Input_End_Due
      then
         Shut_Down (Self, Network.Linux.Reading);
         Self.Input_Close_Requested := True;
      end if;
   end Close_Input;

   ------------------
   -- Close_Output --
   ------------------

   procedure Close_Output (Self : in out Connection) is
      Output_End : constant Network.Errors.Optional_Error :=
        (if Self.Output_End_Due
         then Self.Output_End
         else Network.Errors.No_Error);
   begin
      if Self.State = Connected and then not Self.Output_Is_Closed then
         Shut_Down (Self, Network.Linux.Writing);

         Self :=
           (Self
            with delta
              Output_Ready     => False,
              Output_Is_Closed => True,
              Output_End_Due   => True,
              Output_End       => Output_End,
              Pending          =>
                (Self.Pending
                 with delta
                   Can_Write     => False,
                   Output_Closed =>
                     Self.Pending (Output_Closed) or not Self.Output_End_Due));
      end if;
   end Close_Output;

   ---------------
   -- End_Input --
   ---------------

   procedure End_Input
     (Self : in out Connection; Cause : Network.Errors.Optional_Error) is
   begin
      if not Self.Input_End_Due then
         Self :=
           (Self
            with delta
              Input_Ready   => False,
              Input_End_Due => True,
              Input_End     => Cause,
              Pending       =>
                (Self.Pending
                 with delta Can_Read => False, Input_Closed => True));
      end if;
   end End_Input;

   ----------
   -- Fail --
   ----------

   procedure Fail (Self : in out Connection; Error : Network.Errors.Error) is
      Cause : constant Network.Errors.Optional_Error :=
        (Is_Error => True, Value => Error);

      Input_End : constant Network.Errors.Optional_Error :=
        (if Self.Input_End_Due then Self.Input_End else Cause);

      Output_End : constant Network.Errors.Optional_Error :=
        (if Self.Output_End_Due then Self.Output_End else Cause);
   begin
      Self :=
        (Self
         with delta
           Input_Ready    => False,
           Output_Ready   => False,
           Input_End_Due  => True,
           Output_End_Due => True,
           Input_End      => Input_End,
           Output_End     => Output_End,
           Pending        =>
             (Self.Pending
              with delta
                Can_Read      => False,
                Can_Write     => False,
                Input_Closed  =>
                  Self.Pending (Input_Closed) or not Self.Input_End_Due,
                Output_Closed =>
                  Self.Pending (Output_Closed) or not Self.Output_End_Due));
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
            if (Edge.Input or Edge.Hang_Up) and not Self.Input_End_Due then
               Self :=
                 (Self
                  with delta
                    Input_Ready => True,
                    Pending     => (Self.Pending with delta Can_Read => True));
            end if;

            if Edge.Output and not Self.Output_End_Due then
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
              (State                 => Connecting,
               Socket                => Socket,
               Input_Ready           => False,
               Output_Ready          => False,
               Input_Is_Closed       => False,
               Output_Is_Closed      => False,
               Input_End_Due         => False,
               Output_End_Due        => False,
               Input_Close_Requested => False,
               Pending               => [others => False],
               Rejection             =>
                 (Kind => Network.Errors.Other, Code => 0),
               Input_End             => Network.Errors.No_Error,
               Output_End            => Network.Errors.No_Error);
            Code := 0;
         else
            Network.Linux.Close (Socket, Ignore);
            pragma Unreferenced (Ignore);
            Self := (Self with delta Socket => Socket);
         end if;
      end if;

      Error := Network.Linux.To_Optional_Error (Code);
   end Open;

   ----------
   -- Read --
   ----------

   procedure Read
     (Self : in out Connection;
      Data : in out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset)
   is
      Code : Network.Errors.Operating_System_Code;
   begin
      Network.Linux.Receive (Self.Socket, Data, Last, Code);

      if Code = 0 and Last >= Data'First then
         null;
      elsif Code = 0 or Self.Input_Close_Requested then
         --  The end of input, or any zero-byte read after Close_Input

         End_Input
           (Self,
            (if Code in 0 | Network.Linux.Try_Again
             then Network.Errors.No_Error
             else (Is_Error => True, Value => Network.Linux.To_Error (Code))));
      elsif Code = Network.Linux.Try_Again then
         Self.Input_Ready := False;
      else
         Fail (Self, Network.Linux.To_Error (Code));
      end if;
   end Read;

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
      Both   : constant Boolean := Self.State = Connected;
      --  A Connected connection is released only once both end events are
      --  delivered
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
             [Rejected => not Both, Closed => Both, others => False]);
   end Release;

   ---------------
   -- Shut_Down --
   ---------------

   procedure Shut_Down
     (Self : in out Connection; Direction : Network.Linux.Shutdown_Direction)
   is
      Code    : Network.Errors.Operating_System_Code;
      Pending : Network.Errors.Operating_System_Code;
      Status  : Network.Errors.Operating_System_Code;
   begin
      Network.Linux.Shutdown (Self.Socket, Direction, Code);

      if Code /= 0 then
         Network.Linux.Get_Pending_Error (Self.Socket, Pending, Status);
         Fail
           (Self,
            Network.Linux.To_Error
              (if Status = 0 and Pending /= 0 then Pending else Code));
      end if;
   end Shut_Down;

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

            if Self.Output_End_Due and not Self.Pending (Output_Closed) then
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

            if Self.Input_End_Due and not Self.Pending (Input_Closed) then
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

   -----------
   -- Write --
   -----------

   procedure Write
     (Self : in out Connection;
      Data : Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset)
   is
      Code : Network.Errors.Operating_System_Code;
   begin
      Network.Linux.Send (Self.Socket, Data, Last, Code);

      if Code = 0 then
         null;
      elsif Code = Network.Linux.Try_Again then
         Self.Output_Ready := False;
      else
         Fail (Self, Network.Linux.To_Error (Code));
      end if;
   end Write;

end Network.Connections;
