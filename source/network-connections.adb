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
     Pre  => Self.Data.State = Connected,
     Post =>
       Self.Data.State = Connected
       and Self.Data.Input_Is_Closed = Self.Data.Input_Is_Closed'Old
       and Self.Data.Output_Is_Closed = Self.Data.Output_Is_Closed'Old
       and Self.Data.Input_Close_Requested
           = Self.Data.Input_Close_Requested'Old;
   --  Keep Error as the cause of every end event not yet due and make them
   --  due; no readiness event is due after a failure

   procedure End_Input
     (Self : in out Connection; Cause : Network.Errors.Optional_Error)
   with
     Pre  => Self.Data.State = Connected,
     Post =>
       Self.Data.State = Connected
       and Self.Data.Input_Is_Closed = Self.Data.Input_Is_Closed'Old
       and Self.Data.Output_Is_Closed = Self.Data.Output_Is_Closed'Old;
   --  Make input closed due with Cause, unless it is due already; no can
   --  read is due after it

   procedure Release
     (Self : in out Connection; Input_Ended : Boolean; Output_Ended : Boolean)
   with
     Pre  =>
       Self.Data.State in Connecting | Connected
       and (if Self.Data.State = Connected
            then Self.Data.Input_End_Due and Self.Data.Output_End_Due
            else not Input_Ended and not Output_Ended),
     Post =>
       Self.Data.State = Released
       and Self.Data.Input_Is_Closed
           = (Self.Data.Input_Is_Closed'Old or Input_Ended)
       and Self.Data.Output_Is_Closed
           = (Self.Data.Output_Is_Closed'Old or Output_Ended)
       and Self.Data.Input_End_Due = Self.Data.Input_End_Due'Old
       and Self.Data.Output_End_Due = Self.Data.Output_End_Due'Old
       and Self.Data.Pending (Closed) = (Self.Data.State'Old = Connected)
       and Self.Data.Pending (Rejected) = (Self.Data.State'Old = Connecting)
       and not Self.Data.Pending (Input_Closed)
       and not Self.Data.Pending (Output_Closed);
   --  Close the held descriptor as Close_Socket does, draining it when
   --  Connected, set the closed flags of the ended directions, and make the
   --  terminal event due: closed for a Connected connection, whose both end
   --  events are delivered, rejected for a Connecting one

   procedure Close_Socket
     (Socket : in out Network.Linux.Descriptor;
      Poll   : in out Network.Polls.Poll_Set;
      Drain  : Boolean)
   with
     Pre  => Socket in Network.Linux.Open_Descriptor,
     Post =>
       Socket = Network.Linux.No_Descriptor
       and not Network.Polls.Is_Open (Poll);
   --  Network.Polls.Release of Socket from Poll (stop watching, drain when
   --  Drain, close), then forget Poll

   procedure Shut_Down
     (Self : in out Connection; Direction : Network.Linux.Shutdown_Direction)
   with
     Pre  => Self.Data.State = Connected,
     Post =>
       Self.Data.State = Connected
       and Self.Data.Input_Is_Closed = Self.Data.Input_Is_Closed'Old
       and Self.Data.Output_Is_Closed = Self.Data.Output_Is_Closed'Old
       and Self.Data.Input_Close_Requested
           = Self.Data.Input_Close_Requested'Old;
   --  shutdown(2) of the held descriptor. If it fails (ENOTCONN after a
   --  reset, for example) the connection fails with its pending socket
   --  error, or with the code of shutdown(2) if none is pending, except
   --  ENOTCONN with no socket error, which changes nothing.

   -----------
   -- Adopt --
   -----------

   procedure Adopt
     (Self   : in out Connection;
      Socket : in out Network.Linux.Descriptor;
      Set    : Network.Polls.Poll_Set;
      Slot   : Network.Polls.Slot_Number;
      Error  : out Network.Errors.Optional_Error)
   is
      Ignored : Network.Errors.Operating_System_Code;
   begin
      Network.Polls.Register (Set, Socket, Slot, Error);
      if Error.Is_Error then
         Network.Linux.Close (Socket, Ignored);
      else
         Self.Data :=
           (State   => Connected,
            Socket  => Socket,
            Poll    => Set,
            Pending => [Connected => True, others => False],
            others  => <>);
         Socket := Network.Linux.No_Descriptor;
      end if;
   end Adopt;

   -------------
   -- Abandon --
   -------------

   procedure Abandon (Self : in out Connection) is
      Socket : Network.Linux.Descriptor := Self.Data.Socket;
      Poll   : Network.Polls.Poll_Set := Self.Data.Poll;
   begin
      if Socket /= Network.Linux.No_Descriptor then
         Close_Socket (Socket, Poll, Drain => False);
      end if;

      Self.Data :=
        (Self.Data
         with delta
           State   => Closed,
           Socket  => Socket,
           Poll    => Poll,
           Pending => [others => False]);
   end Abandon;

   ------------------
   -- Close_Socket --
   ------------------

   procedure Close_Socket
     (Socket : in out Network.Linux.Descriptor;
      Poll   : in out Network.Polls.Poll_Set;
      Drain  : Boolean)
   is
      Unwatched : Network.Polls.Poll_Set;
   begin
      Network.Polls.Release (Poll, Socket, Drain);
      Poll := Unwatched;
   end Close_Socket;

   -----------
   -- Close --
   -----------

   procedure Close (Self : in out Connection) is
      Input_End : constant Network.Errors.Optional_Error :=
        (if Self.Data.Input_End_Due
         then Self.Data.Input_End
         else Network.Errors.No_Error);

      Output_End : constant Network.Errors.Optional_Error :=
        (if Self.Data.Output_End_Due
         then Self.Data.Output_End
         else Network.Errors.No_Error);
   begin
      if Self.Data.State = Connected then
         Shut_Down (Self, Network.Linux.Both);

         Self.Data :=
           (Self.Data
            with delta
              Input_Is_Closed  => True,
              Output_Is_Closed => True,
              Input_End_Due    => True,
              Output_End_Due   => True,
              Input_End        => Input_End,
              Output_End       => Output_End,
              Pending          =>
                (Self.Data.Pending
                 with delta
                   Connected     => False,
                   Can_Read      => False,
                   Can_Write     => False,
                   Input_Closed  =>
                     Self.Data.Pending (Input_Closed)
                     or not Self.Data.Input_End_Due,
                   Output_Closed =>
                     Self.Data.Pending (Output_Closed)
                     or not Self.Data.Output_End_Due));
      end if;
   end Close;

   -----------------
   -- Close_Input --
   -----------------

   procedure Close_Input (Self : in out Connection) is
   begin
      if Self.Data.State = Connected
        and then not Self.Data.Input_Close_Requested
        and then not Self.Data.Input_End_Due
      then
         Shut_Down (Self, Network.Linux.Reading);
         Self.Data.Input_Close_Requested := True;

         if not Self.Data.Input_End_Due then
            Self.Data.Pending (Can_Read) := True;
         end if;
      end if;
   end Close_Input;

   ------------------
   -- Close_Output --
   ------------------

   procedure Close_Output (Self : in out Connection) is
      Output_End : constant Network.Errors.Optional_Error :=
        (if Self.Data.Output_End_Due
         then Self.Data.Output_End
         else Network.Errors.No_Error);
   begin
      if Self.Data.State = Connected and then not Self.Data.Output_Is_Closed
      then
         Shut_Down (Self, Network.Linux.Writing);

         Self.Data :=
           (Self.Data
            with delta
              Output_Is_Closed => True,
              Output_End_Due   => True,
              Output_End       => Output_End,
              Pending          =>
                (Self.Data.Pending
                 with delta
                   Connected     => False,
                   Can_Write     => False,
                   Output_Closed =>
                     Self.Data.Pending (Output_Closed)
                     or not Self.Data.Output_End_Due));
      end if;
   end Close_Output;

   ---------------
   -- End_Input --
   ---------------

   procedure End_Input
     (Self : in out Connection; Cause : Network.Errors.Optional_Error) is
   begin
      if not Self.Data.Input_End_Due then
         Self.Data :=
           (Self.Data
            with delta
              Input_End_Due => True,
              Input_End     => Cause,
              Pending       =>
                (Self.Data.Pending
                 with delta Can_Read => False, Input_Closed => True));
      end if;
   end End_Input;

   ------------
   -- Finish --
   ------------

   procedure Finish (Self : in out Connection) is
   begin
      case Self.Data.State is
         when Connecting        =>
            Self.Data.Rejection := (Kind => Network.Errors.Other, Code => 0);
            Release (Self, Input_Ended => False, Output_Ended => False);

         when Connected         =>
            Close (Self);

         when Closed | Released =>
            null;
      end case;
   end Finish;

   ----------
   -- Fail --
   ----------

   procedure Fail (Self : in out Connection; Error : Network.Errors.Error) is
      Cause : constant Network.Errors.Optional_Error :=
        (Is_Error => True, Value => Error);

      Input_End : constant Network.Errors.Optional_Error :=
        (if Self.Data.Input_End_Due then Self.Data.Input_End else Cause);

      Output_End : constant Network.Errors.Optional_Error :=
        (if Self.Data.Output_End_Due then Self.Data.Output_End else Cause);
   begin
      Self.Data :=
        (Self.Data
         with delta
           Input_End_Due  => True,
           Output_End_Due => True,
           Input_End      => Input_End,
           Output_End     => Output_End,
           Pending        =>
             (Self.Data.Pending
              with delta
                Can_Read      => False,
                Can_Write     => False,
                Input_Closed  =>
                  Self.Data.Pending (Input_Closed)
                  or not Self.Data.Input_End_Due,
                Output_Closed =>
                  Self.Data.Pending (Output_Closed)
                  or not Self.Data.Output_End_Due));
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
      case Self.Data.State is
         when Closed | Released =>
            null;

         when Connecting        =>
            if Edge.Output or Edge.Error or Edge.Hang_Up then
               Network.Linux.Get_Pending_Error
                 (Self.Data.Socket, Pending, Code);
               Failure := (if Code /= 0 then Code else Pending);

               if Failure /= 0 then
                  Self.Data.Rejection := Network.Linux.To_Error (Failure);
                  Release (Self, Input_Ended => False, Output_Ended => False);
               elsif Edge.Output then
                  Self.Data :=
                    (Self.Data
                     with delta
                       State   => Connected,
                       Pending =>
                         [Connected => True,
                          Can_Read  => Edge.Input,
                          Can_Write => True,
                          others    => False]);
               end if;
            end if;

         when Connected         =>
            if (Edge.Input or Edge.Hang_Up) and not Self.Data.Input_End_Due
            then
               Self.Data :=
                 (Self.Data
                  with delta
                    Pending =>
                      (Self.Data.Pending with delta Can_Read => True));
            end if;

            if Edge.Output and not Self.Data.Output_End_Due then
               Self.Data :=
                 (Self.Data
                  with delta
                    Pending =>
                      (Self.Data.Pending with delta Can_Write => True));
            end if;

            if Edge.Error or Edge.Hang_Up then
               Network.Linux.Get_Pending_Error
                 (Self.Data.Socket, Pending, Code);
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
            Self.Data :=
              (State                 => Connecting,
               Socket                => Socket,
               Input_Is_Closed       => False,
               Output_Is_Closed      => False,
               Input_End_Due         => False,
               Output_End_Due        => False,
               Input_Close_Requested => False,
               Poll                  => <>,
               Pending               => [others => False],
               Rejection             =>
                 (Kind => Network.Errors.Other, Code => 0),
               Input_End             => Network.Errors.No_Error,
               Output_End            => Network.Errors.No_Error);
            Code := 0;
         else
            Network.Linux.Close (Socket, Ignore);
            pragma Unreferenced (Ignore);
            Self.Data := (Self.Data with delta Socket => Socket);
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
      Network.Linux.Receive (Self.Data.Socket, Data, Last, Code);

      if Code = 0 and Last >= Data'First then
         null;
      elsif Code = 0
        or (Code = Network.Linux.Try_Again and Self.Data.Input_Close_Requested)
      then
         --  The end of input, or any "try again" after Close_Input

         End_Input (Self, Network.Errors.No_Error);
      elsif Code /= Network.Linux.Try_Again then
         Fail (Self, Network.Linux.To_Error (Code));
      end if;
   end Read;

   -------------
   -- Release --
   -------------

   procedure Release
     (Self : in out Connection; Input_Ended : Boolean; Output_Ended : Boolean)
   is
      Socket : Network.Linux.Descriptor := Self.Data.Socket;
      Poll   : Network.Polls.Poll_Set := Self.Data.Poll;
      Input  : constant Boolean := Self.Data.Input_Is_Closed or Input_Ended;
      Output : constant Boolean := Self.Data.Output_Is_Closed or Output_Ended;
      Both   : constant Boolean := Self.Data.State = Connected;
      --  A Connected connection is released only once both end events are
      --  delivered
   begin
      Close_Socket (Socket, Poll, Drain => Both);

      Self.Data :=
        (Self.Data
         with delta
           State            => Released,
           Socket           => Socket,
           Poll             => Poll,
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
      Network.Linux.Shutdown (Self.Data.Socket, Direction, Code);

      if Code /= 0 then
         Network.Linux.Get_Pending_Error (Self.Data.Socket, Pending, Status);

         --  ENOTCONN with no socket error: both ends of the connection have
         --  ended and the kernel has closed the socket. The direction is down
         --  already; queued input stays readable and a read then returns zero.

         if Status = 0 and Pending /= 0 then
            Fail (Self, Network.Linux.To_Error (Pending));
         elsif Status /= 0 or Code /= Network.Linux.Not_Connected then
            Fail (Self, Network.Linux.To_Error (Code));
         end if;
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
            Self.Data.Pending (Event) := False;

         when Rejected                         =>
            Error := (Is_Error => True, Value => Self.Data.Rejection);
            Self.Data :=
              (Self.Data
               with delta State => Closed, Pending => [others => False]);

         when Input_Closed                     =>
            Error := Self.Data.Input_End;

            if Self.Data.Output_End_Due
              and not Self.Data.Pending (Output_Closed)
            then
               Release (Self, Input_Ended => True, Output_Ended => False);
            else
               Self.Data :=
                 (Self.Data
                  with delta
                    Input_Is_Closed => True,
                    Pending         =>
                      (Self.Data.Pending
                       with delta Can_Read => False, Input_Closed => False));
            end if;

         when Output_Closed                    =>
            Error := Self.Data.Output_End;

            if Self.Data.Input_End_Due and not Self.Data.Pending (Input_Closed)
            then
               Release (Self, Input_Ended => False, Output_Ended => True);
            else
               Self.Data :=
                 (Self.Data
                  with delta
                    Output_Is_Closed => True,
                    Pending          =>
                      (Self.Data.Pending
                       with delta Can_Write => False, Output_Closed => False));
            end if;

         when Closed                           =>
            Self.Data :=
              (Self.Data
               with delta State => Closed, Pending => [others => False]);
      end case;
   end Take_Event;

   -----------
   -- Watch --
   -----------

   procedure Watch
     (Self  : in out Connection;
      Set   : Network.Polls.Poll_Set;
      Slot  : Network.Polls.Slot_Number;
      Error : out Network.Errors.Optional_Error) is
   begin
      Network.Polls.Register (Set, Self.Data.Socket, Slot, Error);

      if not Error.Is_Error then
         Self.Data.Poll := Set;
      end if;
   end Watch;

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
      Network.Linux.Send (Self.Data.Socket, Data, Last, Code);

      if Code not in 0 | Network.Linux.Try_Again then
         Fail (Self, Network.Linux.To_Error (Code));
      end if;
   end Write;

   procedure Publish
     (Self : in out Connection; Error : Network.Errors.Optional_Error)
   with
     Refined_Post => Self.Data = Self.Data'Old and Self.Current_Error = Error
   is
   begin
      Self.Current_Error := Error;
   end Publish;

   procedure Clear (Self : in out Connection)
   with
     Refined_Post =>
       Self.Data = Self.Data'Old and not Self.Current_Error.Is_Error
   is
   begin
      Self.Current_Error := Network.Errors.No_Error;
   end Clear;

end Network.Connections;
