--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Ada.Exceptions;
with Ada.Real_Time;

package body Loopback_Peers is

   use type Ada.Real_Time.Time;
   use type Ada.Streams.Stream_Element_Count;
   use type GNAT.Sockets.Selector_Status;
   use type GNAT.Sockets.Error_Type;
   use type GNAT.Sockets.Socket_Type;

   Poll_Interval : constant Duration := 0.05;
   Lifetime      : constant Duration := 30.0;

   procedure Close_Open (Socket : in out GNAT.Sockets.Socket_Type);
   --  Close Socket if it is open

   ------------------
   -- Shared_State --
   ------------------

   protected body Shared_State is

      ------------
      -- Append --
      ------------

      procedure Append (Data : Ada.Streams.Stream_Element_Array) is
      begin
         for Item of Data loop
            Shared_State.Data.Append (Item);
         end loop;
      end Append;

      ----------
      -- Fail --
      ----------

      procedure Fail (Information : String) is
      begin
         Shared_State.Information :=
           Ada.Strings.Unbounded.To_Unbounded_String (Information);

         --  Do not leave Start waiting for a peer that never listens

         Listening := True;
      end Fail;

      -------------
      -- Failure --
      -------------

      function Failure return String is
      begin
         return Ada.Strings.Unbounded.To_String (Information);
      end Failure;

      ------------
      -- Finish --
      ------------

      procedure Finish is
      begin
         Done := True;
      end Finish;

      -----------------
      -- Is_Released --
      -----------------

      function Is_Released return Boolean
      is (Released_Flag);

      ----------
      -- Port --
      ----------

      function Port return GNAT.Sockets.Port_Type
      is (Listen_Port);

      --------------
      -- Received --
      --------------

      function Received return Ada.Streams.Stream_Element_Array is
      begin
         return
            Result : Ada.Streams.Stream_Element_Array (1 .. Data.Last_Index)
         do
            for Index in Result'Range loop
               Result (Index) := Data.Element (Index);
            end loop;
         end return;
      end Received;

      -------------
      -- Release --
      -------------

      procedure Release is
      begin
         Released_Flag := True;
      end Release;

      ------------------
      -- Request_Stop --
      ------------------

      procedure Request_Stop is
      begin
         Stop_Flag := True;
      end Request_Stop;

      ---------------
      -- Set_Reset --
      ---------------

      procedure Set_Reset is
      begin
         Reset_Flag := True;
      end Set_Reset;

      -----------------
      -- Set_Started --
      -----------------

      procedure Set_Started (Value : GNAT.Sockets.Port_Type) is
      begin
         Listen_Port := Value;
         Listening := True;
      end Set_Started;

      --------------------
      -- Stop_Requested --
      --------------------

      function Stop_Requested return Boolean
      is (Stop_Flag);

      ---------------
      -- Was_Reset --
      ---------------

      function Was_Reset return Boolean
      is (Reset_Flag);

      ---------------
      -- Wait_Done --
      ---------------

      entry Wait_Done when Done is
      begin
         null;
      end Wait_Done;

      ------------------
      -- Wait_Started --
      ------------------

      entry Wait_Started when Listening is
      begin
         null;
      end Wait_Started;

   end Shared_State;

   ----------------
   -- Close_Open --
   ----------------

   procedure Close_Open (Socket : in out GNAT.Sockets.Socket_Type) is
   begin
      if Socket /= GNAT.Sockets.No_Socket then
         GNAT.Sockets.Close_Socket (Socket);
         Socket := GNAT.Sockets.No_Socket;
      end if;
   end Close_Open;

   ---------------
   -- Peer_Task --
   ---------------

   task body Peer_Task is
      State        : Shared_State renames Owner.State;
      Mode         : Peer_Mode := Sink;
      Expected     : Ada.Streams.Stream_Element_Count := 0;
      Reply        : Element_Vectors.Vector;
      Listener     : GNAT.Sockets.Socket_Type := GNAT.Sockets.No_Socket;
      Server       : GNAT.Sockets.Socket_Type := GNAT.Sockets.No_Socket;
      Selector     : GNAT.Sockets.Selector_Type;
      Has_Selector : Boolean := False;
      Is_Listening : Boolean := False;
      Deadline     : Ada.Real_Time.Time;

      function Wait_Readable
        (Socket : GNAT.Sockets.Socket_Type) return Boolean;
      --  True when Socket is readable, False when the peer has to stop

      procedure Receive_Until_End;
      --  Read and keep everything until the end of input

      procedure Send_Reply (From, To : Ada.Streams.Stream_Element_Offset);
      --  Send Reply (From .. To) fully

      procedure Serve;
      --  Serve the single connection according to Mode

      procedure Wait_Released;
      --  Wait for Release, a stop request or the deadline

      -------------------
      -- Wait_Readable --
      -------------------

      function Wait_Readable (Socket : GNAT.Sockets.Socket_Type) return Boolean
      is
         Read_Set  : GNAT.Sockets.Socket_Set_Type;
         Write_Set : GNAT.Sockets.Socket_Set_Type;
         Status    : GNAT.Sockets.Selector_Status;
      begin
         while not State.Stop_Requested and then Ada.Real_Time.Clock < Deadline
         loop
            GNAT.Sockets.Empty (Read_Set);
            GNAT.Sockets.Empty (Write_Set);
            GNAT.Sockets.Set (Read_Set, Socket);
            GNAT.Sockets.Check_Selector
              (Selector, Read_Set, Write_Set, Status, Poll_Interval);

            if Status = GNAT.Sockets.Completed
              and then GNAT.Sockets.Is_Set (Read_Set, Socket)
            then
               GNAT.Sockets.Empty (Read_Set);
               return True;
            end if;
         end loop;

         return False;
      end Wait_Readable;

      -----------------------
      -- Receive_Until_End --
      -----------------------

      procedure Receive_Until_End is
         Buffer : Ada.Streams.Stream_Element_Array (1 .. 16_384);
         Last   : Ada.Streams.Stream_Element_Offset;
      begin
         while Wait_Readable (Server) loop
            begin
               GNAT.Sockets.Receive_Socket (Server, Buffer, Last);
            exception
               when Error : GNAT.Sockets.Socket_Error =>
                  if GNAT.Sockets.Resolve_Exception (Error)
                    = GNAT.Sockets.Connection_Reset_By_Peer
                  then
                     State.Set_Reset;
                     return;
                  end if;

                  raise;
            end;

            exit when Last < Buffer'First;

            State.Append (Buffer (Buffer'First .. Last));
         end loop;
      end Receive_Until_End;

      -------------------
      -- Wait_Released --
      -------------------

      procedure Wait_Released is
      begin
         while not State.Is_Released loop
            exit when
              State.Stop_Requested or else Ada.Real_Time.Clock >= Deadline;

            delay 0.01;
         end loop;
      end Wait_Released;

      ----------------
      -- Send_Reply --
      ----------------

      procedure Send_Reply (From, To : Ada.Streams.Stream_Element_Offset) is
         Sent : Ada.Streams.Stream_Element_Offset := From - 1;
         Last : Ada.Streams.Stream_Element_Offset;
      begin
         while Sent < To loop
            declare
               Rest : Ada.Streams.Stream_Element_Array (Sent + 1 .. To);
            begin
               for Index in Rest'Range loop
                  Rest (Index) := Reply.Element (Index);
               end loop;

               GNAT.Sockets.Send_Socket (Server, Rest, Last);
               Sent := Last;
            end;
         end loop;
      end Send_Reply;

      -----------
      -- Serve --
      -----------

      procedure Serve is
         Address : GNAT.Sockets.Sock_Addr_Type;
      begin
         if not Wait_Readable (Listener) then
            return;
         end if;

         GNAT.Sockets.Accept_Socket (Listener, Server, Address);

         case Mode is
            when Reset                =>
               Wait_Released;
               GNAT.Sockets.Set_Socket_Option
                 (Server,
                  GNAT.Sockets.Socket_Level,
                  (Name    => GNAT.Sockets.Linger,
                   Enabled => True,
                   Seconds => 0));

            when Sink                 =>
               Receive_Until_End;

            when Hold_Output          =>
               Send_Reply (1, Reply.Last_Index / 2);
               Wait_Released;

               if State.Is_Released then
                  Send_Reply (Reply.Last_Index / 2 + 1, Reply.Last_Index);
                  Receive_Until_End;
               end if;

            when Half_Reply_Then_Read =>
               Send_Reply (1, Reply.Last_Index / 2);
               Receive_Until_End;

               --  The client ends its output first, so the peer sees the end
               --  of input, not the reset sent when the client closes with
               --  data left unread. That reset makes the next send fail at
               --  once, while after an orderly close the send succeeds.

               delay 0.1;

               declare
                  Last : Ada.Streams.Stream_Element_Offset;
               begin
                  GNAT.Sockets.Send_Socket (Server, [0], Last);
               exception
                  when Error : GNAT.Sockets.Socket_Error =>
                     case GNAT.Sockets.Resolve_Exception (Error) is
                        when GNAT.Sockets.Connection_Reset_By_Peer
                           | GNAT.Sockets.Broken_Pipe =>
                           State.Set_Reset;

                        when others                   =>
                           raise;
                     end case;
               end;

            when Slow_Reader          =>
               Wait_Released;
               Receive_Until_End;

            when Echo_Then_End        =>
               declare
                  Buffer   : Ada.Streams.Stream_Element_Array (1 .. 16_384);
                  Last     : Ada.Streams.Stream_Element_Offset;
                  Received : Ada.Streams.Stream_Element_Count := 0;
               begin
                  while Received < Expected loop
                     if not Wait_Readable (Server) then
                        return;
                     end if;

                     GNAT.Sockets.Receive_Socket
                       (Server,
                        Buffer
                          (1
                           .. Ada.Streams.Stream_Element_Count'Min
                                (Buffer'Last, Expected - Received)),
                        Last);

                     exit when Last < Buffer'First;

                     State.Append (Buffer (1 .. Last));
                     Received := Received + Last;
                  end loop;

                  begin
                     Send_Reply (1, Reply.Last_Index);

                     GNAT.Sockets.Shutdown_Socket
                       (Server, GNAT.Sockets.Shut_Write);
                  exception
                     when Error : GNAT.Sockets.Socket_Error =>
                        case GNAT.Sockets.Resolve_Exception (Error) is
                           when GNAT.Sockets.Connection_Reset_By_Peer
                              | GNAT.Sockets.Transport_Endpoint_Not_Connected
                              | GNAT.Sockets.Broken_Pipe =>
                              State.Set_Reset;
                              return;

                           when others                   =>
                              raise;
                        end case;
                  end;

                  Receive_Until_End;
               end;
         end case;
      end Serve;

   begin
      select
         accept Run
           (Mode     : Peer_Mode;
            Expected : Ada.Streams.Stream_Element_Count;
            Reply    : Ada.Streams.Stream_Element_Array)
         do
            Peer_Task.Mode := Mode;
            Peer_Task.Expected := Expected;

            for Item of Reply loop
               Peer_Task.Reply.Append (Item);
            end loop;

            Deadline :=
              Ada.Real_Time.Clock + Ada.Real_Time.To_Time_Span (Lifetime);

            begin
               GNAT.Sockets.Create_Selector (Selector);
               Has_Selector := True;
               GNAT.Sockets.Create_Socket (Listener);
               GNAT.Sockets.Set_Socket_Option
                 (Listener,
                  GNAT.Sockets.Socket_Level,
                  (Name => GNAT.Sockets.Reuse_Address, Enabled => True));

               if Mode = Slow_Reader then
                  GNAT.Sockets.Set_Socket_Option
                    (Listener,
                     GNAT.Sockets.Socket_Level,
                     (Name => GNAT.Sockets.Receive_Buffer, Size => 4096));
               end if;

               GNAT.Sockets.Bind_Socket
                 (Listener,
                  (Family => GNAT.Sockets.Family_Inet,
                   Addr   => GNAT.Sockets.Loopback_Inet_Addr,
                   Port   => 0));
               GNAT.Sockets.Listen_Socket (Listener);
               State.Set_Started
                 (GNAT.Sockets.Get_Socket_Name (Listener).Port);
               Is_Listening := True;
            exception
               when Error : others =>
                  State.Fail (Ada.Exceptions.Exception_Information (Error));
            end;
         end Run;
      or
         terminate;
      end select;

      begin
         if Is_Listening then
            Serve;
         end if;
      exception
         when Error : others =>
            State.Fail (Ada.Exceptions.Exception_Information (Error));
      end;

      Close_Open (Server);
      Close_Open (Listener);

      if Has_Selector then
         GNAT.Sockets.Close_Selector (Selector);
      end if;

      State.Finish;
   end Peer_Task;

   ----------
   -- Port --
   ----------

   function Port (Self : Peer) return GNAT.Sockets.Port_Type is
   begin
      return Self.State.Port;
   end Port;

   ----------------
   -- Has_Failed --
   ----------------

   function Has_Failed (Self : Peer) return Boolean is
   begin
      return Self.State.Failure /= "";
   end Has_Failed;

   -------------
   -- Failure --
   -------------

   function Failure (Self : Peer) return String is
   begin
      return Self.State.Failure;
   end Failure;

   --------------
   -- Received --
   --------------

   function Received (Self : Peer) return Ada.Streams.Stream_Element_Array is
   begin
      return Self.State.Received;
   end Received;

   -------------
   -- Release --
   -------------

   procedure Release (Self : in out Peer) is
   begin
      Self.State.Release;
   end Release;

   -----------
   -- Start --
   -----------

   procedure Start
     (Self     : in out Peer;
      Mode     : Peer_Mode;
      Expected : Ada.Streams.Stream_Element_Count := 0;
      Reply    : Ada.Streams.Stream_Element_Array := No_Reply) is
   begin
      Self.Started := True;
      Self.Worker.Run (Mode, Expected, Reply);
      Self.State.Wait_Started;
   end Start;

   ----------
   -- Stop --
   ----------

   procedure Stop (Self : in out Peer) is
   begin
      if Self.Started then
         Self.State.Request_Stop;
         Self.State.Wait_Done;
      end if;
   end Stop;

   -----------------
   -- Unused_Port --
   -----------------

   function Unused_Port return GNAT.Sockets.Port_Type is
      Socket : GNAT.Sockets.Socket_Type;
      Result : GNAT.Sockets.Port_Type;
   begin
      GNAT.Sockets.Create_Socket (Socket);

      begin
         GNAT.Sockets.Bind_Socket
           (Socket,
            (Family => GNAT.Sockets.Family_Inet,
             Addr   => GNAT.Sockets.Loopback_Inet_Addr,
             Port   => 0));
         Result := GNAT.Sockets.Get_Socket_Name (Socket).Port;
      exception
         when others =>
            GNAT.Sockets.Close_Socket (Socket);
            raise;
      end;

      GNAT.Sockets.Close_Socket (Socket);

      return Result;
   end Unused_Port;

   ----------
   -- Wait --
   ----------

   procedure Wait (Self : in out Peer) is
   begin
      if Self.Started then
         Self.State.Wait_Done;
      end if;
   end Wait;

   ---------------
   -- Was_Reset --
   ---------------

   function Was_Reset (Self : Peer) return Boolean is
   begin
      return Self.State.Was_Reset;
   end Was_Reset;

end Loopback_Peers;
