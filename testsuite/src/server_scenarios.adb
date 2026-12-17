--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Ada.Finalization;
with GNAT.Sockets;
with Descriptor_Counters;
with Loopback_Peers;
with Network.Connection_Tests;
with Network.Errors;
with Network.Generic_Listeners;
with Network.Generic_Managers;
with Network.Streams;

package body Server_Scenarios is

   use Ada.Streams;

   type Role is (Outgoing, Incoming);

   type Totals is array (Role) of Stream_Element_Count;

   type Peer_Flags is array (1 .. 2) of Boolean;

   type Peer_Ports is array (1 .. 2) of Natural;

   Failure : constant Network.Errors.Optional_Error :=
     (True, (Network.Errors.Reset, 104));

   type State is record
      Stop_After_Error, Stop_Requested  : Boolean := False;
      Starts, Disconnects, Diagnostics  : Totals := [others => 0];
      Ports                             : Peer_Ports := [others => 0];
      Disconnected, Diagnosed           : Peer_Flags := [others => False];
      One_Way                           : Boolean := False;
      Sender                            : Role := Outgoing;
      Reads_After_End, Writes_After_End : Natural := 0;
      Started, Finished                 : Peer_Flags := [others => False];
      Depth, Peak                       : Natural := 0;
      Stream_Error                      : Boolean := False;
      At_Failure                        : Natural := 0;
      Created                           : Natural := 0;
      Size                              : Stream_Element_Count := 0;
      Sent, Received, Closed            : Totals := [others => 0];
      Failure                           : Network.Errors.Optional_Error;
   end record;

   package Listeners is new Network.Generic_Listeners (State);

   package Managers is new Network.Generic_Managers (Listeners);

   Live : Natural := 0;

   Next_Pair, Last_Disconnected, Last_Stream_Release : Natural := 0;

   type Lifetime is new Ada.Finalization.Limited_Controlled with record
      Pair      : Natural := 0;
      Is_Stream : Boolean := False;
   end record;

   overriding
   procedure Initialize (Self : in out Lifetime);

   overriding
   procedure Finalize (Self : in out Lifetime);

   procedure Initialize (Self : in out Lifetime) is
   begin
      if not Self.Is_Stream then
         Live := Live + 1;
      end if;
   end Initialize;

   procedure Finalize (Self : in out Lifetime) is
   begin
      if Self.Is_Stream then
         pragma Assert (Last_Disconnected = Self.Pair);
         Last_Stream_Release := Self.Pair;
      else
         if Self.Pair /= 0 then
            pragma Assert (Last_Stream_Release = Self.Pair);
         end if;
         Live := Live - 1;
      end if;
   end Finalize;

   type Handler is limited new Managers.Connection_Listener with record
      Identity : Natural := 0;
      Marker   : Lifetime;
      Side     : Role;
      Started  : Boolean := False;
   end record;

   type Stream_Handler is limited new Listeners.Stream_Listener with record
      Marker                           : Lifetime;
      Identity                         : Natural := 0;
      Side                             : Role;
      Started, Input_Done, Output_Done : Boolean := False;
   end record;

   type Server is new Managers.Server_Listener with null record;

   overriding
   procedure Input_Failed
     (Self    : in out Handler;
      Error   : Network.Errors.Error;
      Context : in out State);

   overriding
   procedure Output_Failed
     (Self    : in out Handler;
      Error   : Network.Errors.Error;
      Context : in out State);

   overriding
   procedure Disconnected (Self : in out Handler; Context : in out State);

   overriding
   procedure Connected
     (Self     : in out Handler;
      Stream   : in out Network.Streams.Stream'Class;
      Context  : in out State;
      Listener : out Managers.Stream_Listener_Access);

   overriding
   procedure Rejected
     (Self    : in out Handler;
      Error   : Network.Errors.Error;
      Context : in out State);

   overriding
   procedure Can_Read
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out State);

   overriding
   procedure Can_Write
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out State);

   overriding
   procedure Input_Closed
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out State);

   overriding
   procedure Output_Closed
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out State);

   overriding
   procedure Closed (Self : in out Stream_Handler; Context : in out State);

   overriding
   procedure Accepted
     (Self           : in out Server;
      Remote_Address : Managers.IPv4_Octets;
      Remote_Port    : Managers.Port_Number;
      Context        : in out State;
      Listener       : out Managers.Connection_Listener_Access);

   overriding
   procedure Accept_Failed
     (Self    : in out Server;
      Error   : Network.Errors.Error;
      Context : in out State);

   Payload : constant Stream_Element_Array (1 .. 2**24) :=
     [for Index in 1 .. 2**24 => Stream_Element (Index mod 251)];

   Echo : Stream_Element_Array (Payload'Range);

   procedure Enter (Context : in out State);

   procedure Enter (Context : in out State) is
   begin
      Context.Depth := Context.Depth + 1;
      Context.Peak := Natural'Max (Context.Peak, Context.Depth);
      pragma Assert (Context.Depth = 1);
   end Enter;

   procedure Send
     (Self    : Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out State);

   procedure Send
     (Self    : Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out State)
   is
      Sent : Stream_Element_Count renames Context.Sent (Self.Side);

      Limit : constant Stream_Element_Count :=
        (if Context.One_Way or Self.Side = Outgoing
         then Context.Size
         else Context.Received (Incoming));

      Last : Stream_Element_Offset;
   begin
      if Context.One_Way and not Self.Input_Done then
         return;
      end if;

      while Sent < Limit loop
         if Context.One_Way or Self.Side = Outgoing then
            Stream.Write (Payload (Sent + 1 .. Limit), Last);
         else
            Stream.Write (Echo (Sent + 1 .. Limit), Last);
         end if;
         if Last = Sent then
            return;
         end if;
         Sent := Last;
      end loop;

      if Self.Side = Outgoing or Self.Input_Done then
         Stream.Close_Output;
      end if;
   end Send;

   procedure Receive
     (Self    : Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out State);

   procedure Receive
     (Self    : Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out State)
   is
      Count : Stream_Element_Count renames Context.Received (Self.Side);
      Data  : Stream_Element_Array (1 .. 32_768) := [others => 0];
      Last  : Stream_Element_Offset;
   begin
      loop
         Stream.Read (Data, Last);
         exit when Last = 0;
         pragma Assert (Count + Last <= Context.Size);
         pragma
           Assert (Data (1 .. Last) = Payload (Count + 1 .. Count + Last));

         if Self.Side = Incoming then
            Echo (Count + 1 .. Count + Last) := Data (1 .. Last);
         end if;
         Count := Count + Last;
      end loop;
      if Self.Side = Incoming and not Stream.Is_Output_Closed then
         Send (Self, Stream, Context);
      end if;
   end Receive;

   procedure Accepted
     (Self           : in out Server;
      Remote_Address : Managers.IPv4_Octets;
      Remote_Port    : Managers.Port_Number;
      Context        : in out State;
      Listener       : out Managers.Connection_Listener_Access) is
   begin
      Enter (Context);
      Context.Created := Context.Created + 1;
      declare
         use type Managers.IPv4_Octets;
      begin
         pragma Assert (Remote_Address = [127, 0, 0, 1]);
         Context.Ports (Context.Created) := Natural (Remote_Port);
      end;
      Listener :=
        new Handler'
          (Side => Incoming, Identity => Context.Created, others => <>);
      Context.Depth := Context.Depth - 1;
   end Accepted;

   procedure Accept_Failed
     (Self    : in out Server;
      Error   : Network.Errors.Error;
      Context : in out State) is
   begin
      Enter (Context);
      Context.At_Failure := Descriptor_Counters.Count;
      Context.Failure := (True, Error);
      Context.Depth := Context.Depth - 1;
   end Accept_Failed;

   procedure Connected
     (Self     : in out Handler;
      Stream   : in out Network.Streams.Stream'Class;
      Context  : in out State;
      Listener : out Managers.Stream_Listener_Access) is
   begin
      Enter (Context);
      Next_Pair := Next_Pair + 1;
      Self.Marker.Pair := Next_Pair;
      Listener :=
        new Stream_Handler'
          (Marker   =>
             (Ada.Finalization.Limited_Controlled with Next_Pair, True),
           Identity => Self.Identity,
           Side     => Self.Side,
           Started  => True,
           others   => <>);
      pragma
        Assert (not Stream.Is_Input_Closed and not Stream.Is_Output_Closed);
      pragma Assert (not Self.Started);
      if Self.Side = Incoming then
         pragma Assert (not Context.Started (Self.Identity));
         Context.Started (Self.Identity) := True;
      end if;
      Self.Started := True;
      Context.Starts (Self.Side) := Context.Starts (Self.Side) + 1;
      if Context.Stop_After_Error and Self.Side = Context.Sender then
         Network.Connection_Tests.Queue_End (Stream, True, Failure);
      end if;
      if Context.One_Way and Self.Side /= Context.Sender then
         Stream.Close_Output;
      end if;
      Context.Depth := Context.Depth - 1;
   end Connected;

   overriding
   procedure Input_Failed
     (Self    : in out Handler;
      Error   : Network.Errors.Error;
      Context : in out State) is
   begin
      Enter (Context);
      Context.Diagnostics (Self.Side) := Context.Diagnostics (Self.Side) + 1;
      if Context.Stop_After_Error then
         declare
            use type Network.Errors.Error;
         begin
            pragma Assert (Error = Failure.Value);
            Context.Stop_Requested := True;
         end;
      end if;
      if Self.Side = Incoming then
         pragma Assert (Context.Started (Self.Identity));
         Context.Diagnosed (Self.Identity) := True;
      end if;
      Context.Depth := Context.Depth - 1;
   end Input_Failed;

   overriding
   procedure Output_Failed
     (Self    : in out Handler;
      Error   : Network.Errors.Error;
      Context : in out State) is
   begin
      Enter (Context);
      Context.Diagnostics (Self.Side) := Context.Diagnostics (Self.Side) + 1;
      if Self.Side = Incoming then
         pragma Assert (Context.Started (Self.Identity));
         Context.Diagnosed (Self.Identity) := True;
      end if;
      Context.Depth := Context.Depth - 1;
   end Output_Failed;

   overriding
   procedure Disconnected (Self : in out Handler; Context : in out State) is
   begin
      Enter (Context);
      if Self.Side = Incoming then
         pragma Assert (Context.Finished (Self.Identity));
         pragma Assert (not Context.Disconnected (Self.Identity));
         Context.Disconnected (Self.Identity) := True;
      end if;
      Context.Disconnects (Self.Side) := Context.Disconnects (Self.Side) + 1;
      Last_Disconnected := Self.Marker.Pair;
      Context.Depth := Context.Depth - 1;
   end Disconnected;

   procedure Rejected
     (Self    : in out Handler;
      Error   : Network.Errors.Error;
      Context : in out State) is
   begin
      raise Program_Error with "outgoing connection rejected";
   end Rejected;

   procedure Can_Read
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out State) is
   begin
      Enter (Context);
      pragma Assert (Self.Started and not Self.Input_Done);
      if Self.Output_Done then
         Context.Reads_After_End := Context.Reads_After_End + 1;
      end if;
      Receive (Self, Stream, Context);
      Context.Depth := Context.Depth - 1;
   end Can_Read;

   procedure Can_Write
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out State) is
   begin
      Enter (Context);
      pragma Assert (Self.Started and not Self.Output_Done);
      if Self.Input_Done then
         Context.Writes_After_End := Context.Writes_After_End + 1;
      end if;
      if not Context.Stop_After_Error then
         Send (Self, Stream, Context);
      end if;
      Context.Depth := Context.Depth - 1;
   end Can_Write;

   procedure Input_Closed
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out State) is
   begin
      Enter (Context);
      pragma Assert (Self.Started and not Self.Input_Done);
      Self.Input_Done := True;
      if Context.Stop_After_Error then
         pragma Assert (Error = (Self.Side = Context.Sender));
         pragma Assert (Context.Stop_Requested);
      end if;
      if Error then
         Context.Stream_Error := True;
      elsif not Stream.Is_Output_Closed then
         Send (Self, Stream, Context);
      end if;
      Context.Depth := Context.Depth - 1;
   end Input_Closed;

   procedure Output_Closed
     (Self    : in out Stream_Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out State) is
   begin
      Enter (Context);
      pragma Assert (Self.Started and not Self.Output_Done);
      Self.Output_Done := True;
      if Context.Stop_After_Error then
         pragma Assert (not Error);
      end if;
      Context.Stream_Error := Context.Stream_Error or Error;
      Context.Depth := Context.Depth - 1;
   end Output_Closed;

   procedure Closed (Self : in out Stream_Handler; Context : in out State) is
   begin
      Enter (Context);
      pragma Assert (Self.Input_Done and Self.Output_Done);
      if Self.Side = Incoming then
         pragma Assert (Context.Started (Self.Identity));
         pragma Assert (not Context.Finished (Self.Identity));
         Context.Finished (Self.Identity) := True;
      end if;
      Context.Closed (Self.Side) := Context.Closed (Self.Side) + 1;
      Context.Depth := Context.Depth - 1;
   end Closed;

   procedure Run_Exchange
     (Op : in out Trendy_Test.Operation'Class; Context : in out State);

   procedure Run_Exchange
     (Op : in out Trendy_Test.Operation'Class; Context : in out State)
   is
      Before : constant Natural := Descriptor_Counters.Count;
      Port   : constant String := Loopback_Peers.Unused_Port'Image;

      Address : constant String := "127.0.0.1:" & Port (2 .. Port'Last);

      Manager : Managers.Manager (3);
      Error   : Network.Errors.Optional_Error;
      Owner   : Managers.Server_Listener_Access := new Server;

      Client : Managers.Connection_Listener_Access :=
        new Handler'(Side => Outgoing, others => <>);
   begin
      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);
      Managers.Listen (Manager, Address, Owner, Error);
      Op.Assert (not Error.Is_Error);
      Managers.Connect (Manager, Address, Client, Error);
      Op.Assert (not Error.Is_Error);
      for Attempt in 1 .. 1000 loop
         Managers.Process_Events (Manager, Context, 0.01);
         exit when
           Context.Closed = [1, 1]
           or (Context.Stop_Requested and Context.Starts = [1, 1]);
      end loop;
      Op.Assert (Context.Created = 1 and not Context.Failure.Is_Error);
      Op.Assert
        (Context.Stream_Error = Context.Stop_After_Error
         and Context.Depth = 0
         and Context.Peak = 1);
      if Context.Stop_After_Error then
         Op.Assert (Context.Stop_Requested and Context.Depth = 0);
         Op.Assert (Context.Closed = [0, 0] and Live = 2);
         Op.Assert (Context.Diagnostics (Context.Sender) = 1);
      else
         Op.Assert (Context.Closed = [1, 1] and Live = 0);
      end if;
      Managers.Shutdown (Manager, Context);
      Op.Assert (not Managers.Is_Open (Manager));
      Op.Assert (not Managers.Holds_Listeners (Manager));
      Op.Assert (Context.Closed = [1, 1] and Live = 0);
      Op.Assert (Context.Disconnects = [1, 1] and Context.Peak = 1);
      Op.Assert (Context.Depth = 0);
      if Context.Stop_After_Error then
         Op.Assert (Context.Diagnostics (Context.Sender) = 1);
         Op.Assert
           (Context.Diagnostics (Outgoing) + Context.Diagnostics (Incoming)
            = 1);
      end if;
      Op.Assert (Descriptor_Counters.Count = Before);
   end Run_Exchange;

   procedure Exchange
     (Op   : in out Trendy_Test.Operation'Class;
      Size : Ada.Streams.Stream_Element_Count)
   is
      Context : State := (Size => Size, others => <>);
   begin
      Run_Exchange (Op, Context);
      Op.Assert (Context.Received = [Size, Size]);
      Op.Assert (Context.Sent = [Size, Size]);
   end Exchange;

   procedure Half_Close (Op : in out Trendy_Test.Operation'Class) is
   begin
      --  The receiver closes output in Connected. Only EOF on the sender
      --  starts the large transfer, which needs further writable edges.
      for Sender in Role loop
         declare
            Receiver : constant Role :=
              (if Sender = Incoming then Outgoing else Incoming);

            Context : State :=
              (One_Way => True,
               Sender  => Sender,
               Size    => Payload'Length,
               others  => <>);
         begin
            Run_Exchange (Op, Context);
            Op.Assert (Context.Received (Receiver) = Payload'Length);
            Op.Assert (Context.Sent (Sender) = Payload'Length);
            Op.Assert (Context.Reads_After_End > 0);
            Op.Assert (Context.Writes_After_End > 0);
         end;
         declare
            Context : State :=
              (Stop_After_Error => True, Sender => Sender, others => <>);
         begin
            Run_Exchange (Op, Context);
         end;
      end loop;
   end Half_Close;

   procedure Recover
     (Op : in out Trendy_Test.Operation'Class; Cycles, Overloads : Positive)
   is
      use GNAT.Sockets;
      use type Network.Errors.Error_Kind;
      use type Network.Errors.Operating_System_Code;

      Before : constant Natural := Descriptor_Counters.Count;
      Port   : constant Port_Type := Loopback_Peers.Unused_Port;
      Image  : constant String := Port'Image;

      Address : constant String := "127.0.0.1:" & Image (2 .. Image'Last);

      Manager  : Managers.Manager (2);
      Context  : State;
      Error    : Network.Errors.Optional_Error;
      Owner    : Managers.Server_Listener_Access := new Server;
      Baseline : Natural;

      procedure Connect
        (Target : in out Managers.Manager; Peer : out Socket_Type);

      procedure Connect
        (Target : in out Managers.Manager; Peer : out Socket_Type) is
      begin
         Create_Socket (Peer);
         Set_Socket_Option
           (Peer, Socket_Level, (Name => Receive_Timeout, Timeout => 1.0));
         Connect_Socket (Peer, (Family_Inet, Loopback_Inet_Addr, Port));
         Managers.Process_Events (Target, Context, 0.1);
      end Connect;

      procedure Cycle (Reset, Overload, Exchange : Boolean);

      procedure Cycle (Reset, Overload, Exchange : Boolean) is
         Peer, Excess : Socket_Type;
         Data         : Stream_Element_Array (1 .. 8);
         Last         : Stream_Element_Offset;
      begin
         Context := (Size => 8, others => <>);
         Connect (Manager, Peer);
         Op.Assert (Context.Created = 1 and Live = 1);
         if Overload then
            Connect (Manager, Excess);
            Op.Assert (Context.Created = 1 and Context.Failure.Is_Error);
            Op.Assert (Context.Failure.Value.Code = 0);
            Op.Assert
              (Context.Failure.Value.Kind
               = Network.Errors.Resources_Exhausted);
            Op.Assert (Context.At_Failure = Baseline + 3);
            Op.Assert (Context.Started = [True, False] and Live = 1);
            Receive_Socket (Excess, Data, Last);
            Op.Assert (Last = 0);
            Close_Socket (Excess);
         end if;

         if Reset then
            Set_Socket_Option (Peer, Socket_Level, (Linger, True, 0));
            Close_Socket (Peer);
         else
            if Exchange then
               Send_Socket (Peer, Payload (1 .. 8), Last);
               Op.Assert (Last = 8);
            end if;
            Shutdown_Socket (Peer, Shut_Write);
         end if;

         for Attempt in 1 .. 100 loop
            Managers.Process_Events (Manager, Context, 0.01);
            exit when Context.Closed (Incoming) = 1;
         end loop;
         Op.Assert (Context.Closed (Incoming) = 1 and Live = 0);
         Op.Assert (Context.Stream_Error = Reset);
         if not Reset then
            if Exchange then
               Receive_Socket (Peer, Data, Last, Wait_For_A_Full_Reception);
               Op.Assert (Last = 8 and Data = Payload (1 .. 8));
            end if;
            Receive_Socket (Peer, Data, Last);
            Op.Assert (Last = 0);
            Close_Socket (Peer);
         end if;
         Op.Assert (Descriptor_Counters.Count = Baseline);
      end Cycle;

      procedure Check_Reset_Isolation;

      procedure Check_Reset_Isolation is
         Target          : Managers.Manager (3);
         Listener        : Managers.Server_Listener_Access := new Server;
         Survivor, Other : Socket_Type;
         Data            : Stream_Element_Array (1 .. 8);
         Last            : Stream_Element_Offset;

      begin
         Context := (Size => 8, others => <>);
         Managers.Initialize (Target, Error);
         Op.Assert (not Error.Is_Error);
         Managers.Listen (Target, Address, Listener, Error);
         Op.Assert (not Error.Is_Error);
         Connect (Target, Survivor);
         Connect (Target, Other);
         Op.Assert (Context.Created = 2 and Live = 2);
         Op.Assert (Context.Started = [True, True]);
         Op.Assert (Context.Ports (1) /= Context.Ports (2));
         Op.Assert
           (Context.Ports (1) = Natural (Get_Socket_Name (Survivor).Port));
         Op.Assert
           (Context.Ports (2) = Natural (Get_Socket_Name (Other).Port));

         Send_Socket (Survivor, Payload (1 .. 4), Last);
         Op.Assert (Last = 4);
         Set_Socket_Option (Other, Socket_Level, (Linger, True, 0));
         Close_Socket (Other);
         for Attempt in 1 .. 100 loop
            Managers.Process_Events (Target, Context, 0.01);
            exit when
              Context.Closed (Incoming) = 1 and Context.Sent (Incoming) = 4;
         end loop;
         Op.Assert (Context.Stream_Error and Live = 1);
         Op.Assert (Context.Finished = [False, True]);
         Op.Assert (Context.Disconnected = [False, True]);
         Op.Assert (Context.Diagnosed = [False, True]);
         Op.Assert (Context.Sent (Incoming) = 4);
         Context.Stream_Error := False;

         Send_Socket (Survivor, Payload (5 .. 8), Last);
         Op.Assert (Last = 8);
         Shutdown_Socket (Survivor, Shut_Write);
         for Attempt in 1 .. 100 loop
            Managers.Process_Events (Target, Context, 0.01);
            exit when Context.Closed (Incoming) = 2;
         end loop;
         Op.Assert (Context.Closed (Incoming) = 2 and Live = 0);
         Op.Assert (Context.Finished = [True, True]);
         Op.Assert (Context.Disconnected = [True, True]);
         Op.Assert (Context.Diagnosed = [False, True]);
         Op.Assert (Context.Depth = 0 and Context.Peak = 1);
         Op.Assert (not Context.Stream_Error and not Context.Failure.Is_Error);
         Receive_Socket (Survivor, Data, Last, Wait_For_A_Full_Reception);
         Op.Assert (Last = 8 and Data = Payload (1 .. 8));
         Receive_Socket (Survivor, Data, Last);
         Op.Assert (Last = 0);
         Close_Socket (Survivor);
         Managers.Shutdown (Target, Context);
         Op.Assert (Descriptor_Counters.Count = Before);
      end Check_Reset_Isolation;
   begin
      Check_Reset_Isolation;
      Managers.Initialize (Manager, Error);
      Op.Assert (not Error.Is_Error);
      Managers.Listen (Manager, Address, Owner, Error);
      Op.Assert (not Error.Is_Error);
      Baseline := Descriptor_Counters.Count;
      for Round in 1 .. Cycles loop
         Cycle
           (Reset => Round mod 2 = 0, Overload => False, Exchange => False);
      end loop;
      for Round in 1 .. Overloads loop
         Cycle (Reset => False, Overload => True, Exchange => False);
         Cycle (Reset => False, Overload => False, Exchange => True);
      end loop;
      Managers.Shutdown (Manager, Context);
      Op.Assert (Descriptor_Counters.Count = Before);
   end Recover;

end Server_Scenarios;
