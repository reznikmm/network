--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

with Ada.Containers.Vectors;
with Ada.Streams;
with Ada.Strings.Unbounded;

with GNAT.Sockets;

package Loopback_Peers is

   type Peer_Mode is
     (Echo_Then_End,
      Half_Reply_Then_Read,
      Hold_Output,
      Reset,
      Slow_Reader,
      Sink);
   --  How the peer serves its connection:
   --  * Echo_Then_End - receive Expected bytes, send Reply fully, shut down
   --    writing, read until the client ends, then close;
   --  * Half_Reply_Then_Read - send the first half of Reply at once, keep the
   --    output open, read until the end of input, then wait a little and send
   --    one byte; that send fails when the client closed with data left
   --    unread, which Was_Reset reports;
   --  * Hold_Output - send the first half of Reply at once, wait for
   --    Release, send the rest, read until the client ends, then close; the
   --    peer never ends its output before the client;
   --  * Reset - accept, wait for Release, then set SO_LINGER to zero seconds
   --    and close, so the client sees a connection reset;
   --  * Slow_Reader - small receive buffer, read nothing until Release, then
   --    read and keep everything until the end of input;
   --  * Sink - read and keep everything until the end of input.

   type Peer is limited private;
   --  A loopback server running in its own task. It serves exactly one
   --  connection and ends by itself after 30 seconds at most.

   No_Reply : constant Ada.Streams.Stream_Element_Array (1 .. 0) := [];

   procedure Start
     (Self     : in out Peer;
      Mode     : Peer_Mode;
      Expected : Ada.Streams.Stream_Element_Count := 0;
      Reply    : Ada.Streams.Stream_Element_Array := No_Reply);
   --  Listen on 127.0.0.1 with an OS-chosen port and start serving. When
   --  Start returns the socket is listening and Port is known.

   function Port (Self : Peer) return GNAT.Sockets.Port_Type;

   procedure Release (Self : in out Peer);
   --  Let a Slow_Reader peer start reading, or a Reset peer reset

   procedure Wait (Self : in out Peer);
   --  Wait until the peer has finished serving by itself

   procedure Stop (Self : in out Peer);
   --  Ask the peer to stop, close its sockets and wait until it ends

   function Received (Self : Peer) return Ada.Streams.Stream_Element_Array;
   --  All bytes received so far, in order

   function Has_Failed (Self : Peer) return Boolean;
   --  The peer task met an unexpected exception

   function Failure (Self : Peer) return String;
   --  Information about the unexpected exception, empty if none

   function Was_Reset (Self : Peer) return Boolean;
   --  The peer saw a connection reset (while reading, or while sending in the
   --  Half_Reply_Then_Read mode); it counts as the end of input, not as a
   --  failure

   function Unused_Port return GNAT.Sockets.Port_Type;
   --  A loopback port with nothing listening

private

   use type Ada.Streams.Stream_Element;

   subtype Element_Index is
     Ada.Streams.Stream_Element_Offset
       range 1 .. Ada.Streams.Stream_Element_Offset'Last;

   package Element_Vectors is new
     Ada.Containers.Vectors (Element_Index, Ada.Streams.Stream_Element);

   protected type Shared_State is

      procedure Set_Started (Value : GNAT.Sockets.Port_Type);

      function Port return GNAT.Sockets.Port_Type;

      entry Wait_Started;

      procedure Release;

      function Is_Released return Boolean;

      procedure Request_Stop;

      function Stop_Requested return Boolean;

      procedure Finish;

      entry Wait_Done;

      procedure Append (Data : Ada.Streams.Stream_Element_Array);

      function Received return Ada.Streams.Stream_Element_Array;

      procedure Fail (Information : String);

      function Failure return String;

      procedure Set_Reset;

      function Was_Reset return Boolean;

   private

      Listening     : Boolean := False;
      Listen_Port   : GNAT.Sockets.Port_Type := 0;
      Released_Flag : Boolean := False;
      Stop_Flag     : Boolean := False;
      Done          : Boolean := False;
      Reset_Flag    : Boolean := False;
      Data          : Element_Vectors.Vector;
      Information   : Ada.Strings.Unbounded.Unbounded_String;
   end Shared_State;

   task type Peer_Task (Owner : not null access Peer) is
      entry Run
        (Mode     : Peer_Mode;
         Expected : Ada.Streams.Stream_Element_Count;
         Reply    : Ada.Streams.Stream_Element_Array);
   end Peer_Task;

   type Peer is limited record
      State   : aliased Shared_State;
      Worker  : Peer_Task (Peer'Access);
      Started : Boolean := False;
   end record;

end Loopback_Peers;
