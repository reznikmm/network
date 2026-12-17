--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

--  Usage: tcp_client <a.b.c.d:port> [<message>]
--
--  Connects to the numeric IPv4 address, sends the message followed by a
--  line feed (by default "Hello, Network!"), ends its output and prints
--  everything the peer sends until the peer ends its output. Gives up after
--  about 10 seconds. The exit status is non-zero on any failure.

with Ada.Command_Line;
with Ada.Streams;
with Ada.Text_IO;
with Ada.Text_IO.Text_Streams;

with Network.Errors;

with Simple_Clients;

procedure Tcp_Client is

   use type Ada.Streams.Stream_Element_Offset;

   procedure Print_Reply (Context : in out Simple_Clients.Client_Context);
   --  Write the received bytes to the standard output as they are and
   --  forget them

   procedure Report (Error : Network.Errors.Error);
   --  Print Error to the standard error

   procedure Set_Request
     (Context : in out Simple_Clients.Client_Context;
      Text    : String;
      Valid   : out Boolean);
   --  Put Text and a line feed into Context.Request; Valid is False when
   --  they do not fit

   -----------------
   -- Print_Reply --
   -----------------

   procedure Print_Reply (Context : in out Simple_Clients.Client_Context) is
   begin
      Ada.Text_IO.Text_Streams.Stream (Ada.Text_IO.Standard_Output).Write
        (Context.Reply (1 .. Context.Reply_Length));

      Context.Reply_Length := 0;
   end Print_Reply;

   ------------
   -- Report --
   ------------

   procedure Report (Error : Network.Errors.Error) is
   begin
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Error,
         "tcp_client: "
         & Network.Errors.Description (Error.Kind)
         & " (operating-system code"
         & Error.Code'Image
         & ")");
   end Report;

   -----------------
   -- Set_Request --
   -----------------

   procedure Set_Request
     (Context : in out Simple_Clients.Client_Context;
      Text    : String;
      Valid   : out Boolean) is
   begin
      Valid := Text'Length < Simple_Clients.Request_Capacity;

      if Valid then
         for Item of Text loop
            Context.Request_Length := Context.Request_Length + 1;
            Context.Request (Context.Request_Length) := Character'Pos (Item);
         end loop;

         Context.Request_Length := Context.Request_Length + 1;
         Context.Request (Context.Request_Length) := Character'Pos (ASCII.LF);
      end if;
   end Set_Request;

   Manager  : Simple_Clients.Managers.Manager (Capacity => 1);
   Context  : Simple_Clients.Client_Context;
   Listener : Simple_Clients.Managers.Connection_Listener_Access :=
     new Simple_Clients.Simple_Listener;
   Error    : Network.Errors.Optional_Error;
   Valid    : Boolean;

begin
   if Ada.Command_Line.Argument_Count not in 1 .. 2 then
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Error,
         "usage: tcp_client <a.b.c.d:port> [<message>]");
      Simple_Clients.Managers.Free (Listener);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);

      return;
   end if;

   Set_Request
     (Context,
      (if Ada.Command_Line.Argument_Count = 2
       then Ada.Command_Line.Argument (2)
       else "Hello, Network!"),
      Valid);

   if not Valid then
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Error,
         "tcp_client: the message is longer than"
         & Simple_Clients.Request_Capacity'Image
         & " bytes");
      Simple_Clients.Managers.Free (Listener);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);

      return;
   end if;

   Simple_Clients.Managers.Initialize (Manager, Error);

   if Error.Is_Error then
      Report (Error.Value);
      Simple_Clients.Managers.Free (Listener);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);

      return;
   end if;

   Simple_Clients.Managers.Connect
     (Manager, Ada.Command_Line.Argument (1), Listener, Error);

   if Error.Is_Error then
      --  Connect hands the Listener back on error

      Report (Error.Value);
      Simple_Clients.Managers.Free (Listener);
   else
      for Step in 1 .. 100 loop
         Simple_Clients.Managers.Process_Events
           (Manager, Context, Timeout => 0.1);
         Print_Reply (Context);

         exit when Context.Done;
      end loop;

      if Context.Error.Is_Error then
         Report (Context.Error.Value);
      elsif not Context.Done then
         Ada.Text_IO.Put_Line
           (Ada.Text_IO.Standard_Error,
            "tcp_client: no end of the reply in 10 seconds");
      end if;

      if Context.Reply_Lost then
         Ada.Text_IO.Put_Line
           (Ada.Text_IO.Standard_Error,
            "tcp_client: part of the reply was lost: more than"
            & Simple_Clients.Reply_Capacity'Image
            & " bytes arrived at once");
      end if;
   end if;

   Simple_Clients.Managers.Shutdown (Manager, Context);

   if Error.Is_Error
     or Context.Error.Is_Error
     or not Context.Done
     or Context.Reply_Lost
   then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Tcp_Client;
