--  SPDX-FileCopyrightText: 2023 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
----------------------------------------------------------------

with Ada.Exceptions;

with GNAT.Sockets;

with League.Characters.Latin;

with League.Text_Codecs;

package body URL_Fetchers is

   function "+" (X : Wide_Wide_String) return League.Strings.Universal_String
     renames League.Strings.To_Universal_String;

   UTF_8 : constant League.Text_Codecs.Text_Codec :=
     League.Text_Codecs.Codec (+"utf-8");

   --------------
   -- Can_Read --
   --------------

   overriding procedure Can_Read (Self : in out Listener) is
      use type Ada.Streams.Stream_Element_Count;

      procedure Find_CRLF_CRLF
        (Data  : Ada.Streams.Stream_Element_Array;
         First : in out Ada.Streams.Stream_Element_Count);

      procedure Parse_Headers
        (Input : League.Stream_Element_Vectors.Stream_Element_Vector);

      --------------------
      -- Find_CRLF_CRLF --
      --------------------

      procedure Find_CRLF_CRLF
        (Data  : Ada.Streams.Stream_Element_Array;
         First : in out Ada.Streams.Stream_Element_Count)
      is
         use type Ada.Streams.Stream_Element_Array;
      begin
         for J in Data'First .. Data'Last - 3 loop
            if Data (J .. J + 3) = (16#0D#, 16#0A#, 16#0D#, 16#0A#) then
               Self.Parent.Input.Append (Data (First .. J + 1));
               Parse_Headers (Self.Parent.Input);
               Self.Parent.Input.Clear;
               First := J + 4;
               exit;
            end if;
         end loop;
      end Find_CRLF_CRLF;

      -------------------
      -- Parse_Headers --
      -------------------

      procedure Parse_Headers
        (Input : League.Stream_Element_Vectors.Stream_Element_Vector)
      is
         use type Ada.Streams.Stream_Element;

         procedure Parse_Status
           (J      : in out Ada.Streams.Stream_Element_Count;
            Status : in out Natural;
            Ok     : in out Boolean);

         procedure Parse_Header
           (J  : in out Ada.Streams.Stream_Element_Count;
            Ok : in out Boolean);

         procedure Parse_Key
           (J   : in out Ada.Streams.Stream_Element_Count;
            Key : out League.Strings.Universal_String;
            Ok  : in out Boolean);

         procedure Parse_Value
           (J     : in out Ada.Streams.Stream_Element_Count;
            Value : out League.Strings.Universal_String;
            Ok    : in out Boolean);

         procedure Parse_Header
           (J  : in out Ada.Streams.Stream_Element_Count;
            Ok : in out Boolean)
         is
            Key   : League.Strings.Universal_String;
            Value : League.Strings.Universal_String;
         begin
            Parse_Key (J, Key, Ok);

            if Ok then
               Parse_Value (J, Value, Ok);
            end if;

            if not Ok then
               null;
            elsif Self.Parent.Response_Headers.Contains (Key) then
               Self.Parent.Response_Headers (Key).Append (",");
               Self.Parent.Response_Headers (Key).Append (Value);
            else
               Self.Parent.Response_Headers.Insert (Key, Value);
            end if;
         end Parse_Header;

         ---------------
         -- Parse_Key --
         ---------------

         procedure Parse_Key
           (J   : in out Ada.Streams.Stream_Element_Count;
            Key : out League.Strings.Universal_String;
            Ok  : in out Boolean) is
         begin
            while J <= Input.Length loop
               declare
                  Char : constant Wide_Wide_Character :=
                    Wide_Wide_Character'Val (Input.Element (J));
               begin
                  J := J + 1;
                  exit when Char = ':';
                  Key.Append (Char);
               end;
            end loop;

            Ok := Ok and J <= Input.Length;
         end Parse_Key;

         procedure Parse_Status
           (J      : in out Ada.Streams.Stream_Element_Count;
            Status : in out Natural;
            Ok     : in out Boolean)
         is
            Prefix : constant String := "HTTP/1.1 ";
            Value  : String (1 .. 3);
         begin
            for Char of Prefix loop
               Ok := Ok and then
                 J <= Input.Length and then
                 Char = Character'Val (Input.Element (J));
               J := J + 1;
            end loop;

            if Ok then
               for Char of Value loop
                  if J <= Input.Length then
                     Char := Character'Val (Input.Element (J));
                     Ok := Ok and Char in '0' .. '9';
                     J := J + 1;
                  end if;
               end loop;
            end if;

            Ok := Ok and then
              J <= Input.Length and then
              Input.Element (J) = 32;

            while J <= Input.Length loop
               exit when Input.Element (J - 1) = 13 and Input.Element (J) = 10;

               J := J + 1;
            end loop;

            J := J + 1;
            Ok := Ok and then J <= Input.Length;

            if Ok then
               Status := Natural'Value (Value);
            end if;
         end Parse_Status;

         procedure Parse_Value
           (J     : in out Ada.Streams.Stream_Element_Count;
            Value : out League.Strings.Universal_String;
            Ok    : in out Boolean)
         is
            Spaces : Natural := 0;  --  Number of trailing spaces in Value
         begin
            while J <= Input.Length and then Input.Element (J) in 32 | 9 loop
               J := J + 1;
            end loop;

            Ok := Ok and J + 2 <= Input.Length;

            loop
               while J <= Input.Length loop
                  declare
                     Char : constant Wide_Wide_Character :=
                       Wide_Wide_Character'Val (Input.Element (J));
                  begin
                     J := J + 1;

                     exit when Char = Wide_Wide_Character'Val (13)
                       and then Input.Element (J) = 10;

                     Value.Append (Char);

                     Spaces := Spaces +
                       (if Char in ' ' | Wide_Wide_Character'Val (9) then 1
                        else -Spaces);
                  end;
               end loop;

               J := J + 1;  --  Skip 'LF'

               exit when J > Input.Length or else
                 Input.Element (J) not in 32 | 9;

               Value.Append (' ');
               Spaces := Spaces + 1;

               while J <= Input.Length and then
                 Input.Element (J) in 32 | 9
               loop
                  J := J + 1;
               end loop;
            end loop;

            if Spaces > 0 then
               Value := Value.Head_To (Value.Length - Spaces);
            end if;
         end Parse_Value;

         use type League.Strings.Universal_String;

         J  : Ada.Streams.Stream_Element_Count := 1;
         Ok : Boolean := True;
         TE : League.String_Vectors.Universal_String_Vector;
      begin
         Parse_Status (J, Self.Parent.Status, Ok);

         while Ok loop
            Parse_Header (J, Ok);
         end loop;

         Self.Parent.Has_Response_Headers := True;
         TE := Self.Parent.Get_Response_Header (+"Transfer-Encoding")
           .Split (',');

         if TE.Length > 0 and then TE (TE.Length) = +"chunked" then
            Self.Parent.Is_Chuncked := True;
            Self.Parent.Chunked.Set_Input_Listener
              (Self.Parent.Input_Listener);
            Self.Parent.Chunked.Initialize
              (Self.Parent.Connection'Unchecked_Access);
         end if;
      end Parse_Headers;

      Can_Read : Boolean := True;
   begin
      if not Self.Parent.Has_Response_Headers then
         declare
            Buffer : aliased URL_Fetchers.Buffer;
            Data   : Ada.Streams.Stream_Element_Array renames Buffer.Data;
            First  : Ada.Streams.Stream_Element_Count renames Buffer.First;
            Last   : Ada.Streams.Stream_Element_Count renames Buffer.Last;
         begin

            loop
               First := Ada.Streams.Stream_Element_Count'Min
                 (3, Self.Parent.Input.Length);

               for J in 1 .. First loop
                  Data (J) := Self.Parent.Input.Element
                    (Self.Parent.Input.Length - First + J);
               end loop;

               First := First + 1;

               Self.Parent.Connection.Read (Data (First .. Data'Last), Last);

               Can_Read := First <= Last;

               exit when not Can_Read;

               Find_CRLF_CRLF (Data (1 .. Last), First);

               exit when Self.Parent.Has_Response_Headers;

               Self.Parent.Input.Append (Data (First .. Last));
            end loop;

            if First <= Last then
               Self.Parent.Buffer := Buffer'Unchecked_Access;
               Self.Parent.Input_Listener.Can_Read;
               Self.Parent.Buffer := null;
               Self.Parent.Input.Append (Data (First .. Last));
               Can_Read := False;
            end if;
         end;
      end if;

      if Can_Read and Self.Parent.Input.Is_Empty then
         Self.Parent.Input_Listener.Can_Read;
      end if;
   end Can_Read;

   ---------------
   -- Can_Write --
   ---------------

   overriding procedure Can_Write (Self : in out Listener) is
      use type Ada.Streams.Stream_Element_Count;

      Last : Ada.Streams.Stream_Element_Count;
      Data : constant Ada.Streams.Stream_Element_Array :=
        Self.Parent.Output.To_Stream_Element_Array;
   begin
      Self.Parent.Output.Clear;
      Self.Parent.Connection.Write (Data, Last);

      if Last < Data'Last then
         Self.Parent.Output.Append (Data (Last .. Data'Last));
      end if;
   end Can_Write;

   -----------
   -- Close --
   -----------

   overriding procedure Close (Self : in out URL_Fetcher) is
   begin
      Self.Connection.Close;
   end Close;

   ------------
   -- Closed --
   ------------

   overriding procedure Closed
     (Self  : in out Listener;
      Error : League.Strings.Universal_String) is
   begin
      Self.Parent.Input_Listener.Closed (Error);
   end Closed;

   ---------------
   -- Connected --
   ---------------

   overriding procedure Connected
     (Self       : in out Listener;
      Connection : in out Network.Connections.Connection;
      Remote     : Network.Addresses.Address) is
   begin
      Self.Parent.Connection := Connection;
      Connection.Set_Listener (Self'Unchecked_Access);
   end Connected;

   -----------
   -- Fetch --
   -----------

   procedure Fetch
     (Self   : in out URL_Fetcher'Class;
      URL    : League.IRIs.IRI;
      Method : String := "GET")
   is

      function Image (Port : Natural) return Wide_Wide_String;

      procedure Resolve
        (Name   : String;
         Result : out League.Strings.Universal_String;
         Error  : out League.Strings.Universal_String);

      -------------
      -- Resolve --
      -------------

      procedure Resolve
        (Name   : String;
         Result : out League.Strings.Universal_String;
         Error  : out League.Strings.Universal_String) is
      begin
         declare
            Value : constant GNAT.Sockets.Host_Entry_Type :=
              GNAT.Sockets.Get_Host_By_Name (Name);
         begin
            for J in 1 .. Value.Addresses_Length loop
               declare
                  use type GNAT.Sockets.Family_Type;

                  Addr : constant GNAT.Sockets.Inet_Addr_Type :=
                    GNAT.Sockets.Addresses (Value, J);
               begin
                  if Addr.Family = GNAT.Sockets.Family_Inet then
                     Result := League.Strings.From_UTF_8_String
                       (GNAT.Sockets.Image (Addr));
                     Error.Clear;
                     return;
                  end if;
               end;
            end loop;

            for J in 1 .. Value.Aliases_Length loop
               declare
                  Addr : constant String :=
                    GNAT.Sockets.Aliases (Value, J);
               begin
                  Resolve (Addr, Result, Error);

                  if Error.Is_Empty then
                     return;
                  end if;
               end;
            end loop;

            Error.Append ("No IPv4 address found");
         end;

      exception
         when E : GNAT.Sockets.Socket_Error | GNAT.Sockets.Host_Error =>
            Error := League.Strings.From_UTF_8_String
              (Ada.Exceptions.Exception_Message (E));
      end Resolve;

      -----------
      -- Image --
      -----------

      function Image (Port : Natural) return Wide_Wide_String is
         Result : constant Wide_Wide_String := Port'Wide_Wide_Image;
      begin
         return Result (2 .. Result'Last);
      end Image;

      Names : League.String_Vectors.Universal_String_Vector :=
        Self.Request_Header_Names;

      Values : League.String_Vectors.Universal_String_Vector :=
        Self.Request_Header_Values;

      Port    : constant Natural := URL.Get_Port (80);
      Request : League.Strings.Universal_String;
      Host    : League.Strings.Universal_String;
      Address : League.Strings.Universal_String;
   begin
      Self.Error.Clear;
      Self.Status := 0;
      Self.Has_Response_Headers := False;
      Self.Input.Clear;
      Self.Connection := Network.Connections.Null_Connection;

      Resolve (URL.Get_Host.To_UTF_8_String, Host, Self.Error);

      if not Self.Error.Is_Empty then
         Self.Input_Listener.Closed (Self.Error);
         return;
      end if;

      if Names.Index ("host") = 0 then
         Names.Append (+"host");
         Values.Append (URL.Authority);
      end if;

      if Names.Index ("user-agent") = 0 then
         Names.Append (+"user-agent");
         Values.Append (+"URL_Fetcher/0.1");
      end if;

      Request.Append (League.Strings.From_UTF_8_String (Method));
      Request.Append (" /");
      Request.Append (URL.Get_Path.Join ('/'));

      if not URL.Query.Is_Empty then
         Request.Append ('?');
         Request.Append (URL.Query);
      end if;

      Request.Append (" HTTP/1.1");
      Request.Append (League.Characters.Latin.Carriage_Return);
      Request.Append (League.Characters.Latin.Line_Feed);

      for J in 1 .. Names.Length loop
         Request.Append (Names (J));
         Request.Append (':');
         Request.Append (' ');
         Request.Append (Values (J));
         Request.Append (League.Characters.Latin.Carriage_Return);
         Request.Append (League.Characters.Latin.Line_Feed);
      end loop;

      Request.Append (League.Characters.Latin.Carriage_Return);
      Request.Append (League.Characters.Latin.Line_Feed);
      Self.Output := UTF_8.Encode (Request);
      Request.Clear;

      Address.Append ("/ip4/");
      Address.Append (Host);
      Address.Append ("/tcp/");
      Address.Append (Image (if Port = 0 then 80 else Port));

      Self.Manager.Connect
        (Address  => Network.Addresses.To_Address (Address),
         Error    => Self.Error,
         Listener => Self.Listener'Unchecked_Access);

      if not Self.Error.Is_Empty then
         Self.Input_Listener.Closed (Self.Error);
      end if;
   end Fetch;

   -------------------------
   -- Get_Response_Header --
   -------------------------

   function Get_Response_Header
     (Self : URL_Fetcher'Class;
      Name : League.Strings.Universal_String)
      return League.Strings.Universal_String is
        (if Self.Response_Headers.Contains (Name)
         then Self.Response_Headers (Name)
         else League.Strings.Empty_Universal_String);

   ------------------------
   -- Has_Input_Listener --
   ------------------------

   overriding function Has_Input_Listener (Self : URL_Fetcher) return Boolean
     is (Self.Input_Listener.Assigned);

   -------------------------
   -- Has_Output_Listener --
   -------------------------

   overriding function Has_Output_Listener (Self : URL_Fetcher) return Boolean
     is (Self.Output_Listener.Assigned);

   ---------------
   -- Is_Closed --
   ---------------

   overriding function Is_Closed (Self : URL_Fetcher) return Boolean is
      (Self.Connection.Is_Closed);

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Self : in out URL_Fetcher;
      Data : out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset)
   is
      use type Ada.Streams.Stream_Element_Count;

      procedure Read_Buffer (Buffer : Ada.Streams.Stream_Element_Array);

      -----------------
      -- Read_Buffer --
      -----------------

      procedure Read_Buffer (Buffer : Ada.Streams.Stream_Element_Array) is
         Length : constant Ada.Streams.Stream_Element_Count :=
           Ada.Streams.Stream_Element_Count'Min (Data'Length, Buffer'Length);
      begin
         Last := Data'First + Length - 1;

         Data (Data'First .. Last) :=
           Buffer (Buffer'First .. Buffer'First + Length - 1);
      end Read_Buffer;

   begin
      if Self.Buffer /= null and then
        Self.Buffer.First <= Self.Buffer.Last
      then
         Read_Buffer
           (Self.Buffer.Data (Self.Buffer.First .. Self.Buffer.Last));
         Self.Buffer.First := Self.Buffer.First + Last - Data'First + 1;

      elsif not Self.Input.Is_Empty then
         declare
            Buffer : constant Ada.Streams.Stream_Element_Array :=
              Self.Input.To_Stream_Element_Array;
            Next   : Ada.Streams.Stream_Element_Count;
         begin
            Read_Buffer (Buffer);
            Self.Input.Clear;
            Next := Buffer'First + Last - Data'First + 1;

            if Next <= Buffer'Last then
               Self.Input.Append (Buffer (Next .. Buffer'Last));
            end if;
         end;

      else
         Self.Connection.Read (Data, Last);

      end if;
   end Read;

   --------------
   -- Rejected --
   --------------

   overriding procedure Rejected
     (Self   : in out Listener;
      Error  : League.Strings.Universal_String;
      Remote : Network.Addresses.Address) is
   begin
      Self.Parent.Error := Error;
      Self.Parent.Input_Listener.Closed (Error);
   end Rejected;

   ----------------------
   -- Response_Headers --
   ----------------------

   function Response_Headers (Self : URL_Fetcher'Class)
      return League.String_Vectors.Universal_String_Vector is
   begin
      return Result : League.String_Vectors.Universal_String_Vector do
         for K in Self.Response_Headers.Iterate loop
            Result.Append (String_Maps.Key (K));
         end loop;
      end return;
   end Response_Headers;

   ------------------------
   -- Set_Input_Listener --
   ------------------------

   overriding procedure Set_Input_Listener
     (Self     : in out URL_Fetcher;
      Listener : Network.Streams.Input_Listener_Access) is
   begin
      Self.Input_Listener := Listener;
   end Set_Input_Listener;

   -------------------------
   -- Set_Output_Listener --
   -------------------------

   overriding procedure Set_Output_Listener
     (Self     : in out URL_Fetcher;
      Listener : Network.Streams.Output_Listener_Access) is
   begin
      Self.Output_Listener := Listener;
   end Set_Output_Listener;

   ------------------------
   -- Set_Request_Header --
   ------------------------

   procedure Set_Request_Header
     (Self  : in out URL_Fetcher'Class;
      Name  : League.Strings.Universal_String;
      Value : League.Strings.Universal_String)
   is
      Index : constant Natural :=
        Self.Request_Header_Names.Index (Name.To_Lowercase);
   begin
      if Index = 0 then
         Self.Request_Header_Names.Append (Name);
         Self.Request_Header_Values.Append (Value);
      else
         Self.Request_Header_Names.Replace (Index, Value);
      end if;
   end Set_Request_Header;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Self : in out URL_Fetcher;
      Data : Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset) is
   begin
      Self.Connection.Write (Data, Last);
   end Write;

end URL_Fetchers;
