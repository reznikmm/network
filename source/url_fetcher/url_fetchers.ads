--  SPDX-FileCopyrightText: 2023 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
----------------------------------------------------------------

with Ada.Streams;
with Ada.Containers.Hashed_Maps;

with League.IRIs;
with League.Stream_Element_Vectors;
with League.String_Vectors;
with League.Strings;
with League.Strings.Hash;

with Network.Addresses;
with Network.Connections;
with Network.Managers;
with Network.Streams;

with Network.Streams.Buffers;
with Network.Streams.Concatenations;
with Network.Streams.HTTP_Chunked;

package URL_Fetchers is

   type URL_Fetcher
     (Manager : not null access Network.Managers.Manager'Class)
   is limited new
     Network.Streams.Input_Stream and
     Network.Streams.Output_Stream with private;

   procedure Set_Request_Header
     (Self  : in out URL_Fetcher'Class;
      Name  : League.Strings.Universal_String;
      Value : League.Strings.Universal_String);

   procedure Fetch
     (Self   : in out URL_Fetcher'Class;
      URL    : League.IRIs.IRI;
      Method : String := "GET");
   --  Initialize fetching a resource from the given URL. The data from the
   --  server will be streamed through the input listener. Use output stream
   --  interface for POST to get data.

   --  procedure Fetch
   --    (Self   : in out URL_Fetcher'Class;
   --     URL    : String;
   --     Data   : Ada.Streams.Stream_Element_Array;
   --     Method : String := "POST");
   --  Execute POST with given data. Don't use output stream interface.

   function Status (Self : URL_Fetcher'Class) return Natural;
   --  Return response status code if any

   function Error
     (Self : URL_Fetcher'Class) return League.Strings.Universal_String;
   --  Return error if any

   function Response_Headers (Self : URL_Fetcher'Class)
     return League.String_Vectors.Universal_String_Vector;
   --  Return response headers names as a string vector

   function Get_Response_Header
     (Self : URL_Fetcher'Class;
      Name : League.Strings.Universal_String)
     return League.Strings.Universal_String;

   procedure Resolve
     (Name   : League.Strings.Universal_String;
      Result : out League.Strings.Universal_String;
      Error  : out League.Strings.Universal_String);

private

   type Listener (Parent : not null access URL_Fetcher) is limited
     new Network.Managers.Connection_Listener
       and Network.Connections.Listener with null record;

   overriding procedure Connected
     (Self       : in out Listener;
      Connection : in out Network.Connections.Connection;
      Remote     : Network.Addresses.Address);

   overriding procedure Rejected
     (Self   : in out Listener;
      Error  : League.Strings.Universal_String;
      Remote : Network.Addresses.Address);

   overriding procedure Closed
     (Self  : in out Listener;
      Error : League.Strings.Universal_String);

   overriding procedure Can_Read (Self : in out Listener);

   overriding procedure Can_Write (Self : in out Listener);

   function Caseless_Equal
     (Left, Right : League.Strings.Universal_String) return Boolean is
      (League.Strings."=" (Left.To_Lowercase, Right.To_Lowercase));

   function Caseless_Hash
     (Value : League.Strings.Universal_String) return Ada.Containers.Hash_Type
       is (League.Strings.Hash (Value.To_Lowercase));

   package String_Maps is new Ada.Containers.Hashed_Maps
     (League.Strings.Universal_String,
      League.Strings.Universal_String,
      Caseless_Hash,
      Caseless_Equal,
      League.Strings."=");

   type URL_Fetcher
     (Manager : access Network.Managers.Manager'Class) is limited
       new Network.Streams.Input_Stream
         and Network.Streams.Output_Stream with
   record
      Output_Listener        : Network.Streams.Output_Listener_Access;
      Input_Listener         : Network.Streams.Input_Listener_Access;
      Request_Header_Names   : League.String_Vectors.Universal_String_Vector;
      Request_Header_Values  : League.String_Vectors.Universal_String_Vector;
      Response_Headers       : String_Maps.Map;
      Connection             : aliased Network.Connections.Connection;
      Has_Response_Headers   : Boolean := False;
      Is_Chuncked            : Boolean := False;

      Buffer : aliased Network.Streams.Buffers.Buffer_Input_Stream;
      Join : aliased Network.Streams.Concatenations.Concatenation_Input_Stream;
      --  Buffer joined with Connection
      Chunked : aliased Network.Streams.HTTP_Chunked.HTTP_Chunked_Input_Stream;
      --  Chunked stream sourced from Join
      Listener : aliased URL_Fetchers.Listener (URL_Fetcher'Unchecked_Access);

      Status : Natural := 0;
      Output : League.Stream_Element_Vectors.Stream_Element_Vector;
      Input  : League.Stream_Element_Vectors.Stream_Element_Vector;
      Error  : League.Strings.Universal_String;
   end record;

   overriding function Has_Input_Listener (Self : URL_Fetcher) return Boolean;
   overriding function Has_Output_Listener (Self : URL_Fetcher) return Boolean;
   overriding function Is_Closed (Self : URL_Fetcher) return Boolean;
   overriding procedure Close (Self : in out URL_Fetcher);

   overriding procedure Set_Output_Listener
     (Self     : in out URL_Fetcher;
      Listener : Network.Streams.Output_Listener_Access);

   overriding procedure Write
     (Self : in out URL_Fetcher;
      Data : Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Set_Input_Listener
     (Self     : in out URL_Fetcher;
      Listener : Network.Streams.Input_Listener_Access);

   overriding procedure Read
     (Self : in out URL_Fetcher;
      Data : out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset);

   function Status (Self : URL_Fetcher'Class) return Natural is (Self.Status);

   function Error (Self : URL_Fetcher'Class)
     return League.Strings.Universal_String is (Self.Error);

end URL_Fetchers;
