with Ada.Streams.Stream_IO;
with Network.Streams;
with Network.Managers;
with League.Strings;

with URL_Fetchers;

package Listeners is

   type Listener
     (Manager : not null access Network.Managers.Manager'Class)
   is limited new Network.Streams.Input_Listener with record
      F      : URL_Fetchers.URL_Fetcher (Manager);
      Output : Ada.Streams.Stream_IO.File_Type;
      First  : Boolean := True;
      Done   : Boolean := False;
   end record;

   overriding procedure Closed
     (Self  : in out Listener;
      Error : League.Strings.Universal_String);

   overriding procedure Can_Read (Self : in out Listener);

end Listeners;
