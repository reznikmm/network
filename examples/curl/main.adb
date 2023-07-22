with League.IRIs;
with League.Application;
with URL_Fetchers;
with Network.Managers;
with Network.Managers.TCP_V4;
with Listeners;
with Ada.Streams.Stream_IO.C_Streams;
with Interfaces.C_Streams;
with League.Strings;

procedure Main is
   function "+" (V : Wide_Wide_String) return League.Strings.Universal_String
     renames League.Strings.To_Universal_String;

   M : aliased Network.Managers.Manager;
   L : aliased Listeners.Listener (M'Access);
   URL : League.IRIs.IRI :=
     League.IRIs.From_Universal_String
       (League.Application.Arguments.Element (1));
begin
   M.Initialize;
   Network.Managers.TCP_V4.Register (M);
   Ada.Streams.Stream_IO.C_Streams.Open
     (L.Output, Ada.Streams.Stream_IO.Out_File, Interfaces.C_Streams.stdout);

   L.F.Set_Input_Listener (L'Unchecked_Access);
   L.F.Set_Request_Header (+"Connection", +"close");
   L.F.Fetch (URL);

   while not L.Done loop
      M.Wait (0.1);
   end loop;
end Main;
