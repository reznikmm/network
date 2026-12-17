with Protocol;

package body Complete is
   overriding procedure Connected
     (Self : in out Client;
      Stream : in out Network.Streams.Stream'Class;
      Context : in out Roles.State;
      Listener : out Roles.Managers.Stream_Listener_Access) is
   begin
      Listener := new Protocol.Handler;
   end Connected;

   procedure Start (Manager : in out Roles.Managers.Open_Manager) is
      Listener : Roles.Managers.Connection_Listener_Access := new Client;
      Error : Network.Errors.Optional_Error;
   begin
      Roles.Managers.Connect (Manager, "127.0.0.1:1", Listener, Error);
      if Error.Is_Error then
         Roles.Managers.Free (Listener);
      end if;
   end Start;

   overriding procedure Accepted
     (Self : in out Server;
      Remote_Address : Roles.Managers.IPv4_Octets;
      Remote_Port : Roles.Managers.Port_Number;
      Context : in out Roles.State;
      Listener : out Roles.Managers.Connection_Listener_Access) is
   begin
      Listener := new Client;
   end Accepted;
end Complete;
