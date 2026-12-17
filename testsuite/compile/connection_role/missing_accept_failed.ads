with Roles;
with Network.Errors;
with Network.Streams;

package Missing_Accept_Failed is
   type Server is new Roles.Managers.Server_Listener with null record;  -- Expected error

   overriding procedure Accepted
     (Self : in out Server;
      Remote_Address : Roles.Managers.IPv4_Octets;
      Remote_Port : Roles.Managers.Port_Number;
      Context : in out Roles.State;
      Listener : out Roles.Managers.Connection_Listener_Access);
end Missing_Accept_Failed;
