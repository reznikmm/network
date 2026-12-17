with Roles;
with Network.Errors;
with Network.Streams;

package Complete is
   type Client is new Roles.Managers.Connection_Listener with null record;

   overriding procedure Connected
     (Self : in out Client;
      Stream : in out Network.Streams.Stream'Class;
      Context : in out Roles.State;
      Listener : out Roles.Managers.Stream_Listener_Access);

   overriding procedure Rejected
     (Self : in out Client;
      Error : Network.Errors.Error;
      Context : in out Roles.State) is null;

   overriding procedure Input_Failed
     (Self : in out Client;
      Error : Network.Errors.Error;
      Context : in out Roles.State) is null;

   overriding procedure Output_Failed
     (Self : in out Client;
      Error : Network.Errors.Error;
      Context : in out Roles.State) is null;

   overriding procedure Disconnected
     (Self : in out Client; Context : in out Roles.State) is null;

   procedure Start (Manager : in out Roles.Managers.Open_Manager);

   type Server is new Roles.Managers.Server_Listener with null record;

   overriding procedure Accept_Failed
     (Self : in out Server;
      Error : Network.Errors.Error;
      Context : in out Roles.State) is null;

   overriding procedure Accepted
     (Self : in out Server;
      Remote_Address : Roles.Managers.IPv4_Octets;
      Remote_Port : Roles.Managers.Port_Number;
      Context : in out Roles.State;
      Listener : out Roles.Managers.Connection_Listener_Access);
end Complete;
