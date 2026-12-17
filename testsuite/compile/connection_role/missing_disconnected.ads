with Roles;
with Network.Errors;
with Network.Streams;

package Missing_Disconnected is
   type Client is new Roles.Managers.Connection_Listener with null record;  -- Expected error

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
end Missing_Disconnected;
