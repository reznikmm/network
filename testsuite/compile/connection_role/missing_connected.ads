with Roles;
with Network.Errors;
with Network.Streams;

package Missing_Connected is
   type Client is new Roles.Managers.Connection_Listener with null record;  -- Expected error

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
end Missing_Connected;
