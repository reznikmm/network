with Roles;
with Network.Errors;

package Missing_Connected is
   type Client is new Roles.Handler with null record;  -- Expected error

   overriding procedure Rejected
     (Self : in out Client;
      Error : Network.Errors.Error;
      Context : in out Roles.State) is null;
end Missing_Connected;
