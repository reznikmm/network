with Roles;
with Network.Errors;
with Network.Streams;

package Missing_Accepted is
   type Server is new Roles.Managers.Server_Listener with null record;  -- Expected error

   overriding procedure Accept_Failed
     (Self : in out Server;
      Error : Network.Errors.Error;
      Context : in out Roles.State) is null;

end Missing_Accepted;
