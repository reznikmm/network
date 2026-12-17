with Roles;
with Network.Streams;

package Missing_Rejected is
   type Client is new Roles.Handler with null record;  -- Expected error

   overriding procedure Connected
     (Self : in out Client;
      Stream : in out Network.Streams.Stream'Class;
      Context : in out Roles.State) is null;
end Missing_Rejected;
