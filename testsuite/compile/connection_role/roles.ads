with Network.Generic_Managers;
with Protocol;

package Roles is
   subtype State is Protocol.State;

   package Managers is new Network.Generic_Managers (Protocol.Listeners);

end Roles;
