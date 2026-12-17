with Network.Errors;
with Roles;
with Protocol;

procedure Outgoing (Manager : in out Roles.Managers.Open_Manager) is
   type Stream_Access is access Protocol.Listeners.Stream_Listener'Class;

   Listener : Stream_Access := new Protocol.Handler;
   Error : Network.Errors.Optional_Error;
begin
   Roles.Managers.Connect
     (Manager, "127.0.0.1:1", Listener, Error);  -- Expected error
end Outgoing;
