with Protocol;
with Roles;

procedure Factory (Listener : out Roles.Managers.Connection_Listener_Access) is
begin
   Listener := new Protocol.Handler;  -- Expected error
end Factory;
