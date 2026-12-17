with Complete;
with Roles;

procedure Wrong_Stream (Listener : out Roles.Managers.Stream_Listener_Access) is
begin
   Listener := new Complete.Client;  -- Expected error
end Wrong_Stream;
