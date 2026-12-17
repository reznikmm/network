with Network.Generic_Managers;
with Network.Streams;
with Protocol;

package Roles is
   subtype State is Protocol.State;

   package Managers is new Network.Generic_Managers (Protocol.Listeners);

   type Handler is abstract new Managers.Connection_Listener with null record;

   overriding procedure Can_Read
     (Self    : in out Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out State)
   is null;

   overriding procedure Can_Write
     (Self    : in out Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out State)
   is null;

   overriding procedure Input_Closed
     (Self    : in out Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out State)
   is null;

   overriding procedure Output_Closed
     (Self    : in out Handler;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Boolean;
      Context : in out State)
   is null;

   overriding procedure Closed
     (Self : in out Handler; Context : in out State)
   is null;

end Roles;
