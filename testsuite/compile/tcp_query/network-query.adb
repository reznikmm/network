with Ada.Streams;
private with Network.Connections;
with Network.Streams;
with Network.TCP;

procedure Network.Query is
   type Other is new Streams.Stream with null record;

   overriding function Is_Input_Closed (Self : Other) return Boolean is (True);

   overriding function Is_Output_Closed (Self : Other) return Boolean is (True);

   overriding procedure Read
     (Self : in out Other;
      Data : in out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset) is null;

   overriding procedure Write
     (Self : in out Other;
      Data : Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset) is null;

   overriding procedure Close (Self : in out Other) is null;

   overriding procedure Close_Input (Self : in out Other) is null;

   overriding procedure Close_Output (Self : in out Other) is null;

   Fresh : Connections.Connection;
   Unrelated : Other;
   Transport : TCP.Stream'Class renames TCP.Stream'Class (Fresh);
begin
   if Transport.Last_Error.Is_Error
     or else TCP.Last_Error (Streams.Stream'Class (Fresh)).Is_Error
     or else TCP.Last_Error (Unrelated).Is_Error
   then
      raise Program_Error;
   end if;
end Network.Query;
