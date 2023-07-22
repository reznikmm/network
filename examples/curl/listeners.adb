with Ada.Wide_Wide_Text_IO;
with Ada.Streams;
with League.String_Vectors;

with Network.Streams;
with Network.Managers;
with League.Strings;

with URL_Fetchers;

package body Listeners is

   ------------
   -- Closed --
   ------------

   overriding procedure Closed
     (Self  : in out Listener;
      Error : League.Strings.Universal_String)
   is
      List : League.String_Vectors.Universal_String_Vector :=
        Self.F.Response_Headers;
   begin
      Self.Done := True;
      Ada.Wide_Wide_Text_IO.Put ("Closed:");

      if not Error.Is_Empty then
         Ada.Wide_Wide_Text_IO.Put (" error1 ");
         Ada.Wide_Wide_Text_IO.Put (Error.To_Wide_Wide_String);
      end if;

      if not Self.F.Error.Is_Empty then
         Ada.Wide_Wide_Text_IO.Put (" error2 ");
         Ada.Wide_Wide_Text_IO.Put (Self.F.Error.To_Wide_Wide_String);
      end if;

      Ada.Wide_Wide_Text_IO.Put (" status");
      Ada.Wide_Wide_Text_IO.Put (Self.F.Status'Wide_Wide_Image);
      Ada.Wide_Wide_Text_IO.New_Line;

      if Self.First then
         Self.First := False;

         declare
            List : League.String_Vectors.Universal_String_Vector :=
              Self.F.Response_Headers;
         begin
            for J in 1 .. List.Length loop
               Ada.Wide_Wide_Text_IO.Put (List.Element (J).To_Wide_Wide_String);
               Ada.Wide_Wide_Text_IO.Put (": ");
               Ada.Wide_Wide_Text_IO.Put_Line
                 (Self.F.Get_Response_Header
                    (List.Element (J)).To_Wide_Wide_String);
            end loop;
         end;
      end if;
   end Closed;

   --------------
   -- Can_Read --
   --------------

   overriding procedure Can_Read (Self : in out Listener) is
      use type Ada.Streams.Stream_Element_Count;
      Data : Ada.Streams.Stream_Element_Array (1 .. 128);
      Last : Ada.Streams.Stream_Element_Count;
   begin
      if Self.First then
         Self.First := False;

         declare
            List : League.String_Vectors.Universal_String_Vector :=
              Self.F.Response_Headers;
         begin
            for J in 1 .. List.Length loop
               Ada.Wide_Wide_Text_IO.Put (List.Element (J).To_Wide_Wide_String);
               Ada.Wide_Wide_Text_IO.Put (": ");
               Ada.Wide_Wide_Text_IO.Put_Line
                 (Self.F.Get_Response_Header
                    (List.Element (J)).To_Wide_Wide_String);
            end loop;
         end;
      end if;

      while not Self.F.Is_Closed loop
         Self.F.Read (Data, Last);
         exit when Last < Data'First;
         Ada.Streams.Stream_IO.Write (Self.Output, Data (1 .. Last));
      end loop;
   end Can_Read;

end Listeners;
