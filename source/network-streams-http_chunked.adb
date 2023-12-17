--  SPDX-FileCopyrightText: 2023 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
----------------------------------------------------------------

package body Network.Streams.HTTP_Chunked is

   --------------
   -- Can_Read --
   --------------

   overriding procedure Can_Read (Self : in out HTTP_Chunked_Input_Listener) is
   begin
      Self.Parent.Can_Read := True;

      if Self.Parent.Down.Assigned then
         Self.Parent.Down.Can_Read;
      end if;
   end Can_Read;

   -----------
   -- Close --
   -----------

   overriding procedure Close_Input
     (Self : in out HTTP_Chunked_Input_Stream) is
   begin
      Self.Is_Closed := True;
      Self.Up.Close_Input;
   end Close_Input;

   ------------
   -- Closed --
   ------------

   overriding procedure Input_Closed
     (Self  : in out HTTP_Chunked_Input_Listener;
      Error : League.Strings.Universal_String) is
   begin
      if not Self.Parent.Is_Closed then
         Self.Parent.Is_Closed := True;

         if Self.Parent.Down.Assigned then
            Self.Parent.Down.Input_Closed
              (League.Strings.To_Universal_String
                 ("Stream closed unexpectedly"));
         end if;
      end if;
   end Input_Closed;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
     (Self : in out HTTP_Chunked_Input_Stream'Class;
      Up   : not null Network.Streams.Input_Stream_Access)
   is
      Listener : constant Network.Streams.Input_Listener_Access :=
        Self.Listener'Unchecked_Access;
   begin
      Self.Up := Up;
      Self.Chunk_Size := 0;
      Self.State := Chunk_Size;
      Self.Is_Closed := False;
      Self.Can_Read := False;
      Up.Set_Input_Listener (Listener);
   end Initialize;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Self : in out HTTP_Chunked_Input_Stream;
      Data : out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset)
   is
      use type Ada.Streams.Stream_Element_Count;

      Max_Buffer_Size : constant := 8;

      Map : constant array (Chunk_State) of Ada.Streams.Stream_Element_Count :=
        (Chunk_Size              => 3,
         Chunk_Ext               => 2,
         Chunk_Carriage_Return   => 1,
         Data_Bytes              => 0,
         End_Of_Data             => 5,
         Data_Carriage_Return    => 4,
         Trailer                 => Max_Buffer_Size,
         Trailer_Carriage_Return => Max_Buffer_Size,
         Bad_Stream              => 0,
         End_Of_Stream           => 0);

      First : Ada.Streams.Stream_Element_Count := Data'First;
      --  Index of the first unused element in Data

      Limit : Ada.Streams.Stream_Element_Count;
   begin
      Last := Data'First - 1;

      While_Can_Read :
      while Self.Can_Read and not Self.Is_Closed loop
         while Self.State not in Data_Bytes | Bad_Stream | End_Of_Stream loop
            declare
               Byte   : Ada.Streams.Stream_Element;
               Last   : Ada.Streams.Stream_Element_Offset;
               Size   : constant Ada.Streams.Stream_Element_Count :=
                 Ada.Streams.Stream_Element_Count'Min
                   (Max_Buffer_Size, Data'Length + Map (Self.State));

               Buffer : Ada.Streams.Stream_Element_Array (1 .. Size);
            begin
               Self.Up.Read (Buffer, Last);
               Self.Can_Read := Last >= Buffer'First;

               exit While_Can_Read when not Self.Can_Read;

               for J in Buffer'First .. Last loop
                  Byte := Buffer (J);

                  case Self.State is
                     when Chunk_Size =>
                        case Byte is
                           when Character'Pos ('0') .. Character'Pos ('9') =>

                              Self.Chunk_Size := Self.Chunk_Size * 16 +
                                Ada.Streams.Stream_Element_Offset (Byte) -
                                Character'Pos ('0');
                           when Character'Pos ('A') .. Character'Pos ('F') =>

                              Self.Chunk_Size := Self.Chunk_Size * 16 +
                                Ada.Streams.Stream_Element_Offset (Byte) -
                                Character'Pos ('A') + 10;
                           when Character'Pos ('a') .. Character'Pos ('f') =>

                              Self.Chunk_Size := Self.Chunk_Size * 16 +
                                Ada.Streams.Stream_Element_Offset (Byte) -
                                Character'Pos ('a') + 10;
                           when 16#0D# =>

                              Self.State := Chunk_Carriage_Return;
                           when Character'Pos (';') =>

                              Self.State := Chunk_Ext;
                           when others =>

                              Self.State := Bad_Stream;
                        end case;

                     when Chunk_Carriage_Return =>
                        case Byte is
                           when 16#0A# =>

                              if Self.Chunk_Size = 0 then

                                 Self.State := Trailer;
                              else

                                 Self.State := Data_Bytes;

                                 for K in J + 1 .. Last loop
                                    Data (First) := Buffer (K);
                                    First := First + 1;
                                    Self.Chunk_Size := Self.Chunk_Size - 1;
                                    exit when Self.Chunk_Size = 0;
                                 end loop;

                                 if Self.Chunk_Size = 0 then
                                    Self.State := End_Of_Data;
                                 end if;

                              end if;
                           when others =>

                              Self.State := Bad_Stream;
                        end case;

                     when Chunk_Ext =>
                        case Byte is
                           when 16#0D# =>

                              Self.State := Chunk_Carriage_Return;
                           when others =>

                              null;
                        end case;

                     when Trailer =>
                        case Byte is
                           when 16#0D# =>

                              Self.State := Trailer_Carriage_Return;
                           when others =>
                              null;
                        end case;

                     when Trailer_Carriage_Return =>
                        case Byte is
                           when 16#0A# =>

                              Self.State := End_Of_Stream;
                           when others =>

                              Self.State := Bad_Stream;
                        end case;

                     when End_Of_Data =>
                        case Byte is
                           when 16#0D# =>

                              Self.State := Data_Carriage_Return;
                           when others =>

                              Self.State := Bad_Stream;
                        end case;


                     when Data_Carriage_Return =>
                        case Byte is
                           when 16#0A# =>

                              Self.State := Chunk_Size;
                           when others =>

                              Self.State := Bad_Stream;
                        end case;

                     when Data_Bytes | Bad_Stream | End_Of_Stream =>
                        exit;
                  end case;
               end loop;
            end;
         end loop;

         case Self.State is
            when Data_Bytes =>
               Limit := Ada.Streams.Stream_Element_Count'Min
                 (Data'Last - First + 1, Self.Chunk_Size);

               Self.Up.Read (Data (First .. First + Limit - 1), Last);

               Self.Can_Read := Last >= First;

               Self.Chunk_Size := Self.Chunk_Size - (Last - First + 1);
               First := Last + 1;

               if Self.Chunk_Size = 0 then
                  Self.State := End_Of_Data;
               end if;

               exit While_Can_Read when not Self.Can_Read
                 or First > Data'Last
                 or Self.State /= Data_Bytes;

            when End_Of_Stream =>
               Self.Is_Closed := True;
               Self.Down.Input_Closed (League.Strings.Empty_Universal_String);

            when Bad_Stream =>
               Self.Is_Closed := True;
               Self.Down.Input_Closed
                 (League.Strings.To_Universal_String ("Bad stream format"));

            when others =>
               raise Program_Error;
         end case;
      end loop While_Can_Read;
   end Read;

   ------------------------
   -- Set_Input_Listener --
   ------------------------

   overriding procedure Set_Input_Listener
     (Self     : in out HTTP_Chunked_Input_Stream;
      Listener : Network.Streams.Input_Listener_Access) is
   begin
      Self.Down := Listener;

      if Self.Is_Closed then
         Self.Down.Input_Closed (League.Strings.Empty_Universal_String);
      elsif Self.Can_Read then
         Self.Down.Can_Read;
      end if;
   end Set_Input_Listener;

end Network.Streams.HTTP_Chunked;
