--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

procedure Network.Connections.Queue_End
  (Self  : in out Connection;
   Input : Boolean;
   Cause : Network.Errors.Optional_Error) is
begin
   --  Suppress initial readiness to make the two deliveries consecutive.
   Self.Data :=
     (Self.Data
      with delta
        Pending        =>
          (Self.Data.Pending
           with delta
             Can_Read      => False,
             Can_Write     => False,
             Input_Closed  => Input,
             Output_Closed => not Input),
        Input_End_Due  => Input or Self.Data.Input_End_Due,
        Output_End_Due => not Input or Self.Data.Output_End_Due,
        Input_End      => (if Input then Cause else Self.Data.Input_End),
        Output_End     => (if Input then Self.Data.Output_End else Cause));
end Network.Connections.Queue_End;
