--  SPDX-FileCopyrightText: 2021-2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
-------------------------------------------------------------

package Network.Managers.TCP_V4 is

   procedure Register (Manager : in out Network.Managers.Manager);
   --  Allocate a TCP_V4_Protocol and register it with the manager

private

   type TCP_V4_Protocol (Manager : not null Manager_Access) is
     limited new Protocol with null record;

   overriding function Can_Listen
     (Self    : TCP_V4_Protocol;
      Address : Wide_Wide_String) return Boolean is (False);

   overriding function Can_Connect
     (Self    : TCP_V4_Protocol;
      Address : Wide_Wide_String) return Boolean;

   overriding function Listen
     (Self     : in out TCP_V4_Protocol;
      Address  : Wide_Wide_String;
      Listener : not null Connection_Listener_Access;
      Options  : Wide_Wide_String) return Wide_Wide_String is
        ("TCP_V4_Out does not support listening");

   overriding function Connect
     (Self     : in out TCP_V4_Protocol;
      Address  : Wide_Wide_String;
      Listener : not null Connection_Listener_Access;
      Options  : Wide_Wide_String) return Wide_Wide_String;

end Network.Managers.TCP_V4;
