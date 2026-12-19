------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher and reminder outlet serializer for calendar.app.
------------------------------------------------------------------------------
pragma Ada_2022;
with Calendar_Model;

package Calendar_CCL is
   Max_Response_Len : constant := 4096;

   type RPC_Result is record
      OK        : Boolean := False;
      Changed   : Boolean := False;
      Body_Text : String (1 .. Max_Response_Len) := [others => ' '];
      Body_Len  : Natural := 0;
   end record;

   procedure Dispatch
     (S      : in out Calendar_Model.Calendar_State;
      Op     : String;
      Arg    : String;
      Result : out RPC_Result);

   procedure Format_Reminders_Outlet
     (S      : Calendar_Model.Calendar_State;
      Buffer : out String;
      Length : out Natural);
end Calendar_CCL;
