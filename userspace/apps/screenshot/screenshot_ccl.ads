------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher and com.cubit-os.screenshot.latest outlet formatter for
--  screenshot.app (APP-010.5).
------------------------------------------------------------------------------
pragma Ada_2022;
with Screenshot_Model;

package Screenshot_CCL is
   Max_Response_Len : constant := 2048;

   type RPC_Result is record
      OK        : Boolean := False;
      Changed   : Boolean := False;
      Body_Text : String (1 .. Max_Response_Len) := [others => ' '];
      Body_Len  : Natural := 0;
   end record;

   procedure Dispatch
     (M      : in out Screenshot_Model.Model_State;
      Op     : String;
      Arg    : String;
      Result : out RPC_Result);

   procedure Format_Latest_Outlet
     (M      : Screenshot_Model.Model_State;
      Buffer : out String;
      Length : out Natural);
end Screenshot_CCL;
