------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher and com.cubit-os.photos.selection outlet formatter for
--  photos.app (APP-010.7).
------------------------------------------------------------------------------
pragma Ada_2022;
with Photos_Model;

package Photos_CCL is
   Max_Response_Len : constant := 2048;

   type RPC_Result is record
      OK        : Boolean := False;
      Changed   : Boolean := False;
      Body_Text : String (1 .. Max_Response_Len) := [others => ' '];
      Body_Len  : Natural := 0;
   end record;

   procedure Dispatch
     (M      : in out Photos_Model.Model_State;
      Op     : String;
      Arg    : String;
      Result : out RPC_Result);

   procedure Format_Selection_Outlet
     (M      : Photos_Model.Model_State;
      Buffer : out String;
      Length : out Natural);
end Photos_CCL;
