------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher and com.cubit-os.audio-mixer.levels outlet formatter for
--  audio-mixer.app (APP-010.9).
------------------------------------------------------------------------------
pragma Ada_2022;
with Mixer_Model;

package Mixer_CCL is
   Max_Response_Len : constant := 2048;

   type RPC_Result is record
      OK        : Boolean := False;
      Changed   : Boolean := False;
      Body_Text : String (1 .. Max_Response_Len) := [others => ' '];
      Body_Len  : Natural := 0;
   end record;

   procedure Dispatch
     (M      : in out Mixer_Model.Model_State;
      Op     : String;
      Arg    : String;
      Result : out RPC_Result);

   procedure Format_Levels_Outlet
     (M      : Mixer_Model.Model_State;
      Buffer : out String;
      Length : out Natural);
end Mixer_CCL;
