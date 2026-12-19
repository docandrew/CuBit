------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: AGPL-3.0-only
--
--  @summary
--  CCL RPC dispatcher and `com.cubit-os.signal.messages` outlet builder
--  for signal.app (APP-010.15).
------------------------------------------------------------------------------
pragma Ada_2022;
with Signal_Model;

package Signal_CCL is
   function Messages_Outlet_Payload (M : Signal_Model.App_State) return String;

   procedure Dispatch
     (M        : in out Signal_Model.App_State;
      Request  : String;
      Response : out String;
      Resp_Len : out Natural;
      Changed  : out Boolean);
end Signal_CCL;
