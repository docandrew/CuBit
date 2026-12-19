------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher and `com.cubit-os.feeds.updates` outlet builder for
--  CuBit Daily Brief & Feeds (feeds.app, APP-010.17).
------------------------------------------------------------------------------
pragma Ada_2022;
with Feeds_Model;

package Feeds_CCL is

   function Updates_Outlet_Payload (M : Feeds_Model.App_State) return String;

   procedure Dispatch
     (M        : in out Feeds_Model.App_State;
      Request  : String;
      Response : out String;
      Resp_Len : out Natural;
      Changed  : out Boolean);

end Feeds_CCL;
