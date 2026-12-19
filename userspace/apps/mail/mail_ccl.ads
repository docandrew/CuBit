------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher and `com.cubit-os.mail.events` outlet formatter for
--  CuBit Mail & Contacts (mail.app, APP-010.16).
------------------------------------------------------------------------------
pragma Ada_2022;
with Mail_Model;

package Mail_CCL is

   function Events_Outlet_Payload (M : Mail_Model.App_State) return String;

   procedure Dispatch
     (M        : in out Mail_Model.App_State;
      Request  : String;
      Response : out String;
      Resp_Len : out Natural;
      Changed  : out Boolean);

end Mail_CCL;
