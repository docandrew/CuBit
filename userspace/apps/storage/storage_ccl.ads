------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher and com.cubit-os.storage.usage outlet serializer for
--  Storage, Snapshots & Storehouse Manager (storage.app, APP-010.12).
------------------------------------------------------------------------------
pragma Ada_2022;
with Storage_Model;

package Storage_CCL is
   procedure Dispatch
     (M        : in out Storage_Model.Storage_State;
      Request  : String;
      Response : out String;
      Resp_Len : out Natural;
      Changed  : out Boolean);

   function Usage_Payload (M : Storage_Model.Storage_State) return String;
end Storage_CCL;
