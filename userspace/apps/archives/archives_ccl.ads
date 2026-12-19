------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher and progress outlet serializer for Archive Manager
--  (archives.app, APP-010.8).
------------------------------------------------------------------------------
pragma Ada_2022;
with Archives_Model;

package Archives_CCL is
   procedure Dispatch
     (M        : in out Archives_Model.Studio_Archive;
      Request  : String;
      Response : out String;
      Resp_Len : out Natural;
      Changed  : out Boolean);

   function Progress_Payload (M : Archives_Model.Studio_Archive) return String;
end Archives_CCL;
