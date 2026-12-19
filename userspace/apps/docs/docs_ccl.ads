------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher and com.cubit-os.docs.reading outlet serializer for
--  Document & PDF Viewer (docs.app, APP-010.13).
------------------------------------------------------------------------------
pragma Ada_2022;
with Docs_Model;

package Docs_CCL is
   procedure Dispatch
     (M        : in out Docs_Model.Reader_State;
      Request  : String;
      Response : out String;
      Resp_Len : out Natural;
      Changed  : out Boolean);

   function Reading_Payload (M : Docs_Model.Reader_State) return String;
end Docs_CCL;
