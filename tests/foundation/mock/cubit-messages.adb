------------------------------------------------------------------------------
--  CuBit Foundation Hosted Test Fixture: Mock CuBit.Messages Body
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Messages is

   function capCall
     (target : CuBit.Handles.Endpoint; msg : in out Message; Deadline : Unsigned_64)
      return MessageTag
   is
      pragma Unreferenced (target, msg, Deadline);
   begin
      return NULL_TAG;
   end capCall;

end CuBit.Messages;
