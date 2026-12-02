------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Standard producer-owned CuBit.Request_Channels instance for persistent
--  zero-copy block rings.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Block_Ring_Layout;
with CuBit.Request_Channels;

package CuBit.Block_Ring_Channel is new CuBit.Request_Channels
  (Request         => CuBit.Block_Ring_Layout.Submission_Request,
   Result          => CuBit.Block_Ring_Layout.Completion_Result,
   Request_Bits    => CuBit.Block_Ring_Layout.Slot_Bits,
   Completion_Bits => CuBit.Block_Ring_Layout.Slot_Bits);
