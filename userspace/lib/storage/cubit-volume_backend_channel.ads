------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Producer-owned CuBit.Request_Channels instance for persistent zero-syscall
--  VFS <-> volume-backend communication (Volume_Backend_Ring v2).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Request_Channels;
with CuBit.Volume_Backend_Protocol;

package CuBit.Volume_Backend_Channel is new CuBit.Request_Channels
  (Request         => CuBit.Volume_Backend_Protocol.Ring_Request,
   Result          => CuBit.Volume_Backend_Protocol.Ring_Result,
   Request_Bits    => CuBit.Volume_Backend_Protocol.Ring_Slot_Bits,
   Completion_Bits => CuBit.Volume_Backend_Protocol.Ring_Slot_Bits);
