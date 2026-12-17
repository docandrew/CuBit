------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

private package CuBit.Debug_Stub.Capture is

   type Register_Capture is record
      RIP, RSP, RBP, RBX, R12, R13, R14, R15 : Unsigned_64 := 0;
   end record;

   function Entry_Stack_Offset return Unsigned_64 with Inline;

   procedure Capture_Registers (Regs : out Register_Capture) with Inline;
   pragma Inline_Always (Capture_Registers);

end CuBit.Debug_Stub.Capture;
