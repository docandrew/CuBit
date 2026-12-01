------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Lightweight Ada helper for spawning threads within the current process.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Threads is

   type Entry_Procedure is access procedure (Argument : Unsigned_64);

   --  Spawn a thread that runs Entry_Point (Argument) on its own stack and
   --  thread area, then exits cleanly when Entry_Point returns.
   procedure Start
     (Entry_Point : not null Entry_Procedure;
      Argument    : Unsigned_64 := 0;
      Started     : out Boolean);

end CuBit.Threads;
