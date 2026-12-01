------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  This process's channel wakes (IPC-010 option B): the one place they are
--  noted, so no reader drops another's.
--
--  @description
--  A channel peer signals this thread's bound notification (not a specific
--  channel): a wake names no channel, so every channel looks at its ring
--  after one (the look is shared memory, no system call). An activity wait
--  that returns for the wake word notes it (Note_Wake, CuBit.Messages);
--  every receive loop that gets the wake notice instead (Channel_Wake_ABI's
--  label) passes it here (Note_Notice; CuBit.Process_Events does). A
--  channel registers (Watch) and asks whether to look (Take): always, so a
--  wake this process's own loop took without noting it is never missed.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Channel_Bells is

   --  A received event: Is_Notice when it was the wake notice (noted).
   type Words is array (0 .. 3) of Unsigned_64;
   procedure Note_Notice (Label : Unsigned_32; Length : Unsigned_8; W : Words;
                          Is_Notice : out Boolean);

   --  An activity wait returned for the wake word.
   procedure Note_Wake;

   --  Whether a wake was noted since Clear_Noted.
   function Noted return Boolean;
   procedure Clear_Noted;

end CuBit.Channel_Bells;
