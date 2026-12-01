------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Interim notification doorbell notice (deleted with the mailbox in E7b).
--
--  @description
--  Until E7b replaces the mailbox receive with ReplyRecv (155), a bound
--  notification signalled with no waiter raises one coalesced Wake_Label
--  notice (sender NO_PROCESS, Notice_Words word(s), word 0 Wake_Word_Notice).
--  The notice names no channel: the process looks at its channels and bound
--  notifications.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Channel_Wake_ABI with Pure, SPARK_Mode is

   Wake_Label       : constant := 16#010F#;
   Notice_Words     : constant := 1;
   Wake_Word_Notice : constant Unsigned_64 := 0;
   --  The most words a wake notice carries (receivers check lengths with it).
   Wakes_Per_Event  : constant := 4;
   pragma Compile_Time_Error (Notice_Words > Wakes_Per_Event,
                              "a wake notice fits a receiver's bound");

end Channel_Wake_ABI;
