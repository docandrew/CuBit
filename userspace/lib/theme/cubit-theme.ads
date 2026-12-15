------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Shared system UI theme colors
------------------------------------------------------------------------------
with Interfaces; use Interfaces;

package CuBit.Theme is
   subtype Color is Unsigned_32;

   Desktop : constant Color := 16#0023_303B#;
   Panel   : constant Color := 16#00EC_EFF2#;
   Face    : constant Color := 16#00F5_F7F9#;
   Edge    : constant Color := 16#00CF_D6DD#;
   Shadow  : constant Color := 16#009E_A9B4#;
   Text    : constant Color := 16#0018_2026#;
   Muted   : constant Color := 16#0055_626E#;
   Accent  : constant Color := 16#0022_7488#;
   Good    : constant Color := 16#002B_8A5E#;
   Danger  : constant Color := 16#00C4_453B#;
   White   : constant Color := 16#00FF_FFFF#;
   Black   : constant Color := 16#0000_0000#;
end CuBit.Theme;
