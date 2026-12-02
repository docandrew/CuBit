------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Text from elsewhere (UTF-8: a web page's title, a file's name) in the
--  repertoire the bundled UI faces draw: printable ASCII (CuBit.Fonts
--  draws anything above 16#7F# as '?').
--
--  @description
--  Typographic punctuation becomes its ASCII stand-in (dashes '-', curly
--  quotes ' and ", the ellipsis "...", the bullet '*'), the spaces and
--  joiners of Unicode a space or nothing, Latin letters with marks their
--  base letter (e to e, ss for sharp s, AE, OE), and controls a space, so a
--  one-line label stays one line. Anything else, and any byte that is not
--  well-formed UTF-8, shows as '?', one per character, never hiding that
--  something was there. Folding never lengthens the text: every stand-in
--  is at most as long as the UTF-8 it replaces.
--
--  A stop-gap until the UI faces cover more of Unicode (UI-032): then this
--  folds less, and callers stay as they are.
------------------------------------------------------------------------------
package Client_Text_Fold with SPARK_Mode, Pure is
   subtype Printable is Character range ' ' .. '~';

   function Fold (Text : String) return String
     with Post => Fold'Result'Length <= Text'Length
       and then Fold'Result'First = 1
       and then (for all C of Fold'Result => C in Printable);

   LAST_CODE_POINT : constant := 16#10_FFFF#;

   --  The well-formed UTF-8 sequence at Text (Index): its code point and
   --  length. Valid False for a byte that starts none (overlong, surrogate,
   --  past U+10FFFF, truncated): then Length is 1 and Code '?'.
   procedure Decode (Text : String; Index : Positive; Code : out Natural; Length : out Positive; Valid : out Boolean)
     with Pre => Index in Text'Range,
          Post => Length <= 4 and then Length - 1 <= Text'Last - Index and then Code <= LAST_CODE_POINT
            and then (if not Valid then Length = 1);

   --  Printable ASCII (the faces' own) folds to itself.
   function Is_Plain (Text : String) return Boolean is (for all C of Text => C in Printable);
end Client_Text_Fold;
