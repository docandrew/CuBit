------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  The UI faces' encoding and the toolkit's text: what the toolkit draws
--  is UTF-8, what the faces draw is one byte per character (printable
--  ASCII and, above it, Windows-1252: the Latin-1 letters, curly quotes,
--  dashes, the ellipsis, the euro sign; CuBit.Fonts). To_Face turns the
--  one into the other.
--
--  @description
--  A character the faces have becomes its byte; one they lack is folded as
--  Client_Text_Fold folds (Latin Extended-A letters to their base letter, the
--  spaces and joiners of Unicode to a space or nothing, anything else to one
--  '?'), so nothing that was there is hidden and the text never grows.
--
--  Face_Text decides for the toolkit's drawing and measuring entry points:
--  well-formed UTF-8 is converted (controls become spaces), unless it is
--  printable ASCII already; bytes that are not UTF-8 (text already in the
--  faces' encoding, as a reading face's Bible text is) are drawn as they
--  are.
--
--  Code points beyond the faces' one byte (Latin Extended, Greek,
--  Cyrillic, CJK, RTL scripts) need glyph caches keyed by code point;
--  until then they fold (the plan: docs/ladybird-frontend.md, "UI text").
------------------------------------------------------------------------------
package Client_Text_Encoding with SPARK_Mode, Pure is
   --  Windows-1252's byte for a code point, or 0 when it has none (and for
   --  the controls).
   function Byte_Of (Code : Natural) return Natural
     with Post => Byte_Of'Result = 0 or else Byte_Of'Result in 16#20# .. 16#FF#;

   --  Well-formed UTF-8 throughout (no overlong forms, surrogates or values
   --  past U+10FFFF).
   function Is_UTF_8 (Text : String) return Boolean;
   --  Printable ASCII: the faces' own, drawn as it is.
   function Is_Plain (Text : String) return Boolean is (for all C of Text => C in ' ' .. '~');

   --  UTF-8 in the faces' encoding.
   function To_Face (Text : String) return String
     with Post => To_Face'Result'Length <= Text'Length and then To_Face'Result'First = 1;

   --  Face_Text converts Text (see above).
   function Converts (Text : String) return Boolean is (not Is_Plain (Text) and then Is_UTF_8 (Text));

   --  What the toolkit draws for Text.
   function Face_Text (Text : String) return String
     with Post => Face_Text'Result'Length <= Text'Length;

   --  Positions between the two: what Face_Text makes of Text's first
   --  Count bytes is Face_Count of it long, and the longest prefix of Text
   --  ending on a character whose face text is at most Count long is
   --  Source_Count bytes (a caret, a click, a cut for the ellipsis).
   function Face_Count (Text : String; Count : Natural) return Natural
     with Pre => Count <= Text'Length, Post => Face_Count'Result <= Count;
   function Source_Count (Text : String; Count : Natural) return Natural
     with Post => Source_Count'Result <= Text'Length;
   --  The shortest prefix of Text ending on a character whose face text is
   --  at least Count long, in bytes (where a suffix of the face text at
   --  most Face_Text'Length - Count long starts: a path's kept end).
   function Source_Start (Text : String; Count : Natural) return Natural
     with Post => Source_Start'Result <= Text'Length;

   --  UTF-8 by bytes: a byte inside a character, not its first.
   function Is_Continuation (Byte : Character) return Boolean is (Character'Pos (Byte) in 16#80# .. 16#BF#);
   --  The longest prefix of Text at most Count bytes long that does not
   --  split a character (a cut that keeps the text well-formed).
   function Whole_Characters (Text : String; Count : Natural) return Natural
     with Post => Whole_Characters'Result <= Natural'Min (Count, Text'Length);
   --  The last byte of the character that starts at Index.
   function Character_Last (Text : String; Index : Positive) return Positive
     with Pre => Index in Text'Range,
          Post => Character_Last'Result in Index .. Text'Last;
end Client_Text_Encoding;
