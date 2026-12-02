------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
package body Client_Text_Fold with SPARK_Mode is
   subtype Code_Point is Natural range 0 .. 16#10_FFFF#;

   UNKNOWN : constant Character := '?';

   --  Latin-1's letters 16#C0# .. 16#FF#: their base letters ('*' where
   --  the stand-in is two letters, and the sign for the two non-letters).
   LATIN_1 : constant String (1 .. 64) :=
     "AAAAAA*CEEEEIIII" & "DNOOOOOxOUUUUY**" & "aaaaaa*ceeeeiiii" & "dnooooo/ouuuuy*y";
   --  Latin Extended-A 16#100# .. 16#17F#: their base letters.
   LATIN_EXTENDED_A : constant String (1 .. 128) :=
     "AaAaAaCcCcCcCcDd" & "DdEeEeEeEeEeGgGg" & "GgGgHhHhIiIiIiIi" & "Ii**JjKkkLlLlLlL" &
     "lLlNnNnNnnNnOoOo" & "Oo**RrRrRrSsSsSs" & "SsTtTtTtUuUuUuUu" & "UuUuWwYyYZzZzZzs";

   --  A table's mark for a letter whose stand-in is two letters.
   TWO_LETTERS : constant Character := '*';

   --  Those two letters.
   function Ligature (Code : Code_Point) return String is
     (case Code is
        when 16#C6# => "AE", when 16#E6# => "ae", when 16#DF# => "ss", when 16#DE# => "Th", when 16#FE# => "th",
        when 16#152# => "OE", when 16#153# => "oe", when 16#132# => "IJ", when 16#133# => "ij",
        when others => [1 => UNKNOWN])
   with Post => Ligature'Result'First = 1 and then Ligature'Result'Length in 1 .. 2
     and then (for all C of Ligature'Result => C in Printable);

   --  The stand-in for one code point, at most Room characters long.
   function Stand_In (Code : Code_Point; Room : Positive) return String
     with Post => Stand_In'Result'Length <= Room
       and then Stand_In'Result'First = 1
       and then (for all C of Stand_In'Result => C in Printable)
   is
      function Fit (S : String) return String is
        (if S'Length <= Room then S else [1 => UNKNOWN])
      with Pre => S'First = 1 and then (for all C of S => C in Printable),
           Post => Fit'Result'Length <= Room and then Fit'Result'First = 1
             and then (for all C of Fit'Result => C in Printable);
   begin
      case Code is
         when 16#20# .. 16#7E# =>
            return [1 => Character'Val (Code)];
         when 16#00# .. 16#1F# | 16#7F# .. 16#9F# =>
            return " ";
         --  Spaces, and the joiners and marks that show nothing.
         when 16#A0# | 16#2000# .. 16#200A# | 16#202F# | 16#205F# | 16#3000# =>
            return " ";
         when 16#AD# | 16#200B# .. 16#200F# | 16#2060# | 16#FEFF# | 16#0300# .. 16#036F# =>
            return "";
         when 16#AB# | 16#BB# | 16#201C# .. 16#201F# | 16#2033# =>
            return """";
         when 16#B7# | 16#2027# =>
            return ".";
         when 16#2010# .. 16#2015# | 16#2212# =>
            return "-";
         when 16#2018# .. 16#201B# | 16#2032# | 16#B4# =>
            return "'";
         when 16#2039# =>
            return "<";
         when 16#203A# =>
            return ">";
         when 16#2022# | 16#2023# | 16#2043# =>
            return "*";
         when 16#2026# =>
            return Fit ("...");
         when 16#2122# =>
            return Fit ("TM");
         when 16#C0# .. 16#FF# =>
            return (if LATIN_1 (Code - 16#C0# + 1) = TWO_LETTERS then Fit (Ligature (Code))
                    else [1 => LATIN_1 (Code - 16#C0# + 1)]);
         when 16#100# .. 16#17F# =>
            return (if LATIN_EXTENDED_A (Code - 16#100# + 1) = TWO_LETTERS then Fit (Ligature (Code))
                    else [1 => LATIN_EXTENDED_A (Code - 16#100# + 1)]);
         when others =>
            return [1 => UNKNOWN];
      end case;
   end Stand_In;

   procedure Decode (Text : String; Index : Positive; Code : out Natural; Length : out Positive; Valid : out Boolean)
   is
      LEAD_2 : constant := 16#C2#;
      LEAD_3 : constant := 16#E0#;
      LEAD_4 : constant := 16#F0#;
      LEAD_END : constant := 16#F4#;
      PAYLOAD_MASK : constant := 16#3F#;
      CONTINUATION_FIRST : constant := 16#80#;
      CONTINUATION_LAST : constant := 16#BF#;
      First : constant Natural := Character'Pos (Text (Index));
      Needed : constant Natural :=
        (if First < 16#80# then 1
         elsif First in LEAD_2 .. LEAD_3 - 1 then 2
         elsif First in LEAD_3 .. LEAD_4 - 1 then 3
         elsif First in LEAD_4 .. LEAD_END then 4
         else 0);
      Value : Natural;
   begin
      Code := Character'Pos ('?');
      Length := 1;
      Valid := Needed = 1;
      if Needed = 1 then
         Code := First;
         return;
      elsif Needed = 0 or else Text'Last - Index < Needed - 1 then
         return;
      end if;
      Value := First mod (2 ** (7 - Needed));
      for K in 1 .. Needed - 1 loop
         pragma Loop_Invariant (Value < 2 ** (6 * K + 1));
         declare
            B : constant Natural := Character'Pos (Text (Index + K));
         begin
            if B not in CONTINUATION_FIRST .. CONTINUATION_LAST then
               return;
            end if;
            Value := Value * 64 + B mod (PAYLOAD_MASK + 1);
         end;
      end loop;
      --  Overlong forms, surrogates and values past the last code point
      --  are not well-formed.
      if (Needed = 3 and then Value < 16#800#) or else (Needed = 4 and then Value < 16#1_0000#)
        or else Value in 16#D800# .. 16#DFFF# or else Value > Code_Point'Last
      then
         return;
      end if;
      Code := Value;
      Length := Needed;
      Valid := True;
   end Decode;

   function Fold (Text : String) return String is
      Result : String (1 .. Text'Length) := [others => ' '];
      Last : Natural := 0;
      Index : Positive := (if Text'Length = 0 then 1 else Text'First);
      Code : Code_Point;
      Length : Positive;
      Unused_Valid : Boolean;
   begin
      if Text'Length = 0 then
         return "";
      end if;
      loop
         pragma Loop_Invariant (Index in Text'Range);
         pragma Loop_Invariant (Last <= Index - Text'First);
         pragma Loop_Invariant (for all K in 1 .. Last => Result (K) in Printable);
         pragma Loop_Variant (Increases => Index);
         Decode (Text, Index, Code, Length, Unused_Valid);
         declare
            S : constant String := Stand_In (Code, Length);
         begin
            Result (Last + 1 .. Last + S'Length) := S;
            Last := Last + S'Length;
         end;
         exit when Text'Last - Index < Length;
         Index := Index + Length;
      end loop;
      return Result (1 .. Last);
   end Fold;
end Client_Text_Fold;
