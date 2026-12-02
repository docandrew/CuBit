------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
with Client_Text_Fold;

package body Client_Text_Encoding with SPARK_Mode is
   function Byte_Of (Code : Natural) return Natural is
     (case Code is
        --  Printable ASCII and Latin-1 are themselves, but the soft
        --  hyphen, which is drawn as nothing (Client_Text_Fold).
        when 16#20# .. 16#7E# | 16#A0# .. 16#AC# | 16#AE# .. 16#FF# => Code,
        --  Windows-1252's 16#80# .. 16#9F#.
        when 16#20AC# => 16#80#, when 16#201A# => 16#82#, when 16#0192# => 16#83#, when 16#201E# => 16#84#,
        when 16#2026# => 16#85#, when 16#2020# => 16#86#, when 16#2021# => 16#87#, when 16#02C6# => 16#88#,
        when 16#2030# => 16#89#, when 16#0160# => 16#8A#, when 16#2039# => 16#8B#, when 16#0152# => 16#8C#,
        when 16#017D# => 16#8E#, when 16#2018# => 16#91#, when 16#2019# => 16#92#, when 16#201C# => 16#93#,
        when 16#201D# => 16#94#, when 16#2022# => 16#95#, when 16#2013# => 16#96#, when 16#2014# => 16#97#,
        when 16#02DC# => 16#98#, when 16#2122# => 16#99#, when 16#0161# => 16#9A#, when 16#203A# => 16#9B#,
        when 16#0153# => 16#9C#, when 16#017E# => 16#9E#, when 16#0178# => 16#9F#,
        when others => 0);


   function Is_UTF_8 (Text : String) return Boolean is
      Index : Positive;
      Unused_Code : Natural;
      Length : Positive;
      Valid : Boolean;
   begin
      if Text'Length = 0 then
         return True;
      end if;
      Index := Text'First;
      loop
         pragma Loop_Invariant (Index in Text'Range);
         pragma Loop_Variant (Increases => Index);
         Client_Text_Fold.Decode (Text, Index, Unused_Code, Length, Valid);
         if not Valid then
            return False;
         end if;
         exit when Text'Last - Index < Length;
         Index := Index + Length;
      end loop;
      return True;
   end Is_UTF_8;

   --  One character's face text: its byte, or its fold.
   function Face_Of (Text : String; Valid : Boolean; Code : Natural) return String is
     (if Valid and then Byte_Of (Code) /= 0 and then Text'Length >= 1
      then [1 => Character'Val (Byte_Of (Code))]
      else Client_Text_Fold.Fold (Text))
     with Post => Face_Of'Result'Length <= Text'Length and then Face_Of'Result'First = 1;

   function To_Face (Text : String) return String is
      Result : String (1 .. Text'Length) := [others => ' '];
      Last : Natural := 0;
      Index : Positive;
      Code : Natural;
      Length : Positive;
      Valid : Boolean;
   begin
      if Text'Length = 0 then
         return "";
      end if;
      Index := Text'First;
      loop
         pragma Loop_Invariant (Index in Text'Range);
         pragma Loop_Invariant (Last <= Index - Text'First);
         pragma Loop_Variant (Increases => Index);
         Client_Text_Fold.Decode (Text, Index, Code, Length, Valid);
         declare
            Shown : constant String := Face_Of (Text (Index .. Index + (Length - 1)), Valid, Code);
         begin
            Result (Last + 1 .. Last + Shown'Length) := Shown;
            Last := Last + Shown'Length;
         end;
         exit when Text'Last - Index < Length;
         Index := Index + Length;
      end loop;
      return Result (1 .. Last);
   end To_Face;

   function Face_Text (Text : String) return String is
     (if Converts (Text) then To_Face (Text) else Text);

   function Face_Count (Text : String; Count : Natural) return Natural is
     (if Count = 0 or else not Converts (Text) then Count
      else To_Face (Text (Text'First .. Text'First + (Count - 1)))'Length);

   function Source_Count (Text : String; Count : Natural) return Natural is
      Index : Positive;
      Shown : Natural := 0;
      Code : Natural;
      Length : Positive;
      Valid : Boolean;
   begin
      if not Converts (Text) then
         return Natural'Min (Count, Text'Length);
      elsif Text'Length = 0 then
         return 0;
      end if;
      Index := Text'First;
      loop
         pragma Loop_Invariant (Index in Text'Range);
         pragma Loop_Invariant (Shown <= Count and then Shown <= Index - Text'First);
         pragma Loop_Variant (Increases => Index);
         Client_Text_Fold.Decode (Text, Index, Code, Length, Valid);
         declare
            Width : constant Natural := Face_Of (Text (Index .. Index + (Length - 1)), Valid, Code)'Length;
         begin
            if Width > Count - Shown then
               return Index - Text'First;
            end if;
            Shown := Shown + Width;
         end;
         exit when Text'Last - Index < Length;
         Index := Index + Length;
      end loop;
      return Text'Length;
   end Source_Count;
   function Source_Start (Text : String; Count : Natural) return Natural is
      Index : Positive;
      Shown : Natural := 0;
      Code : Natural;
      Length : Positive;
      Valid : Boolean;
   begin
      if not Converts (Text) then
         return Natural'Min (Count, Text'Length);
      elsif Text'Length = 0 or else Count = 0 then
         return 0;
      end if;
      Index := Text'First;
      loop
         pragma Loop_Invariant (Index in Text'Range);
         pragma Loop_Invariant (Shown < Count and then Shown <= Index - Text'First);
         pragma Loop_Variant (Increases => Index);
         Client_Text_Fold.Decode (Text, Index, Code, Length, Valid);
         declare
            Width : constant Natural := Face_Of (Text (Index .. Index + (Length - 1)), Valid, Code)'Length;
         begin
            if Width >= Count - Shown then
               return (Index - Text'First) + Length;
            end if;
            Shown := Shown + Width;
         end;
         exit when Text'Last - Index < Length;
         Index := Index + Length;
      end loop;
      return Text'Length;
   end Source_Start;

   function Whole_Characters (Text : String; Count : Natural) return Natural is
      Kept : Natural := Natural'Min (Count, Text'Length);
   begin
      --  A cut before a continuation byte splits its character: move back
      --  to the character's start (at most three bytes; past that the
      --  bytes are not UTF-8 and any cut is as good).
      for Step in 1 .. 3 loop
         pragma Loop_Invariant (Kept <= Natural'Min (Count, Text'Length));
         exit when Kept = 0 or else Kept = Text'Length or else not Is_Continuation (Text (Text'First + Kept));
         Kept := Kept - 1;
      end loop;
      return Kept;
   end Whole_Characters;

   function Character_Last (Text : String; Index : Positive) return Positive is
      Unused_Code : Natural;
      Length : Positive;
      Unused_Valid : Boolean;
   begin
      Client_Text_Fold.Decode (Text, Index, Unused_Code, Length, Unused_Valid);
      return Index + (Length - 1);
   end Character_Last;
end Client_Text_Encoding;
