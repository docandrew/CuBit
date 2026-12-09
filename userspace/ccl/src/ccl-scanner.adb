------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  Pure, zero-heap, SPARK-proved S-expression / CCL scanner over plain String.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package body CCL.Scanner with
   SPARK_Mode => On
is

   function Next_Token_Pos (Source : String; Pos : Positive) return Positive is
      Cursor  : Positive := Pos;
      Comment : Boolean  := False;
   begin
      while Cursor <= Source'Last loop
         pragma Loop_Variant (Increases => Cursor);
         pragma Loop_Invariant (Cursor in Pos .. Source'Last);
         if Comment then
            if Source (Cursor) = ASCII.LF then
               Comment := False;
            end if;
         elsif Source (Cursor) = '#' then
            Comment := True;
         elsif not Is_Space (Source (Cursor)) then
            exit;
         end if;
         Cursor := Cursor + 1;
      end loop;
      return Cursor;
   end Next_Token_Pos;

   procedure Skip_Whitespace (Source : String; Pos : in out Positive) is
   begin
      Pos := Next_Token_Pos (Source, Pos);
   end Skip_Whitespace;

   procedure Expect_Char
     (Source : String;
      Pos    : in out Positive;
      Ch     : Character;
      OK     : out Boolean)
   is
   begin
      Skip_Whitespace (Source, Pos);
      if Pos <= Source'Last and then Source (Pos) = Ch then
         Pos := Pos + 1;
         OK  := True;
      else
         OK := False;
      end if;
   end Expect_Char;

   procedure Read_Symbol_Span
     (Source : String;
      Pos    : in out Positive;
      First  : out Positive;
      Last   : out Natural;
      OK     : out Boolean)
   is
   begin
      Skip_Whitespace (Source, Pos);
      First := 1;
      Last  := 0;
      OK    := False;
      if Pos > Source'Last
        or else Is_Space (Source (Pos))
        or else Source (Pos) in '(' | ')' | '#'
      then
         return;
      end if;
      First := Pos;
      while Pos <= Source'Last
        and then not Is_Space (Source (Pos))
        and then Source (Pos) not in '(' | ')' | '#'
      loop
         pragma Loop_Variant (Increases => Pos);
         pragma Loop_Invariant (Pos in First .. Source'Last);
         Pos := Pos + 1;
      end loop;
      Last := Pos - 1;
      OK   := True;
   end Read_Symbol_Span;

   procedure Read_Atom
     (Source : String;
      Pos    : in out Positive;
      First  : out Positive;
      Last   : out Natural;
      OK     : out Boolean)
   is
   begin
      Skip_Whitespace (Source, Pos);
      First := 1;
      Last  := 0;
      OK    := False;
      if Pos > Source'Last or else not Is_Atom_Char (Source (Pos)) then
         return;
      end if;
      First := Pos;
      while Pos <= Source'Last and then Is_Atom_Char (Source (Pos)) loop
         pragma Loop_Variant (Increases => Pos);
         pragma Loop_Invariant (Pos in First .. Source'Last);
         Pos := Pos + 1;
      end loop;
      Last := Pos - 1;
      OK   := True;
   end Read_Atom;

   function Span_Equals
     (Source : String;
      First  : Positive;
      Last   : Natural;
      Target : String) return Boolean
   is
   begin
      if Last - First + 1 /= Target'Length then
         return False;
      end if;
      for I in 0 .. Target'Length - 1 loop
         if Source (First + I) /= Target (Target'First + I) then
            return False;
         end if;
      end loop;
      return True;
   end Span_Equals;

   procedure Read_U64
     (Source : String;
      Pos    : in out Positive;
      Value  : out Unsigned_64;
      OK     : out Boolean)
   is
      First   : Positive;
      Last    : Natural;
      Acc     : Unsigned_64 := 0;
      Digit   : Unsigned_64;
      Atom_OK : Boolean;
   begin
      Value := 0;
      OK    := False;
      Read_Atom (Source, Pos, First, Last, Atom_OK);
      if not Atom_OK then
         return;
      end if;
      for I in First .. Last loop
         if Source (I) not in '0' .. '9' then
            return;
         end if;
         Digit := Unsigned_64 (Character'Pos (Source (I)) - Character'Pos ('0'));
         if Acc > (Unsigned_64'Last - Digit) / 10 then
            return;
         end if;
         Acc := Acc * 10 + Digit;
      end loop;
      Value := Acc;
      OK    := True;
   end Read_U64;

   procedure Read_U32
     (Source : String;
      Pos    : in out Positive;
      Value  : out Unsigned_32;
      OK     : out Boolean)
   is
      Wide : Unsigned_64;
      Good : Boolean;
   begin
      Value := 0;
      OK    := False;
      Read_U64 (Source, Pos, Wide, Good);
      if Good and then Wide <= Unsigned_64 (Unsigned_32'Last) then
         Value := Unsigned_32 (Wide);
         OK    := True;
      end if;
   end Read_U32;

   procedure Read_Bool
     (Source : String;
      Pos    : in out Positive;
      Value  : out Boolean;
      OK     : out Boolean)
   is
      First   : Positive;
      Last    : Natural;
      Atom_OK : Boolean;
   begin
      Value := False;
      OK    := False;
      Read_Atom (Source, Pos, First, Last, Atom_OK);
      if not Atom_OK then
         return;
      end if;
      if Span_Equals (Source, First, Last, "true") then
         Value := True;
         OK    := True;
      elsif Span_Equals (Source, First, Last, "false") then
         Value := False;
         OK    := True;
      end if;
   end Read_Bool;

   procedure Scan_Expression
     (Source      : String;
      Pos         : in out Positive;
      Max_Nesting : Positive;
      First       : out Positive;
      Last        : out Natural;
      Too_Deep    : out Boolean;
      Found       : out Boolean)
   is
      Depth   : Natural := 0;
      Quoted  : Boolean := False;
      Escaped : Boolean := False;
      Comment : Boolean := False;
      C       : Character;
   begin
      Skip_Whitespace (Source, Pos);
      First    := 1;
      Last     := 0;
      Too_Deep := False;
      Found    := False;
      if Pos > Source'Last then
         return;
      end if;
      First := Pos;
      while Pos <= Source'Last and then not Too_Deep loop
         pragma Loop_Variant (Increases => Pos);
         pragma Loop_Invariant (Pos in First .. Source'Last and then Depth <= Max_Nesting);
         C := Source (Pos);
         if Comment then
            if C = ASCII.LF then
               Comment := False;
            end if;
         elsif Quoted then
            if Escaped then
               Escaped := False;
            elsif C = '\' then
               Escaped := True;
            elsif C = '"' then
               Quoted := False;
            end if;
         elsif Depth = 0 and then (C = ')' or else Is_Space (C) or else C = '#') then
            exit;
         elsif C = '#' then
            Comment := True;
         elsif C = '"' then
            Quoted := True;
         elsif C = '(' then
            if Depth = Max_Nesting then
               Too_Deep := True;
            else
               Depth := Depth + 1;
            end if;
         elsif C = ')' then
            Depth := Depth - 1;
         end if;
         Pos := Pos + 1;
      end loop;
      if Too_Deep or else Pos = First then
         First := 1;
         Last  := 0;
         return;
      end if;
      Last  := Pos - 1;
      Found := True;
   end Scan_Expression;

end CCL.Scanner;
