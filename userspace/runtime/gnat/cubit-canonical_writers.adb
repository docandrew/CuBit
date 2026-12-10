------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  CuBit.Canonical_Writers - implementation
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Canonical_Writers with SPARK_Mode is
   use type Interfaces.Unsigned_64;

   function To_Text (Source : String) return CuBit.Canonical_Readers.Text is
      Result : CuBit.Canonical_Readers.Text := CuBit.Canonical_Readers.Empty_Text;
      Kept   : constant Natural :=
        Natural'Min (Source'Length, CuBit.Canonical_Readers.Maximum_Canonical);
   begin
      Result.Length := Kept;
      for I in 1 .. Kept loop
         Result.Data (I) := Source (Source'First + I - 1);
      end loop;
      return Result;
   end To_Text;

   procedure Put_Char
     (Target : in out String; Length : in out Natural; OK : in out Boolean; C : Character)
   with Pre  => Target'First = 1 and then Length <= Target'Length,
        Post => Length <= Target'Length and then Length >= Length'Old
                and then (if not OK'Old then not OK and then Length = Length'Old);

   procedure Put_Char
     (Target : in out String; Length : in out Natural; OK : in out Boolean; C : Character) is
   begin
      if not OK then
         return;
      elsif Length >= Target'Length then
         OK := False;
         return;
      end if;
      Length := Length + 1;
      Target (Length) := C;
   end Put_Char;

   procedure Put_Literal
     (Target : in out String; Length : in out Natural; OK : in out Boolean; Literal : String)
   is
   begin
      if not OK then
         return;
      elsif Literal'Length > Target'Length - Length then
         OK := False;
         return;
      end if;
      for K in Literal'Range loop
         pragma Loop_Invariant (Length <= Target'Length);
         pragma Loop_Invariant (Length = Length'Loop_Entry + (K - Literal'First));
         Length := Length + 1;
         Target (Length) := Literal (K);
      end loop;
   end Put_Literal;

   procedure Put_Integer
     (Target : in out String; Length : in out Natural; OK : in out Boolean;
      Value  : Interfaces.Integer_64)
   is
      Digits_Buf : String (1 .. 20) := [others => '0'];
      Count      : Natural range 0 .. 20 := 0;
      Mag        : Interfaces.Unsigned_64;
   begin
      if not OK then
         return;
      end if;
      if Value = 0 then
         Put_Char (Target, Length, OK, '0');
         return;
      end if;
      if Value < 0 then
         Put_Char (Target, Length, OK, '-');
         if not OK then
            return;
         end if;
         if Value = Interfaces.Integer_64'First then
            Mag := Interfaces.Unsigned_64 (Interfaces.Integer_64'Last) + 1;
         else
            Mag := Interfaces.Unsigned_64 (-Value);
         end if;
      else
         Mag := Interfaces.Unsigned_64 (Value);
      end if;
      while Mag > 0 and then Count < 20 loop
         pragma Loop_Invariant (Count < 20);
         pragma Loop_Variant (Decreases => Mag);
         Count := Count + 1;
         Digits_Buf (Count) := Character'Val (Character'Pos ('0') + Natural (Mag mod 10));
         Mag := Mag / 10;
      end loop;
      for I in reverse 1 .. Count loop
         Put_Char (Target, Length, OK, Digits_Buf (I));
         exit when not OK;
      end loop;
   end Put_Integer;

   procedure Put_Boolean
     (Target : in out String; Length : in out Natural; OK : in out Boolean;
      Value  : Boolean)
   is
   begin
      if Value then
         Put_Literal (Target, Length, OK, "true");
      else
         Put_Literal (Target, Length, OK, "false");
      end if;
   end Put_Boolean;

   procedure Put_Text
     (Target : in out String; Length : in out Natural; OK : in out Boolean;
      Item   : CuBit.Canonical_Readers.Text)
   is
   begin
      if not OK then
         return;
      end if;
      Put_Char (Target, Length, OK, '"');
      for I in 1 .. Item.Length loop
         exit when not OK;
         declare
            C : constant Character := Item.Data (I);
         begin
            if C = '"' then
               Put_Literal (Target, Length, OK, '\' & '"');
            elsif C = '\' then
               Put_Literal (Target, Length, OK, "\\");
            elsif C = ASCII.LF then
               Put_Literal (Target, Length, OK, "\n");
            elsif C = ASCII.CR then
               Put_Literal (Target, Length, OK, "\r");
            elsif Character'Pos (C) in 32 .. 126 then
               Put_Char (Target, Length, OK, C);
            else
               --  Non-printable bytes cannot appear in canonical ASCII CCL source.
               OK := False;
            end if;
         end;
      end loop;
      Put_Char (Target, Length, OK, '"');
   end Put_Text;

end CuBit.Canonical_Writers;
