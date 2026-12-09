------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.Scanner; use CCL.Scanner;

package body Boot_State with SPARK_Mode is

   procedure Advance_On_Boot
     (Before      : State_Record;
      After       : out State_Record;
      Selected    : out Unsigned_32;
      Decision    : out Boot_Decision;
      Needs_Write : out Boolean)
   is
   begin
      After := Before;
      if Before.Pending = 0 then
         Selected := Before.Current;
         Decision := Normal_Current;
         Needs_Write := False;
      elsif Before.Tries > 0 then
         Selected := Before.Pending;
         After.Tries := Before.Tries - 1;
         Decision := Trying_Pending;
         Needs_Write := True;
      else
         Selected := Before.Current;
         After.Pending := 0;
         After.Tries := 0;
         After.Rolled_Back_From := Before.Pending;
         Decision := Rolled_Back;
         Needs_Write := True;
      end if;
   end Advance_On_Boot;

   function Confirm_Healthy (Before : State_Record) return State_Record is
   begin
      if Before.Pending > 0 then
         return (Current          => Before.Pending,
                 Pending          => 0,
                 Tries            => 0,
                 Rolled_Back_From => 0);
      else
         return (Current          => Before.Current,
                 Pending          => 0,
                 Tries            => 0,
                 Rolled_Back_From => Before.Rolled_Back_From);
      end if;
   end Confirm_Healthy;

   procedure Parse
     (Source : String;
      State  : out State_Record;
      OK     : out Boolean)
   is
      Pos      : Positive := 1;
      Prev_Pos : Positive;
      First    : Positive;
      Last     : Natural;
      Val      : Unsigned_32;
      Step_OK  : Boolean;
   begin
      State := (Current => 1, Pending => 0, Tries => 0, Rolled_Back_From => 0);
      OK := False;
      if Source'Length = 0 then
         return;
      end if;

      Expect_Char (Source, Pos, '(', Step_OK);
      if not Step_OK then return; end if;

      Read_Atom (Source, Pos, First, Last, Step_OK);
      if not Step_OK or else not Span_Equals (Source, First, Last, "cubit-boot-state") then
         return;
      end if;

      Read_Atom (Source, Pos, First, Last, Step_OK);
      if not Step_OK or else not Span_Equals (Source, First, Last, "v1") then
         return;
      end if;

      loop
         pragma Loop_Invariant (Pos in 1 .. Source'Length + 1);
         Prev_Pos := Pos;
         Skip_Whitespace (Source, Pos);
         if Pos > Source'Length then
            return;
         end if;
         if Source (Pos) = ')' then
            Pos := Pos + 1;
            exit;
         end if;

         Expect_Char (Source, Pos, '(', Step_OK);
         if not Step_OK then return; end if;

         Read_Atom (Source, Pos, First, Last, Step_OK);
         if not Step_OK then return; end if;

         Read_U32 (Source, Pos, Val, Step_OK);
         if not Step_OK then return; end if;

         if Span_Equals (Source, First, Last, "current") then
            State.Current := Val;
         elsif Span_Equals (Source, First, Last, "pending") then
            State.Pending := Val;
         elsif Span_Equals (Source, First, Last, "tries") then
            State.Tries := Val;
         elsif Span_Equals (Source, First, Last, "rolled-back-from") then
            State.Rolled_Back_From := Val;
         else
            return;
         end if;

         Expect_Char (Source, Pos, ')', Step_OK);
         if not Step_OK or else Pos <= Prev_Pos then
            return;
         end if;
      end loop;

      Skip_Whitespace (Source, Pos);
      if Pos <= Source'Length then
         return;
      end if;

      if Valid_State (State) then
         OK := True;
      end if;
   end Parse;

   procedure Append_Str (Buf : in out String; Len : in out Natural; Text : String)
   with Pre  => Buf'First = 1 and then Buf'Length <= Max_State_Bytes
                and then Len <= Buf'Length and then Text'Length <= Buf'Length - Len,
        Post => Len = Len'Old + Text'Length
   is
   begin
      for I in 0 .. Text'Length - 1 loop
         Buf (Len + 1 + I) := Text (Text'First + I);
      end loop;
      Len := Len + Text'Length;
   end Append_Str;

   procedure Append_U32 (Buf : in out String; Len : in out Natural; Value : Unsigned_32)
   with Pre  => Buf'First = 1 and then Buf'Length <= Max_State_Bytes
                and then Len <= Buf'Length and then Buf'Length - Len >= 10,
        Post => Len in Len'Old + 1 .. Len'Old + 10
   is
      Digits_Buf : String (1 .. 10) := [others => '0'];
      Idx        : Positive := 10;
      V          : Unsigned_32 := Value;
   begin
      if V = 0 then
         Buf (Len + 1) := '0';
         Len := Len + 1;
         return;
      end if;

      while V > 0 loop
         pragma Loop_Invariant (Idx in 1 .. 10);
         pragma Loop_Variant (Decreases => V);
         Digits_Buf (Idx) := Character'Val (Character'Pos ('0') + Natural (V mod 10));
         V := V / 10;
         if V > 0 and then Idx > 1 then
            Idx := Idx - 1;
         end if;
      end loop;

      declare
         Count : constant Positive := 10 - Idx + 1;
      begin
         for I in 0 .. Count - 1 loop
            Buf (Len + 1 + I) := Digits_Buf (Idx + I);
         end loop;
         Len := Len + Count;
      end;
   end Append_U32;

   procedure Format
     (State  : State_Record;
      Output : out String;
      Length : out Natural)
   is
   begin
      Output := [others => ' '];
      Length := 0;

      Append_Str (Output, Length, "(cubit-boot-state v1" & ASCII.LF);
      Append_Str (Output, Length, "  (current ");
      Append_U32 (Output, Length, State.Current);
      Append_Str (Output, Length, ")" & ASCII.LF);
      Append_Str (Output, Length, "  (pending ");
      Append_U32 (Output, Length, State.Pending);
      Append_Str (Output, Length, ")" & ASCII.LF);
      Append_Str (Output, Length, "  (tries ");
      Append_U32 (Output, Length, State.Tries);
      Append_Str (Output, Length, ")" & ASCII.LF);
      Append_Str (Output, Length, "  (rolled-back-from ");
      Append_U32 (Output, Length, State.Rolled_Back_From);
      Append_Str (Output, Length, "))" & ASCII.LF);
   end Format;

end Boot_State;
