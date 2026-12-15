------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.UI.Accessibility with SPARK_Mode is

   function Valid_Locale_Char (C : Character) return Boolean is
     (C in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_');

   function Make_Locale (Tag : String) return Locale_Tag is
      Result : Locale_Tag := (Text => [others => ' '], Length => 0);
      N      : Natural;
   begin
      if Tag'Length = 0 then
         return Default_Locale;
      end if;
      N := Natural'Min (Tag'Length, Max_Locale_Len);
      for I in 0 .. N - 1 loop
         if not Valid_Locale_Char (Tag (Tag'First + I)) then
            return Default_Locale;
         end if;
         Result.Text (1 + I) := Tag (Tag'First + I);
      end loop;
      Result.Length := N;
      return Result;
   end Make_Locale;

   procedure Reset
     (S         : out Snapshot;
      Locale    : Locale_Tag := Default_Locale;
      Direction : Text_Direction := Direction_LTR;
      Shielded  : Boolean := False)
   is
   begin
      S :=
        (Nodes             => [others => Empty_Node],
         Count             => 0,
         Arena             => [others => ' '],
         Arena_Used        => 0,
         Locale            => Locale,
         Direction         => Direction,
         Focused_ID        => 0,
         Text_Input_Active => False,
         Active_Input_Hint => Hint_None,
         Caret_Rect        => (0, 0, 0, 0),
         Shielded_Domain   => Shielded,
         Truncated         => False);
   end Reset;

   procedure Append_Text
     (S      : in out Snapshot;
      Text   : String;
      Start  : out Arena_Offset;
      Length : out Arena_Offset)
     with Pre  => Valid (S),
          Post => Valid (S)
                  and then S.Count = S.Count'Old
                  and then S.Nodes = S.Nodes'Old
                  and then S.Arena_Used >= S.Arena_Used'Old
                  and then Start <= S.Arena_Used
                  and then Length <= S.Arena_Used - Start
   is
      Room : constant Arena_Offset := Text_Arena_Size - S.Arena_Used;
      Take : Natural;
   begin
      Start := S.Arena_Used;
      Length := 0;
      if Text'Length = 0 or else Room = 0 then
         if Text'Length > 0 then
            S.Truncated := True;
         end if;
         return;
      end if;
      Take := Natural'Min (Text'Length, Room);
      if Take < Text'Length then
         S.Truncated := True;
      end if;
      for I in 0 .. Take - 1 loop
         pragma Loop_Invariant (Start + I < Text_Arena_Size);
         pragma Loop_Invariant (Valid (S));
         S.Arena (Start + 1 + I) := Text (Text'First + I);
      end loop;
      S.Arena_Used := Start + Take;
      Length := Take;
   end Append_Text;

   procedure Add_Node
     (S           : in out Snapshot;
      ID          : Natural;
      Parent_ID   : Natural;
      Role        : Role_Kind;
      Bounds      : Rect;
      Name        : String;
      Value       : String := "";
      State       : State_Flags := Default_State;
      Shortcut    : CuBit.Keys.Chord := CuBit.Keys.No_Chord;
      Input_Hint  : Text_Input_Hint := Hint_None;
      Has_Numeric : Boolean := False;
      Numeric_Min : Integer := 0;
      Numeric_Val : Integer := 0;
      Numeric_Max : Integer := 0;
      Direction   : Text_Direction := Direction_LTR)
   is
      Must_Redact : constant Boolean :=
        Role = Role_Password_Field
        or else State.Sensitive
        or else (S.Shielded_Domain and then Role = Role_Text_Field);
      Eff_State   : State_Flags := State;
      N_Start, N_Len : Arena_Offset;
      V_Start, V_Len : Arena_Offset := 0;
      Eff_Hint    : Text_Input_Hint := Input_Hint;
   begin
      if S.Count = Max_Nodes then
         S.Truncated := True;
         return;
      end if;
      if Must_Redact then
         Eff_State.Sensitive := True;
         if Role = Role_Password_Field then
            Eff_Hint := Hint_Password;
         end if;
      end if;
      Append_Text (S, Name, N_Start, N_Len);
      if not Must_Redact and then Value'Length > 0 then
         Append_Text (S, Value, V_Start, V_Len);
      end if;
      S.Count := S.Count + 1;
      S.Nodes (S.Count) :=
        (ID           => ID,
         Parent_ID    => Parent_ID,
         Role         => Role,
         Bounds       => Bounds,
         State        => Eff_State,
         Shortcut     => Shortcut,
         Name_Start   => N_Start,
         Name_Length  => N_Len,
         Value_Start  => V_Start,
         Value_Length => V_Len,
         Has_Numeric  => Has_Numeric,
         Numeric_Min  => Numeric_Min,
         Numeric_Val  => Numeric_Val,
         Numeric_Max  => Numeric_Max,
         Input_Hint   => Eff_Hint,
         Direction    => Direction);
      if Eff_State.Focused and then ID /= 0 then
         S.Focused_ID := ID;
      end if;
   end Add_Node;

   procedure Note_Text_Input
     (S          : in out Snapshot;
      Focused_ID : Natural;
      Hint       : Text_Input_Hint;
      Caret      : Rect)
   is
   begin
      S.Focused_ID := Focused_ID;
      S.Active_Input_Hint := Hint;
      S.Text_Input_Active := Hint /= Hint_None;
      S.Caret_Rect := (if Hint /= Hint_None then Caret else (0, 0, 0, 0));
   end Note_Text_Input;

   function Name_Of (S : Snapshot; Index : Node_Index) return String is
      N : Node renames S.Nodes (Index);
   begin
      if N.Name_Length = 0 then
         return "";
      end if;
      return S.Arena (N.Name_Start + 1 .. N.Name_Start + N.Name_Length);
   end Name_Of;

   function Value_Of (S : Snapshot; Index : Node_Index) return String is
      N : Node renames S.Nodes (Index);
   begin
      if N.Role = Role_Password_Field or else N.State.Sensitive or else N.Value_Length = 0 then
         return "";
      end if;
      return S.Arena (N.Value_Start + 1 .. N.Value_Start + N.Value_Length);
   end Value_Of;

   function Find_By_ID (S : Snapshot; ID : Natural) return Node_Count is
   begin
      if ID = 0 then
         return 0;
      end if;
      for I in 1 .. S.Count loop
         if S.Nodes (I).ID = ID then
            return I;
         end if;
      end loop;
      return 0;
   end Find_By_ID;

   procedure Sanitize_For_Export
     (Source   : Snapshot;
      Shielded : Boolean;
      Exported : out Snapshot)
   is
   begin
      Exported := Source;
      Exported.Shielded_Domain := Source.Shielded_Domain or else Shielded;
      for I in 1 .. Exported.Count loop
         pragma Loop_Invariant (Exported.Count = Source.Count);
         pragma Loop_Invariant (Exported.Arena_Used = Source.Arena_Used);
         pragma Loop_Invariant
           (for all J in 1 .. Exported.Count =>
              Exported.Nodes (J).Name_Start <= Exported.Arena_Used
              and then Exported.Nodes (J).Name_Length <= Exported.Arena_Used - Exported.Nodes (J).Name_Start
              and then Exported.Nodes (J).Value_Start <= Exported.Arena_Used
              and then Exported.Nodes (J).Value_Length <= Exported.Arena_Used - Exported.Nodes (J).Value_Start);
         pragma Loop_Invariant
           (for all J in 1 .. I - 1 =>
              (if Exported.Nodes (J).Role = Role_Password_Field
                 or else Exported.Nodes (J).State.Sensitive
                 or else (Shielded and then Exported.Nodes (J).Role = Role_Text_Field)
               then Exported.Nodes (J).Value_Length = 0 and then Exported.Nodes (J).State.Sensitive));
         if Exported.Nodes (I).Role = Role_Password_Field
           or else Exported.Nodes (I).State.Sensitive
           or else (Shielded and then Exported.Nodes (I).Role = Role_Text_Field)
         then
            declare
               VS : constant Arena_Offset := Exported.Nodes (I).Value_Start;
               VL : constant Arena_Offset := Exported.Nodes (I).Value_Length;
            begin
               if VL > 0 then
                  for K in 0 .. VL - 1 loop
                     pragma Loop_Invariant (VS + K < Text_Arena_Size);
                     Exported.Arena (VS + 1 + K) := ' ';
                  end loop;
               end if;
            end;
            Exported.Nodes (I).State.Sensitive := True;
            Exported.Nodes (I).Value_Start := 0;
            Exported.Nodes (I).Value_Length := 0;
         end if;
      end loop;
   end Sanitize_For_Export;

   function Extract_IME_Report (S : Snapshot) return IME_Report is
     ((Active    => S.Text_Input_Active,
       Hint      => S.Active_Input_Hint,
       Caret     => S.Caret_Rect,
       Locale    => S.Locale,
       Direction => S.Direction));
end CuBit.UI.Accessibility;
