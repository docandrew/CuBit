-------------------------------------------------------------------------------
--  CuBit Models Library — SPARK-Proved Constrained Grammar & CaMeL Tool Guard
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Models.Grammar with
   SPARK_Mode => On
is
   Prefix_Tool : constant String (1 .. 9) := "{""tool"":""";
   Mid_Arg     : constant String (1 .. 8) := ",""arg"":""";

   function Bit_For (Idx : Choice_Index) return Unsigned_8 is
     (Shift_Left (Unsigned_8 (1), Idx - 1));

   function All_Mask (Count : Choice_Count) return Unsigned_8 is
      M : Unsigned_8 := 0;
   begin
      for I in 1 .. Count loop
         M := M or Bit_For (I);
      end loop;
      return M;
   end All_Mask;

   procedure Add_Choice
     (G      : in out Enum_Grammar;
      Choice : String;
      Ok     : out Boolean)
   is
   begin
      Ok := False;
      if G.Count = Max_Choices
        or else Choice'Length = 0
        or else Choice'Length > Max_Choice_Len
      then
         return;
      end if;
      for C of Choice loop
         if C not in '!' .. '~' or else C in '"' | '\' | '<' | '>' | '{' | '}' then
            return;
         end if;
      end loop;
      G.Count := G.Count + 1;
      G.Choices (G.Count).Data := [others => ' '];
      G.Choices (G.Count).Len  := Choice'Length;
      for I in 0 .. Choice'Length - 1 loop
         G.Choices (G.Count).Data (1 + I) := Choice (Choice'First + I);
      end loop;
      Ok := True;
   end Add_Choice;

   function Initial_Enum_State (G : Enum_Grammar) return Enum_State is
     ((Pos  => 0,
       Mask => All_Mask (G.Count),
       Dead => (G.Count = 0)));

   procedure Advance_Enum_Char
     (G     : Enum_Grammar;
      State : in out Enum_State;
      Ch    : Character)
   is
      Next_Mask : Unsigned_8 := 0;
   begin
      if State.Dead or else State.Mask = 0 or else State.Pos = Max_Choice_Len then
         State.Dead := True;
         State.Mask := 0;
         return;
      end if;

      for I in 1 .. G.Count loop
         if (State.Mask and Bit_For (I)) /= 0 then
            if State.Pos < G.Choices (I).Len
              and then G.Choices (I).Data (State.Pos + 1) = Ch
            then
               Next_Mask := Next_Mask or Bit_For (I);
            end if;
         end if;
      end loop;

      if Next_Mask = 0 then
         State.Dead := True;
         State.Mask := 0;
      else
         State.Pos  := State.Pos + 1;
         State.Mask := Next_Mask;
      end if;
   end Advance_Enum_Char;

   procedure Advance_Enum_Piece
     (G     : Enum_Grammar;
      State : in out Enum_State;
      Piece : String)
   is
   begin
      for I in Piece'Range loop
         Advance_Enum_Char (G, State, Piece (I));
         exit when State.Dead;
      end loop;
   end Advance_Enum_Piece;

   function Enum_Match_Index (G : Enum_Grammar; State : Enum_State) return Choice_Count is
   begin
      if State.Dead or else State.Mask = 0 then
         return 0;
      end if;
      for I in 1 .. G.Count loop
         if (State.Mask and Bit_For (I)) /= 0 and then State.Pos = G.Choices (I).Len then
            return I;
         end if;
      end loop;
      return 0;
   end Enum_Match_Index;

   function Can_Extend_Enum
     (G     : Enum_Grammar;
      State : Enum_State;
      Piece : String) return Boolean
   is
      Probe : Enum_State := State;
   begin
      if Piece'Length = 0 then
         return Enum_Is_Alive (State);
      end if;
      Advance_Enum_Piece (G, Probe, Piece);
      return Enum_Is_Alive (Probe);
   end Can_Extend_Enum;

   procedure Validate_Enum_Output
     (G       : Enum_Grammar;
      Text    : String;
      Valid   : out Boolean;
      Matched : out Choice_Count)
   is
      St : Enum_State := Initial_Enum_State (G);
   begin
      Advance_Enum_Piece (G, St, Text);
      Matched := Enum_Match_Index (G, St);
      if Matched in 1 .. G.Count then
         Valid := True;
      else
         Valid   := False;
         Matched := 0;
      end if;
   end Validate_Enum_Output;

   procedure Add_Allowed_Tool
     (G    : in out Tool_Grammar;
      Name : String;
      Ok   : out Boolean)
   is
   begin
      Add_Choice (G.Tools, Name, Ok);
   end Add_Allowed_Tool;

   function Initial_Tool_State (G : Tool_Grammar) return Tool_State is
     ((Phase       => (if G.Tools.Count = 0 then Ph_Dead else Ph_Prefix_Tool),
       Sub_Pos     => 0,
       Tool_Mask   => All_Mask (G.Tools.Count),
       Matched_Idx => 0,
       Arg_Len     => 0));

   procedure Advance_Tool_Char
     (G     : Tool_Grammar;
      State : in out Tool_State;
      Ch    : Character)
   is
   begin
      case State.Phase is
         when Ph_Dead | Ph_Done =>
            State.Phase := Ph_Dead;

         when Ph_Prefix_Tool =>
            if State.Sub_Pos < Prefix_Tool'Length
              and then Ch = Prefix_Tool (State.Sub_Pos + 1)
            then
               State.Sub_Pos := State.Sub_Pos + 1;
               if State.Sub_Pos = Prefix_Tool'Length then
                  State.Phase   := Ph_Tool_Name;
                  State.Sub_Pos := 0;
               end if;
            else
               State.Phase := Ph_Dead;
            end if;

         when Ph_Tool_Name =>
            if Ch = '"' then
               --  Verify at least one allowlisted tool matched its full length!
               declare
                  Found : Choice_Count := 0;
               begin
                  for I in 1 .. G.Tools.Count loop
                     if (State.Tool_Mask and Bit_For (I)) /= 0
                       and then State.Sub_Pos = G.Tools.Choices (I).Len
                     then
                        Found := I;
                        exit;
                     end if;
                  end loop;
                  if Found in 1 .. G.Tools.Count then
                     State.Matched_Idx := Found;
                     State.Phase       := Ph_Mid_Arg;
                     State.Sub_Pos     := 0;
                  else
                     State.Phase := Ph_Dead;
                  end if;
               end;
            elsif State.Sub_Pos >= Max_Choice_Len then
               State.Phase := Ph_Dead;
            else
               declare
                  Next_Mask : Unsigned_8 := 0;
               begin
                  for I in 1 .. G.Tools.Count loop
                     if (State.Tool_Mask and Bit_For (I)) /= 0
                       and then State.Sub_Pos < G.Tools.Choices (I).Len
                       and then G.Tools.Choices (I).Data (State.Sub_Pos + 1) = Ch
                     then
                        Next_Mask := Next_Mask or Bit_For (I);
                     end if;
                  end loop;
                  if Next_Mask = 0 then
                     State.Phase := Ph_Dead;
                  else
                     State.Tool_Mask := Next_Mask;
                     State.Sub_Pos   := State.Sub_Pos + 1;
                  end if;
               end;
            end if;

         when Ph_Mid_Arg =>
            if State.Sub_Pos < Mid_Arg'Length
              and then Ch = Mid_Arg (State.Sub_Pos + 1)
            then
               State.Sub_Pos := State.Sub_Pos + 1;
               if State.Sub_Pos = Mid_Arg'Length then
                  State.Phase   := Ph_Arg_Val;
                  State.Sub_Pos := 0;
                  State.Arg_Len := 0;
               end if;
            else
               State.Phase := Ph_Dead;
            end if;

         when Ph_Arg_Val =>
            if Ch = '"' then
               State.Phase := Ph_Close_Brace;
            elsif Is_Safe_Arg_Char (Ch) and then State.Arg_Len < Max_Arg_Len then
               State.Arg_Len := State.Arg_Len + 1;
            else
               State.Phase := Ph_Dead;
            end if;

         when Ph_Close_Brace =>
            if Ch = '}' then
               State.Phase := Ph_Done;
            else
               State.Phase := Ph_Dead;
            end if;
      end case;
   end Advance_Tool_Char;

   procedure Advance_Tool_Piece
     (G     : Tool_Grammar;
      State : in out Tool_State;
      Piece : String)
   is
   begin
      for I in Piece'Range loop
         Advance_Tool_Char (G, State, Piece (I));
         exit when State.Phase = Ph_Dead;
      end loop;
   end Advance_Tool_Piece;

   function Can_Extend_Tool
     (G     : Tool_Grammar;
      State : Tool_State;
      Piece : String) return Boolean
   is
      Probe : Tool_State := State;
   begin
      if Piece'Length = 0 then
         return Tool_Is_Alive (State);
      end if;
      Advance_Tool_Piece (G, Probe, Piece);
      return Tool_Is_Alive (Probe);
   end Can_Extend_Tool;

   procedure Validate_Tool_Call
     (G         : Tool_Grammar;
      Text      : String;
      Valid     : out Boolean;
      Tool_Idx  : out Choice_Count;
      Arg_First : out Natural;
      Arg_Last  : out Natural)
   is
      St         : Tool_State := Initial_Tool_State (G);
      A_Start    : Natural    := 1;
      A_End      : Natural    := 0;
      Prev_Phase : Tool_Phase;
   begin
      Valid     := False;
      Tool_Idx  := 0;
      Arg_First := 1;
      Arg_Last  := 0;

      for I in Text'Range loop
         pragma Loop_Invariant
           (A_End < A_Start
            or else (A_Start >= Text'First and then A_End < I));
         Prev_Phase := St.Phase;
         Advance_Tool_Char (G, St, Text (I));
         if Prev_Phase = Ph_Arg_Val and then St.Phase = Ph_Arg_Val then
            if A_End < A_Start then
               A_Start := I;
               A_End   := I;
            else
               A_End := I;
            end if;
         end if;
         exit when St.Phase = Ph_Dead;
      end loop;

      if St.Phase = Ph_Done and then St.Matched_Idx in 1 .. G.Tools.Count then
         Valid     := True;
         Tool_Idx  := St.Matched_Idx;
         Arg_First := A_Start;
         Arg_Last  := A_End;
      end if;
   end Validate_Tool_Call;

end Models.Grammar;
