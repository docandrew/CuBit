-------------------------------------------------------------------------------
--  CuBit Models Library — SPARK-Proved Constrained Grammar & CaMeL Tool Guard
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK deterministic finite-state grammar constraints for token-level
--  logit masking and complete-output verification:
--    1. Enum_Grammar — strictly enforces closed-enum outputs (e.g. Spam_Verdict,
--       Email_Urgency) with zero prose or delimiter smuggling.
--    2. Tool_Grammar — strictly enforces flat CaMeL typed tool calls:
--         {"tool":"<allowlisted>","arg":"<safe-printable-no-inject>"}
--       with nesting depth = 1, allowlisted tool names, zero control chars,
--       zero nested braces/brackets, zero chat-template delimiters ('<' / '>'),
--       and zero trailing bytes after '}'.
-------------------------------------------------------------------------------
pragma Ada_2022;

package Models.Grammar with
   SPARK_Mode => On,
   Pure
is
   Max_Choices    : constant := 8;
   Max_Choice_Len : constant := 32;
   Max_Arg_Len    : constant := 128;

   subtype Choice_Count is Natural range 0 .. Max_Choices;
   subtype Choice_Index is Positive range 1 .. Max_Choices;
   subtype Choice_Len   is Natural range 0 .. Max_Choice_Len;

   type Choice_Slot is record
      Data : String (1 .. Max_Choice_Len) := [others => ' '];
      Len  : Choice_Len                   := 0;
   end record;

   type Choice_Array is array (Choice_Index) of Choice_Slot;

   ----------------------------------------------------------------------------
   --  1. Closed Enum Grammar (token-by-token prefix FSA)
   ----------------------------------------------------------------------------
   type Enum_Grammar is record
      Count   : Choice_Count := 0;
      Choices : Choice_Array := [others => <>];
   end record;

   type Enum_State is record
      Pos      : Choice_Len  := 0;
      Mask     : Unsigned_8  := 0;
      Dead     : Boolean     := False;
   end record;

   procedure Add_Choice
     (G      : in out Enum_Grammar;
      Choice : String;
      Ok     : out Boolean)
   with
      Post => (if Ok then G.Count >= 1 and then G.Count <= Max_Choices);

   function Initial_Enum_State (G : Enum_Grammar) return Enum_State;

   procedure Advance_Enum_Char
     (G     : Enum_Grammar;
      State : in out Enum_State;
      Ch    : Character);

   procedure Advance_Enum_Piece
     (G     : Enum_Grammar;
      State : in out Enum_State;
      Piece : String);

   function Enum_Is_Alive (State : Enum_State) return Boolean is
     (not State.Dead and then State.Mask /= 0);

   function Enum_Match_Index (G : Enum_Grammar; State : Enum_State) return Choice_Count;

   function Can_Extend_Enum
     (G     : Enum_Grammar;
      State : Enum_State;
      Piece : String) return Boolean;

   procedure Validate_Enum_Output
     (G       : Enum_Grammar;
      Text    : String;
      Valid   : out Boolean;
      Matched : out Choice_Count)
   with
      Post => (if Valid then Matched in 1 .. G.Count else Matched = 0);

   ----------------------------------------------------------------------------
   --  2. CaMeL Flat Typed Tool-Call JSON Grammar
   --     Exact syntax: {"tool":"<allowlisted>","arg":"<safe-arg>"}
   ----------------------------------------------------------------------------
   type Tool_Phase is
     (Ph_Prefix_Tool, --  matching `{"tool":"`
      Ph_Tool_Name,   --  matching allowlisted tool name up to `"`
      Ph_Mid_Arg,     --  matching `,"arg":"`
      Ph_Arg_Val,     --  matching safe printable arg chars up to `"`
      Ph_Close_Brace, --  matching `}`
      Ph_Done,        --  exact complete tool call; no trailing bytes allowed
      Ph_Dead);       --  rejected / invalid transition

   type Tool_Grammar is record
      Tools : Enum_Grammar;
   end record;

   type Tool_State is record
      Phase       : Tool_Phase                       := Ph_Prefix_Tool;
      Sub_Pos     : Natural range 0 .. Max_Arg_Len   := 0;
      Tool_Mask   : Unsigned_8                       := 0;
      Matched_Idx : Choice_Count                     := 0;
      Arg_Len     : Natural range 0 .. Max_Arg_Len   := 0;
   end record;

   procedure Add_Allowed_Tool
     (G    : in out Tool_Grammar;
      Name : String;
      Ok   : out Boolean)
   with
      Post => (if Ok then G.Tools.Count >= 1 and then G.Tools.Count <= Max_Choices);

   function Initial_Tool_State (G : Tool_Grammar) return Tool_State;

   function Is_Safe_Arg_Char (Ch : Character) return Boolean is
     (Ch in ' ' .. '~'
      and then Ch /= '"'
      and then Ch /= '\'
      and then Ch /= '{'
      and then Ch /= '}'
      and then Ch /= '['
      and then Ch /= ']'
      and then Ch /= '<'
      and then Ch /= '>');

   procedure Advance_Tool_Char
     (G     : Tool_Grammar;
      State : in out Tool_State;
      Ch    : Character);

   procedure Advance_Tool_Piece
     (G     : Tool_Grammar;
      State : in out Tool_State;
      Piece : String);

   function Tool_Is_Alive (State : Tool_State) return Boolean is
     (State.Phase /= Ph_Dead);

   function Tool_Is_Complete (State : Tool_State) return Boolean is
     (State.Phase = Ph_Done and then State.Matched_Idx >= 1);

   function Can_Extend_Tool
     (G     : Tool_Grammar;
      State : Tool_State;
      Piece : String) return Boolean;

   procedure Validate_Tool_Call
     (G         : Tool_Grammar;
      Text      : String;
      Valid     : out Boolean;
      Tool_Idx  : out Choice_Count;
      Arg_First : out Natural;
      Arg_Last  : out Natural)
   with
      Post =>
        (if Valid then
            Tool_Idx in 1 .. G.Tools.Count
            and then (Arg_Last < Arg_First
                      or else (Arg_First >= Text'First and then Arg_Last <= Text'Last))
         else
            Tool_Idx = 0);

end Models.Grammar;
