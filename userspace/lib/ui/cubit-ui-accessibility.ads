------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Bounded, zero-heap, SPARK-proved semantic accessibility tree and secure
--  IME state projection for CuBit.UI apps and Desktop_Layer built-ins.
--
--  @description
--  Populated automatically by CuBit.UI.Controls, CuBit.UI.Widgets, and
--  CuBit.UI.Boxes with zero per-app boilerplate. Enforces strict security
--  invariants by construction:
--   1. Password / Sensitive fields NEVER place raw characters into the
--      accessibility text arena (Value_Length is proved 0).
--   2. Shielded Trust Domains redact all text-field values on export while
--      preserving structural roles, labels, bounds, and focus for blind users.
--   3. Input-method providers (osk.app) receive only an IME_Report carrying
--      {Active, Hint, Caret_Rect, Locale, Direction} — never node names or
--      application text.
--   4. Every snapshot carries BCP-47 Locale and Writing_Direction (LTR/RTL)
--      for native internationalization from day one.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;

package CuBit.UI.Accessibility with SPARK_Mode is
   Max_Nodes       : constant := 256;
   Text_Arena_Size : constant := 4_096;
   Max_Locale_Len  : constant := 16;

   subtype Node_Count is Natural range 0 .. Max_Nodes;
   subtype Node_Index is Positive range 1 .. Max_Nodes;
   subtype Arena_Offset is Natural range 0 .. Text_Arena_Size;
   subtype Locale_Length is Natural range 0 .. Max_Locale_Len;

   type Role_Kind is
     (Role_None,
      Role_Window,
      Role_Modal,
      Role_Region,
      Role_Heading,
      Role_Label,
      Role_Button,
      Role_Toggle,
      Role_Checkbox,
      Role_Radio,
      Role_Tab,
      Role_Slider,
      Role_Text_Field,
      Role_Password_Field,
      Role_List,
      Role_List_Item,
      Role_Tree_Item,
      Role_Menu,
      Role_Menu_Item,
      Role_Status,
      Role_Alert,
      Role_Progress,
      Role_Scrollbar);

   type Text_Direction is (Direction_LTR, Direction_RTL);

   type Text_Input_Hint is
     (Hint_None,
      Hint_Plain_Text,
      Hint_Password,
      Hint_Numeric,
      Hint_Search,
      Hint_URL,
      Hint_Email,
      Hint_Multiline,
      Hint_Emoji);

   type A11y_Action is
     (Action_None,
      Action_Focus,
      Action_Activate,
      Action_Increment,
      Action_Decrement,
      Action_Scroll_Into_View,
      Action_Dismiss);

   type State_Flags is record
      Focused        : Boolean := False;
      Selected       : Boolean := False;
      Checked        : Boolean := False;
      Expanded       : Boolean := False;
      Disabled       : Boolean := False;
      Read_Only      : Boolean := False;
      Sensitive      : Boolean := False;
      Live_Polite    : Boolean := False;
      Live_Assertive : Boolean := False;
      Modal          : Boolean := False;
   end record;

   Default_State : constant State_Flags := (others => False);

   type Locale_Tag is record
      Text   : String (1 .. Max_Locale_Len) := "en-US           ";
      Length : Locale_Length := 5;
   end record;

   Default_Locale : constant Locale_Tag :=
     (Text => "en-US           ", Length => 5);

   type Node is record
      ID           : Natural := 0;
      Parent_ID    : Natural := 0;
      Role         : Role_Kind := Role_None;
      Bounds       : Rect := (0, 0, 0, 0);
      State        : State_Flags := Default_State;
      Shortcut     : CuBit.Keys.Chord := CuBit.Keys.No_Chord;
      Name_Start   : Arena_Offset := 0;
      Name_Length  : Arena_Offset := 0;
      Value_Start  : Arena_Offset := 0;
      Value_Length : Arena_Offset := 0;
      Has_Numeric  : Boolean := False;
      Numeric_Min  : Integer := 0;
      Numeric_Val  : Integer := 0;
      Numeric_Max  : Integer := 0;
      Input_Hint   : Text_Input_Hint := Hint_None;
      Direction    : Text_Direction := Direction_LTR;
   end record;

   Empty_Node : constant Node :=
     (ID           => 0,
      Parent_ID    => 0,
      Role         => Role_None,
      Bounds       => (0, 0, 0, 0),
      State        => Default_State,
      Shortcut     => CuBit.Keys.No_Chord,
      Name_Start   => 0,
      Name_Length  => 0,
      Value_Start  => 0,
      Value_Length => 0,
      Has_Numeric  => False,
      Numeric_Min  => 0,
      Numeric_Val  => 0,
      Numeric_Max  => 0,
      Input_Hint   => Hint_None,
      Direction    => Direction_LTR);
   type Node_Array is array (Node_Index) of Node;

   type Snapshot is record
      Nodes             : Node_Array := [others => Empty_Node];
      Count             : Node_Count := 0;
      Arena             : String (1 .. Text_Arena_Size) := [others => ' '];
      Arena_Used        : Arena_Offset := 0;
      Locale            : Locale_Tag := Default_Locale;
      Direction         : Text_Direction := Direction_LTR;
      Focused_ID        : Natural := 0;
      Text_Input_Active : Boolean := False;
      Active_Input_Hint : Text_Input_Hint := Hint_None;
      Caret_Rect        : Rect := (0, 0, 0, 0);
      Shielded_Domain   : Boolean := False;
      Truncated         : Boolean := False;
   end record;

   --  Security invariant: no Password_Field or Sensitive node ever carries
   --  raw value bytes in the arena; every slice fits within Arena_Used.
   function Valid (S : Snapshot) return Boolean is
     (for all I in 1 .. S.Count =>
        S.Nodes (I).Name_Start <= S.Arena_Used
        and then S.Nodes (I).Name_Length <= S.Arena_Used - S.Nodes (I).Name_Start
        and then S.Nodes (I).Value_Start <= S.Arena_Used
        and then S.Nodes (I).Value_Length <= S.Arena_Used - S.Nodes (I).Value_Start
        and then (if S.Nodes (I).Role = Role_Password_Field or else S.Nodes (I).State.Sensitive
                  then S.Nodes (I).Value_Length = 0 and then S.Nodes (I).State.Sensitive));

   --  Least-privilege projection delivered to the admitted Input_Method (osk.app):
   --  carries zero app text, node labels, or window contents.
   type IME_Report is record
      Active    : Boolean := False;
      Hint      : Text_Input_Hint := Hint_None;
      Caret     : Rect := (0, 0, 0, 0);
      Locale    : Locale_Tag := Default_Locale;
      Direction : Text_Direction := Direction_LTR;
   end record;

   procedure Reset
     (S         : out Snapshot;
      Locale    : Locale_Tag := Default_Locale;
      Direction : Text_Direction := Direction_LTR;
      Shielded  : Boolean := False)
     with Post => Valid (S) and then S.Count = 0 and then S.Arena_Used = 0;

   function Make_Locale (Tag : String) return Locale_Tag;

   --  Append a semantic node. If Role = Role_Password_Field, State.Sensitive,
   --  or (Shielded_Domain and Role = Role_Text_Field), Value is NEVER copied
   --  into the text arena and State.Sensitive is forced True.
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
     with Pre  => Valid (S),
          Post => Valid (S);

   --  Record active text input focus (called automatically by Draw_Text_Edit_Field
   --  and sensitive editors so Desktop can pop up osk.app positioned cleanly away
   --  from Caret_Rect, with predictions disabled for Hint_Password).
   procedure Note_Text_Input
     (S          : in out Snapshot;
      Focused_ID : Natural;
      Hint       : Text_Input_Hint;
      Caret      : Rect)
     with Pre  => Valid (S),
          Post => Valid (S) and then S.Text_Input_Active = (Hint /= Hint_None);

   function Name_Of (S : Snapshot; Index : Node_Index) return String
     with Pre => Valid (S) and then Index <= S.Count;

   function Value_Of (S : Snapshot; Index : Node_Index) return String
     with Pre  => Valid (S) and then Index <= S.Count,
          Post => (if S.Nodes (Index).Role = Role_Password_Field
                     or else S.Nodes (Index).State.Sensitive
                   then Value_Of'Result'Length = 0);

   function Find_By_ID (S : Snapshot; ID : Natural) return Node_Count
     with Pre  => Valid (S),
          Post => Find_By_ID'Result <= S.Count;

   --  Redacted export for an admitted assistive consumer. When Shielded is
   --  True, all text-field values are stripped (leaving structure, labels,
   --  bounds, and focus intact for screen-reader navigation).
   procedure Sanitize_For_Export
     (Source   : Snapshot;
      Shielded : Boolean;
      Exported : out Snapshot)
     with Pre  => Valid (Source),
          Post => Valid (Exported)
                  and then Exported.Count = Source.Count
                  and then (for all I in 1 .. Exported.Count =>
                              (if Exported.Nodes (I).Role = Role_Password_Field
                                 or else Exported.Nodes (I).State.Sensitive
                                 or else (Shielded and then Exported.Nodes (I).Role = Role_Text_Field)
                               then Exported.Nodes (I).Value_Length = 0));

   function Extract_IME_Report (S : Snapshot) return IME_Report
     with Pre => Valid (S);
end CuBit.UI.Accessibility;
