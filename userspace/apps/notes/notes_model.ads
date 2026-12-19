------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure, bounded, zero-allocation Markdown notebook model for Notes
--  (notes.app, APP-010.2) with direct block editing, instant full-text
--  search, Markdown serialization, and automatic cross-note To-Do / @due(...)
--  extraction for Calendar and Alerts IPC.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Civil_Time;

package Notes_Model is
   Max_Notes      : constant := 64;
   Max_Blocks     : constant := 128;
   Max_Todos      : constant := 128;
   Max_Title_Len  : constant := 64;
   Max_Line_Len   : constant := 256;
   Max_Due_Len    : constant := 32;
   Max_Time_Len   : constant := 16;
   Max_Filter_Len : constant := 64;

   subtype Note_Count  is Natural range 0 .. Max_Notes;
   subtype Note_Index  is Positive range 1 .. Max_Notes;
   subtype Block_Count is Natural range 0 .. Max_Blocks;
   subtype Block_Index is Positive range 1 .. Max_Blocks;
   subtype Todo_Count  is Natural range 0 .. Max_Todos;
   subtype Todo_Index  is Positive range 1 .. Max_Todos;

   type Notebook_Kind is
     (NB_Personal,
      NB_Work,
      NB_Ideas,
      NB_Vault);

   type Sidebar_Mode is (Mode_Notes, Mode_Todos);
   type Template_Kind is (Tmpl_Grocery, Tmpl_Meal_Plan, Tmpl_Packing, Tmpl_Errands, Tmpl_Meeting);

   type Block_Kind is
     (Block_Heading1,
      Block_Heading2,
      Block_Paragraph,
      Block_Todo,
      Block_Code);

   type Note_Block is record
      Kind     : Block_Kind := Block_Paragraph;
      Checked  : Boolean := False;
      Text     : String (1 .. Max_Line_Len) := [others => ' '];
      Text_Len : Natural range 0 .. Max_Line_Len := 0;
      Due      : String (1 .. Max_Due_Len) := [others => ' '];
      Due_Len  : Natural range 0 .. Max_Due_Len := 0;
   end record;

   type Block_Array is array (Block_Index) of Note_Block;

   type Note_Record is record
      Id          : Positive := 1;
      Title       : String (1 .. Max_Title_Len) := [others => ' '];
      Title_Len   : Natural range 0 .. Max_Title_Len := 0;
      Notebook    : Notebook_Kind := NB_Personal;
      Updated     : String (1 .. Max_Time_Len) := [others => ' '];
      Updated_Len : Natural range 0 .. Max_Time_Len := 0;
      Pinned      : Boolean := False;
      Locked      : Boolean := False;
      Modified    : Boolean := False;
      Blocks      : Block_Array;
      Block_Total : Block_Count := 0;
   end record;

   type Note_Array is array (Note_Index) of Note_Record;
   type Note_Index_Array is array (Note_Index) of Note_Index;

   type Todo_Entry is record
      Note_Slot  : Note_Index := 1;
      Note_Id    : Positive := 1;
      Block_Slot : Block_Index := 1;
      Checked    : Boolean := False;
      Text       : String (1 .. Max_Line_Len) := [others => ' '];
      Text_Len   : Natural range 0 .. Max_Line_Len := 0;
      Due        : String (1 .. Max_Due_Len) := [others => ' '];
      Due_Len    : Natural range 0 .. Max_Due_Len := 0;
   end record;

   type Todo_Array is array (Todo_Index) of Todo_Entry;

   type Model_State is record
      Notes            : Note_Array;
      Note_Total       : Note_Count := 0;
      Next_Note_Id     : Positive := 1;

      --  Sidebar filter & mode.
      Sidebar          : Sidebar_Mode := Mode_Notes;
      Notebook_Filter  : Natural range 0 .. 4 := 0; -- 0 = All, 1..4 = Notebook_Kind'Pos + 1
      Filter_Text      : String (1 .. Max_Filter_Len) := [others => ' '];
      Filter_Len       : Natural range 0 .. Max_Filter_Len := 0;

      --  Filtered visible notes.
      Visible_Notes    : Note_Index_Array := [others => 1];
      Visible_Count    : Note_Count := 0;
      Selected_Note_Id : Natural := 0;
      Selected_Row     : Note_Count := 0;

      --  Aggregated To-Dos across ALL notes (auto-extracted from checkboxes).
      Todos            : Todo_Array;
      Todo_Total       : Todo_Count := 0;
      Open_Todo_Total  : Todo_Count := 0;
      Selected_Todo    : Todo_Count := 0;

      --  Active block cursor inside the selected note.
      Active_Block     : Block_Count := 0;
      Todos_Revision   : Unsigned_64 := 1;

      --  Current local wall-clock date used to anchor relative @due(...) tags
      --  (today, tomorrow, Monday, 23 Dec) into immutable YYYY-MM-DD dates.
      Today_Year       : Civil_Time.Year_Number := 2026;
      Today_Month      : Civil_Time.Month_Number := 12;
      Today_Day        : Civil_Time.Day_Number := 18;
   end record;

   procedure Initialize (M : out Model_State; Seed_Examples : Boolean := True);
   procedure Set_Today
     (M     : in out Model_State;
      Year  : Civil_Time.Year_Number;
      Month : Civil_Time.Month_Number;
      Day   : Civil_Time.Day_Number);

   --  Recompute Visible_Notes and aggregated Todos across all notes.
   procedure Rebuild_Indices (M : in out Model_State);

   --  Note lifecycle & Markdown serialization.
   procedure Create_Note
     (M         : in out Model_State;
      Title     : String;
      Notebook  : Notebook_Kind;
      Updated   : String := "Just now";
      Created   : out Note_Count);
   procedure Create_From_Template
     (M        : in out Model_State;
      Template : Template_Kind;
      Created  : out Note_Count);
   procedure Clear_Checked_Blocks
     (M         : in out Model_State;
      Note_Slot : Note_Index;
      Removed   : out Natural);
   function Note_Checked_Todos (Note : Note_Record) return Natural;
   function Template_Label (T : Template_Kind) return String;
   procedure Delete_Selected_Note (M : in out Model_State);
   procedure Parse_Markdown (Note : in out Note_Record; Markdown : String);
   procedure Serialize_Markdown (Note : Note_Record; Buffer : out String; Length : out Natural);
   procedure Mark_All_Saved (M : in out Model_State);

   --  Direct block editing & automatic To-Do extraction.
   procedure Update_Note_Title (M : in out Model_State; Note_Slot : Note_Index; Title : String);
   procedure Update_Block_Text
     (M          : in out Model_State;
      Note_Slot  : Note_Index;
      Block_Slot : Block_Index;
      Raw_Text   : String);
   procedure Toggle_Block_Checked
     (M          : in out Model_State;
      Note_Slot  : Note_Index;
      Block_Slot : Block_Index);
   procedure Convert_Or_Insert_Todo
     (M          : in out Model_State;
      Note_Slot  : Note_Index;
      Block_Slot : in out Block_Count);
   procedure Set_Block_Due
     (M          : in out Model_State;
      Note_Slot  : Note_Index;
      Block_Slot : Block_Index;
      Due_Expr   : String);
   procedure Insert_Block_After
     (M          : in out Model_State;
      Note_Slot  : Note_Index;
      After_Slot : Block_Count;
      Kind       : Block_Kind;
      New_Slot   : out Block_Count);
   procedure Delete_Block
     (M          : in out Model_State;
      Note_Slot  : Note_Index;
      Block_Slot : Block_Index);
   procedure Append_Markdown_Line
     (M         : in out Model_State;
      Note_Slot : Note_Index;
      Line      : String;
      Added     : out Boolean);
   procedure Toggle_Todo_By_Index (M : in out Model_State; Index : Todo_Count);

   --  Filtering & selection.
   procedure Set_Filter (M : in out Model_State; Text : String);
   procedure Set_Notebook_Filter (M : in out Model_State; Filter_Slot : Natural);
   procedure Select_Note_Row (M : in out Model_State; Row : Note_Count);
   procedure Select_Note_By_Id (M : in out Model_State; Id : Positive);
   procedure Jump_To_Todo (M : in out Model_State; Index : Todo_Count);

   --  Queries & formatting helpers.
   function Has_Selected_Note (M : Model_State) return Boolean is
     (M.Selected_Row in 1 .. M.Visible_Count);
   function Selected_Note_Slot (M : Model_State) return Note_Index
     with Pre => Has_Selected_Note (M);
   function Note_Slot_At_Row (M : Model_State; Row : Note_Index) return Note_Index
     with Pre => Row <= M.Visible_Count;
   function Note_Open_Todos (Note : Note_Record) return Natural;
   function Note_Word_Count (Note : Note_Record) return Natural;
   function Note_Title (Note : Note_Record) return String;
   function Note_Updated (Note : Note_Record) return String;
   function Block_Text (B : Note_Block) return String;
   function Block_Due (B : Note_Block) return String;
   function Block_Edit_String (B : Note_Block) return String;
   function Todo_Text (T : Todo_Entry) return String;
   function Todo_Due (T : Todo_Entry) return String;
   function Notebook_Label (NB : Notebook_Kind) return String;
   function Format_Unsigned (V : Unsigned_64) return String;

end Notes_Model;
