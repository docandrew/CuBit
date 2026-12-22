------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK-proved Desktop Icons grid, snap-to-grid drag/drop, collision
--  nudge, marquee multi-select, keyboard navigation, and resolution-clamping
--  model (Phase 2). Zero IPC, zero pixel pointers; shared identically between
--  desktop.svc and hosted tests (tests/desktop-icons).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with UI_Rect_Geometry;

package Desktop_Icon_Grid with SPARK_Mode is
   package G renames UI_Rect_Geometry;

   Max_Desktop_Items : constant := 128;
   Max_Key_Len       : constant := 96;
   Max_Label_Len     : constant := 64;
   Max_Target_Len    : constant := 192;

   type Grid_Col is range 0 .. 63;
   type Grid_Row is range 0 .. 31;

   type Icon_Size_Preset is (Size_32, Size_48, Size_64);

   type Sort_Mode is (Sort_Manual, Sort_By_Name, Sort_By_Kind, Sort_By_Type);

   type Desktop_Item_Kind is
     (Item_Pinned_App,
      Item_Desktop_Folder,
      Item_Desktop_File,
      Item_Mounted_Volume);

   subtype Item_Count is Natural range 0 .. Max_Desktop_Items;
   subtype Item_Index is Positive range 1 .. Max_Desktop_Items;

   type Bounded_Key is record
      Data : String (1 .. Max_Key_Len) := [others => ' '];
      Len  : Natural range 0 .. Max_Key_Len := 0;
   end record;

   type Bounded_Label is record
      Data : String (1 .. Max_Label_Len) := [others => ' '];
      Len  : Natural range 0 .. Max_Label_Len := 0;
   end record;

   type Bounded_Target is record
      Data : String (1 .. Max_Target_Len) := [others => ' '];
      Len  : Natural range 0 .. Max_Target_Len := 0;
   end record;

   function Make_Key (S : String) return Bounded_Key;
   function Make_Label (S : String) return Bounded_Label;
   function Make_Target (S : String) return Bounded_Target;
   function Key_Text (K : Bounded_Key) return String is (K.Data (1 .. K.Len));
   function Label_Text (L : Bounded_Label) return String is (L.Data (1 .. L.Len));
   function Target_Text (T : Bounded_Target) return String is (T.Data (1 .. T.Len));
   function Same_Key (A, B : Bounded_Key) return Boolean is
     (A.Len = B.Len and then A.Data (1 .. A.Len) = B.Data (1 .. B.Len));

   type Desktop_Item is record
      Kind         : Desktop_Item_Kind := Item_Pinned_App;
      Key          : Bounded_Key;
      Label        : Bounded_Label;
      Target       : Bounded_Target; -- program name, full file/folder path, or volume prefix
      File_Size    : Unsigned_64 := 0;
      Ejectable    : Boolean := False;
      Icon_Token   : Natural := 0; -- Desktop_Icons.Icon_ID'Pos or Stock_Icons index
      Uses_Stock   : Boolean := False; -- False = Desktop_Icons app icon, True = Stock_Icons
      Zone_Accent  : Unsigned_32 := 0; -- 0 = none, else RGB accent for zone-bound badge
      Col          : Grid_Col := 0;
      Row          : Grid_Row := 0;
      Has_Position : Boolean := False;
      Selected     : Boolean := False;
   end record;

   type Item_Array is array (Item_Index) of Desktop_Item;

   --  Saved position entry for persistence across refreshes and restarts.
   type Saved_Pos is record
      Key : Bounded_Key;
      Col : Grid_Col := 0;
      Row : Grid_Row := 0;
   end record;
   type Saved_Pos_Array is array (Item_Index) of Saved_Pos;

   type Grid_Metrics is record
      Origin_X   : Natural := 12;
      Origin_Y   : Natural := 12;
      Cell_W     : Positive range 32 .. 256 := 88;
      Cell_H     : Positive range 32 .. 256 := 96;
      Gap_X      : Natural range 0 .. 64 := 8;
      Gap_Y      : Natural range 0 .. 64 := 8;
      Icon_Edge  : Positive range 16 .. 128 := 48;
      Cols       : Positive range 1 .. Positive (Grid_Col'Last) + 1 := 1;
      Rows       : Positive range 1 .. Positive (Grid_Row'Last) + 1 := 1;
   end record;

   type Drag_Kind is (Drag_None, Drag_Icons, Drag_Marquee);

   type Grid_State is record
      Items          : Item_Array;
      Count          : Item_Count := 0;
      Saved          : Saved_Pos_Array;
      Saved_Count    : Item_Count := 0;
      Preset         : Icon_Size_Preset := Size_48;
      Sort           : Sort_Mode := Sort_Manual;
      Visible        : Boolean := True;
      Work_Area      : G.Box := (0, 0, 1024, 720);
      Metrics        : Grid_Metrics;
      Hover_Index    : Item_Count := 0;
      Focus_Index    : Item_Count := 0;
      Anchor_Index   : Item_Count := 0;
      Drag           : Drag_Kind := Drag_None;
      Drag_Start_X   : Natural := 0;
      Drag_Start_Y   : Natural := 0;
      Drag_Cur_X     : Natural := 0;
      Drag_Cur_Y     : Natural := 0;
      Drag_Moved     : Boolean := False;
      Drag_Lead      : Item_Count := 0;
      Last_Click_Idx : Item_Count := 0;
      Last_Click_Ms  : Unsigned_64 := 0;
      Last_Click_X   : Natural := 0;
      Last_Click_Y   : Natural := 0;
   end record;

   Double_Click_Ms     : constant Unsigned_64 := 420;
   Drag_Threshold_Px   : constant Natural := 5;

   function Icon_Edge_Of (Preset : Icon_Size_Preset) return Positive is
     (case Preset is
         when Size_32 => 32,
         when Size_48 => 48,
         when Size_64 => 64);

   function Compute_Metrics (Work_Area : G.Box; Preset : Icon_Size_Preset) return Grid_Metrics;

   procedure Configure_Work_Area
     (S         : in out Grid_State;
      Work_Area : G.Box;
      Preset    : Icon_Size_Preset);

   function Cell_Box (M : Grid_Metrics; Col : Grid_Col; Row : Grid_Row) return G.Box;
   function Icon_Box (M : Grid_Metrics; Col : Grid_Col; Row : Grid_Row) return G.Box;
   function Label_Box (M : Grid_Metrics; Col : Grid_Col; Row : Grid_Row) return G.Box;

   --  Map a pixel point to the nearest grid cell clamped inside M.Cols x M.Rows.
   procedure Pixel_To_Cell
     (M   : Grid_Metrics;
      X   : Natural;
      Y   : Natural;
      Col : out Grid_Col;
      Row : out Grid_Row);

   function Find_By_Key (S : Grid_State; Key : Bounded_Key) return Item_Count;
   function Cell_Occupied
     (S      : Grid_State;
      Col    : Grid_Col;
      Row    : Grid_Row;
      Ignore : Item_Count := 0) return Boolean;

   --  Find the nearest unoccupied cell to (Want_Col, Want_Row) within M.Cols x M.Rows
   --  by Manhattan distance (tie-broken column-major top-to-bottom, left-to-right).
   procedure Find_Nearest_Free
     (S        : Grid_State;
      Want_Col : Grid_Col;
      Want_Row : Grid_Row;
      Ignore   : Item_Count;
      Out_Col  : out Grid_Col;
      Out_Row  : out Grid_Row;
      Found    : out Boolean);

   --  Record a persisted grid coordinate for Key (replaces existing if present).
   procedure Set_Saved_Pos
     (S   : in out Grid_State;
      Key : Bounded_Key;
      Col : Grid_Col;
      Row : Grid_Row);

   --  Replace visible item list while preserving selection/saved positions,
   --  applying current Sort_Mode or manual coordinates + clamping/collision nudge.
   procedure Begin_Rebuild (S : in out Grid_State);
   procedure Append_Item (S : in out Grid_State; Item : Desktop_Item);
   procedure Finish_Rebuild (S : in out Grid_State);

   --  Re-sort and compact all items cleanly into column-major order.
   procedure Clean_Up_Grid (S : in out Grid_State; Mode : Sort_Mode);

   --  Hit-testing and selection queries.
   function Hit_Item (S : Grid_State; X, Y : Natural) return Item_Count;
   function Selected_Count (S : Grid_State) return Item_Count;
   function First_Selected (S : Grid_State) return Item_Count;
   procedure Clear_Selection (S : in out Grid_State);
   procedure Select_All (S : in out Grid_State);
   function Marquee_Box (S : Grid_State) return G.Box;

   type Pointer_Outcome is record
      Changed          : Boolean := False;
      Double_Clicked   : Item_Count := 0;
      Layout_Persisted : Boolean := False;
   end record;

   procedure Handle_Pointer_Down
     (S       : in out Grid_State;
      X, Y    : Natural;
      Now_Ms  : Unsigned_64;
      Ctrl    : Boolean;
      Shift   : Boolean;
      Outcome : out Pointer_Outcome);

   procedure Handle_Pointer_Move
     (S       : in out Grid_State;
      X, Y    : Natural;
      Changed : out Boolean);

   procedure Handle_Pointer_Up
     (S       : in out Grid_State;
      X, Y    : Natural;
      Outcome : out Pointer_Outcome);

   procedure Cancel_Drag (S : in out Grid_State; Changed : out Boolean);

   --  Right-click selection rule: right-clicking an unselected item selects
   --  solely that item; right-clicking an already-selected item preserves
   --  multi-selection; right-clicking empty wallpaper clears selection.
   procedure Handle_Secondary_Press
     (S       : in out Grid_State;
      X, Y    : Natural;
      Hit_Idx : out Item_Count;
      Changed : out Boolean);

   type Nav_Direction is (Nav_Up, Nav_Down, Nav_Left, Nav_Right);

   procedure Move_Focus
     (S       : in out Grid_State;
      Dir     : Nav_Direction;
      Extend  : Boolean;
      Changed : out Boolean);

end Desktop_Icon_Grid;
