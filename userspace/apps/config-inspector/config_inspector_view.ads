------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant view for config-inspector.app: live key
--  filtering, CuBit Isometric icons, aligned Precision Form metadata, clear
--  Secret/Namespace/Setting views, contextual help, and quiet status chrome.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Config_Inspection;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Icons;
with CuBit.UI.Line_Edits;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with CuBit.UI.Trees;
with Config_Tree;

package Config_Inspector_View is
   package T renames Config_Tree;
   package P renames CuBit.Config_Inspection;
   package B renames CuBit.UI.Boxes;

   package Filter_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 64);

   Refresh_ID      : constant CuBit.UI.Controls.Control_ID := 1;
   Split_ID        : constant CuBit.UI.Controls.Control_ID := 2;
   Tree_Scroll_ID  : constant CuBit.UI.Controls.Control_ID := 3;
   Value_Scroll_ID : constant CuBit.UI.Controls.Control_ID := 4;
   Copy_Value_ID   : constant CuBit.UI.Controls.Control_ID := 5;
   Copy_Key_ID     : constant CuBit.UI.Controls.Control_ID := 6;
   Filter_ID       : constant CuBit.UI.Controls.Control_ID := 7;
   Clear_Filter_ID : constant CuBit.UI.Controls.Control_ID := 8;
   Help_ID         : constant CuBit.UI.Controls.Control_ID := 9;

   Tree_Area_ID    : constant B.Widget_Id := 12;
   Value_Area_ID   : constant B.Widget_Id := 13;
   Status_ID       : constant B.Widget_Id := 14;
   First_Row_ID    : constant CuBit.UI.Controls.Control_ID := 20;

   type Toolbar_Icon_Kind is (Icon_Refresh, Icon_Copy, Icon_Key);
   type Toolbar_Icon_Array is array (Toolbar_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type Hero_Icon_Kind is (Icon_Machine, Icon_Namespace, Icon_Setting, Icon_Secret, Icon_Error);
   type Hero_Icon_Array is array (Hero_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (32);

   type View_State is limited record
      Model            : T.Model;
      Rows             : T.Rows;
      Selected         : Natural := 1;
      Tree_Scroll      : Natural := 0;
      Value_Scroll     : Natural := 0;
      Split            : Natural := 285;
      Tree             : CuBit.UI.Trees.Tree_State;
      Tree_Bounds      : CuBit.UI.Rect := (others => 0);
      Tree_Viewport    : CuBit.UI.Rect := (others => 0);
      Value_Bounds     : CuBit.UI.Rect := (others => 0);
      Visible_Rows     : Positive := 1;
      Value_Max_Scroll : Natural := 0;
      Focused          : Boolean := True;
      Filter_Focused   : Boolean := False;
      Filter_Edit      : Filter_Edits.Edit_State;

      Loaded           : Boolean := False;
      Load_Status      : P.Status := P.Unavailable;
      Value            : P.Text;
      Value_Status     : P.Status := P.OK;

      Notice           : String (1 .. 64) := [others => ' '];
      Notice_Len       : Natural range 0 .. 64 := 0;

      Layout           : B.Tree (Capacity => 128, Text_Capacity => 3_072);
      Toolbar_Icons    : Toolbar_Icon_Array;
      Hero_Icons       : Hero_Icon_Array;
      Tree_Art         : aliased CuBit.UI.Icon_Catalogs.Context (4);
      Tips             : aliased CuBit.UI.Tooltips.Tip_Table;
      Tip              : CuBit.UI.Tooltips.Tooltip;
      Help_Dialog      : aliased CuBit.UI.Message_Dialogs.Dialog;
      Help_Art         : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;
      Initialized      : Boolean := False;
   end record;

   procedure Initialize (V : in out View_State);
   function Explain (Status : P.Status) return String;
   function Active_Filter (V : View_State) return String;

   procedure Rebuild_Rows (V : in out View_State);
   procedure Reveal_Selection (V : in out View_State);
   procedure Set_Notice (V : in out View_State; Text : String);
   procedure Clear_Notice (V : in out View_State);

   function Can_Copy_Value (V : View_State) return Boolean;
   function Can_Copy_Key (V : View_State) return Boolean;

   procedure Render
     (V      : aliased in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full   : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme);

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64;
   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect);
   procedure Dismiss_Tooltip (V : in out View_State; Damage : out CuBit.UI.Rect);

end Config_Inspector_View;
