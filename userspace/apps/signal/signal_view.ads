------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: AGPL-3.0-only
--
--  @summary
--  Machined Alloy HIG-compliant view for CuBit Signal Messenger (signal.app):
--    - Full CuBit.UI.Boxes layout with resizable split & auto-scrolling panes
--    - Cached CuBit Isometric CVIF icons loaded once in Initialize
--    - Badges reserved strictly for exceptions (Unverified Key, Disappearing, Muted)
--    - Collapsible Security / Link QR / About inspector with Precision Forms
--    - Contextual help (more-info) bubbles wired to Tooltips + Message_Dialogs
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with Signal_Model;

package Signal_View is
   package B renames CuBit.UI.Boxes;

   package Search_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 64);
   package Compose_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 200);

   type Focus_Target is (Focus_Composer, Focus_Search);
   type Host_Action is (Action_None, Action_State_Changed, Action_Close);

   type Row_Map_Array is array (1 .. Signal_Model.MAX_CHATS) of Natural;

   type Small_Icon_Kind is
     (Icon_New,
      Icon_Security,
      Icon_Alerts,
      Icon_Alerts_Off,
      Icon_Attach,
      Icon_Timer,
      Icon_Send,
      Icon_Verify,
      Icon_Rekey,
      Icon_Copy,
      Icon_Qr_Code,
      Icon_Lock,
      Icon_Warning,
      Icon_Team);
   type Small_Icon_Array is array (Small_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type Hero_Icon_Kind is
     (Hero_Secure,
      Hero_Warning,
      Hero_Qr_Code,
      Hero_Signal);
   type Hero_Icon_Array is array (Hero_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (32);

   type View_State is limited record
      Model             : Signal_Model.App_State;
      Menu_State        : CuBit.UI.Menus.Menu_State;
      Search            : Search_Edits.Edit_State;
      Composer          : Compose_Edits.Edit_State;
      Focus             : Focus_Target := Focus_Composer;

      Layout            : B.Tree (Capacity => 256, Text_Capacity => 6_144);
      Split             : Natural := 272;
      List_Scroll       : Natural := 0;
      List_Max_Scroll   : Natural := 0;
      Thread_Scroll     : Natural := 0;
      Thread_Max_Scroll : Natural := 0;
      Thread_Pin_Bottom : Boolean := True;
      Drawer_Scroll     : Natural := 0;

      List_Rect         : CuBit.UI.Rect := (0, 0, 0, 0);
      Thread_Rect       : CuBit.UI.Rect := (0, 0, 0, 0);
      Drawer_Rect       : CuBit.UI.Rect := (0, 0, 0, 0);
      Row_Map           : Row_Map_Array := [others => 0];
      Row_Count         : Natural := 0;

      Small_Icons       : Small_Icon_Array;
      Hero_Icons        : Hero_Icon_Array;
      Empty_Signal_Icon : aliased CuBit.UI.Icons.Icon_Object (48);
      Icons_Ready       : Boolean := False;

      Tips              : aliased CuBit.UI.Tooltips.Tip_Table;
      Tip               : CuBit.UI.Tooltips.Tooltip;
      Help_Dialog       : aliased CuBit.UI.Message_Dialogs.Dialog;
      Help_Art          : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID  : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;

      Notice            : String (1 .. 96) := [others => ' '];
      Notice_Len        : Natural range 0 .. 96 := 0;
   end record;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := False);
   procedure Shutdown (V : in out View_State);

   function All_Icons_Loaded (V : View_State) return Boolean;
   procedure Set_Notice (V : in out View_State; Text : String);
   procedure Clear_Notice (V : in out View_State);

   procedure Render
     (V      : aliased in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Area   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : out Host_Action);

   procedure Handle_Pointer
     (V       : in out View_State;
      Map     : in out CuBit.UI.Controls.Control_Map;
      Target  : CuBit.UI.Controls.Control_ID;
      PAction : CuBit.UI.Controls.Pointer_Action;
      X, Y    : Natural;
      Handled : out Boolean;
      Action  : out Host_Action;
      Now_Ms  : Interfaces.Unsigned_64 := 0);

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Handled : out Boolean);

   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Text
     (V       : in out View_State;
      Ch      : Character;
      Handled : out Boolean);

   function Next_Tooltip_Deadline (V : View_State) return Interfaces.Unsigned_64;
   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Interfaces.Unsigned_64;
      Damage : out CuBit.UI.Rect);
   procedure Dismiss_Tooltip (V : in out View_State; Damage : out CuBit.UI.Rect);
end Signal_View;
