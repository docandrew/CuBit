------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  3-pane Alloy 3D-beveled UI view for CuBit Mail & Contacts (mail.app).
--  Strictly uses existing CuBit.UI / CuBit.UI.Widgets primitives.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Controls;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.State;
with Mail_Model;

package Mail_View is
   package Field_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 160);

   type Host_Action is (Action_None, Action_State_Changed, Action_Close);

   type Focus_Field is
     (Focus_None, Focus_Search, Focus_Reply,
      Focus_Compose_To, Focus_Compose_Subj, Focus_Compose_Body);

   type View_State is record
      Model        : Mail_Model.App_State;
      Menu_State   : CuBit.UI.Menus.Menu_State;
      Search_Edit  : Field_Edits.Edit_State;
      Reply_Edit   : Field_Edits.Edit_State;
      Comp_To_Edit : Field_Edits.Edit_State;
      Comp_Subj    : Field_Edits.Edit_State;
      Comp_Body    : Field_Edits.Edit_State;
      Focus        : Focus_Field := Focus_None;
   end record;

   procedure Initialize (V : out View_State; Seed_Demo : Boolean := False);

   procedure Render
     (V        : in out View_State;
      C        : CuBit.UI.Canvas;
      UI_St    : in out CuBit.UI.State.UI_State;
      Controls : in out CuBit.UI.Controls.Control_Map;
      Bounds   : CuBit.UI.Rect;
      Damage   : CuBit.UI.Rect;
      Colors   : CuBit.UI.Theme;
      Action   : out Host_Action);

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

   procedure Handle_Pointer
     (V        : in out View_State;
      Controls : in out CuBit.UI.Controls.Control_Map;
      Hit      : CuBit.UI.Controls.Control_ID;
      Act      : CuBit.UI.Controls.Pointer_Action;
      X, Y     : Natural;
      Handled  : out Boolean;
      Host_Act : out Host_Action);

end Mail_View;
