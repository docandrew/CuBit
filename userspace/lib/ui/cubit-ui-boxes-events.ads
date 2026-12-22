------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Toolkit-owned Focus Manager, keyboard traversal, and automatic text /
--  clipboard / wheel / table event routing for CuBit.UI.Boxes (UI-066.3).
--
--  @description
--  Apps call Process_Event inside Handle_Event (before app-specific shortcuts)
--  and inspect the returned Semantic_Event. Zero kernel IPC dependencies so
--  the exact same routing code runs in hosted tests (tests/ui-fuzz) and live
--  CuBit apps (with native clipboard hooks plugged in from CuBit.UI.App).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Controls;
with CuBit.UI.Focus;
with CuBit.UI.Input;

package CuBit.UI.Boxes.Events is
   package Ctl renames CuBit.UI.Controls;
   package BR  renames CuBit.UI.Boxes.Render;

   type Clipboard_Copy_Fn is access procedure (Text : String);
   type Clipboard_Paste_Fn is access procedure (Text : out String; Length : out Natural);

   type Event_Hooks is record
      Extras          : BR.Render_Extras := BR.No_Extras;
      Clipboard_Copy  : Clipboard_Copy_Fn := null;
      Clipboard_Paste : Clipboard_Paste_Fn := null;
   end record;

   type Semantic_Kind is
     (Semantic_None,
      Semantic_Activated,
      Semantic_Text_Changed,
      Semantic_Submitted,
      Semantic_Selection_Changed,
      Semantic_Sort_Changed,
      Semantic_Focus_Changed);

   type Event_Result is record
      Consumed      : Boolean        := False;
      Needs_Repaint : Boolean        := False;
      Kind          : Semantic_Kind  := Semantic_None;
      Target_ID     : Ctl.Control_ID := Ctl.NO_CONTROL;
      Row_Index     : Natural        := 0;
   end record;

   function Target_Key (R : Event_Result) return Ctl.Widget_Key is
     (Ctl.From_Control_ID (R.Target_ID)) with Inline;

   --  Route one input event through toolkit focus, text inputs, multiline
   --  editors, keyboard activation, and table row/header interactions.
   --  When Result.Consumed is True, apps must not treat the key as an
   --  application-level single-key shortcut.
   procedure Process_Event
     (T      : Tree;
      Map    : in out Ctl.Control_Map;
      Focus  : in out CuBit.UI.Focus.Focus_State;
      Event  : CuBit.UI.Input.Input_Event;
      Hooks  : Event_Hooks;
      Result : out Event_Result);
end CuBit.UI.Boxes.Events;
