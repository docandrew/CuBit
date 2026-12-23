------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant CuBit.UI.Boxes view for camera.app:
--  Toolbar + Expanding Live Camera Stage + Quiet Status Bar with shortcut
--  keycaps and contextual privacy help bubble.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Image;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Focus;
with CuBit.UI.Icons;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with UVC_Types;

package Camera_View is
   package B     renames CuBit.UI.Boxes;
   package Ctrls renames CuBit.UI.Controls;

   type Host_Action is
     (Action_None,
      Action_Toggle_Preview,
      Action_Take_Snapshot,
      Action_Close);

   type Small_Icon_Kind is (Icon_Play, Icon_Stop, Icon_Snapshot);
   type Small_Icon_Array is array (Small_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type Pixel_Buf_Ptr is access CuBit.Image.Pixel_Buffer;

   type Camera_State is record
      Service_Connected : Boolean := False;
      Camera_Present    : Boolean := False;
      Streaming         : Boolean := False;
      Has_Frame         : Boolean := False;
      Frame_W           : Natural := 0;
      Frame_H           : Natural := 0;
      FPS               : Natural := 0;
      Format            : UVC_Types.Pixel_Format := UVC_Types.Format_Unknown;
      UVC_Ver           : UVC_Types.UVC_Version := UVC_Types.UVC_Unknown;
      Vendor_ID         : Interfaces.Unsigned_16 := 0;
      Product_ID        : Interfaces.Unsigned_16 := 0;
      Frame_Count       : Interfaces.Unsigned_64 := 0;
      Snapshot_Count    : Natural := 0;
      Notice            : String (1 .. 96) := [others => ' '];
      Notice_Len        : Natural range 0 .. 96 := 0;
      Notice_Is_Error   : Boolean := False;
      Frame_Pixels      : Pixel_Buf_Ptr := null;
   end record;

   procedure Set_Notice (S : in out Camera_State; Text : String; Is_Error : Boolean := False);

   type View_State is limited record
      State            : Camera_State;
      Layout           : B.Tree (Capacity => 128, Text_Capacity => 4_096);
      Stage_Area       : CuBit.UI.Rect := (0, 0, 0, 0);
      Icons_Loaded     : Boolean := False;
      Small_Icons      : Small_Icon_Array;
      Empty_Icon       : aliased CuBit.UI.Icons.Icon_Object (48);
      Help_Art         : aliased CuBit.UI.Context_Help.Cache;
      Help_Dialog      : aliased CuBit.UI.Message_Dialogs.Dialog;
      Tips             : aliased CuBit.UI.Tooltips.Tip_Table;
      Tip              : CuBit.UI.Tooltips.Tooltip;
      Focus            : aliased CuBit.UI.Focus.Focus_State;
      Activate_Help_ID : Ctrls.Control_ID := Ctrls.NO_CONTROL;
   end record;

   procedure Initialize (V : in out View_State);

   procedure Render
     (V      : aliased in out View_State;
      C      : CuBit.UI.Canvas;
      Full   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out Ctrls.Control_Map;
      Action : out Host_Action);

   procedure Handle_Key
     (V       : in out View_State;
      Chord   : CuBit.Keys.Chord;
      Handled : out Boolean;
      Action  : out Host_Action);

end Camera_View;
