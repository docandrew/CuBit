------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG & CuBit.UI.Boxes view for CuBit Amp — WinAmp-inspired
--  Music Player & Internet Radio (music.app, APP-010.11):
--  Top LCD Deck (7-segment timer, 16-band spectrum analyzer, track metadata,
--  cover art, 3D seek/transport/volume/balance + CuBit Isometric icons) +
--  10-Band Graphic Equalizer + Sources / Internet Radio + Playlist Table +
--  Contextual Help + Auto-Sized Add Station Modal.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tables;
with CuBit.UI.Tooltips;
with Music_Model;

package Music_View is
   package B            renames CuBit.UI.Boxes;
   package Filter_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 48);
   package Name_Edits   is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 64);
   package URL_Edits    is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 128);

   FULL_WIDTH  : constant Positive := 780;
   FULL_HEIGHT : constant Positive := 580;
   MINI_WIDTH  : constant Positive := 560;
   MINI_HEIGHT : constant Positive := 240;

   type Host_Action is
     (Action_None,
      Action_Now_Playing_Changed,
      Action_Seek,
      Action_Layout_Changed,
      Action_Stations_Changed,
      Action_Open_Folder,
      Action_Open_File,
      Action_Import_Stations,
      Action_Reset_Stations,
      Action_Export_M3U,
      Action_Close);

   Cover_Max_Side : constant Positive := 128;
   type Cover_Pixel_Array is array (Natural range <>) of Unsigned_32;

   type Add_Modal_Field is (Field_Name, Field_Genre, Field_URL);

   --  Cached CuBit Isometric icons (decoded once in Initialize).
   type Small_Icon_Kind is
     (Icon_Music,
      Icon_Mixer,
      Icon_Volume,
      Icon_Volume_Muted,
      Icon_Radio,
      Icon_Files,
      Icon_Reset,
      Icon_Save,
      Icon_Spectrum,
      Icon_Media_Prev,
      Icon_Media_Play,
      Icon_Media_Pause,
      Icon_Media_Stop,
      Icon_Media_Next);
   type Small_Icon_Array is
     array (Small_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type Hero_Icon_Kind is (Hero_Music, Hero_Radio, Hero_Files);
   type Hero_Icon_Array is
     array (Hero_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (32);

   type View_State is limited record
      Model            : Music_Model.Model_State;

      --  Canonical CuBit.UI.Boxes layout trees (audited by Test_Audit.Audit_Layout)
      Layout           : B.Tree (Capacity => 224, Text_Capacity => 4_096);
      Modal_Layout     : B.Tree (Capacity => 64,  Text_Capacity => 1_024);

      --  Cached CuBit Isometric artwork
      Small_Icons      : Small_Icon_Array;
      Hero_Icons       : Hero_Icon_Array;
      Icons_Loaded     : Boolean := False;

      --  Tooltips & contextual help modal
      Tips             : aliased CuBit.UI.Tooltips.Tip_Table;
      Tip              : CuBit.UI.Tooltips.Tooltip;
      Help_Dialog      : aliased CuBit.UI.Message_Dialogs.Dialog;
      Help_Art         : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;

      --  Interactive widgets & scroll state
      Menu_State       : CuBit.UI.Menus.Menu_State;
      Split_Pos        : Natural := 0;
      Split_Sized      : Boolean := False;
      Preset_Combo     : CuBit.UI.Combo_Boxes.Combo_State;
      Filter_Edit      : Filter_Edits.Edit_State;
      Filter_Focus     : Boolean := False;
      PL_Cols          : CuBit.UI.Tables.Column_Layout;
      Hovered_Row      : Natural := 0;
      Hovered_Sta      : Natural := 0;
      Station_Top      : Natural := 0;
      Station_Rect     : CuBit.UI.Rect := (0, 0, 0, 0);
      Playlist_Top     : Natural := 0;
      Playlist_Rect    : CuBit.UI.Rect := (0, 0, 0, 0);
      Left_Scroll_Y    : Natural := 0;

      --  Add Radio Station modal (auto-sized CuBit.UI.Boxes Begin_Modal)
      Add_Open         : Boolean := False;
      Add_Focus        : Add_Modal_Field := Field_Name;
      Add_Name         : Name_Edits.Edit_State;
      Add_Genre        : Name_Edits.Edit_State;
      Add_URL          : URL_Edits.Edit_State;
      Add_Err          : String (1 .. 72) := [others => ' '];
      Add_Err_Len      : Natural := 0;

      --  Transient feedback notice (empty at rest per HIG quiet chrome)
      Status_Text      : String (1 .. 96) := [others => ' '];
      Status_Len       : Natural := 0;

      --  Cached decoded album cover artwork (0xAARRGGBB, up to 128x128)
      Cover_Pixels     : Cover_Pixel_Array (0 .. Cover_Max_Side * Cover_Max_Side - 1) := [others => 0];
      Cover_W          : Natural := 0;
      Cover_H          : Natural := 0;
      Has_Cover        : Boolean := False;

      --  Stream exception state (surfaced via exception-only danger badge)
      Stream_Error     : String (1 .. 64) := [others => ' '];
      Stream_Error_Len : Natural := 0;
   end record;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := True);

   procedure Set_Status (V : in out View_State; Msg : String);
   procedure Clear_Status (V : in out View_State);
   procedure Set_Stream_Error (V : in out View_State; Msg : String);
   procedure Clear_Stream_Error (V : in out View_State);
   procedure Set_Cover_Art
     (V      : in out View_State;
      Pixels : Cover_Pixel_Array;
      W, H   : Positive);
   procedure Clear_Cover_Art (V : in out View_State);

   procedure Render
     (V      : aliased in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : out Host_Action);

   procedure Handle_Pointer
     (V       : in out View_State;
      Map     : in out CuBit.UI.Controls.Control_Map;
      Target  : CuBit.UI.Controls.Control_ID;
      PAction : CuBit.UI.Controls.Pointer_Action;
      Handled : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Text
     (V       : in out View_State;
      Text    : String;
      Handled : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Handled : out Boolean);

   --  Contextual help modal & tooltip loop integration
   function Has_Open_Help (V : View_State) return Boolean;
   procedure Handle_Help_Key
     (V       : in out View_State;
      Chord   : CuBit.Keys.Chord;
      Handled : out Boolean);
   procedure Handle_Help_Pointer
     (V       : in out View_State;
      PAction : CuBit.UI.Controls.Pointer_Action;
      X, Y    : Natural;
      Handled : out Boolean);
   procedure Update_Tooltip_Pointer
     (V      : in out View_State;
      Map    : CuBit.UI.Controls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect);
   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64;
   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect);
   procedure Dismiss_Tooltip (V : in out View_State; Damage : out CuBit.UI.Rect);
end Music_View;
