------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Shared CuBit.UI widget-toolkit view for CuBit Icon Studio (.cvif)
--
--  @description
--  Renders the full Icon Studio interface using CuBit.UI, CuBit.UI.Menus,
--  CuBit.UI.Message_Dialogs, CuBit.UI.Widgets, CuBit.UI.Tables,
--  CuBit.UI.Icons, and CuBit.UI.Keycaps:
--    - Native CuBit menubar (File: New, Open, Save, Save Single Icon As,
--      Save Pack, Save Pack As, Quit; Edit; View)
--    - Top 3D-beveled toolbar (quick file actions, undo, tools, grid)
--    - Left pane: Layers table (+ Bezier segment controls) / Pack browser
--    - Center pane: Interactive 48x48 snapped vector canvas with 2:1 CAD
--      isometric grid and draggable vertex & Bezier tangent handles
--    - Right pane: Live 16/24/32/48/64px multi-size preview strip + Precision
--      Workstation palette & gradient/silhouette/stroke/alpha inspector
--    - Bottom non-clickable metadata status bar with target & live byte count
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.CVIF;
with CuBit.CVIF.Codec;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Menus;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with Icon_Studio_Model;

package Icon_Studio_View is
   package M  renames Icon_Studio_Model;
   package CC renames CuBit.CVIF.Codec;

   type Host_Action is
     (Action_None,
      Action_Open_Path,
      Action_Save,
      Action_Save_Single_As,
      Action_Save_Pack,
      Action_Save_Pack_As,
      Action_Quit);

   type Prompt_Mode is
     (Prompt_None,
      Prompt_Open,
      Prompt_Save_Single_As,
      Prompt_Save_Pack_As);

   type View_State is record
      Studio             : M.Studio_State;
      Menu_State         : CuBit.UI.Menus.Menu_State;
      Dialog             : CuBit.UI.Message_Dialogs.Dialog;
      Dialog_Mode        : Prompt_Mode   := Prompt_None;
      Dialog_Path        : String (1 .. 512) := [others => ' '];
      Dialog_Path_Len    : Natural       := 0;
      Current_Path       : String (1 .. 512) := [others => ' '];
      Current_Path_Len   : Natural       := 0;
      Single_Dir         : String (1 .. 512) := [others => ' '];
      Single_Dir_Len     : Natural       := 0;
      Prev_64            : CuBit.UI.Icons.Icon_Object (Max_Edge => 64);
      Prev_48            : CuBit.UI.Icons.Icon_Object (Max_Edge => 48);
      Prev_32            : CuBit.UI.Icons.Icon_Object (Max_Edge => 32);
      Prev_24            : CuBit.UI.Icons.Icon_Object (Max_Edge => 24);
      Prev_16            : CuBit.UI.Icons.Icon_Object (Max_Edge => 16);
      Win_Rect           : CuBit.UI.Rect := (0, 0, 0, 0);
      Canvas_Box         : CuBit.UI.Rect := (0, 0, 0, 0);
      Pointer_X          : Natural       := 0;
      Pointer_Y          : Natural       := 0;
      Show_Dark_UI       : Boolean       := False;
      --  Cached canvas raster so idle pointer motion never re-rasterizes CVIF.
      Canvas_Cache_Edge  : Natural       := 0;
      Canvas_Cache_Dark  : Boolean       := False;
      Canvas_Cache_Dirty : Boolean       := True;
      Canvas_Grid        : CuBit.CVIF.Pixel_Grid
        (0 .. CuBit.CVIF.Max_Render_Edge - 1, 0 .. CuBit.CVIF.Max_Render_Edge - 1) :=
        [others => [others => 0]];
   end record;

   procedure Initialize (V : in out View_State);

   --  Inform the view of the active file/pack path and default directory for
   --  single-icon exports so Save As / Open dialogs pre-fill sensible paths.
   procedure Set_Current_Path
     (V          : in out View_State;
      Path       : String;
      Single_Dir : String := "");

   function Dialog_Path_Text (V : View_State) return String;
   function Has_Overlay (V : View_State) return Boolean;
   function Is_Menu_Open (V : View_State) return Boolean;
   function Is_Dialog_Open (V : View_State) return Boolean;
   function Is_Menu_Control (Target : CuBit.UI.Controls.Control_ID) return Boolean;

   procedure Open_Save_Single_Prompt (V : in out View_State);
   procedure Open_Save_Pack_Prompt (V : in out View_State);
   procedure Open_File_Prompt (V : in out View_State);
   procedure Set_Alt_Held (V : in out View_State; Held : Boolean);

   --  Render the complete Icon Studio UI (menubar, toolbar, 3 panes, status
   --  bar, and modal dialog overlay) and process widget activations.
   procedure Render
     (V          : in out View_State;
      C          : CuBit.UI.Canvas;
      St         : in out CuBit.UI.State.UI_State;
      Controls   : in out CuBit.UI.Controls.Control_Map;
      Damage     : CuBit.UI.Rect;
      Colors     : CuBit.UI.Theme;
      Pack_Bytes : CC.Byte_Array;
      Action     : out Host_Action)
     with Pre => Pack_Bytes'First = 0;

   --  Unified event handlers for modal dialogs, menubar, shortcuts, and canvas.
   procedure Handle_Pointer
     (V        : in out View_State;
      Map      : in out CuBit.UI.Controls.Control_Map;
      X, Y     : Natural;
      Action_P : CuBit.UI.Controls.Pointer_Action;
      Handled  : out Boolean;
      Action   : out Host_Action);

   procedure Handle_Key
     (V       : in out View_State;
      Pressed : CuBit.Keys.Chord;
      Handled : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Text
     (V       : in out View_State;
      Text    : String;
      Handled : out Boolean);

   --  Direct canvas pointer helpers (also invoked internally by Handle_Pointer).
   function Handle_Canvas_Down (V : in out View_State; PX, PY : Natural) return Boolean;
   function Handle_Canvas_Move (V : in out View_State; PX, PY : Natural) return Boolean;
   procedure Handle_Canvas_Up (V : in out View_State);
end Icon_Studio_View;
