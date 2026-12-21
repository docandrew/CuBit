------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  First-class CuBit UI Toolkit Node Graph widget and container chrome.
--
--  @description
--  Provides a reusable, zoomable, pannable 2D node-graph surface and themed
--  3D beveled node container chrome for any CuBit application:
--    - Integer fixed-point camera (Pan_X, Pan_Y, Zoom 50%..200%) with
--      zoom-toward-cursor and Fit_Bounds;
--    - Fast scaled major/minor dot-grid canvas background;
--    - Smooth 24-segment cubic Bezier wires with drop shadows, directional
--      flow chevrons, hover glow, and 3D circular port sockets;
--    - Themed 3D beveled node containers with subtle vertical title-bar
--      gradients, colored accent rails, varying typography sizes, and a
--      recessed Body_Rect that hosts any CuBit.UI child widget;
--    - Crisp colorful procedural vector icons for toolbars and node headers;
--    - Layered topological DAG Auto_Layout supporting variable node sizes.
--
--  Zero heap allocations, zero floating-point math; designed for sub-ms
--  immediate-mode rendering on CuBit software and GPU canvases.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Icons;

package CuBit.UI.Node_Graphs is

   subtype Zoom_Percent is Positive range 50 .. 200;
   Default_Zoom : constant Zoom_Percent := 100;
   Zoom_Step    : constant := 10;

   type Viewport is record
      Pan_X : Integer := 0;
      Pan_Y : Integer := 0;
      Zoom  : Zoom_Percent := Default_Zoom;
   end record;

   --  Semantic tone for node containers (selects mild title gradient + rail).
   type Node_Tone is
     (Tone_Live,      --  emerald-slate: pure/read-only live reactive node
      Tone_Frozen,    --  violet-slate: pinned immutable snapshot node
      Tone_Input,     --  cyan-slate: interactive static/live parameter input
      Tone_Stale,     --  amber-slate: effectful node awaiting explicit run
      Tone_Stream,    --  blue-slate: live stream / process / build node
      Tone_Error,     --  coral-slate: diagnostic / error node
      Tone_Neutral);  --  standard alloy dark slate

   --  Colorful procedural 12x12 vector icons for node chrome and toolbars.
   type Node_Icon is
     (Icon_Live,
      Icon_Frozen,
      Icon_Stale,
      Icon_Input,
      Icon_Table,
      Icon_Edit,
      Icon_Filter,
      Icon_Process,
      Icon_Stream,
      Icon_Error,
      Icon_Tidy,
      Icon_Zoom_In,
      Icon_Zoom_Out,
      Icon_Fit,
      Icon_Add,
      Icon_Pin,
      Icon_Run,
      Icon_Sort_Asc,
      Icon_Sort_Desc,
      Icon_Expand,
      Icon_Delete,
      Icon_Undo,
      Icon_Shield,
      Icon_Lock,
      Icon_Globe,
      Icon_Key);

   --  Visual style for translucent world-space boundary / Venn regions.
   type Boundary_Style is
     (Boundary_Venn,      --  soft translucent wash + dashed perimeter (overlapping Venn sets)
      Boundary_Membrane,  --  double-walled solid 3D membrane perimeter (strict isolation)
      Boundary_Group);    --  subtle dashed grouping container (racks / clusters / subnets)

   type Node_Metrics is record
      Frame       : Rect := (others => 0);      --  Screen-space clipped frame
      Header      : Rect := (others => 0);      --  Node-local logical header rect (for Node_Canvas)
      Body_Area   : Rect := (others => 0);      --  Node-local logical body rect (for Node_Canvas)
      Resize_Grip : Rect := (others => 0);      --  Node-local logical corner grip rect
      Node_Canvas : Canvas;                     --  Scaled sub-canvas (0..World_W, 0..World_H)
      Screen_X    : Integer := 0;
      Screen_Y    : Integer := 0;
      Zoom_Num    : Client_Canvas_Geometry.Component := 1;
      Zoom_Den    : Client_Canvas_Geometry.Component := 1;
      Out_Port_X  : Integer := 0;
      Out_Port_Y  : Integer := 0;
      In_Port_X   : Integer := 0;
      In_Port_Y   : Integer := 0;
      Visible     : Boolean := False;
   end record;

   --  Map a node-local logical Rect (drawn on M.Node_Canvas) to clipped screen
   --  coordinates inside Bounds for accurate hit-testing at any zoom level.
   function To_Screen (M : Node_Metrics; Local_R : Rect; Bounds : Rect) return Rect;

   ---------------------------------------------------------------------------
   --  Camera & coordinate transforms (world space <-> screen space)
   ---------------------------------------------------------------------------
   function World_To_Screen_X (V : Viewport; Bounds : Rect; WX : Integer) return Integer;
   function World_To_Screen_Y (V : Viewport; Bounds : Rect; WY : Integer) return Integer;
   function Screen_To_World_X (V : Viewport; Bounds : Rect; SX : Integer) return Integer;
   function Screen_To_World_Y (V : Viewport; Bounds : Rect; SY : Integer) return Integer;
   function Scale (V : Viewport; World_Size : Natural) return Natural;

   --  Zoom in or out by Delta_Percent keeping world point under (CX, CY) fixed.
   procedure Zoom_At
     (V             : in out Viewport;
      Bounds        : Rect;
      Cursor_X      : Natural;
      Cursor_Y      : Natural;
      Delta_Percent : Integer);

   --  Center and zoom V so the world bounding box fits neatly inside Bounds.
   procedure Fit_Bounds
     (V                      : in out Viewport;
      Bounds                 : Rect;
      Min_X, Min_Y           : Integer;
      Max_X, Max_Y           : Integer;
      Padding                : Natural := 32);

   ---------------------------------------------------------------------------
   --  Canvas background, Bezier wires, ports & procedural icons
   ---------------------------------------------------------------------------
   procedure Draw_Background
     (C      : Canvas;
      Bounds : Rect;
      V      : Viewport;
      Base   : Color;
      Grid   : Color;
      Major  : Color);

   procedure Draw_Icon
     (C      : Canvas;
      X, Y   : Natural;
      Kind   : Node_Icon;
      Accent : Color);

   procedure Draw_Icon_Button
     (C       : Canvas;
      R       : Rect;
      Colors  : Theme;
      Kind    : Node_Icon;
      Accent  : Color;
      Hot     : Boolean;
      Active  : Boolean := False;
      Pressed : Boolean := False);

   procedure Draw_Port
     (C      : Canvas;
      Bounds : Rect;
      CX, CY : Integer;
      Fill   : Color;
      Hot    : Boolean := False);

   --  Smooth cubic Bezier curve from (X1, Y1) to (X2, Y2) with soft glow,
   --  drop shadow, midpoint directional chevron, and circular end sockets.
   --  When Dip_Y /= 0, drapes as a C1-smooth two-arc patch cord through
   --  ((X1 + X2) / 2, Dip_Y) so skip-column cables arc gracefully below cards.
   procedure Draw_Bezier_Wire
     (C          : Canvas;
      Bounds     : Rect;
      X1, Y1     : Integer;
      X2, Y2     : Integer;
      Wire_Color : Color;
      Hot        : Boolean := False;
      Show_Ports : Boolean := True;
      Dip_Y      : Integer := 0);

   --  Draw a world-space translucent boundary / membrane / Venn-diagram region
   --  with a floating 3D beveled title pill. Multiple overlapping Boundary_Venn
   --  regions alpha-blend naturally in their intersections!
   procedure Draw_Boundary_Region
     (C        : Canvas;
      Bounds   : Rect;
      V        : Viewport;
      World_X  : Integer;
      World_Y  : Integer;
      World_W  : Positive;
      World_H  : Positive;
      Accent   : Color;
      Style    : Boundary_Style;
      Label    : String;
      Subtitle : String := "";
      Colors   : Theme;
      Selected : Boolean := False);

   --  Draw a themed 3D beveled toolkit node container with drop shadow,
   --  mild vertical title-bar gradient, left accent rail, icon, and title;
   --  returns Header and recessed Body_Area for hosting any CuBit.UI widget.
   --  When Accent_Override /= 0, derives header/rail accents from that RGB color.
   procedure Draw_Node_Container
     (C               : Canvas;
      Bounds          : Rect;
      V               : Viewport;
      World_X         : Integer;
      World_Y         : Integer;
      World_W         : Positive;
      World_H         : Positive;
      Tone            : Node_Tone;
      Icon            : Node_Icon;
      Badge           : String;
      Title           : String;
      Type_Tag        : String;
      Colors          : Theme;
      Selected        : Boolean := False;
      Hovered         : Boolean := False;
      Right_Reserve   : Natural := 0;
      Metrics         : out Node_Metrics;
      Accent_Override : Color := 0;
      Custom_Icon     : access CuBit.UI.Icons.Icon_Object := null);

   ---------------------------------------------------------------------------
   --  Layered topological DAG Auto_Layout (variable node sizes)
   ---------------------------------------------------------------------------
   Maximum_Layout_Nodes : constant := 32;
   subtype Layout_Count is Natural range 0 .. Maximum_Layout_Nodes;
   subtype Layout_Index is Positive range 1 .. Maximum_Layout_Nodes;
   Maximum_Node_Deps : constant := 8;
   type Dep_Index_Array is array (1 .. Maximum_Node_Deps) of Layout_Count;

   type Layout_Node is record
      Active    : Boolean := False;
      Width     : Positive := 280;
      Height    : Positive := 120;
      Dep_Count : Natural range 0 .. Maximum_Node_Deps := 0;
      Deps      : Dep_Index_Array := [others => 0];
      X         : Integer := 0;
      Y         : Integer := 0;
   end record;
   type Layout_Array is array (Layout_Index) of Layout_Node;

   procedure Auto_Layout
     (Nodes   : in out Layout_Array;
      Count   : Layout_Count;
      Col_Gap : Positive := 76;
      Row_Gap : Positive := 26;
      Margin  : Natural := 28);

end CuBit.UI.Node_Graphs;
