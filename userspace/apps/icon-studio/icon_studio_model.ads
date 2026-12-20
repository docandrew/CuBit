------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Platform-independent state & editing engine for CuBit Icon Studio (.cvif)
--
--  @description
--  Shared by both the Linux SDL2 host (tools/icon-studio) and the native
--  CuBit app (userspace/apps/icon-studio). Zero dynamic allocation in the
--  icon editing model: supports polygons, rounded rects, circles, polylines,
--  quadratic/cubic Bezier paths with draggable anchor & control handles,
--  layer reordering, undo stack, live byte-size encoding, and pack browsing.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.CVIF;
with CuBit.CVIF.Codec;

package Icon_Studio_Model is
   package CV renames CuBit.CVIF;
   package CC renames CuBit.CVIF.Codec;

   type Tool_Kind is
     (Tool_Select,
      Tool_Polygon,
      Tool_RRect,
      Tool_Circle,
      Tool_Polyline,
      Tool_Bezier_Fill,
      Tool_Bezier_Stroke);

   type Grid_Mode is (Grid_Square, Grid_Isometric, Grid_Off);
   type Left_Tab is (Tab_Layers, Tab_Pack);
   type Color_Slot is (Slot_C0, Slot_C1, Slot_Ink);

   type Handle_Role is
     (Handle_None,
      Handle_Vertex,      --  Polygon / Polyline vertex (Index = 1..Count)
      Handle_Origin,      --  RRect (X,Y) / Circle center / Bezier Start (X,Y)
      Handle_Extent,      --  RRect (X+W, Y+H) / Circle rim (X+R, Y)
      Handle_Seg_End,     --  Bezier segment endpoint (X, Y)
      Handle_Seg_C1,      --  Bezier Quad/Cubic control point 1 (CX1, CY1)
      Handle_Seg_C2);     --  Bezier Cubic control point 2 (CX2, CY2)

   type Handle_Ref is record
      Role  : Handle_Role := Handle_None;
      Index : Natural     := 0;  --  Vertex index or 1-based offset within Cmd's segments
   end record;

   Max_Undo : constant := 24;
   type Undo_Ring is array (1 .. Max_Undo) of CV.Icon_Program;

   --  Precision Workstation palette (matches assets/desktop-icons/make.py).
   Palette_Count : constant := 20;
   type Palette_Colors is array (1 .. Palette_Count) of CV.Color;
   Workstation_Palette : constant Palette_Colors :=
     [16#F6F8FA#, 16#D2DAE2#, 16#97A5B4#, 16#5B6A7A#,  --  Alloy
      16#596878#, 16#374350#, 16#222B34#, 16#18222C#,  --  Slate / Ink
      16#7CE2EF#, 16#2693A8#, 16#18687A#, 16#C6B0FF#,  --  Teal + Violet Hi
      16#805CE6#, 16#5638B5#, 16#FFE294#, 16#E2A236#,  --  Violet + Brass
      16#7EE3AF#, 16#2EA06C#, 16#FF9B8F#, 16#D24B3F#]; --  Emerald + Crimson

   type Studio_State is record
      Program        : CV.Icon_Program := CV.Empty_Program;
      Selected_Layer : Natural         := 0;  --  0 = none, 1..Cmd_Count
      Selected_Seg   : Natural         := 0;  --  1-based offset inside Bezier cmd
      Active_Tool    : Tool_Kind       := Tool_Select;
      Grid           : Grid_Mode       := Grid_Isometric;
      Left_Mode      : Left_Tab        := Tab_Layers;
      Active_Color   : Color_Slot      := Slot_C0;
      Dark_Preview   : Boolean         := False;
      Snap_Enabled   : Boolean         := True;

      --  Interactive handle drag & selection state
      Dragging        : Boolean         := False;
      Drag_Handle     : Handle_Ref      := (others => <>);
      Selected_Handle : Handle_Ref      := (others => <>);
      Hover_Handle    : Handle_Ref      := (others => <>);
      Cursor_FX      : CV.Coord        := 192;
      Cursor_FY      : CV.Coord        := 192;
      Cursor_In_Box  : Boolean         := False;

      --  Undo stack (snapshots before destructive/drag edits)
      Undo_Stack     : Undo_Ring       := [others => CV.Empty_Program];
      Undo_Depth     : Natural         := 0;

      --  Encoded size & dirty tracking
      Encoded_Bytes  : Natural         := 0;
      Modified       : Boolean         := False;
      Preview_Dirty  : Boolean         := True;

      --  Active file / icon name & status message
      Icon_Name      : String (1 .. 64)  := [others => ' '];
      Icon_Name_Len  : Natural           := 0;
      Status_Text    : String (1 .. 128) := [others => ' '];
      Status_Len     : Natural           := 0;

      --  Optional loaded pack state (indices into caller-owned Pack_Bytes)
      Pack_Loaded    : Boolean           := False;
      Pack           : CC.Pack_View      := CC.Empty_Pack;
      Pack_Selected  : Natural           := 0;
      Pack_Scroll    : Natural           := 0;
      Layer_Scroll   : Natural           := 0;
   end record;

   procedure Init_Sample_Icon (S : in out Studio_State);
   procedure Reset_Empty (S : in out Studio_State);
   procedure Set_Status (S : in out Studio_State; Msg : String);
   procedure Set_Icon_Name (S : in out Studio_State; Name : String);
   procedure Refresh_Encoded_Size (S : in out Studio_State);

   procedure Push_Undo (S : in out Studio_State);
   procedure Undo (S : in out Studio_State);

   --  Snap a fixed-point coordinate to 1/2-unit (4) or 1-unit (8) when Snap_Enabled.
   function Snap_Coord (V : Integer; Enabled : Boolean) return CV.Coord;

   --  Layer operations
   procedure Add_Shape_At (S : in out Studio_State; Kind : CV.Shape_Kind; FX, FY : CV.Coord);
   procedure Delete_Selected_Layer (S : in out Studio_State);
   procedure Duplicate_Selected_Layer (S : in out Studio_State);
   procedure Move_Selected_Layer (S : in out Studio_State; Delta_Pos : Integer);

   --  Bezier segment helpers on Selected_Layer
   procedure Append_Bezier_Segment
     (S    : in out Studio_State;
      Kind : CV.Segment_Kind;
      FX   : CV.Coord;
      FY   : CV.Coord);
   procedure Delete_Last_Bezier_Segment (S : in out Studio_State);

   --  Style mutations & color query on Selected_Layer
   function Active_Slot_Color (S : Studio_State) return CV.Color;
   procedure Apply_Palette_Color (S : in out Studio_State; Col : CV.Color);
   procedure Set_Gradient_Axis (S : in out Studio_State; Axis : CV.Gradient_Axis);
   procedure Adjust_Silhouette (S : in out Studio_State; Delta_W : Integer);
   procedure Adjust_Stroke_Width (S : in out Studio_State; Delta_W : Integer);
   procedure Adjust_Radius (S : in out Studio_State; Delta_R : Integer);
   procedure Adjust_Alpha (S : in out Studio_State; Delta_A : Integer);
   procedure Toggle_Tintable (S : in out Studio_State);

   --  Nudge Selected_Handle (if selected) or the entire Selected_Layer by
   --  (DX, DY) in 1/8-unit fixed-point coordinates (8 = 1px on 48x48 grid).
   procedure Nudge_Selected (S : in out Studio_State; DX, DY : Integer);
   procedure Clear_Handle_Selection (S : in out Studio_State);

   --  Canvas pointer interactions (FX, FY in 1/8-unit fixed-point design box).
   function Find_Handle_Near
     (S         : Studio_State;
      FX, FY    : CV.Coord;
      Hit_Dist  : Positive := 14) return Handle_Ref;

   procedure Canvas_Pointer_Down (S : in out Studio_State; FX, FY : CV.Coord);
   procedure Canvas_Pointer_Move (S : in out Studio_State; FX, FY : CV.Coord);
   procedure Canvas_Pointer_Up (S : in out Studio_State);

   --  Load single .cvif file or inspect a .cvif pack from raw bytes.
   procedure Load_CVIF_Bytes
     (S      : in out Studio_State;
      Bytes  : CC.Byte_Array;
      Name   : String;
      Status : out CC.Decode_Status)
     with Pre => Bytes'First = 0;

   procedure Select_Pack_Icon
     (S          : in out Studio_State;
      Pack_Bytes : CC.Byte_Array;
      Index      : CC.Pack_Icon_Index;
      Status     : out CC.Decode_Status)
     with Pre => Pack_Bytes'First = 0
            and then CC.Valid_Pack_View (Pack_Bytes, S.Pack)
            and then Index <= S.Pack.Icon_Count;

   procedure Save_To_Bytes
     (S         : Studio_State;
      Out_Bytes : out CC.Byte_Array;
      Written   : out Natural;
      Status    : out CC.Decode_Status)
     with Pre => Out_Bytes'First = 0;
end Icon_Studio_Model;
