------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package body Icon_Studio_Model is
   use type CV.Shape_Kind, CV.Segment_Kind, CV.Gradient_Axis, CC.Decode_Status;

   function Clamp_Coord (V : Integer) return CV.Coord is
     (if V < CV.Coord'First then CV.Coord'First
      elsif V > CV.Coord'Last then CV.Coord'Last
      else CV.Coord (V));

   function Snap_Coord (V : Integer; Enabled : Boolean) return CV.Coord is
   begin
      if not Enabled then
         return Clamp_Coord (V);
      end if;
      --  Snap to 0.5-unit (4/8) increments for crisp isometric & icon geometry.
      declare
         Step : constant Integer := 4;
         S    : constant Integer :=
           (if V >= 0 then ((V + Step / 2) / Step) * Step
            else ((V - Step / 2) / Step) * Step);
      begin
         return Clamp_Coord (S);
      end;
   end Snap_Coord;

   procedure Set_Status (S : in out Studio_State; Msg : String) is
      N : constant Natural := Natural'Min (Msg'Length, S.Status_Text'Length);
   begin
      S.Status_Text := [others => ' '];
      if N > 0 then
         S.Status_Text (1 .. N) := Msg (Msg'First .. Msg'First + N - 1);
      end if;
      S.Status_Len := N;
   end Set_Status;

   procedure Set_Icon_Name (S : in out Studio_State; Name : String) is
      N : constant Natural := Natural'Min (Name'Length, S.Icon_Name'Length);
   begin
      S.Icon_Name := [others => ' '];
      if N > 0 then
         S.Icon_Name (1 .. N) := Name (Name'First .. Name'First + N - 1);
      end if;
      S.Icon_Name_Len := N;
   end Set_Icon_Name;

   procedure Refresh_Encoded_Size (S : in out Studio_State) is
      Buf : CC.Byte_Array (0 .. CC.Max_Icon_Bytes - 1);
      W   : Natural;
      St  : CC.Decode_Status;
   begin
      CC.Encode_Icon (S.Program, Buf, W, St);
      if St = CC.OK then
         S.Encoded_Bytes := W;
      else
         S.Encoded_Bytes := 0;
      end if;
      S.Preview_Dirty := True;
   end Refresh_Encoded_Size;

   procedure Push_Undo (S : in out Studio_State) is
   begin
      if S.Undo_Depth < Max_Undo then
         S.Undo_Depth := S.Undo_Depth + 1;
         S.Undo_Stack (S.Undo_Depth) := S.Program;
      else
         for I in 1 .. Max_Undo - 1 loop
            S.Undo_Stack (I) := S.Undo_Stack (I + 1);
         end loop;
         S.Undo_Stack (Max_Undo) := S.Program;
      end if;
   end Push_Undo;

   procedure Undo (S : in out Studio_State) is
   begin
      if S.Undo_Depth = 0 then
         Set_Status (S, "Nothing to undo");
         return;
      end if;
      S.Program := S.Undo_Stack (S.Undo_Depth);
      S.Undo_Depth := S.Undo_Depth - 1;
      if S.Selected_Layer > S.Program.Cmd_Count then
         S.Selected_Layer := S.Program.Cmd_Count;
      end if;
      S.Selected_Seg := 0;
      S.Selected_Handle := (Handle_None, 0);
      S.Dragging := False;
      S.Modified := True;
      Refresh_Encoded_Size (S);
      Set_Status (S, "Undid last edit");
   end Undo;

   --  Compact segment pool after deleting/modifying a Bezier command.
   procedure Compact_Segments (P : in out CV.Icon_Program) is
      New_Segs  : CV.Path_Segment_Pool := [others => <>];
      New_Total : CV.Pool_Segment_Count := 0;
   begin
      for I in 1 .. P.Cmd_Count loop
         if P.Cmds (I).Kind in CV.Shape_Bezier_Fill | CV.Shape_Bezier_Stroke then
            declare
               Old_First : constant CV.Pool_Segment_Index := P.Cmds (I).Seg_First;
               Cnt       : constant CV.Segment_Count := P.Cmds (I).Seg_Count;
            begin
               if Cnt > 0 and then New_Total + Cnt <= CV.Max_Icon_Segments then
                  P.Cmds (I).Seg_First := New_Total + 1;
                  for K in 0 .. Cnt - 1 loop
                     New_Total := New_Total + 1;
                     New_Segs (New_Total) := P.Segs (Old_First + K);
                  end loop;
               else
                  P.Cmds (I).Seg_First := 1;
                  P.Cmds (I).Seg_Count := 0;
               end if;
            end;
         end if;
      end loop;
      P.Segs := New_Segs;
      P.Seg_Total := New_Total;
   end Compact_Segments;

   procedure Init_Sample_Icon (S : in out Studio_State) is
      C : CV.Command;
   begin
      S.Program := CV.Empty_Program;
      S.Program.Ink := CV.Default_Ink;
      S.Program.Tintable := False;

      --  Layer 1: Machined alloy rounded slab
      C := (others => <>);
      C.Kind := CV.Shape_RRect;
      C.X := 48; C.Y := 48; C.W := 288; C.H := 288; C.Radius := 44;
      C.C0 := 16#F6F8FA#; C.C1 := 16#97A5B4#; C.Axis := CV.Diagonal;
      C.Silhouette := 20;
      S.Program.Cmds (1) := C;

      --  Layer 2: Cubic Bezier teal wave crest with inner hole
      C := (others => <>);
      C.Kind := CV.Shape_Bezier_Fill;
      C.X := 88; C.Y := 232;
      C.C0 := 16#7CE2EF#; C.C1 := 16#18687A#; C.Axis := CV.Vertical;
      C.Silhouette := 14;
      C.Seg_First := 1;
      C.Seg_Count := 3;
      S.Program.Segs (1) :=
        (Kind => CV.Seg_Cubic_To, CX1 => 112, CY1 => 96, CX2 => 272, CY2 => 96, X => 296, Y => 232);
      S.Program.Segs (2) :=
        (Kind => CV.Seg_Cubic_To, CX1 => 260, CY1 => 304, CX2 => 124, CY2 => 304, X => 88, Y => 232);
      S.Program.Segs (3) := (Kind => CV.Seg_Close, others => <>);
      S.Program.Cmds (2) := C;

      --  Layer 3: Violet Bezier highlight curve
      C := (others => <>);
      C.Kind := CV.Shape_Bezier_Stroke;
      C.X := 116; C.Y := 196;
      C.Width := 16;
      C.C0 := 16#C6B0FF#; C.C1 := 16#805CE6#; C.Axis := CV.Horizontal;
      C.Silhouette := 0;
      C.Seg_First := 4;
      C.Seg_Count := 2;
      S.Program.Segs (4) :=
        (Kind => CV.Seg_Quad_To, CX1 => 192, CY1 => 112, X => 268, Y => 196, others => <>);
      S.Program.Segs (5) :=
        (Kind => CV.Seg_Quad_To, CX1 => 192, CY1 => 256, X => 116, Y => 196, others => <>);
      S.Program.Cmds (3) := C;

      --  Layer 4: Brass specular dot
      C := (others => <>);
      C.Kind := CV.Shape_Circle;
      C.X := 192; C.Y := 176; C.Radius := 28;
      C.C0 := 16#FFE294#; C.C1 := 16#E2A236#; C.Axis := CV.Diagonal;
      C.Silhouette := 12;
      S.Program.Cmds (4) := C;

      S.Program.Cmd_Count := 4;
      S.Program.Seg_Total := 5;
      S.Selected_Layer := 2;
      S.Selected_Seg := 1;
      S.Selected_Handle := (Handle_None, 0);
      S.Undo_Depth := 0;
      S.Modified := False;
      Set_Icon_Name (S, "untitled.cvif");
      Refresh_Encoded_Size (S);
      Set_Status (S, "Drag Bezier handles or pick a tool to edit");
   end Init_Sample_Icon;

   procedure Reset_Empty (S : in out Studio_State) is
   begin
      Push_Undo (S);
      S.Program := CV.Empty_Program;
      S.Selected_Layer := 0;
      S.Selected_Seg := 0;
      S.Selected_Handle := (Handle_None, 0);
      S.Dragging := False;
      S.Modified := True;
      Set_Icon_Name (S, "new-icon.cvif");
      Refresh_Encoded_Size (S);
      Set_Status (S, "Created empty 48x48 CVIF canvas");
   end Reset_Empty;

   procedure Add_Shape_At (S : in out Studio_State; Kind : CV.Shape_Kind; FX, FY : CV.Coord) is
      C  : CV.Command := (others => <>);
      SX : constant CV.Coord := Snap_Coord (FX, S.Snap_Enabled);
      SY : constant CV.Coord := Snap_Coord (FY, S.Snap_Enabled);
   begin
      if S.Program.Cmd_Count = CV.Max_Commands then
         Set_Status (S, "Layer limit reached (64 commands)");
         return;
      end if;
      Push_Undo (S);
      C.Kind := Kind;
      C.C0 := 16#7CE2EF#;
      C.C1 := 16#18687A#;
      C.Axis := CV.Vertical;
      C.Alpha := 255;
      C.Silhouette := 16;

      case Kind is
         when CV.Shape_Polygon =>
            C.Count := 4;
            C.Verts (1) := (Clamp_Coord (SX), Clamp_Coord (SY - 48));
            C.Verts (2) := (Clamp_Coord (SX + 56), Clamp_Coord (SY));
            C.Verts (3) := (Clamp_Coord (SX), Clamp_Coord (SY + 48));
            C.Verts (4) := (Clamp_Coord (SX - 56), Clamp_Coord (SY));

         when CV.Shape_RRect =>
            C.X := Clamp_Coord (SX - 48);
            C.Y := Clamp_Coord (SY - 40);
            C.W := 96;
            C.H := 80;
            C.Radius := 16;

         when CV.Shape_Circle =>
            C.X := SX;
            C.Y := SY;
            C.Radius := 44;

         when CV.Shape_Polyline =>
            C.Count := 3;
            C.Width := 16;
            C.Silhouette := 0;
            C.Axis := CV.Solid;
            C.C0 := 16#FFE294#;
            C.C1 := 16#FFE294#;
            C.Verts (1) := (Clamp_Coord (SX - 56), Clamp_Coord (SY + 24));
            C.Verts (2) := (SX, Clamp_Coord (SY - 24));
            C.Verts (3) := (Clamp_Coord (SX + 56), Clamp_Coord (SY + 24));

         when CV.Shape_Ellipse =>
            C.X := SX;
            C.Y := SY;
            C.W := 72;
            C.H := 40;
            C.Angle := 0;

         when CV.Shape_Bezier_Fill =>
            if S.Program.Seg_Total + 3 > CV.Max_Icon_Segments then
               Set_Status (S, "Bezier segment pool full (128 max)");
               return;
            end if;
            C.X := Clamp_Coord (SX - 64);
            C.Y := SY;
            C.Seg_First := S.Program.Seg_Total + 1;
            C.Seg_Count := 3;
            S.Program.Segs (S.Program.Seg_Total + 1) :=
              (Kind => CV.Seg_Cubic_To,
               CX1 => Clamp_Coord (SX - 48), CY1 => Clamp_Coord (SY - 64),
               CX2 => Clamp_Coord (SX + 48), CY2 => Clamp_Coord (SY - 64),
               X => Clamp_Coord (SX + 64), Y => SY);
            S.Program.Segs (S.Program.Seg_Total + 2) :=
              (Kind => CV.Seg_Cubic_To,
               CX1 => Clamp_Coord (SX + 48), CY1 => Clamp_Coord (SY + 64),
               CX2 => Clamp_Coord (SX - 48), CY2 => Clamp_Coord (SY + 64),
               X => Clamp_Coord (SX - 64), Y => SY);
            S.Program.Segs (S.Program.Seg_Total + 3) := (Kind => CV.Seg_Close, others => <>);
            S.Program.Seg_Total := S.Program.Seg_Total + 3;

         when CV.Shape_Bezier_Stroke =>
            if S.Program.Seg_Total + 1 > CV.Max_Icon_Segments then
               Set_Status (S, "Bezier segment pool full (128 max)");
               return;
            end if;
            C.X := Clamp_Coord (SX - 64);
            C.Y := SY;
            C.Width := 16;
            C.Silhouette := 0;
            C.C0 := 16#C6B0FF#;
            C.C1 := 16#C6B0FF#;
            C.Axis := CV.Solid;
            C.Seg_First := S.Program.Seg_Total + 1;
            C.Seg_Count := 1;
            S.Program.Segs (S.Program.Seg_Total + 1) :=
              (Kind => CV.Seg_Cubic_To,
               CX1 => Clamp_Coord (SX - 24), CY1 => Clamp_Coord (SY - 64),
               CX2 => Clamp_Coord (SX + 24), CY2 => Clamp_Coord (SY + 64),
               X => Clamp_Coord (SX + 64), Y => SY);
            S.Program.Seg_Total := S.Program.Seg_Total + 1;
      end case;

      S.Program.Cmd_Count := S.Program.Cmd_Count + 1;
      S.Program.Cmds (S.Program.Cmd_Count) := C;
      S.Selected_Layer := S.Program.Cmd_Count;
      S.Selected_Seg := (if Kind in CV.Shape_Bezier_Fill | CV.Shape_Bezier_Stroke then 1 else 0);
      S.Selected_Handle := (Handle_None, 0);
      S.Active_Tool := Tool_Select;
      S.Modified := True;
      Refresh_Encoded_Size (S);
      Set_Status (S, "Added layer #" & S.Selected_Layer'Image);
   end Add_Shape_At;

   procedure Delete_Selected_Layer (S : in out Studio_State) is
   begin
      if S.Selected_Layer = 0 or else S.Selected_Layer > S.Program.Cmd_Count then
         return;
      end if;
      Push_Undo (S);
      for I in S.Selected_Layer .. S.Program.Cmd_Count - 1 loop
         S.Program.Cmds (I) := S.Program.Cmds (I + 1);
      end loop;
      S.Program.Cmd_Count := S.Program.Cmd_Count - 1;
      Compact_Segments (S.Program);
      if S.Selected_Layer > S.Program.Cmd_Count then
         S.Selected_Layer := S.Program.Cmd_Count;
      end if;
      S.Selected_Seg := 0;
      S.Selected_Handle := (Handle_None, 0);
      S.Modified := True;
      Refresh_Encoded_Size (S);
      Set_Status (S, "Deleted selected layer");
   end Delete_Selected_Layer;

   procedure Duplicate_Selected_Layer (S : in out Studio_State) is
      Src : CV.Command;
   begin
      if S.Selected_Layer = 0 or else S.Selected_Layer > S.Program.Cmd_Count then
         return;
      end if;
      if S.Program.Cmd_Count = CV.Max_Commands then
         Set_Status (S, "Layer limit reached (64 commands)");
         return;
      end if;
      Src := S.Program.Cmds (S.Selected_Layer);
      if Src.Kind in CV.Shape_Bezier_Fill | CV.Shape_Bezier_Stroke
        and then S.Program.Seg_Total + Src.Seg_Count > CV.Max_Icon_Segments
      then
         Set_Status (S, "Segment pool full (128 max)");
         return;
      end if;
      Push_Undo (S);
      if Src.Kind in CV.Shape_Bezier_Fill | CV.Shape_Bezier_Stroke then
         declare
            Old_First : constant CV.Pool_Segment_Index := Src.Seg_First;
            New_First : constant CV.Pool_Segment_Index := S.Program.Seg_Total + 1;
         begin
            for K in 0 .. Src.Seg_Count - 1 loop
               S.Program.Seg_Total := S.Program.Seg_Total + 1;
               S.Program.Segs (S.Program.Seg_Total) := S.Program.Segs (Old_First + K);
            end loop;
            Src.Seg_First := New_First;
         end;
      end if;
      S.Program.Cmd_Count := S.Program.Cmd_Count + 1;
      S.Program.Cmds (S.Program.Cmd_Count) := Src;
      S.Selected_Layer := S.Program.Cmd_Count;
      S.Modified := True;
      Refresh_Encoded_Size (S);
      Set_Status (S, "Duplicated layer to #" & S.Selected_Layer'Image);
   end Duplicate_Selected_Layer;

   procedure Move_Selected_Layer (S : in out Studio_State; Delta_Pos : Integer) is
      Target : Integer;
      Tmp    : CV.Command;
   begin
      if S.Selected_Layer = 0 or else S.Selected_Layer > S.Program.Cmd_Count then
         return;
      end if;
      Target := S.Selected_Layer + Delta_Pos;
      if Target < 1 or else Target > S.Program.Cmd_Count then
         return;
      end if;
      Push_Undo (S);
      Tmp := S.Program.Cmds (S.Selected_Layer);
      S.Program.Cmds (S.Selected_Layer) := S.Program.Cmds (Target);
      S.Program.Cmds (Target) := Tmp;
      S.Selected_Layer := Target;
      S.Modified := True;
      Refresh_Encoded_Size (S);
   end Move_Selected_Layer;

   procedure Append_Bezier_Segment
     (S    : in out Studio_State;
      Kind : CV.Segment_Kind;
      FX   : CV.Coord;
      FY   : CV.Coord)
   is
      New_Segs  : CV.Path_Segment_Pool := [others => <>];
      New_Total : CV.Pool_Segment_Count := 0;
      Seg       : CV.Path_Segment := (others => <>);
   begin
      if S.Selected_Layer = 0 or else S.Selected_Layer > S.Program.Cmd_Count then
         return;
      end if;
      if S.Program.Cmds (S.Selected_Layer).Kind not in CV.Shape_Bezier_Fill | CV.Shape_Bezier_Stroke then
         Set_Status (S, "Select a Bezier layer to add segments");
         return;
      end if;
      if S.Program.Cmds (S.Selected_Layer).Seg_Count = CV.Max_Path_Segments
        or else S.Program.Seg_Total = CV.Max_Icon_Segments
      then
         Set_Status (S, "Bezier segment limit reached");
         return;
      end if;
      Push_Undo (S);

      Seg.Kind := Kind;
      Seg.X := FX;
      Seg.Y := FY;
      Seg.CX1 := Clamp_Coord (FX - 24);
      Seg.CY1 := Clamp_Coord (FY - 32);
      Seg.CX2 := Clamp_Coord (FX + 24);
      Seg.CY2 := Clamp_Coord (FY - 32);

      --  Rebuild segment pool inserting Seg at the end of Selected_Layer's slice.
      for I in 1 .. S.Program.Cmd_Count loop
         if S.Program.Cmds (I).Kind in CV.Shape_Bezier_Fill | CV.Shape_Bezier_Stroke then
            declare
               Old_First : constant CV.Pool_Segment_Index := S.Program.Cmds (I).Seg_First;
               Cnt       : constant CV.Segment_Count := S.Program.Cmds (I).Seg_Count;
            begin
               S.Program.Cmds (I).Seg_First := New_Total + 1;
               for K in 0 .. Cnt - 1 loop
                  New_Total := New_Total + 1;
                  New_Segs (New_Total) := S.Program.Segs (Old_First + K);
               end loop;
               if I = S.Selected_Layer then
                  New_Total := New_Total + 1;
                  New_Segs (New_Total) := Seg;
                  S.Program.Cmds (I).Seg_Count := Cnt + 1;
                  S.Selected_Seg := Cnt + 1;
               end if;
            end;
         end if;
      end loop;
      S.Program.Segs := New_Segs;
      S.Program.Seg_Total := New_Total;
      S.Modified := True;
      Refresh_Encoded_Size (S);
      Set_Status (S, "Appended Bezier segment");
   end Append_Bezier_Segment;

   procedure Delete_Last_Bezier_Segment (S : in out Studio_State) is
   begin
      if S.Selected_Layer = 0 or else S.Selected_Layer > S.Program.Cmd_Count then
         return;
      end if;
      if S.Program.Cmds (S.Selected_Layer).Kind not in CV.Shape_Bezier_Fill | CV.Shape_Bezier_Stroke then
         return;
      end if;
      if S.Program.Cmds (S.Selected_Layer).Seg_Count <= 1 then
         Set_Status (S, "Bezier path needs at least 1 segment");
         return;
      end if;
      Push_Undo (S);
      S.Program.Cmds (S.Selected_Layer).Seg_Count :=
        S.Program.Cmds (S.Selected_Layer).Seg_Count - 1;
      Compact_Segments (S.Program);
      S.Selected_Seg := S.Program.Cmds (S.Selected_Layer).Seg_Count;
      S.Modified := True;
      Refresh_Encoded_Size (S);
      Set_Status (S, "Removed last Bezier segment");
   end Delete_Last_Bezier_Segment;

   function Active_Slot_Color (S : Studio_State) return CV.Color is
   begin
      if S.Active_Color = Slot_Ink then
         return S.Program.Ink;
      elsif S.Selected_Layer in 1 .. S.Program.Cmd_Count then
         if S.Active_Color = Slot_C0 then
            return S.Program.Cmds (S.Selected_Layer).C0;
         else
            return S.Program.Cmds (S.Selected_Layer).C1;
         end if;
      end if;
      return S.Program.Ink;
   end Active_Slot_Color;

   procedure Apply_Palette_Color (S : in out Studio_State; Col : CV.Color) is
   begin
      if S.Active_Color = Slot_Ink then
         Push_Undo (S);
         S.Program.Ink := Col;
         S.Modified := True;
         Refresh_Encoded_Size (S);
         return;
      end if;
      if S.Selected_Layer = 0 or else S.Selected_Layer > S.Program.Cmd_Count then
         return;
      end if;
      Push_Undo (S);
      if S.Active_Color = Slot_C0 then
         S.Program.Cmds (S.Selected_Layer).C0 := Col;
         if S.Program.Cmds (S.Selected_Layer).Axis = CV.Solid then
            S.Program.Cmds (S.Selected_Layer).C1 := Col;
         end if;
      else
         S.Program.Cmds (S.Selected_Layer).C1 := Col;
         if S.Program.Cmds (S.Selected_Layer).Axis = CV.Solid then
            S.Program.Cmds (S.Selected_Layer).Axis := CV.Vertical;
         end if;
      end if;
      S.Modified := True;
      Refresh_Encoded_Size (S);
   end Apply_Palette_Color;

   procedure Set_Gradient_Axis (S : in out Studio_State; Axis : CV.Gradient_Axis) is
   begin
      if S.Selected_Layer = 0 or else S.Selected_Layer > S.Program.Cmd_Count then
         return;
      end if;
      Push_Undo (S);
      S.Program.Cmds (S.Selected_Layer).Axis := Axis;
      S.Modified := True;
      Refresh_Encoded_Size (S);
   end Set_Gradient_Axis;

   procedure Adjust_Silhouette (S : in out Studio_State; Delta_W : Integer) is
      Cur : Integer;
   begin
      if S.Selected_Layer = 0 or else S.Selected_Layer > S.Program.Cmd_Count then
         return;
      end if;
      Cur := Integer (S.Program.Cmds (S.Selected_Layer).Silhouette) + Delta_W;
      Cur := Integer'Max (0, Integer'Min (Integer (CV.Stroke_Width'Last), Cur));
      Push_Undo (S);
      S.Program.Cmds (S.Selected_Layer).Silhouette := CV.Stroke_Width (Cur);
      S.Modified := True;
      Refresh_Encoded_Size (S);
   end Adjust_Silhouette;

   procedure Adjust_Stroke_Width (S : in out Studio_State; Delta_W : Integer) is
      Cur : Integer;
   begin
      if S.Selected_Layer = 0 or else S.Selected_Layer > S.Program.Cmd_Count then
         return;
      end if;
      Cur := Integer (S.Program.Cmds (S.Selected_Layer).Width) + Delta_W;
      Cur := Integer'Max (0, Integer'Min (Integer (CV.Stroke_Width'Last), Cur));
      Push_Undo (S);
      S.Program.Cmds (S.Selected_Layer).Width := CV.Stroke_Width (Cur);
      S.Modified := True;
      Refresh_Encoded_Size (S);
   end Adjust_Stroke_Width;

   procedure Adjust_Radius (S : in out Studio_State; Delta_R : Integer) is
      Cur : Integer;
   begin
      if S.Selected_Layer = 0 or else S.Selected_Layer > S.Program.Cmd_Count then
         return;
      end if;
      Cur := Integer (S.Program.Cmds (S.Selected_Layer).Radius) + Delta_R;
      Cur := Integer'Max (0, Integer'Min (Integer (CV.Radius_Value'Last), Cur));
      Push_Undo (S);
      S.Program.Cmds (S.Selected_Layer).Radius := CV.Radius_Value (Cur);
      S.Modified := True;
      Refresh_Encoded_Size (S);
   end Adjust_Radius;

   procedure Adjust_Alpha (S : in out Studio_State; Delta_A : Integer) is
      Cur : Integer;
   begin
      if S.Selected_Layer = 0 or else S.Selected_Layer > S.Program.Cmd_Count then
         return;
      end if;
      Cur := Integer (S.Program.Cmds (S.Selected_Layer).Alpha) + Delta_A;
      Cur := Integer'Max (0, Integer'Min (255, Cur));
      Push_Undo (S);
      S.Program.Cmds (S.Selected_Layer).Alpha := Unsigned_8 (Cur);
      S.Modified := True;
      Refresh_Encoded_Size (S);
   end Adjust_Alpha;

   procedure Toggle_Tintable (S : in out Studio_State) is
   begin
      Push_Undo (S);
      S.Program.Tintable := not S.Program.Tintable;
      S.Modified := True;
      Refresh_Encoded_Size (S);
      Set_Status (S, (if S.Program.Tintable then "Icon marked Tintable (monochrome symbol)"
                      else "Icon marked Full-Color"));
   end Toggle_Tintable;

   procedure Clear_Handle_Selection (S : in out Studio_State) is
   begin
      S.Selected_Handle := (Handle_None, 0);
   end Clear_Handle_Selection;

   procedure Nudge_Selected (S : in out Studio_State; DX, DY : Integer) is
   begin
      if (DX = 0 and then DY = 0)
        or else S.Selected_Layer not in 1 .. S.Program.Cmd_Count
      then
         return;
      end if;
      Push_Undo (S);
      declare
         Cmd : CV.Command renames S.Program.Cmds (S.Selected_Layer);
      begin
         if S.Selected_Handle.Role /= Handle_None then
            --  Nudge only the selected vertex / anchor / control handle.
            case S.Selected_Handle.Role is
               when Handle_None =>
                  null;
               when Handle_Vertex =>
                  if Cmd.Kind in CV.Shape_Polygon | CV.Shape_Polyline
                    and then S.Selected_Handle.Index in 1 .. Cmd.Count
                  then
                     Cmd.Verts (S.Selected_Handle.Index).X :=
                       Clamp_Coord (Integer (Cmd.Verts (S.Selected_Handle.Index).X) + DX);
                     Cmd.Verts (S.Selected_Handle.Index).Y :=
                       Clamp_Coord (Integer (Cmd.Verts (S.Selected_Handle.Index).Y) + DY);
                  end if;
               when Handle_Origin =>
                  if Cmd.Kind = CV.Shape_RRect then
                     declare
                        X1 : constant Integer := Integer (Cmd.X) + Integer (Cmd.W);
                        Y1 : constant Integer := Integer (Cmd.Y) + Integer (Cmd.H);
                        NX : constant CV.Coord := CV.Coord'Min (Clamp_Coord (Integer (Cmd.X) + DX), Clamp_Coord (X1));
                        NY : constant CV.Coord := CV.Coord'Min (Clamp_Coord (Integer (Cmd.Y) + DY), Clamp_Coord (Y1));
                     begin
                        Cmd.X := NX;
                        Cmd.Y := NY;
                        Cmd.W := Clamp_Coord (Integer'Max (0, X1 - Integer (NX)));
                        Cmd.H := Clamp_Coord (Integer'Max (0, Y1 - Integer (NY)));
                     end;
                  else
                     Cmd.X := Clamp_Coord (Integer (Cmd.X) + DX);
                     Cmd.Y := Clamp_Coord (Integer (Cmd.Y) + DY);
                  end if;
               when Handle_Extent =>
                  if Cmd.Kind = CV.Shape_RRect then
                     Cmd.W := Clamp_Coord (Integer'Max (0, Integer (Cmd.W) + DX));
                     Cmd.H := Clamp_Coord (Integer'Max (0, Integer (Cmd.H) + DY));
                  elsif Cmd.Kind = CV.Shape_Circle then
                     declare
                        R : constant Integer :=
                          Integer'Max (4, Integer'Min (Integer (CV.Radius_Value'Last),
                                                       Integer (Cmd.Radius) + DX - DY));
                     begin
                        Cmd.Radius := CV.Radius_Value (R);
                     end;
                  end if;
               when Handle_Seg_End | Handle_Seg_C1 | Handle_Seg_C2 =>
                  if Cmd.Kind in CV.Shape_Bezier_Fill | CV.Shape_Bezier_Stroke
                    and then S.Selected_Handle.Index in 1 .. Cmd.Seg_Count
                  then
                     declare
                        SI  : constant CV.Pool_Segment_Index := Cmd.Seg_First + S.Selected_Handle.Index - 1;
                        Seg : CV.Path_Segment renames S.Program.Segs (SI);
                     begin
                        case S.Selected_Handle.Role is
                           when Handle_Seg_End =>
                              Seg.X := Clamp_Coord (Integer (Seg.X) + DX);
                              Seg.Y := Clamp_Coord (Integer (Seg.Y) + DY);
                           when Handle_Seg_C1 =>
                              Seg.CX1 := Clamp_Coord (Integer (Seg.CX1) + DX);
                              Seg.CY1 := Clamp_Coord (Integer (Seg.CY1) + DY);
                           when Handle_Seg_C2 =>
                              Seg.CX2 := Clamp_Coord (Integer (Seg.CX2) + DX);
                              Seg.CY2 := Clamp_Coord (Integer (Seg.CY2) + DY);
                           when others =>
                              null;
                        end case;
                     end;
                  end if;
            end case;
            Set_Status (S, "Nudged handle #" & S.Selected_Handle.Index'Image);
         else
            --  Nudge the entire selected layer.
            case Cmd.Kind is
               when CV.Shape_Polygon | CV.Shape_Polyline =>
                  for I in 1 .. Cmd.Count loop
                     Cmd.Verts (I).X := Clamp_Coord (Integer (Cmd.Verts (I).X) + DX);
                     Cmd.Verts (I).Y := Clamp_Coord (Integer (Cmd.Verts (I).Y) + DY);
                  end loop;
               when CV.Shape_RRect | CV.Shape_Circle | CV.Shape_Ellipse =>
                  Cmd.X := Clamp_Coord (Integer (Cmd.X) + DX);
                  Cmd.Y := Clamp_Coord (Integer (Cmd.Y) + DY);
               when CV.Shape_Bezier_Fill | CV.Shape_Bezier_Stroke =>
                  Cmd.X := Clamp_Coord (Integer (Cmd.X) + DX);
                  Cmd.Y := Clamp_Coord (Integer (Cmd.Y) + DY);
                  for Off in 0 .. Cmd.Seg_Count - 1 loop
                     declare
                        Seg : CV.Path_Segment renames S.Program.Segs (Cmd.Seg_First + Off);
                     begin
                        case Seg.Kind is
                           when CV.Seg_Move_To | CV.Seg_Line_To =>
                              Seg.X := Clamp_Coord (Integer (Seg.X) + DX);
                              Seg.Y := Clamp_Coord (Integer (Seg.Y) + DY);
                           when CV.Seg_Quad_To =>
                              Seg.CX1 := Clamp_Coord (Integer (Seg.CX1) + DX);
                              Seg.CY1 := Clamp_Coord (Integer (Seg.CY1) + DY);
                              Seg.X   := Clamp_Coord (Integer (Seg.X) + DX);
                              Seg.Y   := Clamp_Coord (Integer (Seg.Y) + DY);
                           when CV.Seg_Cubic_To =>
                              Seg.CX1 := Clamp_Coord (Integer (Seg.CX1) + DX);
                              Seg.CY1 := Clamp_Coord (Integer (Seg.CY1) + DY);
                              Seg.CX2 := Clamp_Coord (Integer (Seg.CX2) + DX);
                              Seg.CY2 := Clamp_Coord (Integer (Seg.CY2) + DY);
                              Seg.X   := Clamp_Coord (Integer (Seg.X) + DX);
                              Seg.Y   := Clamp_Coord (Integer (Seg.Y) + DY);
                           when CV.Seg_Close =>
                              null;
                        end case;
                     end;
                  end loop;
            end case;
            Set_Status (S, "Nudged layer #" & S.Selected_Layer'Image);
         end if;
      end;
      S.Modified := True;
      Refresh_Encoded_Size (S);
   end Nudge_Selected;

   function Find_Handle_Near
     (S        : Studio_State;
      FX, FY   : CV.Coord;
      Hit_Dist : Positive := 14) return Handle_Ref
   is
      Best_D2 : Integer := Hit_Dist * Hit_Dist;
      Best    : Handle_Ref := (Role => Handle_None, Index => 0);

      procedure Consider (PX, PY : Integer; Ref : Handle_Ref) is
         DX : constant Integer := Integer (FX) - PX;
         DY : constant Integer := Integer (FY) - PY;
         D2 : constant Integer := DX * DX + DY * DY;
      begin
         if D2 <= Best_D2 then
            Best_D2 := D2;
            Best := Ref;
         end if;
      end Consider;
   begin
      if S.Selected_Layer = 0 or else S.Selected_Layer > S.Program.Cmd_Count then
         return Best;
      end if;
      declare
         Cmd : constant CV.Command := S.Program.Cmds (S.Selected_Layer);
      begin
         case Cmd.Kind is
            when CV.Shape_Polygon | CV.Shape_Polyline =>
               for I in 1 .. Cmd.Count loop
                  Consider (Cmd.Verts (I).X, Cmd.Verts (I).Y, (Handle_Vertex, I));
               end loop;

            when CV.Shape_RRect =>
               Consider (Cmd.X, Cmd.Y, (Handle_Origin, 1));
               Consider (Cmd.X + Cmd.W, Cmd.Y + Cmd.H, (Handle_Extent, 1));

            when CV.Shape_Circle =>
               Consider (Cmd.X, Cmd.Y, (Handle_Origin, 1));
               Consider (Cmd.X + Integer (Cmd.Radius), Cmd.Y, (Handle_Extent, 1));

            when CV.Shape_Ellipse =>
               Consider (Cmd.X, Cmd.Y, (Handle_Origin, 1));
               Consider (Cmd.X + Integer (Cmd.W), Cmd.Y + Integer (Cmd.H), (Handle_Extent, 1));

            when CV.Shape_Bezier_Fill | CV.Shape_Bezier_Stroke =>
               Consider (Cmd.X, Cmd.Y, (Handle_Origin, 1));
               for Off in 0 .. Cmd.Seg_Count - 1 loop
                  declare
                     Seg : constant CV.Path_Segment := S.Program.Segs (Cmd.Seg_First + Off);
                     Idx : constant Natural := Off + 1;
                  begin
                     case Seg.Kind is
                        when CV.Seg_Line_To | CV.Seg_Move_To =>
                           Consider (Seg.X, Seg.Y, (Handle_Seg_End, Idx));
                        when CV.Seg_Quad_To =>
                           Consider (Seg.CX1, Seg.CY1, (Handle_Seg_C1, Idx));
                           Consider (Seg.X, Seg.Y, (Handle_Seg_End, Idx));
                        when CV.Seg_Cubic_To =>
                           Consider (Seg.CX1, Seg.CY1, (Handle_Seg_C1, Idx));
                           Consider (Seg.CX2, Seg.CY2, (Handle_Seg_C2, Idx));
                           Consider (Seg.X, Seg.Y, (Handle_Seg_End, Idx));
                        when CV.Seg_Close =>
                           null;
                     end case;
                  end;
               end loop;
         end case;
      end;
      return Best;
   end Find_Handle_Near;

   procedure Canvas_Pointer_Down (S : in out Studio_State; FX, FY : CV.Coord) is
      Hit : Handle_Ref;
   begin
      S.Cursor_FX := FX;
      S.Cursor_FY := FY;
      case S.Active_Tool is
         when Tool_Select =>
            Hit := Find_Handle_Near (S, FX, FY);
            if Hit.Role /= Handle_None then
               Push_Undo (S);
               S.Dragging := True;
               S.Drag_Handle := Hit;
               S.Selected_Handle := Hit;
               if Hit.Role in Handle_Seg_End | Handle_Seg_C1 | Handle_Seg_C2 then
                  S.Selected_Seg := Hit.Index;
               end if;
               Set_Status (S, "Selected handle #" & Hit.Index'Image & " (arrows nudge 1px, Esc = whole layer)");
            else
               S.Selected_Handle := (Handle_None, 0);
            end if;
         when Tool_Polygon =>
            Add_Shape_At (S, CV.Shape_Polygon, FX, FY);
         when Tool_RRect =>
            Add_Shape_At (S, CV.Shape_RRect, FX, FY);
         when Tool_Circle =>
            Add_Shape_At (S, CV.Shape_Circle, FX, FY);
         when Tool_Polyline =>
            Add_Shape_At (S, CV.Shape_Polyline, FX, FY);
         when Tool_Bezier_Fill =>
            Add_Shape_At (S, CV.Shape_Bezier_Fill, FX, FY);
         when Tool_Bezier_Stroke =>
            Add_Shape_At (S, CV.Shape_Bezier_Stroke, FX, FY);
      end case;
   end Canvas_Pointer_Down;

   procedure Canvas_Pointer_Move (S : in out Studio_State; FX, FY : CV.Coord) is
      SX : constant CV.Coord := Snap_Coord (FX, S.Snap_Enabled);
      SY : constant CV.Coord := Snap_Coord (FY, S.Snap_Enabled);
   begin
      S.Cursor_FX := FX;
      S.Cursor_FY := FY;
      if not S.Dragging then
         S.Hover_Handle := Find_Handle_Near (S, FX, FY);
         return;
      end if;
      if S.Selected_Layer = 0 or else S.Selected_Layer > S.Program.Cmd_Count then
         S.Dragging := False;
         return;
      end if;

      declare
         Cmd : CV.Command renames S.Program.Cmds (S.Selected_Layer);
      begin
         case S.Drag_Handle.Role is
            when Handle_None =>
               null;
            when Handle_Vertex =>
               if S.Drag_Handle.Index in 1 .. Cmd.Count then
                  Cmd.Verts (S.Drag_Handle.Index) := (X => SX, Y => SY);
               end if;
            when Handle_Origin =>
               if Cmd.Kind = CV.Shape_RRect then
                  declare
                     X1 : constant Integer := Integer (Cmd.X) + Integer (Cmd.W);
                     Y1 : constant Integer := Integer (Cmd.Y) + Integer (Cmd.H);
                     NX : constant CV.Coord := CV.Coord'Min (SX, Clamp_Coord (X1));
                     NY : constant CV.Coord := CV.Coord'Min (SY, Clamp_Coord (Y1));
                  begin
                     Cmd.X := NX;
                     Cmd.Y := NY;
                     Cmd.W := Clamp_Coord (Integer'Max (0, X1 - Integer (NX)));
                     Cmd.H := Clamp_Coord (Integer'Max (0, Y1 - Integer (NY)));
                  end;
               else
                  Cmd.X := SX;
                  Cmd.Y := SY;
               end if;
            when Handle_Extent =>
               if Cmd.Kind = CV.Shape_RRect then
                  Cmd.W := Clamp_Coord (Integer'Max (0, Integer (SX) - Integer (Cmd.X)));
                  Cmd.H := Clamp_Coord (Integer'Max (0, Integer (SY) - Integer (Cmd.Y)));
               elsif Cmd.Kind = CV.Shape_Circle then
                  declare
                     DX : constant Integer := abs (Integer (SX) - Integer (Cmd.X));
                     DY : constant Integer := abs (Integer (SY) - Integer (Cmd.Y));
                     R  : constant Integer := Integer'Max (4, Integer'Min (Integer (CV.Radius_Value'Last), Integer'Max (DX, DY)));
                  begin
                     Cmd.Radius := CV.Radius_Value (R);
                  end;
               end if;
            when Handle_Seg_End | Handle_Seg_C1 | Handle_Seg_C2 =>
               if Cmd.Kind in CV.Shape_Bezier_Fill | CV.Shape_Bezier_Stroke
                 and then S.Drag_Handle.Index in 1 .. Cmd.Seg_Count
               then
                  declare
                     SI  : constant CV.Pool_Segment_Index := Cmd.Seg_First + S.Drag_Handle.Index - 1;
                     Seg : CV.Path_Segment renames S.Program.Segs (SI);
                  begin
                     case S.Drag_Handle.Role is
                        when Handle_Seg_End =>
                           Seg.X := SX; Seg.Y := SY;
                        when Handle_Seg_C1 =>
                           Seg.CX1 := SX; Seg.CY1 := SY;
                        when Handle_Seg_C2 =>
                           Seg.CX2 := SX; Seg.CY2 := SY;
                        when others =>
                           null;
                     end case;
                  end;
               end if;
         end case;
      end;

      S.Modified := True;
      Refresh_Encoded_Size (S);
   end Canvas_Pointer_Move;

   procedure Canvas_Pointer_Up (S : in out Studio_State) is
   begin
      S.Dragging := False;
      S.Drag_Handle := (Handle_None, 0);
   end Canvas_Pointer_Up;

   procedure Load_CVIF_Bytes
     (S      : in out Studio_State;
      Bytes  : CC.Byte_Array;
      Name   : String;
      Status : out CC.Decode_Status)
   is
      Prog : CV.Icon_Program;
      Pack : CC.Pack_View;
   begin
      if Bytes'Length >= CC.File_Header_Bytes and then Bytes (5) = CC.Kind_Icon_Pack then
         CC.Inspect_Pack (Bytes, Pack, Status);
         if Status = CC.OK then
            S.Pack_Loaded := True;
            S.Pack := Pack;
            S.Left_Mode := Tab_Pack;
            S.Pack_Scroll := 0;
            Select_Pack_Icon (S, Bytes, 1, Status);
            if Status = CC.OK then
               Set_Status (S, "Loaded pack (" & Pack.Icon_Count'Image & " icons)");
            end if;
         else
            Set_Status (S, "Invalid CVIF pack: " & Status'Image);
         end if;
         return;
      end if;

      CC.Decode_Icon (Bytes, Prog, Status);
      if Status = CC.OK then
         S.Program := Prog;
         S.Selected_Layer := (if Prog.Cmd_Count > 0 then 1 else 0);
         S.Selected_Seg := 0;
         S.Selected_Handle := (Handle_None, 0);
         S.Undo_Depth := 0;
         S.Modified := False;
         S.Pack_Loaded := False;
         S.Pack := CC.Empty_Pack;
         S.Left_Mode := Tab_Layers;
         Set_Icon_Name (S, Name);
         Refresh_Encoded_Size (S);
         Set_Status (S, "Opened " & Name & " (" & S.Encoded_Bytes'Image & " B)");
      else
         Set_Status (S, "Decode failed: " & Status'Image);
      end if;
   end Load_CVIF_Bytes;

   procedure Select_Pack_Icon
     (S          : in out Studio_State;
      Pack_Bytes : CC.Byte_Array;
      Index      : CC.Pack_Icon_Index;
      Status     : out CC.Decode_Status)
   is
      Prog : CV.Icon_Program;
      Info : CC.Pack_Entry_Info;
   begin
      CC.Decode_Pack_Icon (Pack_Bytes, S.Pack, Index, Prog, Status);
      if Status = CC.OK then
         CC.Read_Pack_Entry (Pack_Bytes, S.Pack, Index, Info);
         S.Program := Prog;
         S.Pack_Selected := Index;
         S.Selected_Layer := (if Prog.Cmd_Count > 0 then 1 else 0);
         S.Selected_Seg := 0;
         S.Selected_Handle := (Handle_None, 0);
         S.Undo_Depth := 0;
         S.Modified := False;
         Set_Icon_Name (S, Info.Name (1 .. Info.Name_Len) & ".cvif");
         Refresh_Encoded_Size (S);
         Set_Status (S, "Pack icon " & Info.Name (1 .. Info.Name_Len) & " (" & Info.Length'Image & " B)");
      end if;
   end Select_Pack_Icon;

   procedure Save_To_Bytes
     (S         : Studio_State;
      Out_Bytes : out CC.Byte_Array;
      Written   : out Natural;
      Status    : out CC.Decode_Status)
   is
   begin
      CC.Encode_Icon (S.Program, Out_Bytes, Written, Status);
   end Save_To_Bytes;
end Icon_Studio_Model;
