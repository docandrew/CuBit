------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Accessibility;
with CuBit.UI.Icon_Targets;
with CuBit.UI.Vector_Icons;
with CuBit.UI.Icons.Atlas;
with CuBit.UI_Metrics;
with Icon_Edge_Choice;

package body CuBit.UI.Icons is

   SMALL_EDGE : constant := 16;
   LARGE_EDGE : constant := 32;
   Edges : constant Icon_Edge_Choice.Edge_List := [SMALL_EDGE, LARGE_EDGE];

   procedure Draw (c : Canvas; x, y : Natural; Item : Icon; Enabled : Boolean := True) is
   begin
      if c.densityNumerator = c.densityDenominator then
         Draw_Bitmap (c, x, y, Atlas.Pixels_16 (Item), Enabled);
      elsif Edges (Icon_Edge_Choice.Nearest (Edges, ICON_SIZE, c.densityNumerator, c.densityDenominator)) =
            LARGE_EDGE
      then
         Draw_Bitmap_Native (c, (x, y, ICON_SIZE, ICON_SIZE), Atlas.Pixels_32 (Item), Enabled);
      else
         Draw_Bitmap_Native (c, (x, y, ICON_SIZE, ICON_SIZE), Atlas.Pixels_16 (Item), Enabled);
      end if;
   end Draw;

   procedure Draw_Tool_Button
     (c : Canvas; Bounds : Rect; Colors : Theme; Item : Icon; Enabled, Hot, Pressed : Boolean;
      Checked : Boolean := False)
   is
      X : constant Natural := Bounds.x + (if Bounds.w > ICON_SIZE then (Bounds.w - ICON_SIZE) / 2 else 0);
      Y : constant Natural := Bounds.y + (if Bounds.h > ICON_SIZE then (Bounds.h - ICON_SIZE) / 2 else 0);
      Shift : constant Natural := (if Pressed or else Checked then 1 else 0);
   begin
      if Is_Empty (Bounds) then
         return;
      end if;
      if Enabled and then (Pressed or else Checked) then
         Draw_Button_Frame (c, Bounds, Colors, Button_Pressed);
      elsif Enabled and then Hot then
         Draw_Button_Frame (c, Bounds, Colors, Button_Hot);
      else
         Fill_Rect (c, Bounds, Colors.face);
      end if;
      Draw (With_Clip (c, Bounds), X + Shift, Y + Shift, Item, Enabled);
   end Draw_Tool_Button;

   procedure Clear (Obj : out Icon_Object) is
   begin
      Obj.Loaded := False;
      Obj.Program := CuBit.CVIF.Empty_Program;
      Obj.Dirty := True;
      Obj.Cached_Edge := 0;
      Obj.Dense_Edge := 0;
      Obj.Hit_Edge := 0;
      Obj.Hit_Dense := False;
      Obj.Cached_Use_Tint := False;
      Obj.Cached_Tint := 0;
      Obj.Cache := [others => [others => 0]];
   end Clear;

   procedure Invalidate (Obj : in out Icon_Object) is
   begin
      Obj.Dirty := True;
      Obj.Cached_Edge := 0;
      Obj.Dense_Edge := 0;
      Obj.Hit_Edge := 0;
      Obj.Hit_Dense := False;
   end Invalidate;

   procedure Load_Program
     (Obj     : out Icon_Object;
      Program : CuBit.CVIF.Icon_Program)
   is
   begin
      Clear (Obj);
      Obj.Program := Program;
      Obj.Loaded := True;
      Obj.Dirty := True;
   end Load_Program;

   procedure Load_Commands
     (Obj      : out Icon_Object;
      Commands : CuBit.CVIF.Command_Array;
      Ink      : Color   := CuBit.CVIF.Default_Ink;
      Tintable : Boolean := False)
   is
      Prog : CuBit.CVIF.Icon_Program;
   begin
      CuBit.CVIF.From_Commands (Commands, Prog, Ink => Ink, Tintable => Tintable);
      Load_Program (Obj, Prog);
   end Load_Commands;

   procedure Load_Bytes
     (Obj    : out Icon_Object;
      Bytes  : CuBit.CVIF.Codec.Byte_Array;
      Status : out CuBit.CVIF.Codec.Decode_Status)
   is
      use type CuBit.CVIF.Codec.Decode_Status;
      Prog : CuBit.CVIF.Icon_Program;
   begin
      Clear (Obj);
      CuBit.CVIF.Codec.Decode_Icon (Bytes, Prog, Status);
      if Status = CuBit.CVIF.Codec.OK then
         Obj.Program := Prog;
         Obj.Loaded := True;
         Obj.Dirty := True;
      end if;
   end Load_Bytes;

   procedure Load_From_Pack_Index
     (Obj        : out Icon_Object;
      Pack_Bytes : CuBit.CVIF.Codec.Byte_Array;
      Pack       : CuBit.CVIF.Codec.Pack_View;
      Index      : CuBit.CVIF.Codec.Pack_Icon_Index;
      Status     : out CuBit.CVIF.Codec.Decode_Status)
   is
      use type CuBit.CVIF.Codec.Decode_Status;
      Prog : CuBit.CVIF.Icon_Program;
   begin
      Clear (Obj);
      CuBit.CVIF.Codec.Decode_Pack_Icon (Pack_Bytes, Pack, Index, Prog, Status);
      if Status = CuBit.CVIF.Codec.OK then
         Obj.Program := Prog;
         Obj.Loaded := True;
         Obj.Dirty := True;
      end if;
   end Load_From_Pack_Index;

   procedure Load_From_Pack_Name
     (Obj        : out Icon_Object;
      Pack_Bytes : CuBit.CVIF.Codec.Byte_Array;
      Pack       : CuBit.CVIF.Codec.Pack_View;
      Name       : String;
      Found      : out Boolean;
      Status     : out CuBit.CVIF.Codec.Decode_Status)
   is
      Idx : CuBit.CVIF.Codec.Pack_Icon_Count;
   begin
      Clear (Obj);
      CuBit.CVIF.Codec.Find_Pack_Icon_By_Name (Pack_Bytes, Pack, Name, Found, Idx);
      if not Found or else Idx = 0 then
         Status := CuBit.CVIF.Codec.Bad_Pack_Name;
         return;
      end if;
      Load_From_Pack_Index (Obj, Pack_Bytes, Pack, Idx, Status);
   end Load_From_Pack_Name;

   procedure Load_From_Pack_Codepoint
     (Obj        : out Icon_Object;
      Pack_Bytes : CuBit.CVIF.Codec.Byte_Array;
      Pack       : CuBit.CVIF.Codec.Pack_View;
      Codepoint  : Unsigned_32;
      Found      : out Boolean;
      Status     : out CuBit.CVIF.Codec.Decode_Status)
   is
      Idx : CuBit.CVIF.Codec.Pack_Icon_Count;
   begin
      Clear (Obj);
      CuBit.CVIF.Codec.Find_Pack_Icon_By_Codepoint (Pack_Bytes, Pack, Codepoint, Found, Idx);
      if not Found or else Idx = 0 then
         Status := CuBit.CVIF.Codec.Bad_Codepoint;
         return;
      end if;
      Load_From_Pack_Index (Obj, Pack_Bytes, Pack, Idx, Status);
   end Load_From_Pack_Codepoint;

   procedure Raster
     (Program : CuBit.CVIF.Icon_Program; Pixels : in out ARGB_Bitmap;
      Edge : Cache_Edge; Use_Tint : Boolean; Tint : Color)
   is
      Flat : CuBit.CVIF.Flat_Pixels (0 .. Edge * Edge - 1);
   begin
      CuBit.CVIF.Rasterize_Flat (Program, Edge, Flat, Use_Tint => Use_Tint, Tint => Tint);
      for PY in 0 .. Edge - 1 loop
         for PX in 0 .. Edge - 1 loop
            Pixels (PY + 1, PX + 1) := Flat (PY * Edge + PX);
         end loop;
      end loop;
   end Raster;

   procedure Prepare
     (Obj : in out Icon_Object; Edge : Cache_Edge;
      Use_Tint : Boolean := False; Tint : Color := 0)
   is
   begin
      if Obj.Dirty
        or else Obj.Cached_Edge /= Edge
        or else Obj.Cached_Use_Tint /= Use_Tint
        or else (Use_Tint and then Obj.Cached_Tint /= Tint)
      then
         Raster (Obj.Program, Obj.Cache, Edge, Use_Tint, Tint);
         if Obj.Base_Builds < Natural'Last then Obj.Base_Builds := Obj.Base_Builds + 1; end if;
         Obj.Dirty := False;
         Obj.Cached_Edge := Edge;
         Obj.Cached_Use_Tint := Use_Tint;
         Obj.Cached_Tint := Tint;
      end if;
      Obj.Hit_Edge := Edge;
      Obj.Hit_Dense := False;
   end Prepare;

   procedure Draw_Icon
     (C        : Canvas;
      R        : Rect;
      Obj      : in out Icon_Object;
      Enabled  : Boolean := True;
      Use_Tint : Boolean := False;
      Tint     : Color   := 0;
      Badge    : Icon_Badges.Badge := Icon_Badges.No_Badge;
      Ribbon   : Icon_Ribbons.Ribbon := Icon_Ribbons.No_Ribbon)
   is
      T : constant Icon_Targets.Target := Icon_Targets.Resolve (C, R, Badge);
      Edge : constant Natural := T.Square.w;
      procedure Draw_Scaled is new Icon_Targets.Draw_Dense;
   begin
      if not Obj.Loaded or else Edge = 0 then return; end if;
      if Edge <= Obj.Max_Edge then
         Prepare (Obj, Edge, Use_Tint, Tint);
         Obj.Hit_Edge := T.Logical.w;
         Draw_Bitmap_Region (T.Surface, T.Square.x, T.Square.y, Obj.Cache, Edge, Edge, Enabled);
      elsif Edge <= 2 * Obj.Max_Edge then
         Draw_Scaled (T, Obj, Enabled, Use_Tint, Tint);
      else
         declare
            --  One contiguous ARGB buffer, including at the 128px limit.
            Img : ARGB_Bitmap (0 .. Edge - 1, 0 .. Edge - 1);
         begin
            Obj.Hit_Edge := 0;
            Vector_Icons.Rasterize (Obj.Program, Edge, Img, Use_Tint => Use_Tint, Tint => Tint);
            if Obj.Base_Builds < Natural'Last then Obj.Base_Builds := Obj.Base_Builds + 1; end if;
            Draw_Bitmap (T.Surface, T.Square.x, T.Square.y, Img, enabled => Enabled);
         end;
      end if;
      Icon_Ribbons.Draw (T.Surface, T.Square, Ribbon, Obj.Legend);
      if T.Show_Badge then
         Icon_Badges.Draw (C, T.Logical, Badge, Obj.Mark);
      end if;
   end Draw_Icon;

   procedure Icon_View
     (C        : Canvas;
      Bounds   : Rect;
      Colors   : Theme;
      Obj      : in out Icon_Object;
      Style    : Icon_Frame_Style := Plain;
      Enabled  : Boolean          := True;
      Use_Tint : Boolean          := False;
      Tint     : Color            := 0)
   is
      Inner : Rect := Bounds;
      Eff_Tint : constant Color := (if Tint = 0 then Colors.text else Tint);
   begin
      case Style is
         when Plain =>
            null;
         when Sunken_Well =>
            Draw_Sunken_Box (C, Bounds, Colors.field, Colors);
            Inner := (x => Bounds.x + 4, y => Bounds.y + 4,
                      w => Sub_Clamp (Bounds.w, 8), h => Sub_Clamp (Bounds.h, 8));
         when Raised_Plaque =>
            Draw_Raised_Box (C, Bounds, Colors);
            Inner := (x => Bounds.x + 4, y => Bounds.y + 4,
                      w => Sub_Clamp (Bounds.w, 8), h => Sub_Clamp (Bounds.h, 8));
      end case;
      Draw_Icon (C, Inner, Obj, Enabled => Enabled, Use_Tint => Use_Tint, Tint => Eff_Tint);
   end Icon_View;

   function Icon_Button_Width
     (Label     : String           := "";
      Icon_Size : Positive         := 16;
      Hint      : CuBit.Keys.Chord := CuBit.Keys.No_Chord) return Natural
   is
      Pad      : constant Natural := 8;
      Gap      : constant Natural := CuBit.UI_Metrics.Space_S;
      Has_Text : constant Boolean := Label'Length > 0;
      Has_Hint : constant Boolean := CuBit.Keys.Is_Chord (CuBit.UI.Keycaps.Persistent (Hint));
      W        : Natural := 2 * Pad + Icon_Size;
   begin
      if Has_Text then
         W := W + Gap + UI_Text_Width (Label);
      end if;
      if Has_Hint then
         W := W + Gap + CuBit.UI.Keycaps.Width (Hint);
      end if;
      return W;
   end Icon_Button_Width;

   procedure Icon_Button
     (C         : Canvas;
      St        : in out CuBit.UI.State.UI_State;
      Controls  : in out CuBit.UI.Controls.Control_Map;
      ID        : CuBit.UI.Controls.Control_ID;
      Bounds    : Rect;
      Damage    : Rect;
      Colors    : Theme;
      Obj       : in out Icon_Object;
      Result    : out Widget_Result;
      Label     : String                := "";
      Icon_Size : Positive              := 16;
      Active    : Boolean               := False;
      Enabled   : Boolean               := True;
      Quiet     : Boolean               := False;
      Use_Tint  : Boolean               := True;
      Tint      : Color                 := 0;
      Hint      : CuBit.Keys.Chord      := CuBit.Keys.No_Chord;
      Shade     : CuBit.UI.Keycaps.Tone := CuBit.UI.Keycaps.Neutral;
      Accessible_Name : String := "";
      Retained_Input : Boolean := False)
   is
      PC       : constant Canvas :=
        (if Is_Empty (Damage) then C else With_Repair_Clip (C, Damage));
      Hit_Area : constant Rect := Input_Rect (C, Bounds);
      Act_Area : constant Rect :=
        (if Is_Empty (Damage) then Hit_Area else Union_Rect (Damage, Hit_Area));
      Style    : Button_Style;
      Clipped  : constant Canvas := With_Clip (PC, Bounds);
      Gap      : constant Natural := CuBit.UI_Metrics.Space_S;
      Has_Text : constant Boolean := Label'Length > 0;
      Has_Hint : constant Boolean := CuBit.Keys.Is_Chord (CuBit.UI.Keycaps.Persistent (Hint));
      Text_W   : constant Natural := (if Has_Text then UI_Text_Width (Label) else 0);
      Cap_W    : constant Natural := (if Has_Hint then CuBit.UI.Keycaps.Width (Hint) else 0);
      Edge     : constant Natural :=
        Natural'Min (Icon_Size, Sub_Clamp (Natural'Min (Bounds.w, Bounds.h), 6));
      Group_W  : Natural := Edge;
      Cur_X    : Natural;
      Eff_Tint : Color;
      Text_Col : Color;
   begin
      if Enabled and then Retained_Input then
         CuBit.UI.Controls.Add_Button (Controls, ID, Hit_Area, Act_Area);
         Result :=
           (hot => St.pointer.enabled and then
              Point_In_Rect
                (St.pointer.x, St.pointer.y, CuBit.UI.Controls.Bounds (Controls, ID)),
            active => CuBit.UI.Controls.Is_Active (Controls, ID) and then
              St.pointer.enabled and then
              Point_In_Rect
                (St.pointer.x, St.pointer.y, CuBit.UI.Controls.Bounds (Controls, ID)),
            activated => False);
      elsif Enabled then
         CuBit.UI.Controls.Add (Controls, ID, Hit_Area, Act_Area);
         Result := CuBit.UI.State.Button
           (St, CuBit.UI.Controls.Bounds (Controls, ID),
            CuBit.UI.State.Widget_ID (ID));
         if Result.activated then
            CuBit.UI.State.Request_Followup_Render (St);
         end if;
      else
         Result := (hot => False, active => False, activated => False);
      end if;

      Style :=
        (if not Enabled then Button_Normal
         elsif Result.active or else Active then Button_Pressed
         elsif Result.hot then Button_Hot
         else Button_Normal);

      if not Quiet or else Result.hot or else Result.active or else Active then
         if Active and then not Result.active then
            Fill_Rect (PC, Bounds, Colors.selection);
            Stroke_Rect (PC, Bounds, Colors.shadow, Colors.highlight);
         else
            Draw_Button_Frame (PC, Bounds, Colors, Style);
         end if;
      end if;

      if Has_Text then
         Group_W := Group_W + (if Edge > 0 then Gap else 0) + Text_W;
      end if;
      if Has_Hint then
         Group_W := Group_W + Gap + Cap_W;
      end if;

      Cur_X := Bounds.x + (if Bounds.w > Group_W then (Bounds.w - Group_W) / 2 else 0);
      Text_Col :=
        (if not Enabled then Colors.muted
         elsif Active and then not Result.active then Colors.selectionText
         else Colors.text);
      Eff_Tint := (if Tint /= 0 then Tint else Text_Col);

      if Edge > 0 then
         declare
            Icon_Y : constant Natural :=
              Bounds.y + (if Bounds.h > Edge then (Bounds.h - Edge) / 2 else 0)
              + (if Result.active then 1 else 0);
         begin
            Draw_Icon
              (Clipped,
               (x => Cur_X, y => Icon_Y, w => Edge, h => Edge),
               Obj,
               Enabled  => Enabled,
               Use_Tint => Use_Tint,
               Tint     => Eff_Tint);
         end;
         Cur_X := Cur_X + Edge + (if Has_Text or else Has_Hint then Gap else 0);
      end if;

      if Has_Text then
         Draw_UI_Text_Transparent
           (Clipped, Cur_X,
            Bounds.y + (Bounds.h - Natural'Min (Bounds.h, UI_Text_Height)) / 2
            + (if Result.active then 1 else 0),
            Label, Text_Col);
         Cur_X := Cur_X + Text_W + (if Has_Hint then Gap else 0);
      end if;

      if Has_Hint then
         CuBit.UI.Keycaps.Draw
           (Clipped, Cur_X,
            Bounds.y + (Bounds.h - Natural'Min (Bounds.h, CuBit.UI.Keycaps.Height)) / 2
            + (if Result.active then 1 else 0),
            Hint, Colors, Shade);
      end if;

      CuBit.UI.Controls.Set_Shortcut (Controls, ID, Hint);
      CuBit.UI.Controls.Record_Semantic
        (Controls, ID, CuBit.UI.Accessibility.Role_Button, Bounds,
         (if Accessible_Name = "" then Label else Accessible_Name),
         state => (Focused => CuBit.UI.State.Is_Last_Widget_Focused (St),
                   Checked => Active,
                   Disabled => not Enabled,
                   others => False),
         shortcut => Hint);

      if Enabled and then CuBit.UI.State.Is_Last_Widget_Focused (St) then
         Draw_Focus_Ring (PC, Bounds, Colors);
      end if;
   end Icon_Button;
end CuBit.UI.Icons;
