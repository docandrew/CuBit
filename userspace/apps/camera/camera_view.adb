------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant CuBit.UI.Boxes view for camera.app.
--  Strictly uses standard CuBit.UI.* widgets — zero hand-rolled controls.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements;
with CuBit.CVIF.Codec;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Status_Lines;
with CuBit.UI.Stock_Icons;
with CuBit.UI_Metrics;

package body Camera_View is
   package UI      renames CuBit.UI;
   package BR      renames CuBit.UI.Boxes.Render;
   package Catalog renames CuBit.UI.Icon_Catalogs;
   package Codec   renames CuBit.CVIF.Codec;
   package Icons   renames CuBit.UI.Icons;
   package MD      renames CuBit.UI.Message_Dialogs;
   package SL      renames CuBit.UI.Status_Lines;
   package Stock   renames CuBit.UI.Stock_Icons;
   package TT      renames CuBit.UI.Tooltips;
   package Foc     renames CuBit.UI.Focus;
   package Metrics renames CuBit.UI_Metrics;
   package Keys    renames CuBit.Keys;

   use type Keys.Key, Keys.Chord;
   use type Codec.Decode_Status;

   Stock_Art : Catalog.Context (1);

   ID_BTN_TOGGLE  : constant Ctrls.Control_ID := 10;
   ID_BTN_SNAP    : constant Ctrls.Control_ID := 11;
   ID_HELP_CAM    : constant Ctrls.Control_ID := 12;
   ID_STAGE_BEZEL : constant B.Widget_Id      := 20;
   ID_STATUS_BAR  : constant B.Widget_Id      := 30;

   Slot_Small_Base : constant Natural := 1;

   function Small_Slot (Kind : Small_Icon_Kind) return Natural is
     (Slot_Small_Base + Small_Icon_Kind'Pos (Kind));

   type View_Access is access all View_State;
   Current_View : View_Access := null;

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      if Slot >= Slot_Small_Base
        and then Slot <= Slot_Small_Base + Small_Icon_Kind'Pos (Small_Icon_Kind'Last)
      then
         declare
            K : constant Small_Icon_Kind := Small_Icon_Kind'Val (Slot - Slot_Small_Base);
         begin
            return Current_View.Small_Icons (K)'Unchecked_Access;
         end;
      end if;
      return null;
   end Lookup_Icon;

   Chord_Space  : constant Keys.Chord := Keys."+" (Keys.Space);
   Chord_S      : constant Keys.Chord := Keys."+" (Keys.S);
   Chord_Ctrl_Q : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      if S'Length > 0 and then S (S'First) = ' ' then
         return S (S'First + 1 .. S'Last);
      end if;
      return S;
   end Trim_Nat;

   procedure Set_Notice (S : in out Camera_State; Text : String; Is_Error : Boolean := False) is
      L : constant Natural := Natural'Min (Text'Length, S.Notice'Length);
   begin
      S.Notice := [others => ' '];
      if L > 0 then
         S.Notice (1 .. L) := Text (Text'First .. Text'First + L - 1);
      end if;
      S.Notice_Len := L;
      S.Notice_Is_Error := Is_Error;
   end Set_Notice;

   procedure Load_Icons (V : in out View_State) is
      procedure Load_Small (Kind : Small_Icon_Kind; Ref : Catalog.Icon_Ref) is
         St : Codec.Decode_Status;
      begin
         Catalog.Load (Stock_Art, Ref, V.Small_Icons (Kind), St);
         if St /= Codec.OK then
            Icons.Clear (V.Small_Icons (Kind));
         end if;
      end Load_Small;
      St_Emp : Codec.Decode_Status;
   begin
      if V.Icons_Loaded then
         return;
      end if;
      V.Icons_Loaded := True;
      Load_Small (Icon_Play,     Stock.Media_Play);
      Load_Small (Icon_Stop,     Stock.Media_Stop);
      Load_Small (Icon_Snapshot, Stock.Screenshot);
      Catalog.Load (Stock_Art, Stock.Video, V.Empty_Icon, St_Emp);
      if St_Emp /= Codec.OK then
         Icons.Clear (V.Empty_Icon);
      end if;
   end Load_Icons;

   procedure Initialize (V : in out View_State) is
   begin
      V.State := (others => <>);
      V.Activate_Help_ID := Ctrls.NO_CONTROL;
      Foc.Clear (V.Focus);
      TT.Clear (V.Tips);
      Load_Icons (V);
   end Initialize;

   ---------------------------------------------------------------------------
   --  Direct Aspect-Preserving Scanline Frame Blitter
   ---------------------------------------------------------------------------
   procedure Blit_Camera_Frame
     (C      : UI.Canvas;
      Dst    : UI.Rect;
      Pixels : CuBit.Image.Pixel_Buffer;
      Src_W  : Positive;
      Src_H  : Positive)
   is
      use System.Storage_Elements;
      type Scanline is array (0 .. 4095) of Unsigned_32;
   begin
      if Dst.w = 0 or else Dst.h = 0
        or else Dst.x + Dst.w > C.width
        or else Dst.y + Dst.h > C.height
      then
         return;
      end if;
      if C.densityNumerator = 1 and then C.densityDenominator = 1 and then not C.clipEnabled then
         for DY in 0 .. Dst.h - 1 loop
            declare
               SY       : constant Natural := (DY * Src_H) / Dst.h;
               Src_Row  : constant Natural := SY * Src_W;
               Row_Addr : constant System.Address :=
                 C.addr + Storage_Offset ((Dst.y + DY) * C.pitch + Dst.x * 4);
               Row      : Scanline with Address => Row_Addr, Import;
            begin
               for DX in 0 .. Dst.w - 1 loop
                  Row (DX) := Pixels (Src_Row + (DX * Src_W) / Dst.w);
               end loop;
            end;
         end loop;
      else
         for DY in 0 .. Dst.h - 1 loop
            declare
               SY : constant Natural := (DY * Src_H) / Dst.h;
            begin
               for DX in 0 .. Dst.w - 1 loop
                  UI.Fill_Rect
                    (C, (Dst.x + DX, Dst.y + DY, 1, 1),
                     UI.Color (Pixels (SY * Src_W + (DX * Src_W) / Dst.w)));
               end loop;
            end;
         end loop;
      end if;
   end Blit_Camera_Frame;

   procedure Draw_Stage_Bezel
     (V       : in out View_State;
      C       : UI.Canvas;
      Bezel_R : UI.Rect;
      Colors  : UI.Theme)
   is
      Dark_Bezel : constant UI.Color := UI.Color (16#FF0E_141B#);
      Bezel_Clip : constant UI.Canvas := UI.With_Clip (C, Bezel_R);
   begin
      if UI.Is_Empty (Bezel_R) or else Bezel_R.w < 40 or else Bezel_R.h < 40 then
         return;
      end if;

      UI.Fill_Rect (C, Bezel_R, Dark_Bezel);
      UI.Stroke_Rect (C, Bezel_R, Colors.edge, Colors.highlight);

      if not V.State.Streaming or else not V.State.Has_Frame
        or else V.State.Frame_Pixels = null
        or else V.State.Frame_W = 0 or else V.State.Frame_H = 0
      then
         declare
            Msg1 : constant String :=
              (if not V.State.Service_Connected then "Camera service unavailable"
               elsif not V.State.Camera_Present then "No camera detected"
               elsif not V.State.Streaming then "Camera paused"
               else "Starting camera preview...");
            Msg2 : constant String :=
              (if not V.State.Service_Connected
               then "The system camera service is not running in this session."
               elsif not V.State.Camera_Present
               then "Connect a USB webcam to preview live video and take snapshots."
               elsif not V.State.Streaming
               then "Video streaming is stopped and the hardware camera LED is off."
               else "Waiting for the first frame from the camera.");
            W1     : constant Natural := UI.Emphasis_Text_Width (Msg1);
            Max_TW : constant Natural := (if Bezel_R.w > 48 then Bezel_R.w - 48 else Bezel_R.w);
            Lines2 : constant Natural := Positive'Max (1, B.Line_Count (Msg2, B.Body_Text, Max_TW));
            Icon_E : constant Positive := 48;
            Tot_H  : constant Natural := Icon_E + 12 + Metrics.Line_Height + 6 + Lines2 * Metrics.Line_Height;
            CX     : constant Natural := Bezel_R.x + Bezel_R.w / 2;
            Top_Y  : constant Natural :=
              Bezel_R.y + (if Bezel_R.h > Tot_H then (Bezel_R.h - Tot_H) / 2 else 8);
            Row    : Natural := 0;

            procedure Draw_Msg2_Line (First, Last : Natural) is
               Line_S : constant String := Msg2 (First .. Last);
               LW     : constant Natural := UI.UI_Text_Width (Line_S);
               LX     : constant Natural := (if CX > LW / 2 then CX - LW / 2 else Bezel_R.x + 12);
            begin
               UI.Draw_UI_Text_Transparent
                 (Bezel_Clip, LX, Top_Y + Icon_E + 12 + Metrics.Line_Height + 6 + Row * Metrics.Line_Height,
                  Line_S, UI.Color (16#FF94_A3B8#));
               Row := Row + 1;
            end Draw_Msg2_Line;

            procedure Wrap_Msg2 is new B.Wrap (Draw_Msg2_Line);
         begin
            if Icons.Is_Loaded (V.Empty_Icon) then
               Icons.Draw_Icon
                 (Bezel_Clip,
                  ((if CX > Icon_E / 2 then CX - Icon_E / 2 else Bezel_R.x + 8), Top_Y, Icon_E, Icon_E),
                  V.Empty_Icon, Use_Tint => False);
            end if;
            UI.Draw_Emphasis_Text_Transparent
              (Bezel_Clip,
               (if CX > W1 / 2 then CX - W1 / 2 else Bezel_R.x + 12),
               Top_Y + Icon_E + 12,
               Msg1, UI.Color (16#FFE2_E8F0#));
            Wrap_Msg2 (Msg2, B.Body_Text, Max_TW);
         end;
         return;
      end if;

      --  Centered aspect-preserving live video frame
      declare
         Pad_B : constant Natural := 10;
         Max_W : constant Natural := (if Bezel_R.w > 2 * Pad_B then Bezel_R.w - 2 * Pad_B else Bezel_R.w);
         Max_H : constant Natural := (if Bezel_R.h > 2 * Pad_B then Bezel_R.h - 2 * Pad_B else Bezel_R.h);
         Src_W : constant Positive := V.State.Frame_W;
         Src_H : constant Positive := V.State.Frame_H;
         Vid_W : Natural := Max_W;
         Vid_H : Natural := (Max_W * Src_H) / Src_W;
         Vid_X, Vid_Y : Natural;
      begin
         if Vid_H > Max_H then
            Vid_H := Max_H;
            Vid_W := (Max_H * Src_W) / Src_H;
         end if;
         Vid_X := Bezel_R.x + (if Bezel_R.w > Vid_W then (Bezel_R.w - Vid_W) / 2 else 0);
         Vid_Y := Bezel_R.y + (if Bezel_R.h > Vid_H then (Bezel_R.h - Vid_H) / 2 else 0);

         if Vid_W > 0 and then Vid_H > 0 then
            Blit_Camera_Frame
              (C, (Vid_X, Vid_Y, Vid_W, Vid_H),
               V.State.Frame_Pixels.all, Src_W, Src_H);
            UI.Stroke_Rect
              (C, (Vid_X, Vid_Y, Vid_W, Vid_H),
               UI.Color (16#FF1E_293B#), UI.Color (16#FF0B_1016#));
         end if;
      end;
   end Draw_Stage_Bezel;

   procedure Render
     (V      : aliased in out View_State;
      C      : UI.Canvas;
      Full   : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme;
      UI_St  : in out UI.State.UI_State;
      Map    : in out Ctrls.Control_Map;
      Action : out Host_Action)
   is
      Shell_Pad  : constant B.Extent := Metrics.Space_S;
      Modal_Open : constant Boolean := MD.Is_Open (V.Help_Dialog);
      Toggle_Lbl : constant String :=
        (if V.State.Streaming then "Stop Preview" else "Start Preview");
   begin
      Action := Action_None;
      if not V.Icons_Loaded then
         Load_Icons (V);
      end if;

      Ctrls.Clear (Map);
      TT.Clear (V.Tips);
      UI.Fill_Rect (C, Full, Colors.face);
      if Full.w < 200 or else Full.h < 160 then
         return;
      end if;

      B.Clear (V.Layout);
      B.Begin_App_Shell (V.Layout, Margin => Shell_Pad, Spacing => Metrics.Space_S);

         --  1. Top Machined 3D Toolbar (responsive Flow_Row)
         B.Begin_Toolbar
           (V.Layout, Spacing => Metrics.Space_XS, Pad_X => Metrics.Space_XS + 2,
            Pad_Y => Metrics.Space_XS + 2);
            B.Begin_Flow_Row
              (V.Layout, Spacing => Metrics.Space_XS, Row_Spacing => Metrics.Space_XS,
               Align => B.Align_Center, Width_Growth => B.Fill);
               BR.Add_Icon_Button
                 (V.Layout, Toggle_Lbl, B.Widget_Id (ID_BTN_TOGGLE),
                  Icon_Slot => Small_Slot (if V.State.Streaming then Icon_Stop else Icon_Play),
                  Icon_Size => 16,
                  Enabled   => V.State.Camera_Present,
                  Tone      => (if V.State.Camera_Present and then not V.State.Streaming
                                then B.Button_Accent else B.Button_Normal),
                  Shortcut  => Chord_Space);
               BR.Add_Icon_Button
                 (V.Layout, "Snapshot", B.Widget_Id (ID_BTN_SNAP),
                  Icon_Slot => Small_Slot (Icon_Snapshot),
                  Icon_Size => 16,
                  Enabled   => V.State.Streaming and then V.State.Has_Frame,
                  Shortcut  => Chord_S);

               --  Active privacy alert badge (shown ONLY while hardware LED / stream is ON)
               if V.State.Streaming then
                  B.Add_Badge (V.Layout, "Camera Active", B.Badge_Danger);
               end if;

               B.Add_Context_Help
                 (V.Layout, B.Widget_Id (ID_HELP_CAM), "Camera Privacy",
                  "Camera access is confined through the system camera service." & ASCII.LF
                  & "Applications never receive raw USB access. Whenever preview "
                  & "stops or Camera closes, the webcam returns to idle so the "
                  & "hardware LED turns off immediately. Snapshots are saved as "
                  & "lossless PNG files under @home/Pictures/.");
            B.End_Box (V.Layout);
         B.End_Box (V.Layout);

         --  2. Expanding Live Camera Preview Stage
         B.Add_Block
           (V.Layout, ID_STAGE_BEZEL,
            B.Expand_Hint (Minimum => 240),
            B.Expand_Hint (Minimum => 160));

         --  3. Quiet Status Bar with Raised Shortcut Keycaps + Active Resolution
         B.Add_Status_Bar (V.Layout, ID_STATUS_BAR);
      B.End_Box (V.Layout);

      B.Arrange (V.Layout, Full);
      V.Stage_Area := B.Bounds (V.Layout, ID_STAGE_BEZEL);

      declare
         Extras : constant BR.Render_Extras :=
           (Icons            => Lookup_Icon'Access,
            Badges           => null,
            Tips             => V.Tips'Unchecked_Access,
            Focus            => V.Focus'Unchecked_Access,
            Dialog           => V.Help_Dialog'Unchecked_Access,
            Help_Art         => V.Help_Art'Unchecked_Access,
            Full_Bounds      => Full,
            Activate_Help_ID => V.Activate_Help_ID,
            others           => <>);
         Idle_St : UI.State.UI_State;
      begin
         Foc.Begin_Order (V.Focus);
         Current_View := V'Unchecked_Access;
         if Modal_Open then
            BR.Draw (C, Idle_St, Map, V.Layout, Colors, Damage, Retained_Input => False, Extras => Extras);
         else
            BR.Draw (C, UI_St, Map, V.Layout, Colors, Damage, Retained_Input => False, Extras => Extras);
         end if;
         Foc.End_Order (V.Focus);
         Current_View := null;
         V.Activate_Help_ID := Ctrls.NO_CONTROL;
      end;

      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_TOGGLE)) then
         Action := Action_Toggle_Preview;
      elsif BR.Activated (V.Layout, B.Widget_Id (ID_BTN_SNAP)) then
         Action := Action_Take_Snapshot;
      end if;

      Draw_Stage_Bezel (V, C, V.Stage_Area, Colors);

      --  Quiet Status Bar: transient notice left, keycaps center, active mode right
      declare
         Line  : SL.Line;
         Lead  : constant String :=
           (if V.State.Notice_Is_Error and then V.State.Notice_Len > 0
            then "Error: " & V.State.Notice (1 .. V.State.Notice_Len)
            else V.State.Notice (1 .. V.State.Notice_Len));
         Right : constant String :=
           (if V.State.Camera_Present and then V.State.Frame_W > 0
            then Trim_Nat (V.State.Frame_W) & "x" & Trim_Nat (V.State.Frame_H)
                 & " " & UVC_Types.Format_Name (V.State.Format)
                 & (if V.State.FPS > 0 then " " & Trim_Nat (V.State.FPS) & " fps" else "")
            elsif V.State.Camera_Present then "USB Camera"
            elsif not V.State.Service_Connected then "Unavailable"
            else "No camera");
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_Space, "preview");
         SL.Add_Hint (Line, Chord_S, "snapshot");
         SL.Add_Hint (Line, Chord_Ctrl_Q, "quit");
         SL.Draw (C, B.Bounds (V.Layout, ID_STATUS_BAR), Colors, Lead, Line, Right);
      end;

      if Modal_Open then
         Ctrls.Clear (Map);
         MD.Draw (C, V.Help_Dialog, Full, Colors, UI_St.pointer.x, UI_St.pointer.y);
      else
         TT.Draw (C, V.Tip, V.Tips, Full, Colors);
      end if;
   end Render;

   procedure Handle_Key
     (V       : in out View_State;
      Chord   : Keys.Chord;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
      Ans : MD.Answer;
      pragma Warnings (Off, Ans);
   begin
      Handled := False;
      Action := Action_None;

      if MD.Is_Open (V.Help_Dialog) then
         MD.Handle_Key (V.Help_Dialog, Chord, Ans);
         Handled := True;
         return;
      end if;

      if Chord = Chord_Ctrl_Q then
         Action := Action_Close;
         Handled := True;
      elsif Chord.Pressed = Keys.Tab and then not Chord.Modifiers (Keys.Ctrl)
        and then not Chord.Modifiers (Keys.Alt)
      then
         Foc.Move (V.Focus, Forward => not Chord.Modifiers (Keys.Shift));
         Handled := True;
      elsif Chord.Pressed in Keys.Enter | Keys.Keypad_Enter
        and then V.Focus.Focused /= Ctrls.NO_CONTROL
      then
         if V.Focus.Focused = ID_HELP_CAM then
            V.Activate_Help_ID := ID_HELP_CAM;
            Handled := True;
         elsif V.Focus.Focused = ID_BTN_TOGGLE and then V.State.Camera_Present then
            Action := Action_Toggle_Preview;
            Handled := True;
         elsif V.Focus.Focused = ID_BTN_SNAP and then V.State.Streaming and then V.State.Has_Frame then
            Action := Action_Take_Snapshot;
            Handled := True;
         end if;
      elsif Chord = Chord_Space then
         if V.Focus.Focused = ID_HELP_CAM then
            V.Activate_Help_ID := ID_HELP_CAM;
            Handled := True;
         elsif V.Focus.Focused = ID_BTN_SNAP and then V.State.Streaming and then V.State.Has_Frame then
            Action := Action_Take_Snapshot;
            Handled := True;
         elsif V.State.Camera_Present then
            Action := Action_Toggle_Preview;
            Handled := True;
         end if;
      elsif Chord = Chord_S and then V.State.Streaming and then V.State.Has_Frame then
         Action := Action_Take_Snapshot;
         Handled := True;
      end if;
   end Handle_Key;

end Camera_View;
