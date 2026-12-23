------------------------------------------------------------------------------
--  CuBitOS Hosted UI Quality-Gate Tests for camera.app
--  Verifies CuBit.UI.Test_Audit.Layout_Healthy across default (760x580) and
--  minimum (520x400) window sizes in both Light (CuBit_Alloy) and Dark
--  (CuBit_Alloy_Dark) themes for empty, paused, and live streaming states.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with Camera_View;
with CuBit.Image;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with UVC_Pixel_Convert;
with UVC_Types;

procedure Camera_App_Tests is
   package UI renames CuBit.UI;
   package TA renames CuBit.UI.Test_Audit;
   package CV renames Camera_View;
   use type CV.Host_Action;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Name : String; OK : Boolean) is
   begin
      if OK then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Put_Line ("FAIL: " & Name);
      end if;
   end Check;

   type Frame_Buf is array (Natural range <>) of Unsigned_32;
   type Frame_Buf_Ptr is access Frame_Buf;

   procedure Render_And_Audit
     (V      : aliased in out CV.View_State;
      W, H   : Positive;
      Colors : UI.Theme;
      Label  : String)
   is
      Pixels : constant Frame_Buf_Ptr := new Frame_Buf (0 .. W * H - 1);
      C      : constant UI.Canvas :=
        (addr => Pixels (0)'Address, width => W, height => H, pitch => W * 4,
         clipEnabled => False, clip => (0, 0, W, H), others => <>);
      UI_St  : UI.State.UI_State;
      Map    : UI.Controls.Control_Map;
      Tree   : aliased UI.Accessibility.Snapshot;
      Full   : constant UI.Rect := (0, 0, W, H);
      Act    : CV.Host_Action := CV.Action_None;
      Aud    : TA.Layout_Audit_Result;
   begin
      Pixels.all := [others => 0];
      UI.Accessibility.Reset (Tree);
      UI.Controls.Attach_Accessibility (Map, Tree'Unchecked_Access);
      UI.Reset_Truncation_Audit (Enable => True);
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      CV.Render (V, C, Full, Full, Colors, UI_St, Map, Act);
      UI.State.Finish_Frame (UI_St);
      Aud := TA.Audit_Layout (V.Layout, Map, Tree);
      Check
        ("Layout_Healthy " & Label & " (" & TA.Layout_Audit_Summary (Aud) & ")",
         TA.Healthy (Aud));
   end Render_And_Audit;

   V       : aliased CV.View_State;
   Light   : constant UI.Theme := UI.CuBit_Alloy;
   Dark    : constant UI.Theme := UI.CuBit_Alloy_Dark;
   Handled : Boolean;
   Act     : CV.Host_Action;
begin
   CV.Initialize (V);
   V.State.Frame_Pixels := new CuBit.Image.Pixel_Buffer (0 .. 320 * 240 - 1);

   --  1. Empty state ("No camera detected")
   Render_And_Audit (V, 760, 580, Light, "empty-default-light");
   Render_And_Audit (V, 760, 580, Dark,  "empty-default-dark");
   Render_And_Audit (V, 520, 400, Light, "empty-min-light");
   Render_And_Audit (V, 520, 400, Dark,  "empty-min-dark");

   --  2. Camera attached, paused (Alt 0 / LED off)
   V.State.Camera_Present := True;
   V.State.Streaming := False;
   V.State.Frame_W := 640;
   V.State.Frame_H := 480;
   V.State.Format := UVC_Types.Format_YUY2;
   V.State.FPS := 30;
   Render_And_Audit (V, 760, 580, Light, "paused-default-light");
   Render_And_Audit (V, 520, 400, Dark,  "paused-min-dark");

   --  3. Live streaming state with YUY2->ARGB decoded synthetic frame & "Camera Active" badge
   declare
      Raw : constant UVC_Types.Byte_Array (0 .. 320 * 240 * 2 - 1) := [others => 128];
      Dst : UVC_Types.Pixel_Buffer (0 .. 320 * 240 - 1);
   begin
      UVC_Pixel_Convert.Convert_YUY2_To_ARGB (Raw, 320, 240, Dst);
      for I in Dst'Range loop
         V.State.Frame_Pixels (I) := CuBit.Image.Pixel (Dst (I));
      end loop;
   end;
   V.State.Streaming := True;
   V.State.Has_Frame := True;
   V.State.Frame_W := 320;
   V.State.Frame_H := 240;
   CV.Set_Notice (V.State, "Saved @home/Pictures/camera-1.png");
   Render_And_Audit (V, 760, 580, Light, "live-default-light");
   Render_And_Audit (V, 760, 580, Dark,  "live-default-dark");
   Render_And_Audit (V, 520, 400, Light, "live-min-light");
   Render_And_Audit (V, 520, 400, Dark,  "live-min-dark");

   --  4. Keyboard shortcuts
   CV.Handle_Key (V, CuBit.Keys."+" (CuBit.Keys.S), Handled, Act);
   Check ("S triggers snapshot while streaming", Handled and then Act = CV.Action_Take_Snapshot);
   CV.Handle_Key (V, CuBit.Keys."+" (CuBit.Keys.Space), Handled, Act);
   Check ("Space toggles preview", Handled and then Act = CV.Action_Toggle_Preview);
   CV.Handle_Key (V, CuBit.Keys."+" (CuBit.Keys.Ctrl, CuBit.Keys.Q), Handled, Act);
   Check ("Ctrl+Q closes camera.app", Handled and then Act = CV.Action_Close);

   Put_Line ("camera.app UI tests:" & Natural'Image (Passed) & " passed,"
             & Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      raise Program_Error;
   end if;
end Camera_App_Tests;
