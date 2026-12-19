------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted unit, CCL RPC, QOI codec, smart background cutout, render latency,
--  and real CuBit.UI Alloy PNG screenshot generator for screenshot.app
--  (APP-010.5).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Real_Time;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Controls;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with Screenshot_CCL;
with Screenshot_Model;
with Screenshot_View;

procedure Screenshot_App_Tests is
   package UI renames CuBit.UI;
   package SM renames Screenshot_Model;
   package SV renames Screenshot_View;
   package SC renames Screenshot_CCL;
   package RT renames Ada.Real_Time;

   use type SV.View_Action;
   use type Ada.Streams.Stream_Element_Offset;
   use type RT.Time;

   W : constant Positive := 1140;
   H : constant Positive := 710;

   type Frame_Buf is array (0 .. W * H - 1) of Unsigned_32;
   type Frame_Buf_Access is access Frame_Buf;
   FB : constant Frame_Buf_Access := new Frame_Buf'(others => 16#FF00_0000#);

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Name : String; Cond : Boolean) is
   begin
      if Cond then
         Passed := Passed + 1;
         Ada.Text_IO.Put_Line ("  [PASS] " & Name);
      else
         Failed := Failed + 1;
         Ada.Text_IO.Put_Line ("  [FAIL] " & Name);
      end if;
   end Check;

   function Make_Canvas return UI.Canvas is
     ((addr        => FB.all (0)'Address,
       width       => W,
       height      => H,
       pitch       => W * 4,
       clipEnabled => False,
       clip        => (0, 0, W, H),
       others      => <>));

   procedure Save_PPM (Path : String) is
      package SIO renames Ada.Streams.Stream_IO;
      F      : SIO.File_Type;
      S      : SIO.Stream_Access;
      Header : constant String :=
        "P6" & ASCII.LF & "1140 710" & ASCII.LF & "255" & ASCII.LF;
      Row    : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (W * 3));
   begin
      SIO.Create (F, SIO.Out_File, Path);
      S := SIO.Stream (F);
      for Ch of Header loop
         Ada.Streams.Stream_Element'Write (S, Ada.Streams.Stream_Element (Character'Pos (Ch)));
      end loop;
      for Y in 0 .. H - 1 loop
         declare
            O : Ada.Streams.Stream_Element_Offset := 1;
         begin
            for X in 0 .. W - 1 loop
               declare
                  P : constant Unsigned_32 := FB (Y * W + X);
               begin
                  Row (O)     := Ada.Streams.Stream_Element (Shift_Right (P, 16) and 16#FF#);
                  Row (O + 1) := Ada.Streams.Stream_Element (Shift_Right (P, 8) and 16#FF#);
                  Row (O + 2) := Ada.Streams.Stream_Element (P and 16#FF#);
                  O := O + 3;
               end;
            end loop;
            SIO.Write (F, Row);
         end;
      end loop;
      SIO.Close (F);
   end Save_PPM;

   procedure Render_Once (V : in out SV.View_State; Act : out SV.View_Action) is
      C      : constant UI.Canvas := Make_Canvas;
      UI_St  : UI.State.UI_State;
      Map    : UI.Controls.Control_Map;
      Full   : constant UI.Rect := (0, 0, W, H);
      Colors : constant UI.Theme := UI.Current_Theme;
   begin
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      SV.Render (V, C, UI_St, Map, Full, Full, Colors, Act);
      UI.State.Finish_Frame (UI_St);
   end Render_Once;

   function Contains (Haystack, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 or else Needle'Length > Haystack'Length then
         return False;
      end if;
      for I in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         if Haystack (I .. I + Needle'Length - 1) = Needle then
            return True;
         end if;
      end loop;
      return False;
   end Contains;

   --  Reusable static buffers (zero stack bloat)
   QOI_Out : SM.Byte_Array (1 .. 2_097_152) := [others => 0];
   Baked   : constant SM.Pixel_Array_Access := new SM.Pixel_Array'(others => 0);

   M       : SM.Model_State;
   V       : SV.View_State;
   Act     : SV.View_Action;
   Pct     : Natural := 0;
   Undone  : Boolean := False;
   Applied : Boolean := False;
   Q_Len   : Natural := 0;
   Q_OK    : Boolean := False;
   Res     : SC.RPC_Result;
begin
   Ada.Text_IO.Put_Line ("=== Screenshot & Markup (screenshot.app, APP-010.5) Hosted Tests ===");

   --  1. Initialization & seeded demo capture
   SM.Initialize (M, Seed_Demo => True);
   Check ("Demo capture initialized (valid bounded dimensions)",
          M.Has_Image and then M.Img_W >= 640 and then M.Img_H >= 400);
   Check ("Demo seeded 3 annotations & active crop",
          M.Ann_Count = 3 and then M.Has_Crop and then M.History_Count >= 4);

   --  2. Annotations add / undo / clear
   SM.Add_Annotation (M, SM.Ann_Box, SM.Ink_Cobalt, 50, 50, 180, 120);
   Check ("Add_Annotation increments count", M.Ann_Count = 4);
   SM.Undo_Annotation (M, Undone);
   Check ("Undo_Annotation removes last annotation", Undone and then M.Ann_Count = 3);

   --  3. Tier-A Smart Background Removal (Auto Corner Flood-Fill + Feathering)
   SM.Auto_Remove_Background (M, Pct);
   declare
      Corner_A : constant Unsigned_32 := Shift_Right (M.Pixels (0), 24) and 16#FF#;
      Center_A : constant Unsigned_32 :=
        Shift_Right (M.Pixels ((M.Img_H / 2) * M.Img_W + (M.Img_W / 2)), 24) and 16#FF#;
   begin
      Check ("Auto_Remove_Background removes >25% dark backdrop",
             M.BG_Cutout_Done and then Pct >= 25 and then Corner_A = 0);
      Check ("Auto_Remove_Background preserves opaque foreground card",
             Center_A = 255);
   end;

   --  4. Restore_Background + Magic_Wand_Remove_At
   SM.Restore_Background (M);
   Check ("Restore_Background restores 100% opaque alpha",
          not M.BG_Cutout_Done and then M.Transparent_Pct = 0
          and then (Shift_Right (M.Pixels (0), 24) and 16#FF#) = 255);
   SM.Magic_Wand_Remove_At (M, 10, 10, Pct);
   Check ("Magic_Wand_Remove_At flood-removes clicked backdrop",
          M.BG_Cutout_Done and then Pct >= 20
          and then (Shift_Right (M.Pixels (10 * M.Img_W + 10), 24) and 16#FF#) = 0);
   SM.Restore_Background (M);

   --  5. Irreversible Redaction Baking
   SM.Bake_Annotations (M, Baked.all);
   --  Demo annotation #2 is Ann_Redact; verify its interior pixel is solid opaque black
   declare
      RA      : SM.Annotation renames M.Annotations (2);
      Mid_X   : constant Natural := (RA.X0 + RA.X1) / 2;
      Mid_Y   : constant Natural := (RA.Y0 + RA.Y1) / 2;
      Mid_Pix : constant Unsigned_32 := Baked (Mid_Y * M.Img_W + Mid_X);
   begin
      Check ("Bake_Annotations irreversibly paints redacted block black",
             (Mid_Pix and 16#00FF_FFFF#) = 0 and then (Shift_Right (Mid_Pix, 24) and 16#FF#) = 255);
   end;

   --  6. Lossless RGBA QOI Encoder
   SM.Encode_QOI (M, QOI_Out, Q_Len, Q_OK);
   Check ("Encode_QOI succeeds with valid 'qoif' RGBA header & trailer",
          Q_OK
          and then Q_Len > 22
          and then QOI_Out (1) = Character'Pos ('q')
          and then QOI_Out (2) = Character'Pos ('o')
          and then QOI_Out (3) = Character'Pos ('i')
          and then QOI_Out (4) = Character'Pos ('f')
          and then QOI_Out (13) = 4
          and then QOI_Out (Q_Len) = 1
          and then QOI_Out (Q_Len - 1) = 0);
   Check ("Encode_QOI achieves real lossless compression (<40% raw RGBA)",
          Q_Len < (M.Img_W * M.Img_H * 4 * 40) / 100);

   --  7. Crop apply
   SM.Set_Crop (M, (X => 60, Y => 40, W => 680, H => 410));
   SM.Apply_Crop (M, Applied);
   Check ("Apply_Crop resizes capture cleanly",
          Applied and then M.Img_W = 680 and then M.Img_H = 410 and then not M.Has_Crop);

   --  8. CCL RPC Suite (7 operations + typed outlet)
   SC.Dispatch (M, "screenshot.capture", "window", Res);
   Check ("RPC screenshot.capture works",
          Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "CAPTURED|Window"));
   SC.Dispatch (M, "screenshot.annotate", "arrow|200|80|120|150|red", Res);
   Check ("RPC screenshot.annotate adds markup",
          Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "ANNOTATED|1"));
   SC.Dispatch (M, "screenshot.remove-bg", "auto", Res);
   Check ("RPC screenshot.remove-bg auto works",
          Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "BG_REMOVED|"));
   SC.Dispatch (M, "screenshot.remove-bg", "restore", Res);
   Check ("RPC screenshot.remove-bg restore works",
          Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "BG_RESTORED|0%"));
   SC.Dispatch (M, "screenshot.crop", "40|30|500|320", Res);
   Check ("RPC screenshot.crop sets rect",
          Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "CROP_SET|500x320"));
   SC.Dispatch (M, "screenshot.crop", "apply", Res);
   Check ("RPC screenshot.crop apply commits crop",
          Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "CROPPED|500x320"));
   SC.Dispatch (M, "screenshot.undo", "", Res);
   Check ("RPC screenshot.undo works", Res.OK);
   SC.Dispatch (M, "screenshot.save", "", Res);
   Check ("RPC screenshot.save encodes QOI",
          Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "SAVED|QOI|"));
   SC.Dispatch (M, "screenshot.list", "", Res);
   Check ("RPC screenshot.list returns history", Res.OK and then Res.Body_Len > 12);

   declare
      OBuf : String (1 .. 256);
      OLen : Natural := 0;
   begin
      SC.Format_Latest_Outlet (M, OBuf, OLen);
      Check ("Outlet com.cubit-os.screenshot.latest formatted",
             OLen > 0 and then Contains (OBuf (1 .. OLen), "SCREENSHOT|"));
   end;

   --  9. Real CuBit.UI Alloy Rendering + 3 Screenshots + Latency Benchmark
   SV.Initialize (V, Seed_Demo => True);
   Render_Once (V, Act);
   Save_PPM ("build/screenshot-markup.ppm");

   --  Keyboard shortcut test: 'B' toggles smart background cutout
   declare
      Handled : Boolean := False;
      KAct    : SV.View_Action := SV.Action_None;
   begin
      SV.Handle_Key (V, CuBit.Keys.B, CuBit.Keys.No_Modifiers, Handled, KAct);
      Check ("Keyboard 'B' triggers Auto Remove BG",
             Handled and then V.Model.BG_Cutout_Done and then KAct = SV.Action_Publish_Outlet);
   end;
   Render_Once (V, Act);
   Save_PPM ("build/screenshot-cutout.ppm");

   --  Apply Crop + 100% zoom screenshot
   SM.Restore_Background (V.Model);
   declare
      OK : Boolean := False;
   begin
      SM.Apply_Crop (V.Model, OK);
      V.Model.Zoom := SM.Zoom_100;
      SV.Set_Status (V, "Cropped to 592 x 352 px (100% zoom)  |  QOI ready");
   end;
   Render_Once (V, Act);
   Save_PPM ("build/screenshot-cropped.ppm");

   --  9b. Layer 1 viewport-matrix, non-blank canvas, & truncation audit (960x640 & 720x480).
   declare
      procedure Audit_Size (AW, AH : Positive; Tag : String; Expect_Zero_Trunc : Boolean) is
         Bounds : constant UI.Rect := (0, 0, AW, AH);
         C      : constant UI.Canvas :=
           (addr => FB.all (0)'Address, width => AW, height => AH, pitch => W * 4, others => <>);
         UI_St  : UI.State.UI_State;
         Map    : UI.Controls.Control_Map;
         A_Out  : SV.View_Action := SV.Action_None;
         Colors : Natural;
      begin
         FB.all := [others => 0];
         V.Split_Sized := False;
         UI.Reset_Truncation_Audit (Enable => True);
         UI.State.Begin_Frame (UI_St);
         UI.Controls.Clear (Map);
         SV.Render (V, C, UI_St, Map, Bounds, Bounds, UI.CuBit_Alloy, A_Out);
         UI.State.Finish_Frame (UI_St);
         UI.Reset_Truncation_Audit (Enable => False);
         pragma Unreferenced (A_Out);
         Colors := UI.Test_Audit.Region_Distinct_Colors
           (FB.all (0)'Address, W * 4, AW, AH, (60, 72, AW / 2, AH - 110));
         Ada.Text_IO.Put_Line
           ("  [AUDIT] Screenshot " & Tag & ": canvas_colors=" & Natural'Image (Colors)
            & " truncations=" & Natural'Image (UI.Truncation_Count)
            & " (" & UI.Test_Audit.Truncation_Summary & ")");
         Check ("Screenshot " & Tag & " control map healthy",
                UI.Test_Audit.Controls_Healthy (Map));
         Check ("Screenshot " & Tag & " preview canvas renders non-blank content",
                Colors >= 8);
         if Expect_Zero_Trunc then
            Check ("Screenshot " & Tag & " has zero unexpected text truncation",
                   UI.Truncation_Count = 0);
         end if;
      end Audit_Size;
   begin
      SV.Initialize (V, Seed_Demo => True);
      Audit_Size (960, 640, "default 960x640", Expect_Zero_Trunc => True);
      Audit_Size (720, 480, "min 720x480", Expect_Zero_Trunc => False);
   end;

   --  Benchmark 20 full 1140x710 Alloy frames (after warm-up)
   SV.Initialize (V, Seed_Demo => True);
   Render_Once (V, Act);
   declare
      T0 : constant RT.Time := RT.Clock;
      T1 : RT.Time;
      Avg_Us : Natural;
   begin
      for I in 1 .. 20 loop
         Render_Once (V, Act);
      end loop;
      T1 := RT.Clock;
      Avg_Us := Natural (RT.To_Duration (T1 - T0) * 1_000_000.0) / 20;
      Ada.Text_IO.Put_Line ("  [BENCH] Average 1140x710 full render: " & Natural'Image (Avg_Us) & " us");
      Check ("Render latency under 4000 us (hosted software)", Avg_Us < 4000);
   end;

   Ada.Text_IO.Put_Line
     ("Result:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      raise Program_Error with "screenshot_app_tests failed";
   end if;
end Screenshot_App_Tests;
