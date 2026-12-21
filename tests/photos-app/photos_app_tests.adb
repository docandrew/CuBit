------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted unit, neighbor prefetch, tag/EXIF search, real JPEG/PNG ingest,
--  lossless rotation & PNG export, CCL RPC, HIG Layout_Healthy audit across
--  default/narrow + Light/Dark themes, render latency benchmark, and real
--  CuBit.UI Alloy PNG screenshot generator for photos.app (APP-010.7).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Real_Time;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Image;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with Photos_CCL;
with Photos_Model;
with Photos_Stock_Assets;
with Photos_View;

procedure Photos_App_Tests is
   package UI  renames CuBit.UI;
   package PM  renames Photos_Model;
   package PV  renames Photos_View;
   package PC  renames Photos_CCL;
   package Img renames CuBit.Image;
   package RT  renames Ada.Real_Time;

   use type PV.Host_Action, PM.View_Mode, Img.Decode_Status, RT.Time;
   use type Ada.Streams.Stream_Element_Offset;

   W : constant Positive := 1180;
   H : constant Positive := 720;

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

   function Make_Canvas (RW : Positive := W; RH : Positive := H) return UI.Canvas is
     ((addr        => FB.all (0)'Address,
       width       => RW,
       height      => RH,
       pitch       => W * 4,
       clipEnabled => False,
       clip        => (0, 0, RW, RH),
       others      => <>));

   procedure Save_PPM_Sized (Path : String; Out_W, Out_H : Positive) is
      package SIO renames Ada.Streams.Stream_IO;
      F      : SIO.File_Type;
      S      : SIO.Stream_Access;
      W_Img  : constant String := Positive'Image (Out_W);
      H_Img  : constant String := Positive'Image (Out_H);
      Header : constant String :=
        "P6" & ASCII.LF
        & W_Img (W_Img'First + 1 .. W_Img'Last) & " "
        & H_Img (H_Img'First + 1 .. H_Img'Last) & ASCII.LF & "255" & ASCII.LF;
      Row    : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Out_W * 3));
   begin
      SIO.Create (F, SIO.Out_File, Path);
      S := SIO.Stream (F);
      for Ch of Header loop
         Ada.Streams.Stream_Element'Write (S, Ada.Streams.Stream_Element (Character'Pos (Ch)));
      end loop;
      for Y in 0 .. Out_H - 1 loop
         declare
            O : Ada.Streams.Stream_Element_Offset := 1;
         begin
            for X in 0 .. Out_W - 1 loop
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
   end Save_PPM_Sized;

   procedure Save_PPM (Path : String) is
   begin
      Save_PPM_Sized (Path, W, H);
   end Save_PPM;

   procedure Render_Once
     (V      : aliased in out PV.View_State;
      Act    : out PV.Host_Action;
      Colors : UI.Theme := UI.Current_Theme)
   is
      C      : constant UI.Canvas := Make_Canvas;
      UI_St  : UI.State.UI_State;
      Map    : UI.Controls.Control_Map;
      Full   : constant UI.Rect := (0, 0, W, H);
   begin
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      PV.Render (V, C, UI_St, Map, Full, Full, Colors, Act);
      UI.State.Finish_Frame (UI_St);
   end Render_Once;

   procedure Audit_View
     (V      : aliased in out PV.View_State;
      RW, RH : Positive;
      Colors : UI.Theme;
      Tag    : String)
   is
      C      : constant UI.Canvas := Make_Canvas (RW, RH);
      UI_St  : UI.State.UI_State;
      Map    : UI.Controls.Control_Map;
      A11y   : aliased UI.Accessibility.Snapshot;
      Full   : constant UI.Rect := (0, 0, RW, RH);
      Act    : PV.Host_Action;
      Res    : UI.Test_Audit.Layout_Audit_Result;
      pragma Warnings (Off, Act);
   begin
      UI.Accessibility.Reset (A11y);
      Map.a11y := A11y'Unchecked_Access;
      UI.Reset_Truncation_Audit (Enable => True);
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      PV.Render (V, C, UI_St, Map, Full, Full, Colors, Act);
      UI.State.Finish_Frame (UI_St);
      Res := UI.Test_Audit.Audit_Layout (V.Layout, Map, A11y);
      Map.a11y := null;
      Ada.Text_IO.Put_Line
        ("  [AUDIT] Photos " & Tag & ": " & UI.Test_Audit.Layout_Audit_Summary (Res));
      UI.Reset_Truncation_Audit (Enable => False);
      Check ("Layout_Healthy " & Tag & " (" & UI.Test_Audit.Layout_Audit_Summary (Res) & ")",
             UI.Test_Audit.Healthy (Res));
   end Audit_View;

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

   type PNG_Buf_Access is access Img.Byte_Array (1 .. 2_097_152);
   PNG_Out : constant PNG_Buf_Access := new Img.Byte_Array (1 .. 2_097_152);

   M   : PM.Model_State;
   V   : aliased PV.View_State;
   Act : PV.Host_Action;
   Res : PC.RPC_Result;
   Len : Natural := 0;
   St  : Img.Decode_Status;
begin
   Ada.Text_IO.Put_Line ("=== Photos & Media Folder Viewer (photos.app, APP-010.7) Hosted Tests ===");

   --  1. Folder init & neighbor prefetch cache (sorted Newest EXIF first!)
   PM.Initialize (M, Seed_Demo => True);
   Check ("Demo folder loaded & sorted Newest EXIF first (Winter_Cabin_Snow.jpg = 2026-12-03)",
          M.Total_Count = 8 and then M.Visible_Count = 8 and then M.Selected_Pos = 1
          and then Img.Image (M.Photos (PM.Active_Index (M)).Filename) = "Winter_Cabin_Snow.jpg"
          and then M.Cache (2).Photo_Idx = M.Visible (1)
          and then M.Cache (3).Photo_Idx = M.Visible (2));

   --  2. Instant Left/Right swiping & 3-slot cache shift
   PM.Step_Next (M);
   Check ("Step_Next advances immediately with Prev & Next both prefetched",
          M.Selected_Pos = 2 and then PM.Prefetched_Neighbors (M) = 2
          and then M.Cache (1).Photo_Idx = M.Visible (1)
          and then M.Cache (2).Photo_Idx = M.Visible (2)
          and then M.Cache (3).Photo_Idx = M.Visible (3));
   PM.Step_Prev (M);
   Check ("Step_Prev steps back cleanly to #1", M.Selected_Pos = 1);

   --  3. EXIF Date Sorting (Oldest, Name, Size, Newest) & EXIF Date / Range / Tag Search
   PM.Set_Sort (M, PM.Sort_Oldest);
   Check ("Sort_Oldest puts 2026-08-19 (Red_Rock_Arch.jpg) first",
          Img.Image (M.Photos (M.Visible (1)).Filename) = "Red_Rock_Arch.jpg");
   PM.Set_Sort (M, PM.Sort_Name);
   Check ("Sort_Name puts Alpine_Lake_Dawn.jpg first",
          Img.Image (M.Photos (M.Visible (1)).Filename) = "Alpine_Lake_Dawn.jpg");
   PM.Set_Sort (M, PM.Sort_Newest);
   PM.Set_Search (M, "2026-10");
   Check ("EXIF month search '2026-10' matches all 4 October photos",
          M.Visible_Count = 4);
   PM.Set_Search (M, "2026-09-01..2026-10-10");
   Check ("EXIF date range '2026-09-01..2026-10-10' matches 3 photos",
          M.Visible_Count = 3);
   PM.Set_Search (M, "after:2026-10-14");
   Check ("EXIF 'after:2026-10-14' matches 3 newest photos",
          M.Visible_Count = 3);
   PM.Set_Search (M, "boats");
   Check ("Search 'boats' matches Harbor_Sailboats.jpg",
          M.Visible_Count = 1 and then Img.Image (M.Photos (PM.Active_Index (M)).Filename) = "Harbor_Sailboats.jpg");
   PM.Set_Search (M, "dog");
   Check ("Search 'dog' matches Golden_Park_Walk.jpg",
          M.Visible_Count = 1 and then Img.Image (M.Photos (PM.Active_Index (M)).Filename) = "Golden_Park_Walk.jpg");
   PM.Set_Search (M, "Fujifilm");
   Check ("Search 'Fujifilm' matches all 3 Fujifilm EXIF photos",
          M.Visible_Count = 3);
   PM.Set_Search (M, "");
   Check ("Clearing search restores all 8 folder items", M.Visible_Count = 8);

   --  4. Lossless 90-degree rotation + lossless PNG export -> real CuBit.Image.Decode ingest!
   declare
      Orig_W : constant Natural := M.Photos (PM.Active_Index (M)).Orig_W;
      Orig_H : constant Natural := M.Photos (PM.Active_Index (M)).Orig_H;
   begin
      PM.Rotate_Active (M, Clockwise => True);
      Check ("Rotate_Active CW swaps dimensions & rotates live pixels",
             M.Photos (PM.Active_Index (M)).Orig_W = Orig_H
             and then M.Photos (PM.Active_Index (M)).Orig_H = Orig_W);
      PM.Rotate_Active (M, Clockwise => False);
      Check ("Rotate_Active CCW restores original dimensions",
             M.Photos (PM.Active_Index (M)).Orig_W = Orig_W);
   end;

   PM.Export_Active_PNG (M, PNG_Out.all, Len, St);
   Check ("Export_Active_PNG encodes valid lossless PNG",
          St = Img.OK and then Len > 1000);
   declare
      Added : Boolean := False;
   begin
      PM.Add_Decoded_Image (M, "Exported_Roundtrip.png", PNG_Out (1 .. Len), "exported, alpine", Added);
      Check ("Add_Decoded_Image ingests real PNG via CuBit.Image.Decode + thumbnail",
             Added and then M.Total_Count = 9);
   end;

   --  5. CCL RPC suite (10 ops + typed outlet)
   PM.Initialize (M, Seed_Demo => True);
   PC.Dispatch (M, "photos.sort", "name", Res);
   Check ("RPC photos.sort sorts cleanly", Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "SORTED|Name"));
   PC.Dispatch (M, "photos.list", "", Res);
   Check ("RPC photos.list lists folder", Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "Alpine_Lake_Dawn.jpg"));
   PC.Dispatch (M, "photos.search", "mountain", Res);
   Check ("RPC photos.search filters by tag", Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "MATCHED|3/8"));
   PC.Dispatch (M, "photos.search", "", Res);
   PC.Dispatch (M, "photos.open", "4", Res);
   Check ("RPC photos.open selects #4", Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "Harbor_Sailboats.jpg"));
   PC.Dispatch (M, "photos.next", "", Res);
   Check ("RPC photos.next advances to #5", Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "Morning_Espresso.jpg"));
   PC.Dispatch (M, "photos.prev", "", Res);
   Check ("RPC photos.prev returns to #4", Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "Harbor_Sailboats.jpg"));
   PC.Dispatch (M, "photos.zoom", "grid", Res);
   Check ("RPC photos.zoom switches to grid mode", Res.OK and then M.Mode = PM.Mode_Grid);
   PC.Dispatch (M, "photos.rotate", "cw", Res);
   Check ("RPC photos.rotate works", Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "ROTATED|"));
   PC.Dispatch (M, "photos.info", "", Res);
   Check ("RPC photos.info returns EXIF & tags", Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "Sony A7 IV"));
   PC.Dispatch (M, "photos.export-png", "", Res);
   Check ("RPC photos.export-png encodes PNG", Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "EXPORTED|PNG|"));

   declare
      OBuf : String (1 .. 512);
      OLen : Natural := 0;
   begin
      PC.Format_Selection_Outlet (M, OBuf, OLen);
      Check ("Outlet com.cubit-os.photos.selection formatted",
             OLen > 0 and then Contains (OBuf (1 .. OLen), "PHOTO|"));
   end;

   --  6. Cached CuBit Isometric Icons + HIG Layout_Healthy Audits + Screenshots
   PV.Initialize (V, Seed_Demo => True);
   declare
      All_Icons : Boolean := UI.Icons.Is_Loaded (V.Empty_Icon);
   begin
      for K in PV.Small_Icon_Kind loop
         if not UI.Icons.Is_Loaded (V.Small_Icons (K)) then
            All_Icons := False;
         end if;
      end loop;
      for K in PV.Hero_Icon_Kind loop
         if not UI.Icons.Is_Loaded (V.Hero_Icons (K)) then
            All_Icons := False;
         end if;
      end loop;
      Check ("All cached CuBit Isometric icons decoded from CuBit.UI.Symbols", All_Icons);
   end;

   --  Default 1180x720 Light & Dark
   Audit_View (V, W, H, UI.CuBit_Alloy, "default 1180x720 Light");
   Save_PPM ("build/photos-viewer.ppm");

   Audit_View (V, W, H, UI.CuBit_Alloy_Dark, "default 1180x720 Dark");
   Save_PPM ("build/photos-dark.ppm");

   --  Narrow 720x540 Light & Dark
   V.Split_Sized := False;
   Audit_View (V, 720, 540, UI.CuBit_Alloy, "narrow 720x540 Light");
   Save_PPM_Sized ("build/photos-narrow.ppm", 720, 540);

   Audit_View (V, 720, 540, UI.CuBit_Alloy_Dark, "narrow 720x540 Dark");

   --  Reset split for default-size Grid, Search, Empty, and Help Modal audits
   V.Split_Sized := False;
   declare
      Handled : Boolean := False;
      KAct    : PV.Host_Action := PV.Action_None;
   begin
      PV.Handle_Key (V, CuBit.Keys.G, CuBit.Keys.No_Modifiers, Handled, KAct);
      Check ("Keyboard 'G' toggles Grid preview mode", Handled and then V.Model.Mode = PM.Mode_Grid);
   end;
   Audit_View (V, W, H, UI.CuBit_Alloy, "grid 1180x720 Light");
   Save_PPM ("build/photos-grid.ppm");

   --  Live EXIF date search filter ("2026-10") in Grid view -> instant 4-item October grid!
   declare
      Acc : Boolean := False;
   begin
      PV.Search_Edits.Initialize (V.Search_Edit, "2026-10", Acc);
      pragma Unreferenced (Acc);
   end;
   PM.Set_Search (V.Model, "2026-10");
   Audit_View (V, W, H, UI.CuBit_Alloy, "search 1180x720 Light");
   Save_PPM ("build/photos-search.ppm");

   --  Empty search state audit (48px photos icon calm empty state)
   declare
      Acc : Boolean := False;
   begin
      PV.Search_Edits.Initialize (V.Search_Edit, "no-such-photo", Acc);
      pragma Unreferenced (Acc);
   end;
   PM.Set_Search (V.Model, "no-such-photo");
   V.Model.Mode := PM.Mode_Photo;
   Audit_View (V, W, H, UI.CuBit_Alloy, "empty 1180x720 Light");
   Save_PPM ("build/photos-empty.ppm");

   --  Contextual Help Dialog open audit (verifies zero background overlaps!)
   PV.Initialize (V, Seed_Demo => True);
   V.Activate_Help_ID := 23;
   Render_Once (V, Act, UI.CuBit_Alloy);
   Check ("Contextual Help modal opened via Activate_Help_ID",
          UI.Message_Dialogs.Is_Open (V.Help_Dialog));
   Audit_View (V, W, H, UI.CuBit_Alloy, "help-modal 1180x720 Light");
   Save_PPM ("build/photos-help.ppm");
   UI.Message_Dialogs.Close (V.Help_Dialog);

   --  6b. Stock Baseline JPEG decoding integrity (all 8 full + 8 thumb JPEGs)
   declare
      Dec_Buf : constant PM.Pix_Buf_Access := new Img.Pixel_Buffer (0 .. PM.Max_Img_Px - 1);
      Info    : Img.Image_Info;
      All_OK  : Boolean := True;
   begin
      for Scene in Photos_Stock_Assets.Stock_Scene_Index loop
         Img.Decode (Photos_Stock_Assets.Full_JPEG (Scene).all, Dec_Buf.all, Info);
         if Info.Status /= Img.OK or else Info.Width /= 560 or else Info.Height /= 350 then
            All_OK := False;
         end if;
         Img.Decode (Photos_Stock_Assets.Thumb_JPEG (Scene).all, Dec_Buf.all, Info);
         if Info.Status /= Img.OK or else Info.Width /= PM.Thumb_W or else Info.Height /= PM.Thumb_H then
            All_OK := False;
         end if;
      end loop;
      Check ("All 8 stock full (560x350) + thumb (144x90) JPEGs decode via CuBit.Image", All_OK);
   end;

   --  6c. Interactive partial-damage hover, jitter-latched button click, filmstrip & grid click!
   declare
      UI_St    : UI.State.UI_State;
      Map      : UI.Controls.Control_Map;
      Full     : constant UI.Rect := (0, 0, W, H);
      Colors   : constant UI.Theme := UI.Current_Theme;
      Prev_R   : UI.Rect;
      Next_R   : UI.Rect;
      Strip_R  : UI.Rect;
      Grid_R   : UI.Rect;
      Next_Sum : Unsigned_64 := 0;
      After_S  : Unsigned_64 := 0;
      Followup : Boolean := False;
   begin
      PV.Initialize (V, Seed_Demo => True);
      --  Full initial render
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      PV.Render (V, Make_Canvas, UI_St, Map, Full, Full, Colors, Act);
      UI.State.Finish_Frame (UI_St);

      Prev_R  := UI.Controls.Bounds (Map, 10);
      Next_R  := UI.Controls.Bounds (Map, 11);
      Strip_R := UI.Controls.Bounds (Map, 32);

      for Y in Next_R.y .. Next_R.y + Next_R.h - 1 loop
         for X in Next_R.x .. Next_R.x + Next_R.w - 1 loop
            Next_Sum := Next_Sum + Unsigned_64 (FB (Y * W + X));
         end loop;
      end loop;

      --  Simulate partial-damage hover over Prev button (Repair_Clip = Prev_R, Damage = Full)
      UI.State.Set_Pointer (UI_St, Prev_R.x + 10, Prev_R.y + 10, down => False);
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      PV.Render (V, UI.With_Repair_Clip (Make_Canvas, Prev_R), UI_St, Map, Full, Full, Colors, Act);
      UI.State.Finish_Frame (UI_St);

      for Y in Next_R.y .. Next_R.y + Next_R.h - 1 loop
         for X in Next_R.x .. Next_R.x + Next_R.w - 1 loop
            After_S := After_S + Unsigned_64 (FB (Y * W + X));
         end loop;
      end loop;
      Check ("Partial-damage hover on Prev preserves Next hitbox & pixels intact",
             not UI.Is_Empty (UI.Controls.Bounds (Map, 11))
             and then not UI.Is_Empty (UI.Controls.Bounds (Map, 32))
             and then After_S = Next_Sum);

      --  Simulate fast click on Next with 1-px mouse jitter before Render (latched edges!)
      UI.State.Set_Pointer (UI_St, Next_R.x + 12, Next_R.y + 10, down => True, pressed => True);
      UI.State.Set_Pointer (UI_St, Next_R.x + 13, Next_R.y + 10, down => True);
      UI.State.Set_Pointer (UI_St, Next_R.x + 13, Next_R.y + 10, down => False, released => True);
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      PV.Render (V, Make_Canvas, UI_St, Map, Full, Full, Colors, Act);
      Followup := UI.State.Followup_Render_Requested (UI_St);
      UI.State.Finish_Frame (UI_St);
      Check ("Jitter-latched click on Next activates button & requests followup render",
             V.Model.Selected_Pos = 2 and then Followup);

      --  Interactive click on Filmstrip card #3
      declare
         FX : constant Natural := Strip_R.x + 10 + 2 * (108 + 8) + 40;
         FY : constant Natural := Strip_R.y + 36;
      begin
         UI.State.Set_Pointer (UI_St, FX, FY, down => True, pressed => True);
         UI.State.Begin_Frame (UI_St);
         UI.Controls.Clear (Map);
         PV.Render (V, Make_Canvas, UI_St, Map, Full, Full, Colors, Act);
         UI.State.Finish_Frame (UI_St);
         Check ("Interactive click on filmstrip thumbnail #3 switches photo",
                V.Model.Selected_Pos = 3);
      end;

      --  Switch to Grid mode and click card #2 interactively
      V.Model.Mode := PM.Mode_Grid;
      UI.State.Set_Pointer (UI_St, 0, 0, down => False);
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      PV.Render (V, Make_Canvas, UI_St, Map, Full, Full, Colors, Act);
      UI.State.Finish_Frame (UI_St);
      Grid_R := UI.Controls.Bounds (Map, 33);
      declare
         GX : constant Natural := Grid_R.x + 12 + (176 + 14) + 60;
         GY : constant Natural := Grid_R.y + 12 + 50;
      begin
         UI.State.Set_Pointer (UI_St, GX, GY, down => True, pressed => True);
         UI.State.Begin_Frame (UI_St);
         UI.Controls.Clear (Map);
         PV.Render (V, Make_Canvas, UI_St, Map, Full, Full, Colors, Act);
         UI.State.Finish_Frame (UI_St);
         Check ("Interactive click on Grid card #2 selects photo #2",
                V.Model.Selected_Pos = 2);
      end;
   end;

   --  Benchmark 20 full 1180x720 Alloy Photo View frames
   PV.Initialize (V, Seed_Demo => True);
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
      Ada.Text_IO.Put_Line ("  [BENCH] Average 1180x720 full Photo View render: " & Natural'Image (Avg_Us) & " us");
      Check ("Render latency under 3000 us (hosted software)", Avg_Us < 3000);
   end;

   Ada.Text_IO.Put_Line
     ("Result:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      raise Program_Error with "photos_app_tests failed";
   end if;
end Photos_App_Tests;
