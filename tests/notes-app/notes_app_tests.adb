------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted tests, CuBit HIG Layout_Healthy audits (Light/Dark, Default/Narrow,
--  editing, To-Dos, empty state, and modal), latency benchmark, CCL RPC /
--  To-Do outlet verification, and real CuBit.UI PNG screenshot renderer for
--  Notes (notes.app).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Calendar; use Ada.Calendar;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with Notes_CCL;
with Notes_Model;
with Notes_View;

procedure Notes_App_Tests is
   use type Ada.Streams.Stream_Element_Offset;
   use type Notes_Model.Block_Kind, Notes_View.Host_Action;
   package M renames Notes_Model;
   package V renames Notes_View;
   package Keys renames CuBit.Keys;
   package UI renames CuBit.UI;

   WIDTH    : constant := 1_060;
   HEIGHT   : constant := 680;
   NARROW_W : constant := 720;
   NARROW_H : constant := 480;

   type Pixel_Buffer is array (Natural range <>) of Unsigned_32;
   type Pixel_Buffer_Access is access Pixel_Buffer;

   Pixels : constant Pixel_Buffer_Access :=
     new Pixel_Buffer (0 .. WIDTH * HEIGHT - 1);
   Canvas : constant UI.Canvas :=
     (addr => Pixels.all'Address, width => WIDTH, height => HEIGHT, pitch => WIDTH * 4,
      clipEnabled => False, clip => (others => 0), others => <>);
   Bounds : constant UI.Rect := (x => 0, y => 0, w => WIDTH, h => HEIGHT);
   Colors : constant UI.Theme := UI.CuBit_Alloy;

   type UI_State_Access is access UI.State.UI_State;
   type Control_Map_Access is access UI.Controls.Control_Map;
   type View_Access is access V.View_State;

   UI_St : constant UI_State_Access := new UI.State.UI_State;
   Map   : constant Control_Map_Access := new UI.Controls.Control_Map;
   View  : constant View_Access := new V.View_State;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Label : String) is
   begin
      if Cond then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Label);
      end if;
   end Check;

   procedure Render_Once is
      Act : V.Host_Action;
   begin
      UI.State.Begin_Frame (UI_St.all);
      UI.Controls.Clear (Map.all);
      V.Render (View.all, Canvas, UI_St.all, Map.all, Bounds, Bounds, Colors, Act);
      UI.State.Finish_Frame (UI_St.all);
      pragma Unreferenced (Act);
   end Render_Once;

   procedure Write_PPM
     (Path : String;
      Buf  : Pixel_Buffer;
      W, H : Positive)
   is
      use Ada.Streams.Stream_IO;
      File   : File_Type;
      W_Img  : constant String := Positive'Image (W);
      H_Img  : constant String := Positive'Image (H);
      Header : constant String :=
        "P6" & ASCII.LF
        & W_Img (W_Img'First + 1 .. W_Img'Last) & " "
        & H_Img (H_Img'First + 1 .. H_Img'Last) & ASCII.LF
        & "255" & ASCII.LF;
      Row    : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (W * 3));
   begin
      Create (File, Out_File, Path);
      for Ch of Header loop
         Ada.Streams.Stream_Element_Array'Write
           (Stream (File), [1 => Ada.Streams.Stream_Element (Character'Pos (Ch))]);
      end loop;
      for Y in 0 .. H - 1 loop
         for X in 0 .. W - 1 loop
            declare
               P    : constant Unsigned_32 := Buf (Y * W + X);
               Base : constant Ada.Streams.Stream_Element_Offset :=
                 Ada.Streams.Stream_Element_Offset (X * 3);
            begin
               Row (Base + 1) := Ada.Streams.Stream_Element ((Shift_Right (P, 16)) and 16#FF#);
               Row (Base + 2) := Ada.Streams.Stream_Element ((Shift_Right (P, 8)) and 16#FF#);
               Row (Base + 3) := Ada.Streams.Stream_Element (P and 16#FF#);
            end;
         end loop;
         Ada.Streams.Stream_Element_Array'Write (Stream (File), Row);
      end loop;
      Close (File);
   end Write_PPM;

   procedure Audit_And_Capture
     (W, H     : Positive;
      Theme    : UI.Theme;
      Label    : String;
      PPM_Path : String := "")
   is
      Buf   : constant Pixel_Buffer_Access := new Pixel_Buffer (0 .. W * H - 1);
      C     : constant UI.Canvas :=
        (addr => Buf.all'Address, width => W, height => H, pitch => W * 4,
         clipEnabled => False, clip => (others => 0), others => <>);
      R     : constant UI.Rect := (0, 0, W, H);
      A_UI  : UI.State.UI_State;
      A_Map : UI.Controls.Control_Map;
      Tree  : aliased UI.Accessibility.Snapshot;
      Act   : V.Host_Action;
      Aud   : UI.Test_Audit.Layout_Audit_Result;
   begin
      Buf.all := [others => 16#FF00_0000#];
      View.Split_Sized := False;
      UI.Accessibility.Reset (Tree);
      UI.Controls.Attach_Accessibility (A_Map, Tree'Unchecked_Access);
      UI.Reset_Truncation_Audit (Enable => True);
      UI.State.Begin_Frame (A_UI);
      V.Render (View.all, C, A_UI, A_Map, R, R, Theme, Act);
      UI.State.Finish_Frame (A_UI);
      pragma Unreferenced (Act);
      Aud := UI.Test_Audit.Audit_Layout (View.Layout, A_Map, Tree);
      declare
         Summary : constant String := UI.Test_Audit.Layout_Audit_Summary (Aud);
      begin
         UI.Reset_Truncation_Audit (Enable => False);
         Ada.Text_IO.Put_Line ("  [AUDIT] Notes " & Label & ": " & Summary);
         Check
           (UI.Test_Audit.Healthy (Aud),
            "Layout_Healthy " & Label & " (" & Summary & ")");
      end;
      if PPM_Path'Length > 0 then
         Write_PPM (PPM_Path, Buf.all, W, H);
      end if;
   end Audit_And_Capture;

   Changed     : Boolean := False;
   Act         : V.Host_Action := V.Action_None;
   Reply       : Notes_CCL.RPC_Reply;
   Buf         : String (1 .. 4_096);
   Len         : Natural := 0;
   Before_Open : Natural;
begin
   Pixels.all := [others => 16#FF00_0000#];

   --  1. Initialize with the single starter example note and verify To-Do extraction + icons.
   V.Initialize (View.all, Seed_Examples => True);
   Check (V.All_Icons_Loaded (View.all), "all cached CuBit Isometric CVIF icons loaded");
   Check (View.Model.Note_Total = 1, "single default starter note loaded");
   Check (View.Model.Open_Todo_Total = 1, "1 starter checkbox auto-extracted");
   Check (M.Block_Due (View.Model.Notes (1).Blocks (3)) = "Today",
          "parsed @due(Today) cleanly from Markdown checkbox");

   --  2. HIG Layout_Healthy audits & screenshots across default/narrow and Light/Dark themes!
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy,      "Light 1060x680 default", "build/notes-default.ppm");
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy_Dark, "Dark 1060x680 default",  "build/notes-dark.ppm");
   Audit_And_Capture (960, 640, UI.CuBit_Alloy,           "Light 960x640 default");
   Audit_And_Capture (960, 640, UI.CuBit_Alloy_Dark,      "Dark 960x640 default");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy,      "Light 720x480 narrow", "build/notes-narrow.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Dark 720x480 narrow");

   View.Block_Editing := True;
   V.Sync_Block_Editor (View.all);
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy, "Light 1060x680 editing", "build/notes-editing.ppm");
   View.Block_Editing := False;

   View.Model.Sidebar := M.Mode_Todos;
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy, "Light 1060x680 to-dos sidebar", "build/notes-todos-sidebar.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Dark 720x480 to-dos sidebar");
   View.Model.Sidebar := M.Mode_Notes;

   --  Audit empty state (filter matches no notes) and open confirmation modal.
   M.Set_Filter (View.Model, "zzz-no-match-xyz");
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy, "Light 1060x680 empty state");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Dark 720x480 empty state");
   M.Set_Filter (View.Model, "");

   UI.Message_Dialogs.Open
     (View.Confirm_Delete, UI.Message_Dialogs.Confirm,
      "Delete Note?", "Delete 'Welcome to CuBit Notes' and remove its tasks from To-Dos?");
   UI.Message_Dialogs.Layout (View.Confirm_Delete, Bounds);
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy, "Light 1060x680 delete confirm modal");
   UI.Message_Dialogs.Close (View.Confirm_Delete);

   --  3. Verify Markdown serialization round-trip preserves checkboxes & @due tags.
   M.Serialize_Markdown (View.Model.Notes (1), Buf, Len);
   Check (Len > 100, "Serialize_Markdown produced portable .md text");
   declare
      Copy : M.Note_Record;
   begin
      M.Parse_Markdown (Copy, Buf (1 .. Len));
      Check (Copy.Block_Total = View.Model.Notes (1).Block_Total,
             "Markdown round-trip preserved exact block count");
      Check (Copy.Blocks (3).Kind = M.Block_Todo
             and then M.Block_Due (Copy.Blocks (3)) = "Today",
             "Markdown round-trip preserved checkbox and @due tag");
   end;

   --  4. Direct keyboard editing & auto-converting "[] ..." to a live To-Do!
   Before_Open := View.Model.Open_Todo_Total;
   V.Handle_Key (View.all, Keys."+" (Keys.Ctrl, Keys.N), UI_St.all, Changed, Act);
   Check (Changed and then View.Model.Note_Total = 2 and then View.Block_Editing,
          "Ctrl+N creates note and enters direct editing");
   V.Handle_Text (View.all, "[] Ship Weather app @due(Tomorrow 09:00)", Changed, Act);
   Check (Changed and then View.Model.Open_Todo_Total = Before_Open + 1
          and then Act = V.Action_Publish_Todos,
          "typing '[] ... @due(...)' auto-recognizes a live To-Do and triggers outlet publish");

   --  Pressing Enter on a To-Do auto-continues with another To-Do!
   V.Handle_Key (View.all, Keys."+" (Keys.Enter), UI_St.all, Changed, Act);
   Check (View.Model.Notes (M.Selected_Note_Slot (View.Model)).Blocks (View.Model.Active_Block).Kind = M.Block_Todo,
          "Enter on To-Do auto-continues checklist");

   --  5. Full CCL RPC suite + com.cubit-os.notes.todos outlet encoding.
   Notes_CCL.Execute_Command (View.Model, "notes.todos", Reply);
   Check (Reply.OK and then Notes_CCL.Reply_String (Reply)'Length > 80,
          "CCL notes.todos returns aggregated typed Todo records");
   Ada.Text_IO.Put_Line ("CCL todos preview: " &
     Notes_CCL.Reply_String (Reply) (1 .. Natural'Min (160, Reply.Body_Len)) & "...");

   Before_Open := View.Model.Open_Todo_Total;
   Notes_CCL.Execute_Command (View.Model, "notes.toggle-todo 1", Reply);
   Check (Reply.OK and then View.Model.Open_Todo_Total = Before_Open - 1,
          "CCL notes.toggle-todo toggles source checkbox and decrements open count");

   Notes_CCL.Execute_Command (View.Model, "notes.append 1 - [ ] Verify alerts @due(Mon 10:00)", Reply);
   Check (Reply.OK and then Reply.Todos_Dirty, "CCL notes.append adds live To-Do from CLI");

   Notes_CCL.Execute_Command (View.Model, "notes.search alerts", Reply);
   Check (Reply.OK and then View.Model.Visible_Count = 1 and then View.Model.Todo_Total = 1,
          "CCL notes.search filters both notes and aggregated To-Dos");
   Notes_CCL.Execute_Command (View.Model, "notes.search ", Reply);

   --  5b. Smart List Templates (APP-010.18): Weekly Meal Plan & Grocery + Clear Checked
   Notes_CCL.Execute_Command (View.Model, "notes.from-template meal-plan", Reply);
   Check (Reply.OK and then Reply.Todos_Dirty,
          "CCL notes.from-template meal-plan creates calendar-synced meal plan");
   View.Block_Editing := False;
   View.Model.Sidebar := M.Mode_Notes;
   --  Check one meal item so Clear Done button + Unsaved badge appear in the screenshot!
   M.Toggle_Block_Checked (View.Model, M.Selected_Note_Slot (View.Model), 3);
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy, "Light 1060x680 meal plan", "build/notes-meal-plan.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy, "Light 720x480 meal plan narrow");

   declare
      Checked_Before : constant Natural := M.Note_Checked_Todos (View.Model.Notes (M.Selected_Note_Slot (View.Model)));
   begin
      Notes_CCL.Execute_Command (View.Model, "notes.clear-checked", Reply);
      Check (Reply.OK and then Checked_Before = 1
             and then M.Note_Checked_Todos (View.Model.Notes (M.Selected_Note_Slot (View.Model))) = 0,
             "CCL notes.clear-checked removes completed list items");
   end;

   Notes_CCL.Execute_Command (View.Model, "notes.from-template grocery", Reply);
   Check (Reply.OK and then Reply.Todos_Dirty,
          "CCL notes.from-template grocery creates aisle-grouped grocery checklist");

   --  5c. Natural due-date parsing, anchoring, + Due setter, and long-note scrolling.
   declare
      Note_Slot : M.Note_Count;
      Added     : Boolean := False;
      W_Chg     : Boolean := False;
   begin
      M.Set_Today (View.Model, 2026, 12, 18); -- Friday 2026-12-18
      M.Create_Note (View.Model, "Due & Scroll Check", M.NB_Work, "Now", Note_Slot);
      Check (Note_Slot > 0, "created long note for due/scroll check");

      --  Check all natural date forms anchor to concrete ISO dates:
      M.Update_Block_Text (View.Model, Note_Slot, 2, "- [ ] Today task @due(today)");
      Check (M.Block_Due (View.Model.Notes (Note_Slot).Blocks (2)) = "2026-12-18",
             "@due(today) anchors to 2026-12-18");

      M.Update_Block_Text (View.Model, Note_Slot, 2, "- [ ] Tomorrow task @due(tomorrow)");
      Check (M.Block_Due (View.Model.Notes (Note_Slot).Blocks (2)) = "2026-12-19",
             "@due(tomorrow) anchors to immutable 2026-12-19");

      M.Update_Block_Text (View.Model, Note_Slot, 2, "- [ ] Day-month short @due(23 Dec)");
      Check (M.Block_Due (View.Model.Notes (Note_Slot).Blocks (2)) = "2026-12-23",
             "@due(23 Dec) anchors to 2026-12-23");

      M.Update_Block_Text (View.Model, Note_Slot, 2, "- [ ] Day-month-year @due(23 Dec 2026)");
      Check (M.Block_Due (View.Model.Notes (Note_Slot).Blocks (2)) = "2026-12-23",
             "@due(23 Dec 2026) anchors to 2026-12-23");

      M.Update_Block_Text (View.Model, Note_Slot, 2, "- [ ] Month-day @due(Dec 23)");
      Check (M.Block_Due (View.Model.Notes (Note_Slot).Blocks (2)) = "2026-12-23",
             "@due(Dec 23) anchors to 2026-12-23");

      M.Update_Block_Text (View.Model, Note_Slot, 2, "- [ ] Weekday @due(Monday)");
      Check (M.Block_Due (View.Model.Notes (Note_Slot).Blocks (2)) = "2026-12-21",
             "@due(Monday) from Fri 2026-12-18 anchors to Mon 2026-12-21");

      M.Update_Block_Text (View.Model, Note_Slot, 2, "- [ ] Weekday with time @due(Fri 14:00)");
      Check (M.Block_Due (View.Model.Notes (Note_Slot).Blocks (2)) = "2026-12-25 14:00",
             "@due(Fri 14:00) anchors to next Friday with time preserved");

      M.Set_Block_Due (View.Model, Note_Slot, 2, "in 3 days");
      Check (M.Block_Due (View.Model.Notes (Note_Slot).Blocks (2)) = "2026-12-21",
             "Set_Block_Due('in 3 days') anchors cleanly");

      --  Append 40 lines to exceed viewport height and verify scrolling works.
      for K in 1 .. 40 loop
         M.Append_Markdown_Line
           (View.Model, Note_Slot, "- [ ] Scroll test item #" & Natural'Image (K), Added);
      end loop;
      Render_Once;
      Check (View.Doc_Content_H > View.Doc_View_H,
             "long note content height exceeds viewport height");
      --  Verify scrolling visibly shifts pixels in the note document viewport!
      declare
         Before_Scroll : constant Pixel_Buffer_Access := new Pixel_Buffer'(Pixels.all);
         Diff_Px       : Natural;
      begin
         V.Handle_Wheel
           (View.all, View.Doc_Viewport.x + 20, View.Doc_Viewport.y + 20, 1, W_Chg);
         Check (W_Chg and then View.Doc_Scroll > 0,
                "mouse wheel scrolls down inside long note");
         Render_Once;
         Check (View.Doc_Scroll > 0, "scrolled offset persists cleanly across render");
         Diff_Px := UI.Test_Audit.Region_Changed_Pixels
           (Before_Scroll.all'Address, Pixels.all'Address, WIDTH * 4, WIDTH, HEIGHT, View.Doc_Viewport);
         Check (Diff_Px > 1_000, "scrolling note visibly changes >1000 viewport pixels");
      end;

      --  Verify non-blank content + Layout_Healthy on long scrolling Work note!
      Audit_And_Capture (960, 640, UI.CuBit_Alloy, "long note 960x640");
      Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy, "long note 720x480");
      declare
         Cols : constant Natural :=
           UI.Test_Audit.Region_Distinct_Colors
             (Pixels.all'Address, WIDTH * 4, WIDTH, HEIGHT, View.Doc_Viewport);
      begin
         Check (Cols >= 6, "long note document canvas renders non-blank content");
      end;
      View.Split_Sized := False;
   end;

   --  6. Latency benchmark: 10 full 1060x680 Alloy frames.
   declare
      T0, T1 : Time;
   begin
      View.Block_Editing := False;
      T0 := Clock;
      for F in 1 .. 10 loop
         Render_Once;
      end loop;
      T1 := Clock;
      declare
         Per_Frame_Us : constant Natural := Natural (Float (T1 - T0) * 1_000_000.0 / 10.0);
      begin
         Ada.Text_IO.Put_Line ("1060x680 full Alloy frame render: " & Per_Frame_Us'Image & " us");
         Check (Per_Frame_Us < 16_000, "full software frame render faster than 60 Hz budget");
      end;
   end;

   Ada.Text_IO.Put_Line ("notes-app hosted tests: " & Passed'Image & " passed," & Failed'Image & " failed.");
   if Failed > 0 then
      raise Program_Error with "notes-app hosted test failure";
   end if;
end Notes_App_Tests;
