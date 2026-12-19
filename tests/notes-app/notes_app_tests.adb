------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted tests, latency benchmark, CCL RPC / To-Do outlet verification, and
--  real CuBit.UI pixel-buffer screenshot renderer for Notes (notes.app).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Calendar; use Ada.Calendar;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Controls;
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

   WIDTH  : constant := 1_060;
   HEIGHT : constant := 680;

   type Pixel_Buffer is array (0 .. WIDTH * HEIGHT - 1) of Unsigned_32;
   type Pixel_Buffer_Access is access Pixel_Buffer;

   Pixels : constant Pixel_Buffer_Access := new Pixel_Buffer'(others => 16#FF00_0000#);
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
      UI.Controls.Clear (Map.all);
      V.Render (View.all, Canvas, UI_St.all, Map.all, Bounds, Bounds, Colors, Act);
      pragma Unreferenced (Act);
   end Render_Once;

   procedure Save_PPM (Path : String) is
      use Ada.Streams.Stream_IO;
      File   : File_Type;
      Header : constant String := "P6" & ASCII.LF & "1060 680" & ASCII.LF & "255" & ASCII.LF;
      Row    : Ada.Streams.Stream_Element_Array (1 .. WIDTH * 3);
   begin
      Render_Once;
      Create (File, Out_File, Path);
      for Ch of Header loop
         Ada.Streams.Stream_Element_Array'Write
           (Stream (File), [1 => Ada.Streams.Stream_Element (Character'Pos (Ch))]);
      end loop;
      for Y in 0 .. HEIGHT - 1 loop
         for X in 0 .. WIDTH - 1 loop
            declare
               P    : constant Unsigned_32 := Pixels (Y * WIDTH + X);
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
   end Save_PPM;

   Changed : Boolean := False;
   Act     : V.Host_Action := V.Action_None;
   Reply   : Notes_CCL.RPC_Reply;
   Buf     : String (1 .. 4_096);
   Len     : Natural := 0;
   Before_Open : Natural;
begin
   --  1. Initialize with the single starter example note and verify To-Do extraction.
   V.Initialize (View.all, Seed_Examples => True);
   Check (View.Model.Note_Total = 1, "single default starter note loaded");
   Check (View.Model.Open_Todo_Total = 1, "1 starter checkbox auto-extracted");
   Check (M.Block_Due (View.Model.Notes (1).Blocks (3)) = "Today",
          "parsed @due(Today) cleanly from Markdown checkbox");

   --  2. Render calm default screenshot, direct-editing screenshot, and To-Dos sidebar screenshot!
   Save_PPM ("build/notes-default.ppm");

   View.Block_Editing := True;
   V.Sync_Block_Editor (View.all);
   Save_PPM ("build/notes-editing.ppm");
   View.Block_Editing := False;

   View.Model.Sidebar := M.Mode_Todos;
   Save_PPM ("build/notes-todos-sidebar.ppm");
   View.Model.Sidebar := M.Mode_Notes;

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
   --  Check one meal item so Clear Done button appears in the screenshot!
   M.Toggle_Block_Checked (View.Model, M.Selected_Note_Slot (View.Model), 3);
   Save_PPM ("build/notes-meal-plan.ppm");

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

   --  5b. Natural due-date parsing, anchoring, + Due setter, and long-note scrolling.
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

      --  Layer 1 viewport-matrix & truncation audit at startup 960x640 and min 720x480.
      declare
         procedure Audit_Size (AW, AH : Positive; Tag : String) is
            Bnd   : constant UI.Rect := (0, 0, AW, AH);
            C     : constant UI.Canvas :=
              (addr => Pixels.all'Address, width => AW, height => AH, pitch => WIDTH * 4, others => <>);
            A_Out : V.Host_Action;
            Cols  : Natural;
         begin
            Pixels.all := [others => 0];
            View.Split_Sized := False;
            UI.Reset_Truncation_Audit (Enable => True);
            UI.State.Begin_Frame (UI_St.all);
            UI.Controls.Clear (Map.all);
            V.Render (View.all, C, UI_St.all, Map.all, Bnd, Bnd, UI.CuBit_Alloy, A_Out);
            UI.State.Finish_Frame (UI_St.all);
            UI.Reset_Truncation_Audit (Enable => False);
            pragma Unreferenced (A_Out);
            Cols := UI.Test_Audit.Region_Distinct_Colors
              (Pixels.all'Address, WIDTH * 4, AW, AH, View.Doc_Viewport);
            Ada.Text_IO.Put_Line
              ("  [AUDIT] Notes " & Tag & ": doc_colors=" & Natural'Image (Cols)
               & " truncations=" & Natural'Image (UI.Truncation_Count)
               & " (" & UI.Test_Audit.Truncation_Summary & ")");
            Check (UI.Test_Audit.Controls_Healthy (Map.all), "Notes " & Tag & " control map healthy");
            Check (Cols >= 6, "Notes " & Tag & " document canvas renders non-blank content");
         end Audit_Size;
      begin
         Audit_Size (960, 640, "default 960x640");
         Audit_Size (720, 480, "min 720x480");
         View.Split_Sized := False;
      end;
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
