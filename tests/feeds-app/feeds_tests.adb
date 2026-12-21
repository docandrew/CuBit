------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted regression, RSS/Atom/OPML/Podcast, local interest learning,
--  CuBit.Document (docs.app) PDF 1.4 interop, CCL RPC, and Machined Alloy HIG
--  Layout_Healthy + screenshot tests for CuBit Daily Brief & Feeds (feeds.app).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Calendar;
with Ada.Command_Line;
with Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Document;
with CuBit.Feeds;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with Feeds_CCL;
with Feeds_Model;
with Feeds_View;

procedure Feeds_Tests is
   package CF renames CuBit.Feeds;
   package CD renames CuBit.Document;
   package FM renames Feeds_Model;
   package FV renames Feeds_View;
   package TA renames CuBit.UI.Test_Audit;
   package UI renames CuBit.UI;
   use type CF.Source_Kind, CF.Feedback_State;
   use type CD.Doc_Format, CD.Document_Ptr;
   use type FM.Display_Mode, FV.Host_Action;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Assert (Cond : Boolean; Name : String) is
   begin
      if Cond then
         Put_Line ("  [PASS] " & Name);
         Passed := Passed + 1;
      else
         Put_Line ("  [FAIL] " & Name);
         Failed := Failed + 1;
      end if;
   end Assert;

   W        : constant Positive := 1200;
   H        : constant Positive := 740;
   NARROW_W : constant Positive := 760;
   NARROW_H : constant Positive := 480;

   type Pixel_Buf is array (Natural range <>) of aliased Unsigned_32;
   type Pixel_Buf_Ptr is access Pixel_Buf;

   function Trim_Img (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return (if S'Length > 1 and then S (S'First) = ' '
              then S (S'First + 1 .. S'Last) else S);
   end Trim_Img;

   procedure Save_PPM (Path : String; Buf : Pixel_Buf; Img_W, Img_H : Positive) is
      package SIO renames Ada.Streams.Stream_IO;
      use Ada.Streams;
      F      : SIO.File_Type;
      Header : constant String :=
        "P6" & ASCII.LF & Trim_Img (Img_W) & " " & Trim_Img (Img_H) & ASCII.LF & "255" & ASCII.LF;
      Row    : Stream_Element_Array (1 .. Stream_Element_Offset (Img_W * 3));
   begin
      SIO.Create (F, SIO.Out_File, Path);
      declare
         HBytes : Stream_Element_Array (1 .. Header'Length);
      begin
         for I in Header'Range loop
            HBytes (Stream_Element_Offset (I - Header'First + 1)) :=
              Stream_Element (Character'Pos (Header (I)));
         end loop;
         SIO.Write (F, HBytes);
      end;
      for Y in 0 .. Img_H - 1 loop
         for X in 0 .. Img_W - 1 loop
            declare
               P : constant Unsigned_32 := Buf (Y * Img_W + X);
               O : constant Stream_Element_Offset := Stream_Element_Offset (X * 3);
            begin
               Row (O + 1) := Stream_Element (Shift_Right (P, 16) and 16#FF#);
               Row (O + 2) := Stream_Element (Shift_Right (P, 8) and 16#FF#);
               Row (O + 3) := Stream_Element (P and 16#FF#);
            end;
         end loop;
         SIO.Write (F, Row);
      end loop;
      SIO.Close (F);
   end Save_PPM;

   procedure Save_Bytes (Path : String; Data : CF.Byte_Array; Len : Natural) is
      package SIO renames Ada.Streams.Stream_IO;
      use Ada.Streams;
      F : SIO.File_Type;
      Buf : Stream_Element_Array (1 .. Stream_Element_Offset (Len));
   begin
      SIO.Create (F, SIO.Out_File, Path);
      for I in 1 .. Len loop
         Buf (Stream_Element_Offset (I)) := Stream_Element (Data (I));
      end loop;
      SIO.Write (F, Buf);
      SIO.Close (F);
   end Save_Bytes;

   procedure Audit_And_Capture
     (V          : aliased in out FV.View_State;
      Img_W      : Positive;
      Img_H      : Positive;
      Colors     : UI.Theme;
      Label      : String;
      PPM_Path   : String := "";
      Audit_Modal : Boolean := False)
   is
      Buf   : constant Pixel_Buf_Ptr := new Pixel_Buf (0 .. Img_W * Img_H - 1);
      C     : constant UI.Canvas :=
        (addr => Buf.all'Address, width => Img_W, height => Img_H,
         pitch => Img_W * 4, others => <>);
      R     : constant UI.Rect := (0, 0, Img_W, Img_H);
      UI_St : UI.State.UI_State;
      Ctrls : UI.Controls.Control_Map;
      Tree  : aliased UI.Accessibility.Snapshot;
      Act   : FV.Host_Action;
      Aud   : TA.Layout_Audit_Result;
   begin
      Buf.all := [others => 16#FF_DCE2EA#];
      UI.Accessibility.Reset (Tree);
      UI.Controls.Attach_Accessibility (Ctrls, Tree'Unchecked_Access);
      UI.Reset_Truncation_Audit (Enable => True);
      UI.State.Begin_Frame (UI_St);
      FV.Render (V, C, UI_St, Ctrls, R, R, Colors, Act);
      UI.State.Finish_Frame (UI_St);
      pragma Unreferenced (Act);
      if Audit_Modal then
         Aud := TA.Audit_Layout (V.Modal_Layout, Ctrls, Tree);
      else
         Aud := TA.Audit_Layout (V.Layout, Ctrls, Tree);
      end if;
      Assert
        (TA.Healthy (Aud),
         "Layout_Healthy " & Label & " (" & TA.Layout_Audit_Summary (Aud) & ")");
      if PPM_Path'Length > 0 then
         Save_PPM (PPM_Path, Buf.all, Img_W, Img_H);
      end if;
   end Audit_And_Capture;

   type View_Access is access all FV.View_State;
   V    : constant View_Access := new FV.View_State;
   Resp : String (1 .. 1024);
   RLen : Natural := 0;
   Chg  : Boolean := False;
begin
   Put_Line ("=== CuBit Daily Brief & Feeds (feeds.app, APP-010.17) Hosted Tests ===");

   --  0. Clean default state: 0 fake articles/subscriptions + real Suggested Feeds catalog
   FV.Initialize (V.all, Seed_Demo => False);
   Assert (FV.All_Icons_Loaded (V.all),
           "All cached CuBit Isometric CVIF icons loaded once cleanly");
   Assert (V.Model.Item_Count = 0 and then V.Model.Sub_Count = 0
           and then FM.Suggested_URL (1) = "https://lwn.net/headlines/rss",
           "Clean default starts with 0 fake articles/subscriptions and real subscribable catalog");

   Audit_And_Capture (V.all, W, H, UI.CuBit_Alloy,      "Empty Light 1200x740", "build/feeds-default.ppm");
   Audit_And_Capture (V.all, W, H, UI.CuBit_Alloy_Dark, "Empty Dark 1200x740");
   Audit_And_Capture (V.all, NARROW_W, NARROW_H, UI.CuBit_Alloy,      "Empty Light 760x480");
   Audit_And_Capture (V.all, NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Empty Dark 760x480");

   declare
      Ctrl_M : CuBit.Keys.Modifier_Set := CuBit.Keys.No_Modifiers;
      Hand   : Boolean := False;
      KAct   : FV.Host_Action := FV.Action_None;
   begin
      Ctrl_M (CuBit.Keys.Ctrl) := True;
      FV.Handle_Key (V.all, CuBit.Keys.Q, Ctrl_M, Hand, KAct);
      Assert (Hand and then KAct = FV.Action_Close, "Feeds Ctrl+Q emits Action_Close cleanly");
   end;
   declare
      Added : Boolean := False;
   begin
      FM.Subscribe_Suggested (V.Model, 1, Added);
      Assert (Added and then V.Model.Sub_Count = 1
              and then FM.Is_Subscribed_URL (V.Model, FM.Suggested_URL (1)),
              "User can one-click subscribe to a real suggested feed from catalog");
   end;

   --  1. Initialize Feeds & Daily Brief test fixture (RSS 2.0 + Atom 1.0 + Podcast + OS Outlets)
   FV.Initialize (V.all, Seed_Demo => True);
   Assert (V.Model.Item_Count >= 8 and then V.Model.Sub_Count = 4,
           "Daily Brief test fixture initialized with 8 cross-OS/RSS/Podcast items & 4 subscriptions");

   --  Full HIG Layout_Healthy audit matrix across Default & Narrow sizes, Light & Dark themes
   Audit_And_Capture (V.all, W, H, UI.CuBit_Alloy,      "Stream Light 1200x740", "build/feeds-stream.ppm");
   Audit_And_Capture (V.all, W, H, UI.CuBit_Alloy_Dark, "Stream Dark 1200x740",  "build/feeds-dark.ppm");
   Audit_And_Capture (V.all, NARROW_W, NARROW_H, UI.CuBit_Alloy,      "Stream Light 760x480", "build/feeds-narrow.ppm");
   Audit_And_Capture (V.all, NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Stream Dark 760x480");

   --  Verify Subscribe Modal auto-sizing & zero overlap against background
   V.Model.Active_Mode := FM.Mode_Subscribe;
   Audit_And_Capture
     (V.all, W, H, UI.CuBit_Alloy, "Subscribe Modal Light 1200x740",
      "build/feeds-subscribe-modal.ppm", Audit_Modal => True);
   Audit_And_Capture
     (V.all, NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Subscribe Modal Dark 760x480",
      Audit_Modal => True);
   V.Model.Active_Mode := FM.Mode_Stream;

   --  Verify Podcast <enclosure> + <itunes:duration> parsed from RSS 2.0 XML
   Assert (V.Model.Podcast_Idx in 1 .. V.Model.Item_Count
           and then V.Model.Items (V.Model.Podcast_Idx).Kind = CF.Src_Podcast
           and then V.Model.Items (V.Model.Podcast_Idx).Duration_Secs = 2895
           and then V.Model.Items (V.Model.Podcast_Idx).Audio_Len > 10,
           "Podcast RSS 2.0 <enclosure> audio URL & 48:15 duration parsed cleanly");

   --  2. OPML 2.0 round-trip
   declare
      OPML : constant String := CF.Format_OPML (V.Model.Subscriptions, V.Model.Sub_Count);
      Out_Subs : CF.Subscription_Array;
      Out_Cnt  : Natural := 0;
   begin
      CF.Parse_OPML (OPML, Out_Subs, Out_Cnt);
      Assert (Out_Cnt = V.Model.Sub_Count and then Out_Subs (4).Is_Podcast,
              "OPML 2.0 export & re-import round-trip preserves feeds & podcast flags");
   end;

   --  3. Hostile HTML/tracker sanitization in RSS descriptions
   declare
      Bad_RSS : constant String :=
        "<rss><channel><title>Test</title><item><title>Clean &amp; Safe</title>" &
        "<description><script>evil()</script><p>Hello</p><img src=""https://track.bad/1.gif""/></description>" &
        "</item></channel></rss>";
      Parsed : CF.Feed_Item_Array;
      Cnt    : Natural := 0;
   begin
      CF.Parse_Feed_XML (Bad_RSS, "Fallback", Parsed, Cnt);
      Assert (Cnt = 1 and then Parsed (1).Blocked_Trackers = 1
              and then Parsed (1).Title (1 .. Parsed (1).Title_Len) = "Clean & Safe"
              and then Parsed (1).Body_Text (1 .. Parsed (1).Body_Len) = "Hello",
              "Hostile RSS <script> stripped, remote tracker counted, XML entities decoded");
   end;

   --  4. Render & audit Newspaper broadsheet mode across Light/Dark & Default/Narrow
   FM.Toggle_Newspaper_Mode (V.Model);
   Assert (V.Model.Active_Mode = FM.Mode_Newspaper, "Newspaper Reader broadsheet mode toggled");
   Audit_And_Capture
     (V.all, W, H, UI.CuBit_Alloy, "Newspaper Light 1200x740", "build/feeds-newspaper-mode.ppm");
   Audit_And_Capture
     (V.all, NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Newspaper Dark 760x480");
   FM.Toggle_Newspaper_Mode (V.Model);

   --  5. Generate Printable US-Letter PDF 1.4 AND verify it directly in CuBit.Document (docs.app)!
   declare
      PDF_Buf : CF.Byte_Array (1 .. 16_384);
      PDF_Len : Natural := 0;
      OK_Gen  : Boolean := False;
   begin
      FM.Export_Newspaper_PDF (V.Model, PDF_Buf, PDF_Len, OK_Gen);
      Assert (OK_Gen and then PDF_Len > 1200,
              "Generated printable US-Letter PDF 1.4 Morning Edition (" & Natural'Image (PDF_Len) & " B)");
      Save_Bytes ("build/morning-edition.pdf", PDF_Buf, PDF_Len);

      declare
         Doc_Bytes : CD.Byte_Array (1 .. PDF_Len);
         Doc_Ptr   : CD.Document_Ptr := null;
         OK_Load   : Boolean := False;
         Hits      : CD.Hit_Array;
         Hit_Cnt   : Natural := 0;
      begin
         for I in 1 .. PDF_Len loop
            Doc_Bytes (I) := PDF_Buf (I);
         end loop;
         CD.Load_Document (Doc_Bytes, "morning-edition.pdf", Doc_Ptr, OK_Load);
         Assert (OK_Load and then Doc_Ptr /= null and then Doc_Ptr.Format = CD.Fmt_PDF
                 and then Doc_Ptr.Page_Count = 1,
                 "Cross-app interop: CuBit docs.app (CuBit.Document) opens generated Newspaper PDF cleanly");
         if Doc_Ptr /= null then
            CD.Search_Document (Doc_Ptr.all, "CUBIT DAILY BRIEF", Hits, Hit_Cnt);
            Assert (Hit_Cnt >= 1,
                    "Cross-app interop: docs.app full-text search finds masthead inside generated PDF");
            CD.Free_Document (Doc_Ptr);
         end if;
      end;
   end;

   --  6. Private on-device Interest Engine learning (+ boosts, - sinks)
   declare
      Last_Idx  : constant Positive := V.Model.Item_Count;
      Before_Sc : constant Natural := V.Model.Items (Last_Idx).Score_Pct;
      Target_T  : constant String :=
        V.Model.Items (Last_Idx).Title (1 .. V.Model.Items (Last_Idx).Title_Len);
      After_Sc  : Natural := 0;
   begin
      FM.Select_Item (V.Model, Last_Idx);
      FM.Vote_Selected (V.Model, CF.Vote_Interesting);
      for I in 1 .. V.Model.Item_Count loop
         if V.Model.Items (I).Title (1 .. V.Model.Items (I).Title_Len) = Target_T then
            After_Sc := V.Model.Items (I).Score_Pct;
            exit;
         end if;
      end loop;
      Assert (After_Sc > Before_Sc,
              "Local Interest Engine boosts story score immediately on Interesting [+]");

      FM.Vote_Selected (V.Model, CF.Vote_Less);
      for I in 1 .. V.Model.Item_Count loop
         if V.Model.Items (I).Title (1 .. V.Model.Items (I).Title_Len) = Target_T then
            After_Sc := V.Model.Items (I).Score_Pct;
            exit;
         end if;
      end loop;
      Assert (After_Sc < Before_Sc,
              "Local Interest Engine lowers story score immediately on Less Like This [-]");
   end;

   --  7. VIP Desktop Alert gating (fires for VIP/high-relevance, suppressed when Alerts: Off)
   declare
      VIP_Item : CF.Feed_Item;
      Noisy    : CF.Feed_Item;
      Alert    : FM.Pending_Alert;
   begin
      VIP_Item.Kind := CF.Src_RSS;
      VIP_Item.Is_VIP := True;
      VIP_Item.Title (1 .. 18) := "Urgent Kernel Fix!";
      VIP_Item.Title_Len := 18;
      VIP_Item.Source_Name (1 .. 4) := "CISA";
      VIP_Item.Source_Len := 4;
      FM.Ingest_Feed_Item (V.Model, VIP_Item);
      FM.Consume_Pending_Alert (V.Model, Alert);
      Assert (Alert.Ready, "Desktop notification emitted for VIP feed item when Alerts: VIP");

      Noisy.Kind := CF.Src_RSS;
      Noisy.Is_VIP := False;
      Noisy.Title (1 .. 14) := "Random Gadget!";
      Noisy.Title_Len := 14;
      Noisy.Source_Name (1 .. 4) := "Blog";
      Noisy.Source_Len := 4;
      FM.Ingest_Feed_Item (V.Model, Noisy);
      FM.Consume_Pending_Alert (V.Model, Alert);
      Assert (not Alert.Ready, "Desktop notification skipped for low-relevance non-VIP feed item");

      FM.Set_VIP_Alerts (V.Model, False);
      FM.Ingest_Feed_Item (V.Model, VIP_Item);
      FM.Consume_Pending_Alert (V.Model, Alert);
      Assert (not Alert.Ready, "Desktop notification suppressed when Alerts: Off");
   end;

   --  8. Podcast playback controls + Save to Notes + CCL RPC (including local LLM briefing hook)
   FM.Toggle_Podcast_Play (V.Model);
   FM.Skip_Podcast (V.Model, 30);
   FM.Cycle_Podcast_Speed (V.Model);
   Assert (V.Model.Podcast_Playing and then V.Model.Podcast_Pos_S = 790
           and then FM.Speed_Label (V.Model.Podcast_Speed) = "1.5x",
           "Podcast transport controls (Play, +30s skip, 1.5x speed) verified");

   declare
      Todo_Buf : String (1 .. 192);
      Todo_Len : Natural := 0;
   begin
      FM.Select_Item (V.Model, 1);
      FM.Save_Selected_To_Notes (V.Model);
      FM.Consume_Pending_Todo (V.Model, Todo_Buf, Todo_Len);
      Assert (Todo_Len > 10 and then Todo_Buf (1 .. 6) = "- [ ] ",
              "One-click + Save to Notes emits Markdown To-Do for com.cubit-os.notes.todos");
   end;

   Feeds_CCL.Dispatch (V.Model, "feeds.set-briefing Local LLM B1|Local LLM B2|Local LLM B3", Resp, RLen, Chg);
   Assert (Chg and then V.Model.LLM_Brief_Used
           and then V.Model.Bullet_1 (1 .. V.Model.Bullet_1_Len) = "Local LLM B1",
           "RPC feeds.set-briefing (ML-001 local LLM hook) updates Morning Briefing bullets");

   Feeds_CCL.Dispatch (V.Model, "feeds.export-pdf", Resp, RLen, Chg);
   Assert (Chg and then RLen > 10, "RPC feeds.export-pdf generates Morning Edition PDF from CLI");

   Feeds_CCL.Dispatch (V.Model, "feeds.status", Resp, RLen, Chg);
   Assert (RLen > 20, "RPC feeds.status returns unread, affinities & zero-exec sandbox telemetry");

   --  9. Render latency benchmark (10 frames at 1200x740)
   declare
      use Ada.Calendar;
      Pixels : constant Pixel_Buf_Ptr := new Pixel_Buf (0 .. W * H - 1);
      C      : constant UI.Canvas :=
        (addr => Pixels.all'Address, width => W, height => H, pitch => W * 4, others => <>);
      UI_St  : UI.State.UI_State;
      Ctrls  : UI.Controls.Control_Map;
      Act    : FV.Host_Action;
      T0     : Time;
      Avg_Us : Natural;
   begin
      Pixels.all := [others => 16#FF_DCE2EA#];
      --  Warm up icon bitmap caches once before timing steady-state frames.
      UI.State.Begin_Frame (UI_St);
      FV.Render (V.all, C, UI_St, Ctrls, (0, 0, W, H), (0, 0, W, H), UI.CuBit_Alloy, Act);
      UI.State.Finish_Frame (UI_St);
      T0 := Clock;
      for F in 1 .. 10 loop
         UI.State.Begin_Frame (UI_St);
         FV.Render (V.all, C, UI_St, Ctrls, (0, 0, W, H), (0, 0, W, H), UI.CuBit_Alloy, Act);
         UI.State.Finish_Frame (UI_St);
      end loop;
      pragma Unreferenced (Act);
      Avg_Us := Natural (Duration'Max (0.0, Clock - T0) * 100_000.0);
      Put_Line ("  [BENCH] Average 1200x740 CuBit Feeds full render:" & Natural'Image (Avg_Us) & " us");
      Assert (Avg_Us < 2500, "CuBit Feeds render latency under 2500 us (hosted software)");
   end;

   Put_Line ("Result:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Feeds_Tests;
