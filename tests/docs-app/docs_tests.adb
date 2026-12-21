------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted tests, Python PDF/EPUB interop, hostile input safety, CCL RPC tests,
--  HIG Layout_Healthy audits (Light/Dark, Default/Narrow, Empty/Info/Bookmarks/
--  Modal), and Alloy UI screenshot renderer for Document & PDF Viewer
--  (docs.app, APP-010.13).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Real_Time;
with Ada.Streams.Stream_IO;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Document;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with Docs_CCL;
with Docs_Model;
with Docs_View;

procedure Docs_Tests is
   package CD  renames CuBit.Document;
   package DM  renames Docs_Model;
   package DV  renames Docs_View;
   package UI  renames CuBit.UI;
   package MD  renames CuBit.UI.Message_Dialogs;
   package SIO renames Ada.Streams.Stream_IO;
   use type CD.Doc_Format, CD.Document_Ptr, Ada.Streams.Stream_Element_Offset;

   type Pixel_Array is array (Natural range <>) of Unsigned_32;
   type Pixel_Buf_Ptr is access Pixel_Array;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Label : String) is
   begin
      if Cond then
         Passed := Passed + 1;
         Put_Line ("  [PASS] " & Label);
      else
         Failed := Failed + 1;
         Put_Line ("  [FAIL] " & Label);
      end if;
   end Check;

   function Contains (Hay, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 then
         return True;
      end if;
      if Needle'Length > Hay'Length then
         return False;
      end if;
      for I in Hay'First .. Hay'Last - Needle'Length + 1 loop
         if Hay (I .. I + Needle'Length - 1) = Needle then
            return True;
         end if;
      end loop;
      return False;
   end Contains;

   function Read_Bytes_File (Path : String) return CD.Byte_Array is
      F   : SIO.File_Type;
      Len : Natural;
   begin
      SIO.Open (F, SIO.In_File, Path);
      Len := Natural (SIO.Size (F));
      declare
         Buf : CD.Byte_Array (1 .. Len);
         S   : constant SIO.Stream_Access := SIO.Stream (F);
      begin
         for I in 1 .. Len loop
            CD.Byte'Read (S, Buf (I));
         end loop;
         SIO.Close (F);
         return Buf;
      end;
   end Read_Bytes_File;

   procedure Write_PPM (Path : String; W, H : Positive; Pixels : Pixel_Array) is
      F   : SIO.File_Type;
      S   : SIO.Stream_Access;
      Hdr : constant String :=
        "P6" & ASCII.LF & Positive'Image (W) & " " & Positive'Image (H) & ASCII.LF & "255" & ASCII.LF;
      Row : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (W * 3));
   begin
      SIO.Create (F, SIO.Out_File, Path);
      S := SIO.Stream (F);
      String'Write (S, Hdr);
      for Y in 0 .. H - 1 loop
         for X in 0 .. W - 1 loop
            declare
               P   : constant Unsigned_32 := Pixels (Y * W + X);
               Off : constant Ada.Streams.Stream_Element_Offset :=
                 Ada.Streams.Stream_Element_Offset (X * 3);
            begin
               Row (Off + 1) := Ada.Streams.Stream_Element (Shift_Right (P, 16) and 16#FF#);
               Row (Off + 2) := Ada.Streams.Stream_Element (Shift_Right (P, 8) and 16#FF#);
               Row (Off + 3) := Ada.Streams.Stream_Element (P and 16#FF#);
            end;
         end loop;
         Ada.Streams.Stream_Element_Array'Write (S, Row);
      end loop;
      SIO.Close (F);
   end Write_PPM;

   W        : constant Positive := 1120;
   H        : constant Positive := 700;
   NARROW_W : constant Positive := 720;
   NARROW_H : constant Positive := 480;

   Pixels : constant Pixel_Buf_Ptr := new Pixel_Array (0 .. W * H - 1);
   Canvas : constant UI.Canvas :=
     (addr => Pixels.all'Address, width => W, height => H, pitch => W * 4,
      clipEnabled => False, clip => (0, 0, W, H), others => <>);
   Colors : constant UI.Theme := UI.CuBit_Alloy;

   V      : aliased DV.View_State;
   UI_St  : UI.State.UI_State;
   Map    : UI.Controls.Control_Map;
   Act    : DV.Host_Action := DV.Action_None;

   procedure Audit_And_Capture
     (Width    : Positive;
      Height   : Positive;
      Theme    : UI.Theme;
      Label    : String;
      PPM_Path : String := "")
   is
      Buf   : constant Pixel_Buf_Ptr := new Pixel_Array (0 .. Width * Height - 1);
      C     : constant UI.Canvas :=
        (addr => Buf.all'Address, width => Width, height => Height, pitch => Width * 4,
         clipEnabled => False, clip => (0, 0, Width, Height), others => <>);
      R     : constant UI.Rect := (0, 0, Width, Height);
      A_UI  : UI.State.UI_State;
      A_Map : UI.Controls.Control_Map;
      Tree  : aliased UI.Accessibility.Snapshot;
      Req   : DV.Host_Action := DV.Action_None;
      Aud   : UI.Test_Audit.Layout_Audit_Result;
   begin
      Buf.all := [others => 16#FF00_0000#];
      UI.Accessibility.Reset (Tree);
      UI.Controls.Attach_Accessibility (A_Map, Tree'Unchecked_Access);
      UI.Reset_Truncation_Audit (Enable => True);
      UI.State.Begin_Frame (A_UI);
      DV.Render (V, C, A_UI, A_Map, R, R, Theme, Req);
      UI.State.Finish_Frame (A_UI);
      pragma Unreferenced (Req);
      Aud := UI.Test_Audit.Audit_Layout (V.Layout, A_Map, Tree);
      Check
        (UI.Test_Audit.Healthy (Aud),
         "Layout_Healthy " & Label & " (" & UI.Test_Audit.Layout_Audit_Summary (Aud) & ")");
      if PPM_Path'Length > 0 then
         Write_PPM (PPM_Path, Width, Height, Buf.all);
      end if;
   end Audit_And_Capture;

begin
   Put_Line ("=== Document & PDF Viewer (docs.app, APP-010.13) Hosted Tests ===");

   --  0. Clean empty Document Viewer + cached CuBit Isometric icons + Layout_Healthy audit
   DV.Initialize (V, Seed_Demo => False);
   Check (DV.All_Icons_Loaded (V), "All cached CuBit Isometric CVIF icons loaded");
   UI.Controls.Clear (Map);
   DV.Render (V, Canvas, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
   Check (UI.Controls.Is_Valid (Map), "Empty Document Viewer control map valid (zero ID conflicts)");
   Audit_And_Capture (960, 640, UI.CuBit_Alloy,      "Empty Light 960x640", "build/docs-empty.ppm");
   Audit_And_Capture (960, 640, UI.CuBit_Alloy_Dark, "Empty Dark 960x640");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy,      "Empty Light 720x480 narrow");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Empty Dark 720x480 narrow");

   --  1. Demo multi-page zlib /FlateDecode PDF 1.7 + search + neighbor prefetch
   DV.Initialize (V, Seed_Demo => True);
   Check (V.Model.Doc /= null and then V.Model.Doc.Format = CD.Fmt_PDF
          and then V.Model.Doc.Has_Flate and then V.Model.Doc.Page_Count = 4
          and then V.Model.Doc.Outline_Count = 6,
          "Demo PDF 1.7 parsed via SPARK Inflate_Streams (4 FlateDecode pages, 6 outline items)");
   Check (V.Model.Prefetch.Prev_Ready and then V.Model.Prefetch.Cur_Ready and then V.Model.Prefetch.Next_Ready,
          "3-slot neighbor page prefetch window primed around Page 2");

   DM.Set_Search (V.Model, "Confined");
   Check (V.Model.Hit_Count >= 4 and then V.Model.Current_Page = 2,
          "Full-text search locates 'Confined' across all 4 PDF pages");

   --  HIG Layout_Healthy audits & screenshots across default/narrow & Light/Dark themes
   Audit_And_Capture (W, H, UI.CuBit_Alloy,      "PDF Search Light 1120x700 default", "build/docs-pdf-search.ppm");
   Audit_And_Capture (W, H, UI.CuBit_Alloy_Dark, "PDF Search Dark 1120x700 default",  "build/docs-after-dark.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy,      "PDF Search Light 720x480 narrow", "build/docs-after-narrow.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "PDF Search Dark 720x480 narrow");

   --  Sidebar Info tab (full Precision Form inspector) & Bookmarks tab audits
   V.Model.Sidebar_Tab := DM.Side_Info;
   Audit_And_Capture (W, H, UI.CuBit_Alloy,      "Info Tab Light 1120x700", "build/docs-info.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Info Tab Dark 720x480 narrow");

   V.Model.Sidebar_Tab := DM.Side_Bookmarks;
   Audit_And_Capture (W, H, UI.CuBit_Alloy,      "Saved Tab Light 1120x700");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Saved Tab Dark 720x480 narrow");

   --  Exception badge state: "No Matches" when search yields 0 hits
   V.Model.Sidebar_Tab := DM.Side_Outline;
   DM.Set_Search (V.Model, "zzzz-no-match");
   Audit_And_Capture (W, H, UI.CuBit_Alloy,      "No Matches Badge Light 1120x700");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "No Matches Badge Dark 720x480 narrow");
   DM.Set_Search (V.Model, "Confined");

   --  Open Help_Dialog modal: ensure background controls never overlap modal in Audit_Layout
   MD.Open
     (V.Help_Dialog,
      Kind    => MD.Alert,
      Title   => "Read-Only Confinement",
      Message => "Bounded pure-Ada document parser with zero write authority.");
   Audit_And_Capture (W, H, UI.CuBit_Alloy, "Help Dialog Modal Light 1120x700");
   MD.Close (V.Help_Dialog);

   --  Current_Page_Text extraction for Copy
   Check (Contains (DM.Current_Page_Text (V.Model), "SPARK-Proved Confinement"),
          "Current_Page_Text extracts active page content for clipboard copy");

   --  2. Independent Python zlib-compressed PDF interop
   declare
      Py_PDF : constant CD.Byte_Array := Read_Bytes_File ("build/py_flate.pdf");
      Doc    : CD.Document_Ptr := null;
      Ok     : Boolean := False;
      Hits   : CD.Hit_Array;
      HCnt   : Natural := 0;
   begin
      CD.Load_Document (Py_PDF, "py_flate.pdf", Doc, Ok);
      Check (Ok and then Doc /= null and then Doc.Format = CD.Fmt_PDF
             and then Doc.Has_Flate and then Doc.Page_Count = 2
             and then CD.Doc_Title (Doc.all) = "Python Zlib PDF Test",
             "Ada parses independent Python zlib-compressed /FlateDecode PDF (2 pages)");
      if Doc /= null then
         CD.Search_Document (Doc.all, "SPARK", Hits, HCnt);
         Check (HCnt >= 1, "Search finds 'SPARK' inside Python-compressed PDF stream");
         CD.Free_Document (Doc);
      end if;
   end;

   --  3. Independent Python EPUB 3 (DEFLATE ZIP + hostile ../evil.xhtml zip-slip entry)
   declare
      Py_Epub : constant CD.Byte_Array := Read_Bytes_File ("build/py_book.epub");
      Doc     : CD.Document_Ptr := null;
      Ok      : Boolean := False;
      Hits    : CD.Hit_Array;
      HCnt    : Natural := 0;
   begin
      CD.Load_Document (Py_Epub, "py_book.epub", Doc, Ok);
      Check (Ok and then Doc /= null and then Doc.Format = CD.Fmt_EPUB
             and then Doc.Page_Count = 2 and then CD.Doc_Title (Doc.all) = "CuBit Field Guide",
             "Ada parses Python EPUB 3 (2 safe chapters, hostile ../evil.xhtml blocked!)");
      if Doc /= null then
         CD.Search_Document (Doc.all, "hostile", Hits, HCnt);
         Check (HCnt = 0, "Hostile ../evil.xhtml payload never loaded into EPUB pages");
         CD.Free_Document (Doc);
      end if;
   end;

   --  4. Hostile/truncated PDF safely refused without raising exception
   declare
      Junk : constant CD.Byte_Array :=
        [Character'Pos ('%'), Character'Pos ('P'), Character'Pos ('D'),
         Character'Pos ('F'), Character'Pos ('-'), Character'Pos ('1'),
         Character'Pos ('.'), Character'Pos ('7'), 10, 0, 255];
      Doc  : CD.Document_Ptr := null;
      Ok   : Boolean := True;
   begin
      CD.Load_Document (Junk, "broken.pdf", Doc, Ok);
      Check (not Ok and then Doc = null, "Hostile/truncated PDF rejected safely");
   end;

   --  5. Screenshot: EPUB 3 Reader view (built via hardened CuBit.Archive)
   DM.Load_Demo_Doc (V.Model, 1);
   Check (V.Model.Doc /= null and then V.Model.Doc.Format = CD.Fmt_EPUB and then V.Model.Doc.Page_Count = 2,
          "Built-in EPUB 3 loads cleanly with 2 chapters and outline");
   DM.Toggle_Bookmark (V.Model);
   Audit_And_Capture (W, H, UI.CuBit_Alloy, "EPUB 3 Reader Light 1120x700", "build/docs-epub-reader.ppm");

   --  6. CCL RPC operations (com.cubit-os.docs)
   declare
      Resp : String (1 .. 1536);
      Len  : Natural := 0;
      Chg  : Boolean := False;
   begin
      Docs_CCL.Dispatch (V.Model, "docs.open md", Resp, Len, Chg);
      Check (Chg and then Contains (Resp (1 .. Len), "design-notes.md"), "RPC docs.open switches to Markdown");

      Docs_CCL.Dispatch (V.Model, "docs.goto-page 2", Resp, Len, Chg);
      Check (Chg and then V.Model.Current_Page = 2, "RPC docs.goto-page jumps to page 2");

      Docs_CCL.Dispatch (V.Model, "docs.zoom 125", Resp, Len, Chg);
      Check (Chg and then DM.Zoom_Pct (V.Model.Zoom) = 125, "RPC docs.zoom sets 125%");

      Docs_CCL.Dispatch (V.Model, "docs.search com.cubit-os", Resp, Len, Chg);
      Check (Chg and then V.Model.Hit_Count >= 1, "RPC docs.search finds com.cubit-os reference");

      Docs_CCL.Dispatch (V.Model, "docs.info", Resp, Len, Chg);
      Check (Contains (Resp (1 .. Len), "doc=design-notes.md") and then Contains (Resp (1 .. Len), "page=2"),
             "RPC docs.info emits com.cubit-os.docs.reading payload");
   end;

   --  7. Render latency benchmark (20 frames on PDF Page 2)
   DM.Load_Demo_Doc (V.Model, 0);
   DM.Goto_Page (V.Model, 2);
   DM.Set_Search (V.Model, "Confined");
   declare
      use Ada.Real_Time;
      T0, T1 : Time;
      Avg_Us : Natural;
   begin
      T0 := Clock;
      for Frame in 1 .. 20 loop
         UI.Controls.Clear (Map);
         DV.Render (V, Canvas, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
      end loop;
      T1 := Clock;
      Avg_Us := Natural (Float (To_Duration (T1 - T0)) * 1_000_000.0 / 20.0);
      Put_Line ("  [BENCH] Average 1120x700 Document & PDF Viewer render:" & Natural'Image (Avg_Us) & " us");
      Check (Avg_Us < 3000, "Render latency under 3000 us (hosted software)");
   end;

   Put_Line ("Result:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      raise Program_Error with "Document & PDF Viewer hosted tests failed";
   end if;
end Docs_Tests;
