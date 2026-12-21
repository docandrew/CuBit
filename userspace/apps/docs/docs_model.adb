------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  State model implementation for Document & PDF Viewer (docs.app, APP-010.13).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Archive;

package body Docs_Model is
   package CD renames CuBit.Document;
   package CA renames CuBit.Archive;
   use type CD.Document_Ptr;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   procedure Set_Fixed (Dst : out String; Len : out Natural; Src : String) is
      L : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if L > 0 then
         Dst (Dst'First .. Dst'First + L - 1) := Src (Src'First .. Src'First + L - 1);
      end if;
      Len := L;
   end Set_Fixed;

   function Filename_Str (M : Reader_State) return String is
     (if M.Filename_Len = 0 then "(no document)" else M.Filename (1 .. M.Filename_Len));

   function Search_Str (M : Reader_State) return String is
     (if M.Search_Len = 0 then "" else M.Search_Query (1 .. M.Search_Len));

   function Status_Str (M : Reader_State) return String is
     (if M.Status_Len = 0 then "" else M.Status_Text (1 .. M.Status_Len));

   procedure Set_Status (M : in out Reader_State; Msg : String) is
   begin
      Set_Fixed (M.Status_Text, M.Status_Len, Msg);
   end Set_Status;

   function Error_Str (M : Reader_State) return String is
     (if M.Error_Len = 0 then "" else M.Error_Text (1 .. M.Error_Len));

   procedure Set_Error (M : in out Reader_State; Msg : String) is
   begin
      M.Parse_Error := True;
      Set_Fixed (M.Error_Text, M.Error_Len, Msg);
   end Set_Error;

   procedure Clear_Error (M : in out Reader_State) is
   begin
      M.Parse_Error := False;
      M.Error_Len := 0;
      M.Error_Text := [others => ' '];
   end Clear_Error;

   function Current_Page_Text (M : Reader_State) return String is
      Buf : String (1 .. 4096) := [others => ' '];
      Len : Natural := 0;

      procedure Append (S : String) is
         K : constant Natural := Natural'Min (S'Length, Buf'Length - Len);
      begin
         if K > 0 then
            Buf (Len + 1 .. Len + K) := S (S'First .. S'First + K - 1);
            Len := Len + K;
         end if;
      end Append;
   begin
      if M.Doc = null or else M.Current_Page > M.Doc.Page_Count then
         return "";
      end if;
      declare
         P : CD.Page_Data renames M.Doc.Pages (M.Current_Page);
      begin
         for I in 1 .. P.Elem_Count loop
            declare
               Txt : constant String := CD.Elem_Text (P.Elems (I));
            begin
               if Txt'Length > 0 then
                  if Len > 0 then
                     Append ([1 => ASCII.LF]);
                  end if;
                  Append (Txt);
               end if;
            end;
         end loop;
      end;
      return Buf (1 .. Len);
   end Current_Page_Text;

   function Bookmark_Label (B : Bookmark_Entry) return String is
     (if B.Len = 0 then "" else B.Label (1 .. B.Len));

   function Zoom_Pct (Z : Zoom_Mode) return Positive is
     (case Z is
         when Zoom_Fit_Width => 100,
         when Zoom_Fit_Page  => 85,
         when Zoom_100       => 100,
         when Zoom_125       => 125,
         when Zoom_150       => 150);

   function Zoom_Label (Z : Zoom_Mode) return String is
     (case Z is
         when Zoom_Fit_Width => "Fit Width",
         when Zoom_Fit_Page  => "Fit Page",
         when Zoom_100       => "100%",
         when Zoom_125       => "125%",
         when Zoom_150       => "150%");

   function Format_Size (Bytes : Natural) return String is
   begin
      if Bytes < 1024 then
         return Trim_Nat (Bytes) & " B";
      elsif Bytes < 1024 * 1024 then
         declare
            Tenths : constant Natural := (Bytes * 10) / 1024;
         begin
            return Trim_Nat (Tenths / 10) & "." & Trim_Nat (Tenths mod 10) & " KB";
         end;
      else
         declare
            Tenths : constant Natural := (Bytes * 10) / (1024 * 1024);
         begin
            return Trim_Nat (Tenths / 10) & "." & Trim_Nat (Tenths mod 10) & " MB";
         end;
      end if;
   end Format_Size;

   procedure Refresh_Prefetch (M : in out Reader_State) is
      Total : constant Natural := (if M.Doc /= null then M.Doc.Page_Count else 0);
   begin
      M.Prefetch := (others => <>);
      if Total = 0 then return; end if;
      M.Prefetch.Cur_Page := M.Current_Page;
      M.Prefetch.Cur_Ready := True;
      if M.Current_Page > 1 then
         M.Prefetch.Prev_Page := M.Current_Page - 1;
         M.Prefetch.Prev_Ready := True;
      end if;
      if M.Current_Page < Total then
         M.Prefetch.Next_Page := M.Current_Page + 1;
         M.Prefetch.Next_Ready := True;
      end if;
   end Refresh_Prefetch;

   procedure Refresh_Status (M : in out Reader_State) is
      Total : constant Natural := (if M.Doc /= null then M.Doc.Page_Count else 0);
      Match_S : constant String :=
        (if M.Search_Len > 0 then "  |  " & Trim_Nat (M.Hit_Count) & " matches" else "");
   begin
      Set_Fixed
        (M.Status_Text, M.Status_Len,
         Filename_Str (M) & "  |  Page " & Trim_Nat (M.Current_Page) & " of "
         & Trim_Nat (Natural'Max (1, Total)) & "  |  "
         & Trim_Nat (Zoom_Pct (M.Zoom)) & "%" & Match_S);
   end Refresh_Status;

   function Current_Section_Title (M : Reader_State) return String is
      Best : Natural := 0;
   begin
      if M.Doc = null or else M.Doc.Outline_Count = 0 then
         return "";
      end if;
      for I in 1 .. M.Doc.Outline_Count loop
         if M.Doc.Outline (I).Target_Page <= M.Current_Page then
            Best := I;
         end if;
      end loop;
      if Best > 0 then
         return CD.Outline_Title (M.Doc.Outline (Best));
      end if;
      return CD.Outline_Title (M.Doc.Outline (1));
   end Current_Section_Title;

   procedure Sync_Outline_Selection (M : in out Reader_State) is
   begin
      if M.Doc = null or else M.Doc.Outline_Count = 0 then
         M.Selected_Outl := 1;
         return;
      end if;
      for I in 1 .. M.Doc.Outline_Count loop
         if M.Doc.Outline (I).Target_Page <= M.Current_Page then
            M.Selected_Outl := I;
         end if;
      end loop;
   end Sync_Outline_Selection;

   procedure Load_Bytes
     (M        : in out Reader_State;
      Filename : String;
      Data     : CD.Byte_Array;
      Ok       : out Boolean)
   is
      New_Doc : CD.Document_Ptr := null;
   begin
      CD.Load_Document (Data, Filename, New_Doc, Ok);
      if not Ok or else New_Doc = null then
         Set_Error (M, "Could not parse " & Filename);
         return;
      end if;
      Clear_Error (M);
      CD.Free_Document (M.Doc);
      M.Doc := New_Doc;
      Set_Fixed (M.Filename, M.Filename_Len, Filename);
      M.Current_Page := 1;
      M.Selected_Outl := 1;
      M.Bookmark_Count := 0;
      M.Search_Len := 0;
      M.Hit_Count := 0;
      M.Current_Hit := 0;
      Refresh_Prefetch (M);
      Sync_Outline_Selection (M);
      Refresh_Status (M);
   end Load_Bytes;

   procedure Load_Demo_Doc (M : in out Reader_State; Slot : Natural) is
      Ok : Boolean := False;
   begin
      M.Demo_Index := Slot mod 3;
      case M.Demo_Index is
         when 0 =>
            --  Real zlib-compressed (/FlateDecode) multi-page PDF 1.7!
            declare
               type Buf_Ptr is access CD.Byte_Array (1 .. 16_384);
               B : constant Buf_Ptr := new CD.Byte_Array (1 .. 16_384);
               L : Natural := 0;
            begin
               CD.Build_Demo_PDF (B.all, L, Ok);
               if Ok and then L > 0 then
                  Load_Bytes (M, "cubit-architecture-v0.9.pdf", B.all (1 .. L), Ok);
               end if;
            end;
         when 1 =>
            --  Real EPUB 3 ZIP built via hardened CuBit.Archive!
            declare
               Opf : constant String :=
                 "<package><metadata><dc:title>The CuBit Handbook</dc:title>"
                 & "<dc:creator>Jon Andrew</dc:creator></metadata></package>";
               Ch1 : constant String :=
                 "<html><body><h1>Chapter 1: Getting Started</h1>"
                 & "<p>Welcome to CuBit OS, a capability-first desktop environment built in Ada and SPARK.</p>"
                 & "<h2>1.1 Daily-Driver Apps</h2>"
                 & "<p>Every application uses the 3D-beveled Alloy toolkit and exposes typed com.cubit-os CCL outlets.</p>"
                 & "</body></html>";
               Ch2 : constant String :=
                 "<html><body><h1>Chapter 2: Storehouse &amp; Snapshots</h1>"
                 & "<p>Content-addressed SHA-256 executables make atomic upgrades and 60-second Try-It rollbacks effortless.</p>"
                 & "<pre>storage.rollback-plan 4</pre>"
                 & "</body></html>";
               Files : CA.Input_File_Array (1 .. 3);
               Blob  : CA.Byte_Array (1 .. 2048) := [others => 0];
               BPos  : Positive := 1;
               Out_Z : CA.Byte_Array (1 .. 4096);
               Out_L : Natural := 0;
               Z_Ok  : Boolean := False;

               procedure Push (Idx : Positive; Path, Txt : String) is
               begin
                  Files (Idx).Path (1 .. Path'Length) := Path;
                  Files (Idx).Path_Len := Path'Length;
                  Files (Idx).Is_Dir := False;
                  Files (Idx).Offset := BPos;
                  Files (Idx).Length := Txt'Length;
                  for C of Txt loop
                     Blob (BPos) := CA.Byte (Character'Pos (C));
                     BPos := BPos + 1;
                  end loop;
               end Push;
            begin
               Push (1, "OEBPS/content.opf", Opf);
               Push (2, "OEBPS/ch1.xhtml", Ch1);
               Push (3, "OEBPS/ch2.xhtml", Ch2);
               CA.Create_ZIP (Files, Blob (1 .. BPos - 1), Out_Z, Out_L, Z_Ok);
               if Z_Ok and then Out_L > 0 then
                  declare
                     Doc_B : CD.Byte_Array (1 .. Out_L);
                  begin
                     for I in 1 .. Out_L loop Doc_B (I) := Out_Z (I); end loop;
                     Load_Bytes (M, "cubit-handbook.epub", Doc_B, Ok);
                  end;
               end if;
            end;
         when others =>
            --  Real multi-page Markdown specification
            declare
               LF : constant Character := ASCII.LF;
               MD : constant String :=
                 "# CuBit Design Notes (Markdown)" & LF & LF
                 & "Instant local Markdown reading with paginated paper sheets and outline navigation." & LF & LF
                 & "## Keyboard Navigation" & LF
                 & "Use Left/Right arrows to flip pages, +/- to zoom, / to search, and B to bookmark." & LF & LF
                 & "| Shortcut | Action |" & LF
                 & "| --- | --- |" & LF
                 & "| Left / Right | Previous / Next page |" & LF
                 & "| / | Instant full-text search |" & LF
                 & "| B | Toggle page bookmark |" & LF & LF
                 & "---" & LF
                 & "# Page 2: CCL IPC Integration" & LF & LF
                 & "Subscribe to com.cubit-os.docs.reading to track active page and section headings live." & LF
                 & "```" & LF
                 & "docs.goto-page 2" & LF
                 & "docs.search Confined" & LF
                 & "```" & LF;
               B : CD.Byte_Array (1 .. MD'Length);
            begin
               for I in 1 .. MD'Length loop
                  B (I) := CD.Byte (Character'Pos (MD (MD'First + I - 1)));
               end loop;
               Load_Bytes (M, "design-notes.md", B, Ok);
            end;
      end case;
      pragma Unreferenced (Ok);
   end Load_Demo_Doc;

   procedure Initialize (M : in out Reader_State; Seed_Demo : Boolean := True) is
   begin
      CD.Free_Document (M.Doc);
      M.Zoom := Zoom_Fit_Width;
      M.Sidebar_Open := True;
      M.Sidebar_Tab := Side_Outline;
      M.Bookmark_Count := 0;
      M.Search_Len := 0;
      M.Hit_Count := 0;
      M.Current_Hit := 0;
      Clear_Error (M);
      if Seed_Demo then
         Load_Demo_Doc (M, 0);
         --  Start on Page 2 (SPARK-Proved Confinement) with an example bookmark & search ready!
         if M.Doc /= null and then M.Doc.Page_Count >= 2 then
            Goto_Page (M, 2);
            Toggle_Bookmark (M);
         end if;
      else
         Set_Status (M, "Ready  |  Click Open [Ctrl+O] to open a PDF, EPUB, or Markdown file");
      end if;
   end Initialize;

   procedure Goto_Page (M : in out Reader_State; Page : Positive) is
      Total : constant Natural := (if M.Doc /= null then M.Doc.Page_Count else 1);
   begin
      if Total = 0 then return; end if;
      M.Current_Page := Positive'Min (Total, Page);
      Refresh_Prefetch (M);
      Sync_Outline_Selection (M);
      Refresh_Status (M);
   end Goto_Page;

   procedure Next_Page (M : in out Reader_State) is
      Total : constant Natural := (if M.Doc /= null then M.Doc.Page_Count else 1);
   begin
      if M.Current_Page < Total then
         Goto_Page (M, M.Current_Page + 1);
      end if;
   end Next_Page;

   procedure Prev_Page (M : in out Reader_State) is
   begin
      if M.Current_Page > 1 then
         Goto_Page (M, M.Current_Page - 1);
      end if;
   end Prev_Page;

   procedure Set_Zoom (M : in out Reader_State; Z : Zoom_Mode) is
   begin
      M.Zoom := Z;
      Refresh_Status (M);
   end Set_Zoom;

   procedure Step_Zoom (M : in out Reader_State; Delta_Step : Integer) is
      Cur : constant Integer := Zoom_Mode'Pos (M.Zoom);
      Nxt : constant Integer :=
        Integer'Max (0, Integer'Min (Zoom_Mode'Pos (Zoom_Mode'Last), Cur + Delta_Step));
   begin
      M.Zoom := Zoom_Mode'Val (Nxt);
      Refresh_Status (M);
   end Step_Zoom;

   procedure Set_Search (M : in out Reader_State; Query : String) is
   begin
      Set_Fixed (M.Search_Query, M.Search_Len, Query);
      M.Hit_Count := 0;
      M.Current_Hit := 0;
      if M.Doc /= null and then M.Search_Len > 0 then
         CD.Search_Document (M.Doc.all, Search_Str (M), M.Hits, M.Hit_Count);
         if M.Hit_Count > 0 then
            --  Prefer first match on current page, otherwise jump to first match
            M.Current_Hit := 1;
            for I in 1 .. M.Hit_Count loop
               if M.Hits (I).Page_Num = M.Current_Page then
                  M.Current_Hit := I;
                  exit;
               end if;
            end loop;
            if M.Hits (M.Current_Hit).Page_Num /= M.Current_Page then
               Goto_Page (M, M.Hits (M.Current_Hit).Page_Num);
            end if;
         end if;
      end if;
      Refresh_Status (M);
   end Set_Search;

   procedure Next_Hit (M : in out Reader_State) is
   begin
      if M.Hit_Count = 0 then return; end if;
      M.Current_Hit := (if M.Current_Hit < M.Hit_Count then M.Current_Hit + 1 else 1);
      Goto_Page (M, M.Hits (M.Current_Hit).Page_Num);
   end Next_Hit;

   procedure Prev_Hit (M : in out Reader_State) is
   begin
      if M.Hit_Count = 0 then return; end if;
      M.Current_Hit := (if M.Current_Hit > 1 then M.Current_Hit - 1 else M.Hit_Count);
      Goto_Page (M, M.Hits (M.Current_Hit).Page_Num);
   end Prev_Hit;

   function Is_Page_Bookmarked (M : Reader_State; Page : Positive) return Boolean is
   begin
      for I in 1 .. M.Bookmark_Count loop
         if M.Bookmarks (I).Active and then M.Bookmarks (I).Page_Num = Page then
            return True;
         end if;
      end loop;
      return False;
   end Is_Page_Bookmarked;

   procedure Toggle_Bookmark (M : in out Reader_State) is
   begin
      if M.Doc = null then
         Set_Status (M, "No document open — open a file before bookmarking");
         return;
      end if;
      for I in 1 .. M.Bookmark_Count loop
         if M.Bookmarks (I).Active and then M.Bookmarks (I).Page_Num = M.Current_Page then
            --  Remove bookmark by shifting left
            for J in I .. M.Bookmark_Count - 1 loop
               M.Bookmarks (J) := M.Bookmarks (J + 1);
            end loop;
            M.Bookmark_Count := M.Bookmark_Count - 1;
            Refresh_Status (M);
            return;
         end if;
      end loop;
      if M.Bookmark_Count < MAX_BOOKMARKS then
         M.Bookmark_Count := M.Bookmark_Count + 1;
         declare
            B   : Bookmark_Entry renames M.Bookmarks (M.Bookmark_Count);
            Sec : constant String := Current_Section_Title (M);
            Lbl : constant String :=
              "p." & Trim_Nat (M.Current_Page)
              & (if Sec'Length > 0 then " - " & Sec else "");
         begin
            B.Active := True;
            B.Page_Num := M.Current_Page;
            Set_Fixed (B.Label, B.Len, Lbl);
         end;
         Refresh_Status (M);
      end if;
   end Toggle_Bookmark;
end Docs_Model;
