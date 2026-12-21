with Ada.Unchecked_Deallocation;
with Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with Box_Distribution;
with Client_Canvas_Geometry;
with Desktop_Wallpaper;
with CuBit.UI.Window_Chrome;
with CuBit.UI_Metrics;
with CuBit.Display_Arrangement;
with Desktop_Auto_Scale;

package body Desktop_Settings is
   use CuBit.UI;
   use type CuBit.Appearance.Preferences;
   package A renames CuBit.Appearance;
   use type A.Color_Scheme;
   use type A.Backdrop_Kind;
   use type A.Solid_Color;
   use type A.Placement;
   package WC_Catalog renames Desktop_Wallpaper_Catalog;
   package L renames CuBit.Display_Layouts;
   package G renames L.G;
   use type L.Layout;
   use type L.Named_Display_ID;
   use type G.Logical_Coordinate;
   package M renames CuBit.UI_Metrics;
   package B renames CuBit.UI.Boxes;
   package BD renames Box_Distribution;
   use type B.Text_Style;

   package Keys renames CuBit.Keys;
   use type Keys.Key;

   function Img (Value : Natural) return String is
      T : constant String := Value'Image;
   begin
      return T (T'First + 1 .. T'Last);
   end Img;
   function Signed_Img (Value : Integer) return String is
     (if Value < 0 then "-" & Img (-Value) else Img (Value));

   ---------------------------------------------------------------------------
   --  Lists: a field of rows, each Row_Height tall, text List_Inset in.
   ---------------------------------------------------------------------------
   Row_Height : constant := M.Compact_Row_Height;
   List_Inset : constant := M.Text_Inset;
   Scrollbar_Width : constant := 15;
   --  The keyboard focus inside a button or tab, and inside a list.
   Button_Focus_Inset : constant := Focus_Ring_Inset + 1;
   List_Focus_Inset : constant := Focus_Ring_Inset;
   --  A list's width: its widest row text, insets, and vertical scrollbar; it expands.
   function List_Width (Widest : Natural) return BD.Size_Hint is
     ((Minimum => Natural'Min (Widest + 2 * List_Inset + Scrollbar_Width + 2, BD.MAXIMUM_EXTENT),
       Preferred => Natural'Min (Widest + 2 * List_Inset + Scrollbar_Width + 2, BD.MAXIMUM_EXTENT),
       Kind => BD.Expanding, Stretch => 1));
   --  The text's top in a row at Y.
   function Text_Top (Y : Natural) return Natural is
     (Y + (Row_Height - Natural'Min (Row_Height, UI_Text_Height)) / 2);

   --  The time-zone list: Zone_Rows rows.
   package TZ renames Time_Zones;
   use type TZ.Time_Zone;
   use type CuBit.Location.Location_Record;
   Zone_Rows : constant := 9;
   --  The widest zone name, measured once (the bundled database is fixed).
   Zone_Widest : Natural := 0;
   function Widest_Zone return Natural is
   begin
      if Zone_Widest = 0 then
         for Zone in TZ.Time_Zone loop
            Zone_Widest := Natural'Max (Zone_Widest, UI_Text_Width (TZ.Name (Zone)));
         end loop;
      end if;
      return Zone_Widest;
   end Widest_Zone;
   --  Zone_Top such that Zone is visible, moving the list as little as possible.
   function Scrolled_To (Top, Zone : TZ.Time_Zone; Page : Positive) return TZ.Time_Zone is
     (if Zone < Top then Zone
      elsif TZ.Time_Zone'Pos (Zone) >= TZ.Time_Zone'Pos (Top) + Page
      then TZ.Time_Zone'Val (TZ.Time_Zone'Pos (Zone) - (Page - 1))
      else Top);
   --  The zone rows the list shows (Zone_Rows until placed).
   function Zone_Page (View : State) return Positive is
     (if View.Places.Zone_Height = 0 then Zone_Rows
      else Positive'Max (1, View.Places.Zone_Height / Row_Height));
   --  Zone moved by Rows (negative: up), stopping at the ends.
   function Moved (Zone : TZ.Time_Zone; Rows : Integer) return TZ.Time_Zone is
     (TZ.Time_Zone'Val
        (Integer'Max (TZ.Time_Zone'Pos (TZ.Time_Zone'First),
                      Integer'Min (TZ.Time_Zone'Pos (TZ.Time_Zone'Last), TZ.Time_Zone'Pos (Zone) + Rows))));
   procedure Choose_Zone (View : in out State; Zone : TZ.Time_Zone) is
   begin
      View.Pending_Zone := Zone;
      View.Zone_Top := Scrolled_To (View.Zone_Top, Zone, Zone_Page (View));
      View.Zone_Status := Unchanged;
   end Choose_Zone;
   --  The next zone after From (wrapping) whose name starts with Letter.
   function Next_Starting (From : TZ.Time_Zone; Letter : Character) return TZ.Time_Zone is
      Candidate : TZ.Time_Zone := From;
      Case_Offset : constant := Character'Pos ('a') - Character'Pos ('A');
      Upper : constant Character := Character'Val (Character'Pos (Letter) - Case_Offset);
   begin
      for Step in TZ.Time_Zone loop
         Candidate := (if Candidate = TZ.Time_Zone'Last then TZ.Time_Zone'First else TZ.Time_Zone'Succ (Candidate));
         declare Name : constant String := TZ.Name (Candidate); begin
            if Name'Length > 0 and then Name (Name'First) in Letter | Upper then return Candidate; end if;
         end;
      end loop;
      return From;
   end Next_Starting;

   --  The Appearance page's scrollable wallpaper preview gallery: live 16:10
   --  thumbnails arranged in a responsive multi-column grid with an integrated
   --  vertical scrollbar whenever rows exceed the viewport.
   Gallery_Pad        : constant := 6;
   Gallery_Gap        : constant := 8;
   Gallery_Min_Card_W : constant := 144;
   Gallery_Thumb_H    : constant := 60;
   Gallery_Label_H    : constant := M.Line_Height;
   Gallery_Card_H     : constant := Gallery_Thumb_H + Gallery_Label_H + 3;
   Gallery_Row_Pitch  : constant := Gallery_Card_H + Gallery_Gap;
   Gallery_Min_Height : constant := Gallery_Card_H + 2 * Gallery_Pad;
   Gallery_Pref_Height : constant := 2 * Gallery_Card_H + Gallery_Gap + 2 * Gallery_Pad;
   No_Wallpapers : constant String := "No wallpapers";

   function Gallery_Cols (Box_W : Natural) return Positive is
      Reserve : constant Natural := 2 * Gallery_Pad + Scrollbar_Width + 2;
      Avail   : constant Natural := (if Box_W > Reserve then Box_W - Reserve else 0);
      Fit     : constant Natural := (Avail + Gallery_Gap) / (Gallery_Min_Card_W + Gallery_Gap);
   begin
      return Positive'Max (1, Natural'Min (4, Fit));
   end Gallery_Cols;

   function Wallpaper_Cols (View : State) return Positive is
     (if View.Places.Wallpaper_Width = 0 then 3 else Gallery_Cols (View.Places.Wallpaper_Width));

   function Wallpaper_Visible_Rows (View : State) return Positive is
     (if View.Places.Wallpaper_Height <= 2 * Gallery_Pad then 1
      else Positive'Max (1, (View.Places.Wallpaper_Height - 2 * Gallery_Pad + Gallery_Gap) / Gallery_Row_Pitch));

   function Wallpaper_Total_Rows (Cols : Positive) return Natural is
     (if Wallpaper_Rows = 0 then 0 else (Wallpaper_Rows + Cols - 1) / Cols);

   function Wallpaper_Scrolled_To
     (Top, Row : WC_Catalog.Wallpaper_Index; Cols, Visible_Rows : Positive)
      return WC_Catalog.Wallpaper_Index
   is
      Top_Row  : Natural := (Top - 1) / Cols;
      Item_Row : constant Natural := (Row - 1) / Cols;
      Total_R  : constant Natural := Wallpaper_Total_Rows (Cols);
      Max_Top  : constant Natural := (if Total_R > Visible_Rows then Total_R - Visible_Rows else 0);
   begin
      if Item_Row < Top_Row then
         Top_Row := Item_Row;
      elsif Item_Row >= Top_Row + Visible_Rows then
         Top_Row := Item_Row - Visible_Rows + 1;
      end if;
      if Top_Row > Max_Top then
         Top_Row := Max_Top;
      end if;
      return WC_Catalog.Wallpaper_Index (Natural'Min (Wallpaper_Rows, Top_Row * Cols + 1));
   end Wallpaper_Scrolled_To;

   function Wallpaper_Page (View : State) return Positive is
     (Wallpaper_Visible_Rows (View) * Wallpaper_Cols (View));

   function Gallery_Card_Rect
     (List : Rect; Cols : Positive; Scrolls : Boolean; Rel_Index : Natural) return Rect
   is
      Content_W : constant Natural :=
        (if Scrolls and then List.w > Scrollbar_Width + 2
         then List.w - Scrollbar_Width - 1 else List.w);
      Inner_W : constant Natural :=
        (if Content_W > 2 * Gallery_Pad then Content_W - 2 * Gallery_Pad else 0);
      Card_W : constant Natural :=
        (if Inner_W > (Cols - 1) * Gallery_Gap
         then (Inner_W - (Cols - 1) * Gallery_Gap) / Cols else 1);
      Col : constant Natural := Rel_Index mod Cols;
      Row : constant Natural := Rel_Index / Cols;
   begin
      return
        (x => List.x + Gallery_Pad + Col * (Card_W + Gallery_Gap),
         y => List.y + Gallery_Pad + Row * Gallery_Row_Pitch,
         w => Card_W,
         h => Gallery_Card_H);
   end Gallery_Card_Rect;

   function Chosen_Wallpaper (View : State) return Wallpaper_Row is
     (if View.Pending.Kind /= A.Image or else Wallpaper_Rows = 0 then 0
      elsif View.Pending.Image.Length = 0 then WC_Catalog.Default_Wallpaper
      else WC_Catalog.Find (View.Pending.Image));
   procedure Choose_Wallpaper (View : in out State; Row : WC_Catalog.Wallpaper_Index) is
   begin
      View.Pending.Kind := A.Image;
      View.Pending.Image := WC_Catalog.Name (Row);
      View.Wallpaper_Top :=
        Wallpaper_Scrolled_To (View.Wallpaper_Top, Row, Wallpaper_Cols (View), Wallpaper_Visible_Rows (View));
   end Choose_Wallpaper;
   --  The wallpaper Rows away from the chosen one (or from the first),
   --  stopping at the ends.
   function Moved_Wallpaper (View : State; Rows : Integer) return WC_Catalog.Wallpaper_Index is
     (WC_Catalog.Wallpaper_Index
        (Integer'Max (1, Integer'Min (Wallpaper_Rows,
           Integer (Natural'Max (1, Chosen_Wallpaper (View))) + Rows))));

   --  The Snapshots page's timeline list: Snap_List_Rows rows shown,
   --  scrolled by its Up/Down buttons, wheel, and keys.
   Snap_List_Rows : constant := 5;
   No_Snapshots : constant String := "No system snapshots recorded yet";
   Snap_Min_Width : constant := 22 * M.Base_Em;
   Snap_Pref_Width : constant := 34 * M.Base_Em;
   Snap_Detail_Min_Height : constant := 6 * M.Line_Height + 2 * M.Space_S;
   Snap_Detail_Pref_Height : constant := 8 * M.Line_Height + 2 * M.Space_S;

   function Snap_List_Width return BD.Size_Hint is
     ((Minimum => Snap_Min_Width, Preferred => Snap_Pref_Width, Kind => BD.Expanding, Stretch => 1));

   function Snap_Page (View : State) return Positive is
     (if View.Places.Snap_Height = 0 then Snap_List_Rows
      else Positive'Max (1, View.Places.Snap_Height / Row_Height));

   function Snap_Scrolled_To
     (Top, Row : Snap_Row_Index; Page : Positive) return Snap_Row_Index is
     (if Row < Top then Row
      elsif Row >= Top + Page then Row - (Page - 1)
      else Top);

   function Moved_Snap (View : State; Rows : Integer) return Snap_Row_Index is
     (if View.Snap_Count = 0 then 1
      else Snap_Row_Index
        (Integer'Max (1, Integer'Min (View.Snap_Count,
           Integer (Natural'Max (1, View.Snap_Selected)) + Rows))));

   procedure Choose_Snap (View : in out State; Row : Snap_Row_Index) is
   begin
      if Row <= View.Snap_Count then
         View.Snap_Selected := Row;
         View.Snap_Top := Snap_Scrolled_To (View.Snap_Top, Row, Snap_Page (View));
      end if;
   end Choose_Snap;

   function Selected_Snapshot_Number (View : State) return Natural is
     (if View.Snap_Selected in 1 .. View.Snap_Count
      then View.Snap_Rows (View.Snap_Selected).Number
      else View.Snap_Current);

   procedure Set_Snapshots_List (View : in out State; Listing : String; Current : Natural) is
      Pos : Positive := Listing'First;
      Count : Snap_Row_Count := 0;
      Prev_Num : constant Natural := Selected_Snapshot_Number (View);
      Found_Prev : Snap_Row_Count := 0;
      LF : constant Character := Character'Val (10);
   begin
      View.Snap_Current := Current;
      while Pos <= Listing'Last and then Count < Max_Snap_Rows loop
         declare
            Line_End : Natural := Pos;
         begin
            while Line_End <= Listing'Last and then Listing (Line_End) /= LF loop
               Line_End := Line_End + 1;
            end loop;
            declare
               Last_Char : constant Natural :=
                 (if Line_End <= Listing'Last and then Listing (Line_End) = LF
                  then Line_End - 1 else Listing'Last);
               Raw : constant String :=
                 (if Last_Char >= Pos then Listing (Pos .. Last_Char) else "");
            begin
               if Raw'Length > 0 then
                  Count := Count + 1;
                  declare
                     Len : constant Natural := Natural'Min (Raw'Length, Snap_Row_Length);
                     Num : Natural := 0;
                     I : Positive := Raw'First;
                  begin
                     View.Snap_Rows (Count).Text := [others => ' '];
                     View.Snap_Rows (Count).Text (1 .. Len) := Raw (Raw'First .. Raw'First + Len - 1);
                     View.Snap_Rows (Count).Length := Len;
                     if Raw (I) = '#' then
                        I := I + 1;
                        while I <= Raw'Last and then Raw (I) in '0' .. '9' loop
                           if Num <= (Natural'Last - 9) / 10 then
                              Num := Num * 10 + (Character'Pos (Raw (I)) - Character'Pos ('0'));
                           end if;
                           I := I + 1;
                        end loop;
                     end if;
                     View.Snap_Rows (Count).Number := Num;
                     if Num = Prev_Num and then Found_Prev = 0 then
                        Found_Prev := Count;
                     end if;
                  end;
               end if;
            end;
            Pos := Line_End + 1;
         end;
      end loop;
      View.Snap_Count := Count;
      if Count = 0 then
         View.Snap_Selected := 0;
         View.Snap_Top := 1;
      elsif Found_Prev in 1 .. Count then
         View.Snap_Selected := Found_Prev;
         View.Snap_Top := Snap_Scrolled_To (Snap_Row_Index'Min (View.Snap_Top, Count),
                                            View.Snap_Selected, Snap_Page (View));
      else
         View.Snap_Selected := 1;
         View.Snap_Top := 1;
      end if;
   end Set_Snapshots_List;

   procedure Set_Snapshot_Detail (View : in out State; Title : String; Text : String) is
      Pos : Positive := Text'First;
      Used : Snap_Detail_Count := 0;
      LF : constant Character := Character'Val (10);
      Wrap_Col : constant := 64;

      procedure Push_Line (S : String) is
         Len : constant Natural := Natural'Min (S'Length, Snap_Detail_Length);
      begin
         if Used < Max_Snap_Detail_Lines and then Len > 0 then
            Used := Used + 1;
            View.Snap_Detail (Used).Text := [others => ' '];
            View.Snap_Detail (Used).Text (1 .. Len) := S (S'First .. S'First + Len - 1);
            View.Snap_Detail (Used).Length := Len;
         end if;
      end Push_Line;
   begin
      View.Snap_Detail_Title := Line_Of (Title, Available => True);
      while Pos <= Text'Last and then Used < Max_Snap_Detail_Lines loop
         declare
            Line_End : Natural := Pos;
         begin
            while Line_End <= Text'Last and then Text (Line_End) /= LF loop
               Line_End := Line_End + 1;
            end loop;
            declare
               Last_Char : constant Natural :=
                 (if Line_End <= Text'Last and then Text (Line_End) = LF
                  then Line_End - 1 else Text'Last);
               Sub_Start : Natural := Pos;
            begin
               while Sub_Start <= Last_Char and then Used < Max_Snap_Detail_Lines loop
                  declare
                     Rem_Len : constant Natural := Last_Char - Sub_Start + 1;
                     Chunk_End : Natural;
                  begin
                     if Rem_Len <= Wrap_Col then
                        Chunk_End := Last_Char;
                     else
                        Chunk_End := Sub_Start + Wrap_Col - 1;
                        --  Break cleanly at the last space within Wrap_Col if present.
                        for K in reverse Sub_Start + 1 .. Chunk_End loop
                           if Text (K) = ' ' then
                              Chunk_End := K - 1;
                              exit;
                           end if;
                        end loop;
                     end if;
                     Push_Line (Text (Sub_Start .. Chunk_End));
                     Sub_Start := Chunk_End + 1;
                     while Sub_Start <= Last_Char and then Text (Sub_Start) = ' ' loop
                        Sub_Start := Sub_Start + 1;
                     end loop;
                  end;
               end loop;
            end;
            Pos := Line_End + 1;
         end;
      end loop;
      View.Snap_Detail_Used := Used;
   end Set_Snapshot_Detail;

   --  The Monitor page's mode list: a header row, an Auto row, then each
   --  listed mode, in measured columns (size, refresh rate, pixel clock,
   --  status), Mode_Rows rows shown.
   package OM renames CuBit.Output_Modes;
   use type OM.Admission, OM.Kilohertz, Interfaces.Unsigned_32;
   Mode_Rows : constant := 11;
   --  The status column's least width: reasons wrap within it.
   Status_Minimum_Width : constant := 10 * M.Base_Em;
   type Mode_Column is (Size_Column, Rate_Column, Clock_Column, Status_Column);
   function Column_Title (Column : Mode_Column) return String is
     (case Column is
        when Size_Column => "Size", when Rate_Column => "Refresh",
        when Clock_Column => "Pixel clock", when Status_Column => "Status");
   Mode_Columns : constant := Mode_Column'Pos (Mode_Column'Last) + 1;
   function Column_Index (Column : Mode_Column) return BD.Item_Index is (Mode_Column'Pos (Column) + 1);
   Column_Gap : constant := M.Space_L;
   Auto_Text : constant String := "Auto: the best mode the display driver admits";
   function Mode_Count (View : State) return Natural is
     (if View.Monitor_View.Modes = null then 0 else View.Monitor_View.Modes'Length);
   function Last_Row (View : State) return Mode_Row is (Mode_Count (View));
   --  Auto and admitted modes can be chosen; refused modes only shown.
   function Selectable (View : State; Row : Mode_Row) return Boolean is
     (Row = Auto_Row or else
      (Row <= Mode_Count (View) and then View.Monitor_View.Modes (Row).Verdict = OM.Admitted));
   --  The selectable row Rows away from the chosen one (negative: up),
   --  stopping at the ends; refused rows are skipped.
   function Moved_Mode (View : State; Rows : Integer) return Mode_Row is
      Target : constant Integer :=
        Integer'Max (0, Integer'Min (Integer (Last_Row (View)), Integer (View.Mode_Choice) + Rows));
      Step : constant Integer := (if Rows < 0 then -1 else 1);
      Row : Integer := Target;
   begin
      --  The nearest selectable row at or past the target, else before it.
      while Row in 0 .. Integer (Last_Row (View)) loop
         if Selectable (View, Mode_Row (Row)) then return Mode_Row (Row); end if;
         Row := Row + Step;
      end loop;
      Row := Target;
      while Row in 0 .. Integer (Last_Row (View)) loop
         if Selectable (View, Mode_Row (Row)) then return Mode_Row (Row); end if;
         Row := Row - Step;
      end loop;
      return View.Mode_Choice;
   end Moved_Mode;
   --  "59.940" from 59940 (millihertz, or kHz as MHz).
   function Thousandths (Value : Natural) return String is
      F : constant String := Natural'Image (1000 + Value mod 1000);
   begin
      return Img (Value / 1000) & "." & F (F'First + 2 .. F'Last);
   end Thousandths;
   --  What the status column says about a mode: its verdict when refused,
   --  and whether it is current, preferred or saved.
   function Notes_Text (View : State; Row : Mode_Row) return String is
      Item : OM.Listed_Mode renames View.Monitor_View.Modes (Row);
      Saved : constant Boolean := not View.Monitor_View.Saved_Auto and then View.Monitor_View.Saved_Row = Row;
      function Join (Left, Right : String) return String is
        (if Left'Length = 0 then Right elsif Right'Length = 0 then Left else Left & ", " & Right);
   begin
      return Join (Join (Join ((if Item.Verdict = OM.Admitted then "" else OM.Name (Item.Verdict)),
                               (if Item.Current then "current" else "")),
                         (if Item.Preferred then "preferred" else "")),
                   (if Saved then "saved" else ""));
   end Notes_Text;
   function Cell_Text (View : State; Row : Mode_Row; Column : Mode_Column) return String is
      Item : OM.Listed_Mode renames View.Monitor_View.Modes (Row);
   begin
      case Column is
         when Size_Column =>
            return Img (Natural (Item.Size.Width)) & " x " & Img (Natural (Item.Size.Height));
         when Rate_Column =>
            return (if Item.Refresh_Millihertz = 0 then ""
                    else Thousandths (Natural (Item.Refresh_Millihertz)) & " Hz");
         when Clock_Column =>
            return (if Item.Pixel_kHz = 0 then "" else Thousandths (Natural (Item.Pixel_kHz)) & " MHz");
         when Status_Column =>
            return Notes_Text (View, Row);
      end case;
   end Cell_Text;
   --  Each column as wide as its widest cell or title; the status column
   --  takes what the list has left.
   function Column_Hints (View : State) return BD.Hint_Array is
      Hints : BD.Hint_Array (1 .. Mode_Columns);
   begin
      for Column in Mode_Column loop
         declare
            Widest : Natural := UI_Text_Width (Column_Title (Column));
         begin
            for Row in 1 .. Mode_Count (View) loop
               Widest := Natural'Max (Widest, UI_Text_Width (Cell_Text (View, Row, Column)));
            end loop;
            Widest := Natural'Min (Widest, BD.MAXIMUM_EXTENT);
            if Column = Status_Column then
               --  Reasons wrap (the row grows), so the longest reason does
               --  not set the list's width: its longest word, the title, or
               --  Status_Minimum_Width does.
               declare
                  Least : Natural := Natural'Min (Widest, Status_Minimum_Width);
               begin
                  Least := Natural'Max (Least, UI_Text_Width (Column_Title (Column)));
                  for Row in 1 .. Mode_Count (View) loop
                     Least := Natural'Max (Least, B.Longest_Word (Notes_Text (View, Row), B.Body_Text));
                  end loop;
                  Least := Natural'Min (Least, Widest);
                  Hints (Column_Index (Column)) :=
                    (Minimum => Least, Preferred => Widest, Kind => BD.Expanding, Stretch => 1);
               end;
            else
               Hints (Column_Index (Column)) := BD.Fixed_Hint (Widest);
            end if;
         end;
      end loop;
      return Hints;
   end Column_Hints;
   function Mode_List_Width (View : State) return BD.Size_Hint is
      Hints : constant BD.Hint_Array := Column_Hints (View);
      Least : constant Natural := Natural'Max (UI_Text_Width (Auto_Text), BD.Required (Hints, Column_Gap));
      Wanted : Natural := (if Hints'Length = 0 then 0 else (Hints'Length - 1) * Column_Gap);
   begin
      for H of Hints loop
         Wanted := Wanted + H.Preferred;
      end loop;
      Wanted := Natural'Max (Least, Wanted);
      return (Minimum => Natural'Min (Least + 2 * List_Inset + Scrollbar_Width + 2, BD.MAXIMUM_EXTENT),
              Preferred => Natural'Min (Wanted + 2 * List_Inset + Scrollbar_Width + 2, BD.MAXIMUM_EXTENT),
              Kind => BD.Expanding, Stretch => 1);
   end Mode_List_Width;

   --  The columns shared out over a mode list at List (leaving room for the scrollbar).
   function Mode_Spans (View : State; List : Rect) return BD.Span_Array is
      Spans : BD.Span_Array (1 .. Mode_Columns);
      Status : BD.Fit;
      Reserve : constant Natural := 2 * List_Inset + Scrollbar_Width + 2;
   begin
      BD.Distribute (Column_Hints (View), Natural'Min (List.x + List_Inset, BD.MAXIMUM_EXTENT),
                     Natural'Min (List.w - Natural'Min (List.w, Reserve), BD.MAXIMUM_EXTENT),
                     Column_Gap, Spans, Status);
      return Spans;
   end Mode_Spans;

   --  A mode row: one line, or as many as its status wraps to at Width.
   function Status_Lines (View : State; Row : Mode_Row; Width : Natural) return Positive is
     (if Row = Auto_Row or else Row > Last_Row (View) or else Width = 0 then 1
      else Positive'Max (1, B.Line_Count (Notes_Text (View, Row), B.Body_Text, Width)));
   function Mode_Line_Height (View : State; Row : Mode_Row; Width : Natural) return Positive is
     (Row_Height + (Status_Lines (View, Row, Width) - 1) * M.Line_Height);
   --  The rows from Top that fit whole in Space (at least one).
   function Mode_Rows_Fitting (View : State; Top : Mode_Row; Space, Width : Natural) return Positive is
      Used : Natural := 0;
      Count : Natural := 0;
   begin
      for Row in Top .. Last_Row (View) loop
         Used := Used + Mode_Line_Height (View, Row, Width);
         exit when Used > Space;
         Count := Count + 1;
      end loop;
      return Positive'Max (1, Count);
   end Mode_Rows_Fitting;
   --  The placed list's height under its header.
   function Mode_Space (View : State) return Natural is
     (View.Places.Mode_Height - Natural'Min (View.Places.Mode_Height, Row_Height));
   function Mode_Page (View : State) return Positive is
     (if View.Places.Mode_Height = 0 then Mode_Rows
      else Mode_Rows_Fitting (View, View.Mode_Top, Mode_Space (View), View.Places.Status_Width));
   --  The top row nearest Top from which Row shows.
   function Mode_Scrolled_To (View : State; Top, Row : Mode_Row) return Mode_Row is
      First : Mode_Row := Top;
   begin
      if Row < Top then
         return Row;
      elsif View.Places.Mode_Height = 0 then
         return (if Row >= Top + Mode_Rows then Row - (Mode_Rows - 1) else Top);
      end if;
      while First < Row and then
        Row - First >= Mode_Rows_Fitting (View, First, Mode_Space (View), View.Places.Status_Width)
      loop
         First := First + 1;
      end loop;
      return First;
   end Mode_Scrolled_To;
   --  The last top row: the last row shows at the bottom.
   function Last_Mode_Top (View : State) return Mode_Row is (Mode_Scrolled_To (View, Auto_Row, Last_Row (View)));
   procedure Choose_Mode (View : in out State; Row : Mode_Row) is
   begin
      if Row <= Last_Row (View) and then Selectable (View, Row) then
         View.Mode_Choice := Row;
         View.Mode_Top := Mode_Scrolled_To (View, View.Mode_Top, Row);
         if View.Monitor_Status /= Mode_Switching then
            View.Monitor_Status := Mode_Ready;
         end if;
      end if;
   end Choose_Mode;

   function Chosen_Mode (View : State) return OM.Listed_Mode is
     (View.Monitor_View.Modes (View.Mode_Choice));

   ---------------------------------------------------------------------------
   --  The arrangement diagram (Displays): every display's tile scaled by
   --  one divisor so all fit inside Area less Diagram_Margin each side.
   ---------------------------------------------------------------------------
   Diagram_Margin : constant := M.Space_XL;
   Primary_Bar_Inset : constant := M.Space_XS + 1;
   Primary_Bar_Height : constant := 2 * M.Space_XS;

   function Projection (Layout : L.Layout; Area : Rect) return Diagram_Transform is
      Left, Top : Integer := Integer'Last;
      Right, Bottom : Integer := Integer'First;
      Divisor, Width, Height : Positive;
      Inner_W : constant Positive := Positive'Max (1, Area.w - Natural'Min (Area.w, 2 * Diagram_Margin));
      Inner_H : constant Positive := Positive'Max (1, Area.h - Natural'Min (Area.h, 2 * Diagram_Margin));
   begin
      if Layout.Count = 0 then return (others => <>); end if;
      for I in 1 .. Layout.Count loop
         declare R : constant G.Logical_Rectangle := G.Bounds (Layout.Items (I).Geometry); begin
            Left := Integer'Min (Left, Integer (R.Left));
            Top := Integer'Min (Top, Integer (R.Top));
            Right := Integer'Max (Right, Integer (R.Right));
            Bottom := Integer'Max (Bottom, Integer (R.Bottom));
         end;
      end loop;
      Width := Positive (Right - Left);
      Height := Positive (Bottom - Top);
      Divisor := Positive'Max (1, Positive'Max ((Width + Inner_W - 1) / Inner_W, (Height + Inner_H - 1) / Inner_H));
      return (Integer (Area.x) + (Integer (Area.w) - Width / Divisor) / 2,
              Integer (Area.y) + (Integer (Area.h) - Height / Divisor) / 2,
              Left, Top, Divisor);
   end Projection;

   function Tile (View : State; Area : Rect; I : L.Viewport_Index) return Rect is
      T : Diagram_Transform := (if View.Dragging then View.Transform
                               else Projection (View.Pending_Layout, Area));
      R : constant G.Logical_Rectangle := G.Bounds (View.Pending_Layout.Items (I).Geometry);
   begin
      if View.Dragging and View.Pending_Layout.Count > 1 then
         -- Normalization moves the desktop origin, not the stationary tile.
         declare Anchor : constant L.Viewport_Index := (if View.Selected = 1 then 2 else 1); begin
            T.Logical_X := T.Logical_X + Integer (View.Pending_Layout.Items (Anchor).Geometry.X)
              - Integer (View.Drag_Original.Items (Anchor).Geometry.X);
            T.Logical_Y := T.Logical_Y + Integer (View.Pending_Layout.Items (Anchor).Geometry.Y)
              - Integer (View.Drag_Original.Items (Anchor).Geometry.Y);
         end;
      end if;
      return (Natural'Max (0, T.X + (Integer (R.Left) - T.Logical_X) / T.Divisor),
              Natural'Max (0, T.Y + (Integer (R.Top) - T.Logical_Y) / T.Divisor),
              Natural'Max (1, Integer (R.Right - R.Left) / T.Divisor),
              Natural'Max (1, Integer (R.Bottom - R.Top) / T.Divisor));
   end Tile;

   ---------------------------------------------------------------------------
   --  The window's layout (UI-033)
   ---------------------------------------------------------------------------
   --  Widget ids: a control's 'Pos (None is B.No_Id), then the parts that
   --  are not controls.
   type Part is (Sidebar_Part, Sidebar_Title_Part, Page_Part, Page_Header_Part,
                 Section_1_Part, Section_2_Part, Section_3_Part, Footer_Part,
                 Preview_Part, Diagram_Part, Snap_Detail_Part, Trust_Chain_Part);
   function Id (Item : Control) return B.Widget_Id is (Control'Pos (Item));
   function Id (Item : Part) return B.Widget_Id is (Control'Pos (Control'Last) + 1 + Part'Pos (Item));
   function Control_Of (Item : B.Widget_Id) return Control is
     (if Item in 1 .. Control'Pos (Control'Last) then Control'Val (Item) else None);

   --  The wallpaper preview: a 16:10 field with a miniature window.
   Preview_Width : constant := 12 * M.Base_Em;
   Preview_Height : constant := Preview_Width * 10 / 16;
   --  The arrangement diagram's least and natural size.
   Diagram_Minimum_Width : constant := 20 * M.Base_Em;
   Diagram_Width : constant := 34 * M.Base_Em;
   Diagram_Minimum_Height : constant := 8 * M.Base_Em;
   Diagram_Height : constant := 11 * M.Base_Em;
   --  A tree for one page: every widget of the largest page (Monitor with
   --  two attached monitors is about 50 nodes) with room, and its label
   --  text (each Monitor_Line at most Monitor_Text_Length). Tests check no
   --  page overflows.
   Layout_Nodes : constant := 160;
   Layout_Text : constant := 32 * Monitor_Text_Length;
   subtype Layout_Tree is B.Tree (Layout_Nodes, Layout_Text);

   --  The active window chrome in miniature inside the wallpaper preview:
   --  two thirds of it, centred.
   function Miniature_Window (Preview : Rect) return Rect is
     ((Preview.x + Preview.w / 6, Preview.y + Preview.h * 3 / 16, Preview.w * 2 / 3, Preview.h * 5 / 8));

   function Label (Item : Control) return String is
     (case Item is when Appearance_Tab => "Appearance", when Displays_Tab => "Displays",
      when Input_Tab => "Input",
      when Date_Time_Tab => "Region & Time", when Power_Tab => "Power",
      when Security_Tab => "Security", when Snapshots_Tab => "Snapshots",
      when Light => "Alloy Light", when Dark => "Alloy Dark",
      when Slate => "Slate", when Ocean => "Ocean",
      when Fill => "Fill", when Fit => "Fit",
      when Center => "Center", when Apply => "Apply", when Revert => "Revert",
      when Make_Primary => "Make primary",
      when Scale_Down => "-", when Scale_Up => "+", when Scale_Auto => "Auto",
      when Mode_Extend => "Extend", when Mode_Mirror => "Mirror",
      when Subtab_Arrange => "Arrangement & Scenes",
      when Subtab_Modes => "Resolution & Refresh",
      when Select_Disp_1 => "Display 1",
      when Select_Disp_2 => "Display 2",
      when Forget_Scene => "Forget Scene",
      when Disp_Retrain => "Retrain Link",
      when Disp_Toggle_Power => "Turn Off",
      when Keep_Mode => "Keep these settings", when Revert_Mode => "Revert",
      when Profile_Efficiency => "Efficiency",
      when Profile_Balanced => "Balanced",
      when Profile_Performance => "Performance",
      when Mouse_Sens_Down | Touchpad_Sens_Down | Repeat_Delay_Down | Repeat_Rate_Down
         | Locale_Prev | Keyboard_Prev => "-",
      when Mouse_Sens_Up | Touchpad_Sens_Up | Repeat_Delay_Up | Repeat_Rate_Up
         | Locale_Next | Keyboard_Next => "+",
      when Scroll_Standard => "Standard",
      when Scroll_Inverted => "Inverted",
      when Two_Finger_Off | Key_Repeat_Off | Auto_TZ_Off => "Off",
      when Two_Finger_On | Key_Repeat_On | Auto_TZ_On => "On",
      when Location_Set => "Set",
      when Pair_OS_Seal => "Pair OS Seal...",
      when Init_Builder_Key => "Init Local Builder Key",
      when Toggle_Trust_Details => "Technical Details",
      when Snap_Keep => "Keep Permanent", when Snap_Revert_Try => "Revert Now",
      when Snap_Record => "Record Now", when Snap_Rollback => "Undo",
      when Snap_Try => "Try 60s", when Snap_Switch => "Switch Now",
      when Snap_Star => "Star", when Snap_Export => "Export CCL",
      when Snap_GC => "Prune Old",
      when None | Zone_List | Location_Input | Mode_List | Wallpaper_List | Snap_List => "");

   function Page_Title (View : State) return String is
     (case View.Current_Page is
        when Appearance => "Appearance", when Displays => "Displays",
        when Input => "Input",
        when Date_Time => "Region & Time",
        when Power => "Power & Performance",
        when Security => "Security", when Snapshots => "System Snapshots");

   function Text_Of (Line : Monitor_Line) return String is (Line.Text (1 .. Line.Length));

   function Profile_Description (P : Power_Profile) return String is
     (case P is
        when Efficiency =>
          "Favors battery life and low heat. Caps clock speed near base frequency.",
        when Balanced =>
          "Scales dynamically from minimum frequency up to full turbo boost on demand.",
        when Performance =>
          "Prioritizes responsiveness and sustained turbo boost with maximum preference.");

   function HWP_Status_Text (Info : Power_Info) return String is
     (if not Info.Available then "power.svc unavailable"
      elsif Info.HWP_Active and then Info.EPP_Supported then "Active (Intel HWP + EPP)"
      elsif Info.HWP_Active then "Active (Intel HWP)"
      elsif Info.HWP_Supported then "Supported, not enabled"
      else "Unavailable on this CPU");

   function Turbo_Status_Text (Info : Power_Info) return String is
     (if not Info.Available then "Unknown"
      elsif Info.Turbo_Enabled and then Info.Max_MHz > 0 then
        "Enabled (up to " & Img (Info.Max_MHz) & " MHz)"
      elsif Info.Turbo_Enabled then "Enabled"
      elsif Info.Turbo_Supported then "Disabled by firmware"
      else "Not supported");

   function Range_Status_Text (Info : Power_Info) return String is
     (if not Info.Available then "Unknown"
      elsif Info.Min_MHz > 0 and then Info.Max_MHz > Info.Min_MHz then
        Img (Info.Min_MHz) & " - " & Img (Info.Max_MHz) & " MHz (base " & Img (Info.Base_MHz) & " MHz)"
      elsif Info.Base_MHz > 0 then
        "Base " & Img (Info.Base_MHz) & " MHz"
      else "Unknown");

   function Speed_Status_Text (Info : Power_Info) return String is
     (if not Info.Available then "Unknown"
      elsif Info.APERF_MPERF_Active and then Info.Effective_MHz > 0 then
        Img (Info.Effective_MHz) & " MHz (live)"
      elsif Info.Base_MHz > 0 then
        Img (Info.Base_MHz) & " MHz (nominal)"
      else "Not reported");

   --  The line under each page's controls, beside its two action buttons.
   function Status_Text (View : State) return String is
   begin
      case View.Current_Page is
         when Appearance =>
            return (if View.Pending /= View.Applied then "Unapplied changes"
                    elsif View.Status = Saved_In_Config then "Applied / Config is volatile until reboot"
                    elsif View.Status = Session_Only then "Applied / Config unavailable"
                    else "Tab to navigate; Enter to choose");
         when Displays =>
            if View.Displays_Sub = Monitor_Subtab then
               if View.Trial_Open then
                  return "Keep these settings? Reverting in " & Img (View.Trial_Seconds) &
                    (if View.Trial_Seconds = 1 then " second." else " seconds.");
               end if;
               return (case View.Monitor_Status is
                         when Mode_Ready =>
                           (if View.Monitor_View.Modes = null then "This output lists no modes"
                            else "Choose a mode and Try (reverts in 10s unless kept); refused modes show why"),
                         when Mode_Switching => "Switching the display mode...",
                         when Mode_Refused => "The display driver refused that mode",
                         when Mode_Kept =>
                           (if View.Monitor_View.Identified then "Kept per monitor in Config (EDID identity)"
                            else "Kept for this session"),
                         when Mode_Saved_Session_Only => "Kept; Config refused to save it",
                         when Mode_Reverted => "Reverted to the previous mode",
                         when Mode_Timed_Out => "No answer: reverted to the previous mode");
            end if;
            return (if View.Layout_Status = Scale_Rejected then "Scale needs 800 x 480 logical pixels"
                    elsif View.Layout_Status = Rejected then "Could not apply arrangement"
                    elsif View.Pending_Layout /= View.Applied_Layout or
                      View.Pending_Primary /= View.Applied_Primary or
                      View.Pending_Auto /= View.Applied_Auto or
                      View.Pending_Mirror /= View.Applied_Mirror then "Unapplied arrangement"
                    elsif View.Layout_Status = Saved_In_Config then "Applied / scene & scale saved in Config"
                    elsif View.Layout_Status = Session_Only then "Applied / scene kept this session"
                    else "Drag tiles, pick Extend or Mirror, or switch to Resolution & Refresh");
         when Input =>
            return (if View.Pending_Input /= View.Applied_Input then "Unapplied input settings"
                    elsif View.Input_Status = Saved_In_Config then "Applied / kept in Config until reboot"
                    elsif View.Input_Status = Session_Only then "Applied / this session"
                    else "Tab to navigate; Enter to choose");
         when Date_Time =>
            declare
               use type CuBit.Locale.Locale_ID, CuBit.Locale.Keyboard_Layout;
            begin
               return (if View.Pending_Zone /= View.Applied_Zone
                         or else View.Pending_Location /= View.Applied_Location
                         or else View.Pending_Auto_TZ /= View.Applied_Auto_TZ
                         or else View.Pending_Locale /= View.Applied_Locale
                         or else View.Pending_Keyboard /= View.Applied_Keyboard
                       then "Unapplied location / region / time zone changes"
                       elsif View.Zone_Status = Saved_In_Config then "Applied / kept in Config until reboot"
                       elsif View.Zone_Status = Rejected then "Config refused the region or location"
                       else "Tab to navigate; Enter to choose");
            end;
         when Power =>
            if not View.Power_View.Available then
               return "power.svc is not available";
            elsif not View.Power_View.HWP_Active then
               return "CPU frequency scaling unavailable on this processor";
            elsif View.Pending_Profile /= View.Applied_Profile then
               return "Unapplied power profile";
            end if;
            return (case View.Power_Status is
                      when Power_Applied     => "Applied across all CPUs",
                      when Power_Unavailable => "CPU frequency scaling unavailable",
                      when Power_Rejected    => "power.svc refused the change",
                      when Power_Unchanged   => "Tab to navigate; Enter to choose");
         when Security =>
            return (if View.OS_Seal_Paired then "OS Verification Seal paired for this session"
                    else "Pair an OS Verification Seal to prevent spoofed prompts");
         when Snapshots =>
            if View.Snap_Feedback.Length > 0 then
               return Text_Of (View.Snap_Feedback);
            elsif View.Snap_Try_Active then
               return "Try-It active: reverts automatically in " & Img (View.Snap_Try_Seconds) &
                 (if View.Snap_Try_Seconds = 1 then " second." else " seconds.");
            elsif not View.Snap_Available then
               return "snapshots.svc not started on this profile";
            else
               return "Active snapshot #" & Img (View.Snap_Current) &
                 " | Signed binaries enforced (SIGN-001)";
            end if;
      end case;
   end Status_Text;

   --  A full-width scrollable list with an integrated vertical scrollbar.
   --  At least Rows rows show; Grow: more when the window is taller.
   procedure Add_List
     (T : in out Layout_Tree; List : Control; Width : BD.Size_Hint; Rows : Positive;
      Grow : Boolean; Header : Natural := 0)
   is
      Least : constant Natural := Header + Rows * Row_Height;
   begin
      B.Add_Block (T, Id (List), Width,
                   (Least, Least, (if Grow then BD.Expanding else BD.Fixed), 1), Scrolls => True);
   end Add_List;

   --  Monitors attached to outputs nothing drives, one row each.
   Attached_Columns : constant := 4;
   procedure Add_Attached (T : in out Layout_Tree; View : State) is
      Info : Monitor_Info renames View.Monitor_View;
   begin
      if Info.Attached_Used = 0 then
         return;
      end if;
      B.Add_Label (T, (if View.Applied_Mirror then "Mirrored display:" else "Also connected, not in use:"));
      B.Begin_Grid (T, Columns => Attached_Columns, Margin => M.Space_S);
      for Line in 1 .. Info.Attached_Used loop
         B.Add_Label (T, Text_Of (Info.Attached (Line).Connector));
         B.Add_Label (T, Text_Of (Info.Attached (Line).Name));
         B.Add_Label (T, Text_Of (Info.Attached (Line).Size), B.Muted_Text);
         B.Add_Label (T, Text_Of (Info.Attached (Line).Best), B.Muted_Text);
      end loop;
      B.End_Box (T);
   end Add_Attached;

   --  The status line with the page's two action buttons right of it, anchored
   --  inside a grounded footer strip separated from the page sections.
   procedure Add_Actions (T : in out Layout_Tree; View : State; First, Second : Control) is
      First_Label : constant String :=
        (if View.Current_Page = Displays and then View.Displays_Sub = Monitor_Subtab
            and then First = Apply then "Try" else Label (First));
   begin
      B.Begin_Column (T, Id (Footer_Part), Spacing => M.Space_S, Margin => 0, Width_Growth => B.Fill);
      B.Add_Gap (T, M.Space_XS);
      B.Begin_Row (T);
      B.Add_Wrapping_Label (T, Status_Text (View), B.Muted_Text);
      B.Add_Button (T, First_Label, Id (First));
      B.Add_Button (T, Label (Second), Id (Second));
      B.End_Box (T);
      B.End_Box (T);
   end Add_Actions;

   procedure Describe (View : State; T : in out Layout_Tree) is
   begin
      B.Clear (T);
      B.Begin_Row (T, Spacing => 0, Align => B.Align_Start);
      --  Flush vertical notebook sidebar: tabs attach right to the page seam
      --  (zero right margin), so the active tab opens directly into its page.
      B.Begin_Row (T, Id (Sidebar_Part), Spacing => 0, Margin => 0,
                   Align => B.Align_Start, Width_Growth => B.Shrink_Wrap, Height_Growth => B.Fill);
      B.Add_Gap (T, M.Space_S);
      B.Begin_Column (T, Spacing => 2, Margin => 0,
                      Width_Growth => B.Shrink_Wrap, Height_Growth => B.Fill);
      B.Add_Gap (T, M.Space_M);
      B.Begin_Row (T, Spacing => 0, Margin => 0);
      B.Add_Gap (T, M.Space_XS);
      B.Add_Label (T, "Settings", B.Heading_Text, Id => Id (Sidebar_Title_Part));
      B.Add_Gap (T, M.Space_L);
      B.End_Box (T);
      B.Add_Gap (T, M.Space_S);
      for Tab in Tab_Control loop
         B.Add_Tab (T, Label (Tab), Id (Tab));
      end loop;
      B.Add_Glue (T);
      B.End_Box (T);
      B.End_Box (T);

      --  Main page canvas: crisp header rule, machined section cards, footer bar.
      B.Begin_Column (T, Id (Page_Part), Spacing => M.Space_M, Margin => M.Space_L,
                      Width_Growth => B.Fill, Height_Growth => B.Fill);
      B.Begin_Column (T, Id (Page_Header_Part), Spacing => M.Space_XS, Margin => 0,
                      Width_Growth => B.Fill);
      B.Add_Label (T, Page_Title (View), B.Heading_Text);
      B.Add_Gap (T, M.Space_XS);
      B.End_Box (T);
      case View.Current_Page is
         when Appearance =>
            --  Section 1: Theme & Live Preview
            B.Begin_Column (T, Id (Section_1_Part), Spacing => M.Space_S, Margin => M.Space_M,
                            Width_Growth => B.Fill);
            B.Begin_Row (T, Spacing => M.Space_XL, Align => B.Align_Start);
            B.Begin_Column (T, Spacing => M.Space_XS);
            B.Add_Block (T, Id (Preview_Part), BD.Fixed_Hint (Preview_Width), BD.Fixed_Hint (Preview_Height));
            B.Add_Label (T, "Live preview", B.Muted_Text);
            B.End_Box (T);
            B.Begin_Column (T, Spacing => M.Space_S, Width_Growth => B.Fill);
            B.Add_Label (T, "Alloy theme", B.Heading_Text);
            B.Begin_Row (T);
            B.Add_Button (T, Label (Light), Id (Light));
            B.Add_Button (T, Label (Dark), Id (Dark));
            B.End_Box (T);
            B.Add_Wrapping_Label
              (T, "Applies to desktop chrome and shared-toolkit apps immediately without restarting.",
               B.Muted_Text);
            B.End_Box (T);
            B.End_Box (T);
            B.End_Box (T);

            --  Section 2: Desktop Background & Scrollable Wallpaper Gallery
            B.Begin_Column (T, Id (Section_2_Part), Spacing => M.Space_S, Margin => M.Space_M,
                            Width_Growth => B.Fill, Height_Growth => B.From_Content);
            B.Begin_Row (T);
            B.Add_Label (T, "Desktop background", B.Heading_Text);
            B.Add_Glue (T);
            B.Add_Label (T, "Solid fill", B.Muted_Text);
            B.Add_Button (T, Label (Slate), Id (Slate));
            B.Add_Button (T, Label (Ocean), Id (Ocean));
            B.End_Box (T);
            B.Add_Block (T, Id (Wallpaper_List),
                         (2 * Gallery_Min_Card_W + Gallery_Gap + 2 * Gallery_Pad + Scrollbar_Width + 2,
                          3 * Gallery_Min_Card_W + 2 * Gallery_Gap + 2 * Gallery_Pad + Scrollbar_Width + 2,
                          BD.Expanding, 1),
                         (Gallery_Min_Height, Gallery_Pref_Height, BD.Expanding, 1),
                         Scrolls => True);
            B.Begin_Row (T);
            B.Add_Label (T, "Placement");
            B.Add_Glue (T);
            B.Add_Button (T, Label (Fill), Id (Fill));
            B.Add_Button (T, Label (Fit), Id (Fit));
            B.Add_Button (T, Label (Center), Id (Center));
            B.End_Box (T);
            B.End_Box (T);

            Add_Actions (T, View, Apply, Revert);
         when Displays =>
            --  Unified Displays sub-tab bar (3D beveled buttons).
            B.Begin_Row (T, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
            B.Add_Button (T, Label (Subtab_Arrange), Id (Subtab_Arrange));
            B.Add_Button (T, Label (Subtab_Modes), Id (Subtab_Modes));
            B.Add_Glue (T);
            B.End_Box (T);

            if View.Displays_Sub = Arrange_Tab then
               --  Section 1: Screen Arrangement Stage
               B.Begin_Column (T, Id (Section_1_Part), Spacing => M.Space_S, Margin => M.Space_M,
                               Width_Growth => B.Fill, Height_Growth => B.From_Content);
               B.Add_Wrapping_Label (T, "Drag a display tile to match your physical desk arrangement.");
               B.Add_Block (T, Id (Diagram_Part),
                 (Diagram_Minimum_Width, Diagram_Width, BD.Expanding, 1),
                 (Diagram_Minimum_Height, Diagram_Height, BD.Expanding, 1));
               if View.Selected in 1 .. View.Pending_Layout.Count then
                  declare Screen : G.Output renames View.Pending_Layout.Items (View.Selected).Geometry; begin
                     B.Add_Wrapping_Label
                       (T, "Display " & Img (View.Selected) & ": " & Img (Natural (Screen.Width)) & " x " &
                           Img (Natural (Screen.Height)) & " px  |  origin " & Signed_Img (Integer (Screen.X)) &
                           ", " & Signed_Img (Integer (Screen.Y)));
                  end;
               end if;
               B.Add_Wrapping_Label
                 (T, "Edges snap automatically. The top bar marks the primary display.", B.Muted_Text);
               B.End_Box (T);

               --  Section 2: Primary, Display Scale & Multi-Display Mode
               B.Begin_Column (T, Id (Section_2_Part), Spacing => M.Space_S, Margin => M.Space_M,
                               Width_Growth => B.Fill);
               B.Begin_Row (T);
               B.Add_Button (T, Label (Make_Primary), Id (Make_Primary));
               B.Add_Glue (T);
               if View.Selected in 1 .. View.Pending_Layout.Count then
                  declare Screen : G.Output renames View.Pending_Layout.Items (View.Selected).Geometry; begin
                     B.Add_Label
                       (T, "Scale " &
                           Img (100 * Natural (Screen.Scale.Numerator) / Natural (Screen.Scale.Denominator)) & "%" &
                           (if View.Pending_Auto then " (auto)" else ""));
                  end;
               end if;
               B.Add_Button (T, Label (Scale_Down), Id (Scale_Down));
               B.Add_Button (T, Label (Scale_Up), Id (Scale_Up));
               B.Add_Button (T, Label (Scale_Auto), Id (Scale_Auto));
               B.End_Box (T);
               if View.Has_Secondary_Monitor then
                  B.Begin_Row (T);
                  B.Add_Label (T, "Multi-display mode:");
                  B.Add_Glue (T);
                  B.Add_Button (T, Label (Mode_Extend), Id (Mode_Extend));
                  B.Add_Button (T, Label (Mode_Mirror), Id (Mode_Mirror));
                  B.End_Box (T);
               end if;
               B.End_Box (T);

               --  Section 3: Display Scene Memory & Passive/Mirrored Monitors
               B.Begin_Column (T, Id (Section_3_Part), Spacing => M.Space_XS, Margin => M.Space_M,
                               Width_Growth => B.Fill);
               B.Begin_Row (T, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
               B.Add_Label (T, "Display scene memory", B.Heading_Text);
               B.Add_Glue (T);
               if View.Scene_Saved then
                  B.Add_Button (T, Label (Forget_Scene), Id (Forget_Scene));
               end if;
               B.End_Box (T);
               if View.Scene_Summary.Length > 0 then
                  B.Add_Wrapping_Label (T, Text_Of (View.Scene_Summary), B.Muted_Text);
               else
                  B.Add_Wrapping_Label
                    (T, "Arrangement, primary display, scale, and Extend/Mirror save per monitor set.",
                     B.Muted_Text);
               end if;
               if View.Monitor_View.Attached_Used > 0 then
                  Add_Attached (T, View);
               end if;
               B.End_Box (T);
               Add_Actions (T, View, Apply, Revert);
            else
               --  Sub-tab 2: Resolution, Refresh & External Link Controls
               B.Begin_Column (T, Id (Section_1_Part), Spacing => M.Space_S, Margin => M.Space_M,
                               Width_Growth => B.Fill, Height_Growth => B.From_Content);
               if View.Has_Secondary_Monitor or else View.Applied_Layout.Count > 1 then
                  B.Begin_Row (T, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                  B.Add_Label (T, "Monitor:");
                  B.Add_Button (T, Label (Select_Disp_1), Id (Select_Disp_1));
                  B.Add_Button (T, Label (Select_Disp_2), Id (Select_Disp_2));
                  B.Add_Glue (T);
                  if View.Monitor_Target = 2 and then View.Has_Secondary_Monitor then
                     B.Add_Button (T, Label (Disp_Retrain), Id (Disp_Retrain));
                     B.Add_Button
                       (T, (if View.External_Powered_Off then "Wake Display" else "Turn Off"),
                        Id (Disp_Toggle_Power));
                  end if;
                  B.End_Box (T);
               end if;
               B.Add_Wrapping_Label (T, Text_Of (View.Monitor_View.Summary), B.Heading_Text);
               B.Add_Wrapping_Label (T, Text_Of (View.Monitor_View.Detail), B.Muted_Text);
               Add_List (T, Mode_List, Mode_List_Width (View), Mode_Rows,
                         Grow => True, Header => Row_Height);
               B.Add_Wrapping_Label
                 (T, (if View.Monitor_View.Identified then "Kept per monitor in Config (EDID identity)"
                      else "No EDID identity: choices last this session"), B.Muted_Text);
               B.End_Box (T);
               if View.Trial_Open then
                  Add_Actions (T, View, Keep_Mode, Revert_Mode);
               else
                  Add_Actions (T, View, Apply, Revert);
               end if;
            end if;
         when Input =>
            --  Section 1: Mouse
            B.Begin_Column (T, Id (Section_1_Part), Spacing => M.Space_S, Margin => M.Space_M,
                            Width_Growth => B.Fill);
            B.Add_Label (T, "Mouse", B.Heading_Text);
            B.Begin_Row (T);
            B.Add_Label (T, "Sensitivity");
            B.Add_Glue (T);
            B.Add_Label (T, Img (View.Pending_Input.Mouse_Sensitivity) & "%");
            B.Add_Button (T, Label (Mouse_Sens_Down), Id (Mouse_Sens_Down));
            B.Add_Button (T, Label (Mouse_Sens_Up), Id (Mouse_Sens_Up));
            B.End_Box (T);
            B.Begin_Row (T);
            B.Add_Label (T, "Scroll direction");
            B.Add_Glue (T);
            B.Add_Button (T, Label (Scroll_Standard), Id (Scroll_Standard));
            B.Add_Button (T, Label (Scroll_Inverted), Id (Scroll_Inverted));
            B.End_Box (T);
            B.End_Box (T);

            --  Section 2: Touchpad
            B.Begin_Column (T, Id (Section_2_Part), Spacing => M.Space_S, Margin => M.Space_M,
                            Width_Growth => B.Fill);
            B.Add_Label (T, "Touchpad", B.Heading_Text);
            B.Begin_Row (T);
            B.Add_Label (T, "Sensitivity");
            B.Add_Glue (T);
            B.Add_Label (T, Img (View.Pending_Input.Touchpad_Sensitivity) & "%");
            B.Add_Button (T, Label (Touchpad_Sens_Down), Id (Touchpad_Sens_Down));
            B.Add_Button (T, Label (Touchpad_Sens_Up), Id (Touchpad_Sens_Up));
            B.End_Box (T);
            B.Begin_Row (T);
            B.Add_Label (T, "Two-finger scrolling");
            B.Add_Glue (T);
            B.Add_Button (T, Label (Two_Finger_Off), Id (Two_Finger_Off));
            B.Add_Button (T, Label (Two_Finger_On), Id (Two_Finger_On));
            B.End_Box (T);
            B.End_Box (T);

            --  Section 3: Keyboard
            B.Begin_Column (T, Id (Section_3_Part), Spacing => M.Space_S, Margin => M.Space_M,
                            Width_Growth => B.Fill);
            B.Add_Label (T, "Keyboard", B.Heading_Text);
            B.Begin_Row (T);
            B.Add_Label (T, "Key repeat");
            B.Add_Glue (T);
            B.Add_Button (T, Label (Key_Repeat_Off), Id (Key_Repeat_Off));
            B.Add_Button (T, Label (Key_Repeat_On), Id (Key_Repeat_On));
            B.End_Box (T);
            B.Begin_Row (T);
            B.Add_Label (T, "Repeat delay");
            B.Add_Glue (T);
            B.Add_Label (T, Img (View.Pending_Input.Key_Repeat_Delay_Ms) & " ms");
            B.Add_Button (T, Label (Repeat_Delay_Down), Id (Repeat_Delay_Down));
            B.Add_Button (T, Label (Repeat_Delay_Up), Id (Repeat_Delay_Up));
            B.End_Box (T);
            B.Begin_Row (T);
            B.Add_Label (T, "Repeat rate");
            B.Add_Glue (T);
            B.Add_Label (T, Img (View.Pending_Input.Key_Repeat_Rate_Hz) & " /s");
            B.Add_Button (T, Label (Repeat_Rate_Down), Id (Repeat_Rate_Down));
            B.Add_Button (T, Label (Repeat_Rate_Up), Id (Repeat_Rate_Up));
            B.End_Box (T);
            B.End_Box (T);

            B.Add_Glue (T);
            Add_Actions (T, View, Apply, Revert);
         when Date_Time =>
            B.Begin_Column (T, Id (Section_1_Part), Spacing => M.Space_XS, Margin => M.Space_S,
                            Width_Growth => B.Fill);
            B.Add_Label (T, "Current Location (Weather & Travel Time Zone)", B.Heading_Text);
            B.Begin_Row (T, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
            B.Add_Label (T, "ZIP / City:");
            B.Add_Block
              (T, Id (Location_Input),
               Width  => (90, 140, BD.Expanding, 1),
               Height => (Row_Height, Row_Height, BD.Fixed, 1));
            B.Add_Button (T, Label (Location_Set), Id (Location_Set));
            B.Add_Label (T, "Auto TZ:");
            B.Add_Button (T, Label (Auto_TZ_Off), Id (Auto_TZ_Off));
            B.Add_Button (T, Label (Auto_TZ_On), Id (Auto_TZ_On));
            B.End_Box (T);
            if View.Location_Feedback.Length > 0 then
               B.Add_Wrapping_Label (T, Text_Of (View.Location_Feedback), B.Muted_Text);
            else
               B.Add_Wrapping_Label
                 (T, "Active: " & CuBit.Location.Summary (View.Pending_Location), B.Muted_Text);
            end if;
            B.End_Box (T);

            B.Begin_Column (T, Id (Section_2_Part), Spacing => M.Space_XS, Margin => M.Space_S,
                            Width_Growth => B.Fill, Height_Growth => B.From_Content);
            B.Add_Label (T, "Time zone (Config: " & TZ.Name (View.Applied_Zone) & ")", B.Heading_Text);
            Add_List (T, Zone_List, List_Width (Widest_Zone), Zone_Rows, Grow => True);
            B.End_Box (T);

            B.Begin_Column (T, Id (Section_3_Part), Spacing => M.Space_XS, Margin => M.Space_S,
                            Width_Growth => B.Fill);
            B.Add_Label (T, "Home Locale & Keyboard (Language, Formatting & Holidays)", B.Heading_Text);
            B.Begin_Row (T, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
            B.Add_Label (T, "Home Locale:");
            B.Add_Button (T, Label (Locale_Prev), Id (Locale_Prev));
            B.Add_Label (T, CuBit.Locale.Display_Name (View.Pending_Locale)
                         & " [" & CuBit.Locale.Tag (View.Pending_Locale) & "]");
            B.Add_Button (T, Label (Locale_Next), Id (Locale_Next));
            B.End_Box (T);
            B.Begin_Row (T, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
            B.Add_Label (T, "Keyboard:");
            B.Add_Button (T, Label (Keyboard_Prev), Id (Keyboard_Prev));
            B.Add_Label (T, CuBit.Locale.Keyboard_Name (View.Pending_Keyboard));
            B.Add_Button (T, Label (Keyboard_Next), Id (Keyboard_Next));
            B.End_Box (T);
            B.End_Box (T);
            Add_Actions (T, View, Apply, Revert);
         when Power =>
            B.Begin_Column (T, Id (Section_1_Part), Spacing => M.Space_S, Margin => M.Space_M,
                            Width_Growth => B.Fill);
            B.Add_Label (T, "CPU performance profile", B.Heading_Text);
            B.Begin_Row (T);
            B.Add_Button (T, Label (Profile_Efficiency), Id (Profile_Efficiency));
            B.Add_Button (T, Label (Profile_Balanced), Id (Profile_Balanced));
            B.Add_Button (T, Label (Profile_Performance), Id (Profile_Performance));
            B.End_Box (T);
            B.Add_Wrapping_Label (T, Profile_Description (View.Pending_Profile), B.Muted_Text);
            B.End_Box (T);

            B.Begin_Column (T, Id (Section_2_Part), Spacing => M.Space_S, Margin => M.Space_M,
                            Width_Growth => B.Fill);
            B.Add_Label (T, "Processor & power telemetry", B.Heading_Text);
            B.Begin_Grid (T, Columns => 2, Margin => M.Space_XS);
            B.Add_Label (T, "Hardware P-States", B.Muted_Text);
            B.Add_Label (T, HWP_Status_Text (View.Power_View));
            B.Add_Label (T, "Turbo boost", B.Muted_Text);
            B.Add_Label (T, Turbo_Status_Text (View.Power_View));
            B.Add_Label (T, "Frequency range", B.Muted_Text);
            B.Add_Label (T, Range_Status_Text (View.Power_View));
            B.Add_Label (T, "Current speed", B.Muted_Text);
            B.Add_Label (T, Speed_Status_Text (View.Power_View));
            if View.Power_View.Source_Summary.Length > 0 then
               B.Add_Label (T, "Power source", B.Muted_Text);
               B.Add_Label (T, Text_Of (View.Power_View.Source_Summary));
            end if;
            B.End_Box (T);
            B.End_Box (T);

            B.Add_Glue (T);
            Add_Actions (T, View, Apply, Revert);
         when Security =>
            B.Begin_Column (T, Id (Section_1_Part), Spacing => M.Space_S, Margin => M.Space_M,
                            Width_Growth => B.Fill);
            B.Add_Label (T, "OS Verification Seal (Reverse-TOTP)", B.Heading_Text);
            B.Add_Wrapping_Label
              (T, (if View.OS_Seal_Paired
                   then "Paired: Greeter and consent cards show a live 6-digit code matching your phone authenticator."
                   else "Unpaired: pair once with any authenticator app (1Password, Aegis, Yubico, Google/Apple) so CuBit can prove prompts are genuine."),
               B.Muted_Text);
            B.Begin_Row (T);
            B.Add_Button
              (T, (if View.OS_Seal_Paired then "Re-pair OS Seal..." else "Pair OS Seal..."),
               Id (Pair_OS_Seal));
            B.End_Box (T);
            B.End_Box (T);

            B.Begin_Column (T, Id (Section_2_Part), Spacing => M.Space_XS, Margin => M.Space_M,
                            Width_Growth => B.Fill);
            B.Add_Label (T, "Hardware Security Key", B.Heading_Text);
            B.Add_Wrapping_Label
              (T, (if View.HWKey_Status.Length > 0 then Text_Of (View.HWKey_Status)
                   else "No security key detected"),
               (if View.HWKey_Status.Available then B.Body_Text else B.Muted_Text));
            B.End_Box (T);

            B.Begin_Column (T, Id (Section_3_Part), Spacing => M.Space_S, Margin => M.Space_M,
                            Width_Growth => B.Fill);
            B.Add_Label (T, "Running System Trust Chain", B.Heading_Text);
            declare
               Chain_H : constant Natural :=
                 Natural'Max
                   (48,
                    CuBit.UI.Trust_Chain_View.Measure_Height
                      (View.Trust_Chain, View.Show_Trust_Details));
            begin
               B.Add_Block
                 (T, Id (Trust_Chain_Part), Snap_List_Width,
                  (Chain_H, Chain_H, BD.Fixed, 1));
            end;
            B.Begin_Row (T);
            B.Add_Button
              (T, (if View.Show_Trust_Details then "Hide technical details"
                   else "Show technical details"),
               Id (Toggle_Trust_Details));
            B.Add_Button (T, Label (Init_Builder_Key), Id (Init_Builder_Key));
            B.End_Box (T);
            B.Add_Label (T, "Code Signing (SIGN-001)", B.Heading_Text);
            B.Add_Wrapping_Label
              (T, (if View.Builder_Key_Status.Length > 0 then Text_Of (View.Builder_Key_Status)
                   else "Local builder signing key not initialized"),
               (if View.Builder_Key_Status.Available then B.Body_Text else B.Muted_Text));
            B.Add_Wrapping_Label
              (T, "Only CuBit's System compositor can access your OS Seal secret or USB security key.",
               B.Muted_Text);
            B.End_Box (T);
            B.Add_Glue (T);
         when Snapshots =>
            if View.Snap_Try_Active then
               B.Begin_Row (T);
               B.Add_Wrapping_Label
                 (T, "Try-It active: " & Img (View.Snap_Try_Seconds) &
                     "s left before automatic rollback");
               B.Add_Button (T, Label (Snap_Keep), Id (Snap_Keep));
               B.Add_Button (T, Label (Snap_Revert_Try), Id (Snap_Revert_Try));
               B.End_Box (T);
            end if;
            B.Begin_Column (T, Id (Section_1_Part), Spacing => M.Space_S, Margin => M.Space_M,
                            Width_Growth => B.Fill, Height_Growth => B.From_Content);
            B.Add_Label (T, "Snapshot timeline (newest first)", B.Heading_Text);
            Add_List (T, Snap_List,
                      Snap_List_Width, Snap_List_Rows, Grow => True);
            B.End_Box (T);

            B.Begin_Column (T, Id (Section_2_Part), Spacing => M.Space_S, Margin => M.Space_M,
                            Width_Growth => B.Fill, Height_Growth => B.From_Content);
            B.Add_Label
              (T, (if View.Snap_Detail_Title.Length > 0 then Text_Of (View.Snap_Detail_Title)
                   else "Diff against active snapshot"),
               B.Heading_Text);
            B.Add_Block
              (T, Id (Snap_Detail_Part), Snap_List_Width,
               (Snap_Detail_Min_Height, Snap_Detail_Pref_Height, BD.Expanding, 1));
            B.Begin_Row (T);
            B.Add_Button (T, Label (Snap_Record), Id (Snap_Record));
            B.Add_Button (T, Label (Snap_Rollback), Id (Snap_Rollback));
            B.Add_Button (T, Label (Snap_Try), Id (Snap_Try));
            B.Add_Button (T, Label (Snap_Switch), Id (Snap_Switch));
            B.End_Box (T);
            B.Begin_Row (T);
            B.Add_Button (T, Label (Snap_Star), Id (Snap_Star));
            B.Add_Button (T, Label (Snap_Export), Id (Snap_Export));
            B.Add_Button (T, Label (Snap_GC), Id (Snap_GC));
            B.Add_Glue (T);
            B.End_Box (T);
            B.End_Box (T);
            B.Add_Wrapping_Label (T, Status_Text (View), B.Muted_Text);
      end case;
      B.End_Box (T);
      B.End_Box (T);
   end Describe;

   procedure Lay_Out (View : State; Window_Bounds : Rect; T : in out Layout_Tree) is
   begin
      Describe (View, T);
      B.Arrange (T, Window_Bounds);
   end Lay_Out;

   procedure Measure (View : State; Minimum, Natural_Size : out B.Size) is
      T : Layout_Tree;
      Shown : State := View;
   begin
      Minimum := (0, 0);
      Natural_Size := (0, 0);
      --  Shown shares View's mode list (a copy of the access, not freed).
      for P in Page loop
         Shown.Current_Page := P;
         if P = Displays then
            for Sub in Displays_Subtab loop
               Shown.Displays_Sub := Sub;
               Describe (Shown, T);
               declare
                  Least, Wanted : B.Size;
               begin
                  B.Measure (T, Least, Wanted);
                  Minimum := (Natural'Max (Minimum.Width, Least.Width), Natural'Max (Minimum.Height, Least.Height));
                  Natural_Size := (Natural'Max (Natural_Size.Width, Wanted.Width),
                                   Natural'Max (Natural_Size.Height, Wanted.Height));
               end;
            end loop;
         else
            Describe (Shown, T);
            declare
               Least, Wanted : B.Size;
            begin
               B.Measure (T, Least, Wanted);
               Minimum := (Natural'Max (Minimum.Width, Least.Width), Natural'Max (Minimum.Height, Least.Height));
               Natural_Size := (Natural'Max (Natural_Size.Width, Wanted.Width),
                                Natural'Max (Natural_Size.Height, Wanted.Height));
            end;
         end if;
      end loop;
   end Measure;

   function Control_Bounds (View : State; Window_Bounds : Rect; Item : Control) return Rect is
      T : Layout_Tree;
   begin
      Lay_Out (View, Window_Bounds, T);
      return B.Bounds (T, Id (Item));
   end Control_Bounds;

   function Fits (View : State; Window_Bounds : Rect) return Boolean is
      T : Layout_Tree;
   begin
      Lay_Out (View, Window_Bounds, T);
      return B.Fits (T) and then not B.Overflowed (T);
   end Fits;

   --  A list's first row: under the mode list's header.
   function First_Row_Y (List : Control; Box : Rect) return Natural is
     (if List = Mode_List then Box.y + Row_Height else Box.y);

   --  The height of a list's Line (from its top row shown); Status_Width
   --  is the mode list's status column.
   function Line_Height_Of (View : State; List : Control; Line : Natural; Status_Width : Natural)
     return Positive is
     (if List = Mode_List then Mode_Line_Height (View, View.Mode_Top + Line, Status_Width) else Row_Height);
   function Status_Width_Of (View : State; List : Control; Box : Rect) return Natural is
     (if List = Mode_List then Mode_Spans (View, Box) (Column_Index (Status_Column)).Length else 0);

   function Row_Bounds (View : State; Window_Bounds : Rect; List : Control; Line : Natural) return Rect is
      Box : constant Rect := Control_Bounds (View, Window_Bounds, List);
      Width : constant Natural := Status_Width_Of (View, List, Box);
      Y : Natural := First_Row_Y (List, Box);
   begin
      if List = Wallpaper_List then
         declare
            Cols : constant Positive := Gallery_Cols (Box.w);
            Vis  : constant Positive :=
              (if Box.h <= 2 * Gallery_Pad then 1
               else Positive'Max (1, (Box.h - 2 * Gallery_Pad + Gallery_Gap) / Gallery_Row_Pitch));
            Scrolls : constant Boolean := Wallpaper_Total_Rows (Cols) > Vis;
         begin
            return Gallery_Card_Rect (Box, Cols, Scrolls, Line);
         end;
      end if;
      for Before in 0 .. Line - 1 loop
         Y := Y + Line_Height_Of (View, List, Before, Width);
      end loop;
      return (Box.x, Y, Box.w, Line_Height_Of (View, List, Line, Width));
   end Row_Bounds;

   procedure Place (View : in out State; Window_Bounds : Rect) is
      T : Layout_Tree;
   begin
      Lay_Out (View, Window_Bounds, T);
      case View.Current_Page is
         when Date_Time => View.Places.Zone_Height := B.Bounds (T, Id (Zone_List)).h;
         when Appearance =>
            View.Places.Wallpaper_Width  := B.Bounds (T, Id (Wallpaper_List)).w;
            View.Places.Wallpaper_Height := B.Bounds (T, Id (Wallpaper_List)).h;
         when Displays =>
            if View.Displays_Sub = Monitor_Subtab then
               View.Places.Mode_Height := B.Bounds (T, Id (Mode_List)).h;
               View.Places.Status_Width := Status_Width_Of (View, Mode_List, B.Bounds (T, Id (Mode_List)));
            end if;
         when Snapshots =>
            View.Places.Snap_Height := B.Bounds (T, Id (Snap_List)).h;
         when Input | Power | Security => null;
      end case;
   end Place;

   function Page_Rows (View : State; List : Control) return Positive is
     (case List is
        when Zone_List => Zone_Page (View),
        when Mode_List => Mode_Page (View),
        when Snap_List => Snap_Page (View),
        when others => Wallpaper_Page (View));

   --  Shared vertical scrollbar geometry and state mapping for all 4 Settings lists.
   type List_Scroll_Info is record
      Bar_Rect  : Rect := (others => 0);
      Layout    : Vertical_Scrollbar_Layout;
      Total     : Natural := 0;
      Page_Size : Positive := 1;
      Current   : Natural := 0;
      Scrolls   : Boolean := False;
   end record;

   function Scroll_Info (View : State; Item : Control; List : Rect) return List_Scroll_Info is
      Result  : List_Scroll_Info;
      Bar_Top : constant Natural := First_Row_Y (Item, List) + (if Item = Mode_List then 0 else 1);
      Bar_H   : constant Natural :=
        (if List.y + List.h > Bar_Top + 1 then List.y + List.h - Bar_Top - 1 else 0);
   begin
      case Item is
         when Zone_List =>
            Result.Total     := TZ.Time_Zone'Pos (TZ.Time_Zone'Last) + 1;
            Result.Page_Size := Zone_Page (View);
            Result.Current   := TZ.Time_Zone'Pos (View.Zone_Top);
         when Wallpaper_List =>
            declare
               Cols : constant Positive := Gallery_Cols (List.w);
               Vis  : constant Positive :=
                 (if List.h <= 2 * Gallery_Pad then 1
                  else Positive'Max (1, (List.h - 2 * Gallery_Pad + Gallery_Gap) / Gallery_Row_Pitch));
            begin
               Result.Total     := Wallpaper_Total_Rows (Cols);
               Result.Page_Size := Vis;
               Result.Current   := (if Wallpaper_Rows > 0 then (View.Wallpaper_Top - 1) / Cols else 0);
            end;
         when Mode_List =>
            Result.Total     := Last_Row (View) + 1;
            Result.Page_Size := Mode_Page (View);
            Result.Current   := View.Mode_Top;
         when Snap_List =>
            Result.Total     := View.Snap_Count;
            Result.Page_Size := Snap_Page (View);
            Result.Current   := (if View.Snap_Count > 0 then View.Snap_Top - 1 else 0);
         when others =>
            return Result;
      end case;
      if Result.Total > Result.Page_Size and then List.w > Scrollbar_Width + 4 and then Bar_H > 8 then
         Result.Scrolls  := True;
         Result.Bar_Rect := (List.x + List.w - Scrollbar_Width - 1, Bar_Top, Scrollbar_Width, Bar_H);
         Result.Layout   := Layout_Vertical_Scrollbar
           (Result.Bar_Rect, 0, Result.Total - 1, Result.Current, Result.Page_Size);
      end if;
      return Result;
   end Scroll_Info;

   procedure Set_Scroll_Top (View : in out State; Item : Control; Top_Index : Integer) is
      function Clamped (Value, Low, High : Integer) return Integer is
        (Integer'Max (Low, Integer'Min (High, Value)));
   begin
      case Item is
         when Zone_List =>
            declare
               Max_Pos : constant Integer :=
                 TZ.Time_Zone'Pos (Scrolled_To (TZ.Time_Zone'First, TZ.Time_Zone'Last, Zone_Page (View)));
            begin
               View.Zone_Top := TZ.Time_Zone'Val (Clamped (Top_Index, 0, Max_Pos));
            end;
         when Mode_List =>
            View.Mode_Top := Mode_Row (Clamped (Top_Index, Auto_Row, Integer (Last_Mode_Top (View))));
         when Wallpaper_List =>
            if Wallpaper_Rows > 0 then
               declare
                  Cols    : constant Positive := Wallpaper_Cols (View);
                  Vis     : constant Positive := Wallpaper_Visible_Rows (View);
                  Total_R : constant Natural  := Wallpaper_Total_Rows (Cols);
                  Max_R   : constant Integer  := (if Total_R > Vis then Total_R - Vis else 0);
                  Row_Idx : constant Integer  := Clamped (Top_Index, 0, Max_R);
               begin
                  View.Wallpaper_Top :=
                    WC_Catalog.Wallpaper_Index (Natural'Min (Wallpaper_Rows, Row_Idx * Cols + 1));
               end;
            end if;
         when Snap_List =>
            if View.Snap_Count > 0 then
               declare
                  Max_Top : constant Integer :=
                    Snap_Scrolled_To (1, View.Snap_Count, Snap_Page (View));
               begin
                  View.Snap_Top := Snap_Row_Index (Clamped (Top_Index + 1, 1, Max_Top));
               end;
            end if;
         when others =>
            null;
      end case;
   end Set_Scroll_Top;

   procedure Wheel (View : in out State; Window_Bounds : Rect; X, Y : Natural; Notches : Integer) is
      T : Layout_Tree;
      By : constant Integer := -(Notches * Wheel_Rows);
      function Clamped (Value, Low, High : Integer) return Integer is
        (Integer'Max (Low, Integer'Min (High, Value)));
   begin
      Place (View, Window_Bounds);
      Lay_Out (View, Window_Bounds, T);
      case Control_Of (B.Scroll_Target (T, X, Y)) is
         when Zone_List =>
            View.Zone_Top := TZ.Time_Zone'Val
              (Clamped (TZ.Time_Zone'Pos (View.Zone_Top) + By, TZ.Time_Zone'Pos (TZ.Time_Zone'First),
                        TZ.Time_Zone'Pos (Scrolled_To (TZ.Time_Zone'First, TZ.Time_Zone'Last, Zone_Page (View)))));
         when Mode_List =>
            View.Mode_Top := Mode_Row (Clamped (Integer (View.Mode_Top) + By, Auto_Row, Last_Mode_Top (View)));
         when Wallpaper_List =>
            if Wallpaper_Rows > 0 then
               declare
                  Cols : constant Positive := Wallpaper_Cols (View);
                  Cur_Row : constant Integer := (View.Wallpaper_Top - 1) / Cols;
               begin
                  Set_Scroll_Top (View, Wallpaper_List, Cur_Row - Notches);
               end;
            end if;
         when Snap_List =>
            if View.Snap_Count > 0 then
               View.Snap_Top := Snap_Row_Index
                 (Clamped (View.Snap_Top + By, 1,
                           Snap_Scrolled_To (1, View.Snap_Count, Snap_Page (View))));
            end if;
         when others =>
            null;
      end case;
   end Wheel;

   --  Names for Publish_Layout (the runtime keeps no enumeration images).
   function Control_Name (Item : Control) return String is
     (case Item is
        when None => "NONE", when Appearance_Tab => "APPEARANCE_TAB", when Displays_Tab => "DISPLAYS_TAB",
        when Input_Tab => "INPUT_TAB",
        when Date_Time_Tab => "DATE_TIME_TAB", when Power_Tab => "POWER_TAB",
        when Security_Tab => "SECURITY_TAB", when Snapshots_Tab => "SNAPSHOTS_TAB", when Light => "LIGHT",
        when Dark => "DARK", when Slate => "SLATE", when Ocean => "OCEAN", when Wallpaper_List => "WALLPAPER_LIST",
        when Fill => "FILL", when Fit => "FIT", when Center => "CENTER", when Apply => "APPLY",
        when Revert => "REVERT", when Make_Primary => "MAKE_PRIMARY", when Scale_Down => "SCALE_DOWN",
        when Scale_Up => "SCALE_UP", when Scale_Auto => "SCALE_AUTO",
        when Mode_Extend => "MODE_EXTEND", when Mode_Mirror => "MODE_MIRROR",
        when Subtab_Arrange => "SUBTAB_ARRANGE", when Subtab_Modes => "SUBTAB_MODES",
        when Select_Disp_1 => "SELECT_DISP_1", when Select_Disp_2 => "SELECT_DISP_2",
        when Forget_Scene => "FORGET_SCENE", when Disp_Retrain => "DISP_RETRAIN",
        when Disp_Toggle_Power => "DISP_TOGGLE_POWER",
        when Zone_List => "ZONE_LIST",
        when Location_Input => "LOCATION_INPUT", when Location_Set => "LOCATION_SET",
        when Auto_TZ_Off => "AUTO_TZ_OFF",
        when Auto_TZ_On => "AUTO_TZ_ON",
        when Locale_Prev => "LOCALE_PREV", when Locale_Next => "LOCALE_NEXT",
        when Keyboard_Prev => "KEYBOARD_PREV", when Keyboard_Next => "KEYBOARD_NEXT",
        when Mode_List => "MODE_LIST",
        when Keep_Mode => "KEEP_MODE",
        when Revert_Mode => "REVERT_MODE", when Pair_OS_Seal => "PAIR_OS_SEAL",
        when Init_Builder_Key => "INIT_BUILDER_KEY",
        when Toggle_Trust_Details => "TOGGLE_TRUST_DETAILS",
        when Profile_Efficiency => "PROFILE_EFFICIENCY",
        when Profile_Balanced => "PROFILE_BALANCED",
        when Profile_Performance => "PROFILE_PERFORMANCE",
        when Mouse_Sens_Down => "MOUSE_SENS_DOWN",
        when Mouse_Sens_Up => "MOUSE_SENS_UP",
        when Scroll_Standard => "SCROLL_STANDARD",
        when Scroll_Inverted => "SCROLL_INVERTED",
        when Touchpad_Sens_Down => "TOUCHPAD_SENS_DOWN",
        when Touchpad_Sens_Up => "TOUCHPAD_SENS_UP",
        when Two_Finger_Off => "TWO_FINGER_OFF",
        when Two_Finger_On => "TWO_FINGER_ON",
        when Key_Repeat_Off => "KEY_REPEAT_OFF",
        when Key_Repeat_On => "KEY_REPEAT_ON",
        when Repeat_Delay_Down => "REPEAT_DELAY_DOWN",
        when Repeat_Delay_Up => "REPEAT_DELAY_UP",
        when Repeat_Rate_Down => "REPEAT_RATE_DOWN",
        when Repeat_Rate_Up => "REPEAT_RATE_UP",
        when Snap_List => "SNAP_LIST",
        when Snap_Keep => "SNAP_KEEP", when Snap_Revert_Try => "SNAP_REVERT_TRY",
        when Snap_Record => "SNAP_RECORD", when Snap_Rollback => "SNAP_ROLLBACK",
        when Snap_Try => "SNAP_TRY", when Snap_Switch => "SNAP_SWITCH",
        when Snap_Star => "SNAP_STAR", when Snap_Export => "SNAP_EXPORT", when Snap_GC => "SNAP_GC");
   function Part_Name (Item : Part) return String is
     (case Item is
        when Sidebar_Part => "SIDEBAR", when Sidebar_Title_Part => "SIDEBAR_TITLE",
        when Page_Part => "PAGE", when Page_Header_Part => "PAGE_HEADER",
        when Section_1_Part => "SECTION_1", when Section_2_Part => "SECTION_2",
        when Section_3_Part => "SECTION_3", when Footer_Part => "FOOTER",
        when Preview_Part => "PREVIEW", when Diagram_Part => "DIAGRAM",
        when Snap_Detail_Part => "SNAP_DETAIL", when Trust_Chain_Part => "TRUST_CHAIN");

   procedure Publish_Layout (View : State; Window_Bounds : Rect) is
      T : Layout_Tree;
      procedure Line (Name : String; Box : Rect) is
      begin
         Put ("Settings layout " & Name & " " & Img (Box.x) & " " & Img (Box.y) & " " & Img (Box.w) & " " &
              Img (Box.h));
      end Line;
      procedure Named (Item : B.Widget_Id; Box : Rect) is
      begin
         if Control_Of (Item) /= None then
            Line (Control_Name (Control_Of (Item)), Box);
         else
            for P in Part loop
               if Id (P) = Item then
                  Line (Part_Name (P), Box);
               end if;
            end loop;
         end if;
      end Named;
      procedure Each is new B.Visit_Named (Named);
   begin
      Lay_Out (View, Window_Bounds, T);
      Each (T);
      if View.Current_Page = Appearance then
         Line ("PREVIEW_WINDOW", Miniature_Window (B.Bounds (T, Id (Preview_Part))));
      end if;
   end Publish_Layout;

   procedure Open (View : out State; Current : A.Preferences; Layout : L.Layout;
                   Primary : L.Named_Display_ID; Auto_Scale : Boolean;
                   Zone : Time_Zones.Time_Zone) is
      --  The mode list lives on (Set_Monitor replaces and frees it).
      Kept : constant Monitor_Info := View.Monitor_View;
   begin
      View := (Monitor_View => Kept, Pending => Current, Applied => Current,
               Pending_Layout => Layout, Applied_Layout => Layout,
               Pending_Primary => Primary, Applied_Primary => Primary,
               Pending_Auto => Auto_Scale, Applied_Auto => Auto_Scale,
               Pending_Zone => Zone, Applied_Zone => Zone,
               Zone_Top => Scrolled_To (TZ.Time_Zone'First, Zone, Zone_Rows),
               Selected => (if Layout.Count > 0 then 1 else 0), others => <>);
      if Chosen_Wallpaper (View) > 0 then
         View.Wallpaper_Top :=
           Wallpaper_Scrolled_To (1, Chosen_Wallpaper (View), Wallpaper_Cols (View), Wallpaper_Visible_Rows (View));
      end if;
   end Open;

   function Line_Of (Text : String; Available : Boolean := False) return Monitor_Line is
      Result : Monitor_Line;
      Count : constant Natural := Natural'Min (Text'Length, Monitor_Text_Length);
   begin
      Result.Text (1 .. Count) := Text (Text'First .. Text'First + Count - 1);
      Result.Length := Count;
      Result.Available := Available;
      return Result;
   end Line_Of;

   function Describe_Attached (Item : CuBit.Output_Discovery.Description; Name : String) return Attached_Monitor is
      package OD renames CuBit.Output_Discovery;
      Kind : constant String :=
        (case Item.Connector is
           when OD.Unknown_Connector => "Display", when OD.HDMI => "HDMI", when OD.DVI => "DVI",
           when OD.DisplayPort => "DisplayPort", when OD.Embedded_DisplayPort => "eDP");
   begin
      return (Connector => Line_Of (Kind),
              Name => Line_Of (Name),
              Size => (if Item.Width_MM /= 0 and then Item.Height_MM /= 0
                       then Line_Of (Img (Item.Width_MM) & " x " & Img (Item.Height_MM) & " mm")
                       else Line_Of ("")),
              --  An output without an EDID advertises the smallest extent.
              Best => (if Item.Advertised_Width > OD.Extent'First and then Item.Advertised_Height > OD.Extent'First
                       then Line_Of ("best " & Img (Item.Advertised_Width) & " x " & Img (Item.Advertised_Height))
                       else Line_Of ("")));
   end Describe_Attached;

   procedure Release is new Ada.Unchecked_Deallocation (Monitor_Modes, Monitor_Mode_List);
   procedure Free (Modes : in out Monitor_Mode_List) is
   begin
      Release (Modes);
   end Free;

   procedure Set_Monitor (View : in out State; Info : Monitor_Info) is
      Old : Monitor_Mode_List := View.Monitor_View.Modes;
   begin
      if Old /= Info.Modes then
         Free (Old);
      end if;
      View.Monitor_View := Info;
      View.Mode_Choice := (if Info.Saved_Auto then Auto_Row else Info.Saved_Row);
      if not Selectable (View, View.Mode_Choice) then
         View.Mode_Choice := Auto_Row;
      end if;
      View.Mode_Top := Mode_Scrolled_To (View, Auto_Row, View.Mode_Choice);
   end Set_Monitor;

   procedure Set_Input (View : in out State; Prefs : Input_Preferences; Sync_Pending : Boolean := True) is
   begin
      View.Applied_Input := Prefs;
      if Sync_Pending then
         View.Pending_Input := Prefs;
      end if;
   end Set_Input;

   procedure Set_Power (View : in out State; Info : Power_Info; Sync_Pending : Boolean := False) is
   begin
      View.Power_View := Info;
      if Info.Available then
         View.Applied_Profile := Info.Active_Profile;
         if Sync_Pending then
            View.Pending_Profile := Info.Active_Profile;
         end if;
      end if;
   end Set_Power;

   procedure Select_Page (View : in out State; Target : Page) is
   begin
      View.Current_Page := Target;
      View.Focused :=
        (case Target is
           when Appearance => Appearance_Tab,
           when Displays   => Displays_Tab,
           when Input      => Input_Tab,
           when Date_Time  => Date_Time_Tab,
           when Power      => Power_Tab,
           when Security   => Security_Tab,
           when Snapshots  => Snapshots_Tab);
      View.Hovered := None;
      View.Pressed := None;
      View.Scroll_Drag_List := None;
      View.Scroll_Hover_List := None;
      View.Scroll_Hover_Part := Scrollbar_None;
      View.Gallery_Hover_Item := 0;
      View.Scroll_Pressed_List := None;
      View.Scroll_Pressed_Part := Scrollbar_None;
      View.Gallery_Hover_Item := 0;
   end Select_Page;

   function Visible (View : State; Item : Control) return Boolean is
     (Item in Tab_Control or else
       (Item in Apply .. Revert
        and then View.Current_Page not in Security | Snapshots
        and then not (View.Current_Page = Displays and then View.Displays_Sub = Monitor_Subtab
                      and then View.Trial_Open)) or else
       (View.Current_Page = Security
         and then Item in Pair_OS_Seal | Init_Builder_Key | Toggle_Trust_Details) or else
       (View.Current_Page = Snapshots and then
          (Item = Snap_List
           or else Item in Snap_Record .. Snap_GC
           or else (View.Snap_Try_Active and then Item in Snap_Keep .. Snap_Revert_Try))) or else
       (View.Current_Page = Date_Time
        and then Item in Zone_List | Location_Input | Location_Set
                       | Auto_TZ_Off | Auto_TZ_On
                       | Locale_Prev | Locale_Next | Keyboard_Prev | Keyboard_Next) or else
       (View.Current_Page = Displays and then
          (Item in Subtab_Arrange .. Subtab_Modes
           or else (View.Displays_Sub = Arrange_Tab and then
                      (Item in Make_Primary .. Scale_Auto
                       or else (View.Has_Secondary_Monitor and then Item in Mode_Extend .. Mode_Mirror)
                       or else (View.Scene_Saved and then Item = Forget_Scene)))
           or else (View.Displays_Sub = Monitor_Subtab and then
                      ((if View.Trial_Open then Item in Keep_Mode .. Revert_Mode else Item = Mode_List)
                       or else ((View.Has_Secondary_Monitor or else View.Applied_Layout.Count > 1)
                                and then Item in Select_Disp_1 .. Select_Disp_2)
                       or else (View.Monitor_Target = 2 and then View.Has_Secondary_Monitor
                                and then Item in Disp_Retrain .. Disp_Toggle_Power))))) or else
       (View.Current_Page = Input and then Item in Mouse_Sens_Down .. Repeat_Rate_Up) or else
       (View.Current_Page = Power and then Item in Profile_Efficiency .. Profile_Performance) or else
       (View.Current_Page = Appearance and then Item in Light .. Revert));

   procedure Render (View : State; C : Canvas; Window_Bounds : Rect) is
      Colors : constant Theme := Current_Theme;
      Preview_Colors : constant Theme := Palette (View.Pending.Scheme);
      Is_Dark : constant Boolean := (Interfaces.Unsigned_32 (Colors.panel) / 65536) mod 256 < 128;
      Section_Bg : constant Color := (if Is_Dark then 16#28303B# else 16#FAFBFD#);
      Section_Edge : constant Color := (if Is_Dark then 16#3A4656# else 16#C2CCD8#);
      Section_Hi : constant Color := (if Is_Dark then 16#343F4E# else 16#FFFFFF#);
      Seam_Col : constant Color := (if Is_Dark then 16#3D495A# else 16#B5C0CE#);
      T : Layout_Tree;
      Sidebar, S1, S2, S3, Page_Hdr, Footer : Rect;
      function Point_In (X, Y : Natural; R : Rect) return Boolean is
        (R.w > 0 and then R.h > 0
         and then X >= R.x and then X < R.x + R.w
         and then Y >= R.y and then Y < R.y + R.h);
      procedure Draw_Section_Card (R : Rect) is
      begin
         if R.w < 6 or else R.h < 6 then
            return;
         end if;
         Fill_Rect (C, R, Section_Bg);
         Stroke_Rect (C, R, Section_Edge, Section_Edge);
         Fill_Rect (C, (R.x + 1, R.y + 1, R.w - 2, 1), Section_Hi);
      end Draw_Section_Card;
      function Selected (Item : Control) return Boolean is
        (case Item is
         when Appearance_Tab => View.Current_Page = Appearance,
         when Displays_Tab => View.Current_Page = Displays,
         when Input_Tab => View.Current_Page = Input,
         when Date_Time_Tab => View.Current_Page = Date_Time,
         when Power_Tab => View.Current_Page = Power,
         when Security_Tab => View.Current_Page = Security,
         when Snapshots_Tab => View.Current_Page = Snapshots,
         when Profile_Efficiency => View.Pending_Profile = Efficiency,
         when Profile_Balanced => View.Pending_Profile = Balanced,
         when Profile_Performance => View.Pending_Profile = Performance,
         when Scroll_Standard => not View.Pending_Input.Invert_Scroll,
         when Scroll_Inverted => View.Pending_Input.Invert_Scroll,
         when Two_Finger_Off => not View.Pending_Input.Two_Finger_Scroll,
         when Two_Finger_On => View.Pending_Input.Two_Finger_Scroll,
         when Key_Repeat_Off => not View.Pending_Input.Key_Repeat_Enabled,
         when Key_Repeat_On => View.Pending_Input.Key_Repeat_Enabled,
         when Auto_TZ_Off => not View.Pending_Auto_TZ,
         when Auto_TZ_On => View.Pending_Auto_TZ,
         when Light => View.Pending.Scheme = A.Alloy_Light,
         when Dark => View.Pending.Scheme = A.Alloy_Dark,
         when Slate => View.Pending.Kind = A.Solid and then View.Pending.Color = A.Slate,
         when Ocean => View.Pending.Kind = A.Solid and then View.Pending.Color = A.Ocean,
         when Fill => View.Pending.Position = A.Fill,
         when Fit => View.Pending.Position = A.Fit,
         when Center => View.Pending.Position = A.Center,
         when Scale_Auto => View.Pending_Auto,
         when Mode_Extend => not View.Pending_Mirror,
         when Mode_Mirror => View.Pending_Mirror,
         when Subtab_Arrange => View.Displays_Sub = Arrange_Tab,
         when Subtab_Modes => View.Displays_Sub = Monitor_Subtab,
         when Select_Disp_1 => View.Monitor_Target = 1,
         when Select_Disp_2 => View.Monitor_Target = 2,
         when others => False);
      procedure Focus_Ring (R : Rect; Inset : Natural) is
      begin
         if R.w > 2 * Inset and then R.h > 2 * Inset then
            Stroke_Rect (C, (R.x + Inset, R.y + Inset, R.w - 2 * Inset, R.h - 2 * Inset),
                         Colors.shadow, Colors.shadow);
         end if;
      end Focus_Ring;
      procedure Text (X, Y : Natural; Value : String; Style : B.Text_Style; Item : B.Widget_Id) is
         In_Section : constant Boolean :=
           Point_In (X, Y, S1) or else Point_In (X, Y, S2) or else Point_In (X, Y, S3);
         Back : constant Color :=
           (if Item = Id (Sidebar_Title_Part) then Colors.panel
            elsif In_Section then Section_Bg
            else Colors.face);
         Ink : constant Color :=
           (if Style = B.Muted_Text then Colors.muted
            elsif Style = B.Heading_Text and then not In_Section and then Item /= Id (Sidebar_Title_Part) then Colors.text
            elsif Style = B.Heading_Text and then In_Section then Colors.accent
            else Colors.text);
      begin
         Draw_UI_Text (C, X, Y, Value, Ink, Back);
      end Text;
      procedure Button (R : Rect; Caption : String; Item_Id : B.Widget_Id) is
         Item : constant Control := Control_Of (Item_Id);
      begin
         if Item in Tab_Control then
            Draw_Tab (C, R, Colors, Selected (Item), Item = View.Hovered,
                      Item = View.Pressed and then Item = View.Hovered, Caption, Orientation => Vertical);
            if Item = View.Focused and then R.w > 10 and then R.h > 6 then
               if Selected (Item) then
                  --  Reinforce the left accent rail cleanly without cutting across the open right seam.
                  Fill_Rect (C, (R.x + 3, R.y + 3, 1, R.h - 6), Colors.accent);
               else
                  Stroke_Rect (C, (R.x + 4, R.y + 2, R.w - 7, R.h - 4), Colors.shadow, Colors.shadow);
               end if;
            end if;
         else
            Draw_Button (C, R, Colors,
              (if Item = View.Pressed and Item = View.Hovered then Button_Pressed
               elsif Selected (Item) then Button_Active
               elsif Item = View.Hovered then Button_Hot else Button_Normal), Caption);
            if Item = View.Focused then
               Focus_Ring (R, Button_Focus_Inset);
            end if;
         end if;
      end Button;
      procedure Draw_Labels_And_Buttons is new B.Draw (Text, Button);

      function One_Line (Line : Natural) return Positive is
         pragma Unreferenced (Line);
      begin
         return Row_Height;
      end One_Line;
      --  Lists whose rows can all be chosen.
      function Never_Muted (Line : Natural) return Boolean is
         pragma Unreferenced (Line);
      begin
         return False;
      end Never_Muted;
      --  Machined vertical scrollbar painted purely with the Render generic's
      --  output-safe primitives (works identically on software & Vulkan outputs).
      procedure Draw_List_Scrollbar (Item : Control; S : List_Scroll_Info) is
         Track_Bg : constant Color := (if Is_Dark then 16#1B212A# else 16#DFE5EC#);
         Btn_Top  : constant Color := (if Is_Dark then 16#313B48# else 16#F3F6FA#);
         Btn_Bot  : constant Color := (if Is_Dark then 16#262F3A# else 16#E0E6EE#);
         Btn_Hot  : constant Color := (if Is_Dark then 16#3B4858# else 16#FAFBFD#);
         Btn_Prs  : constant Color := (if Is_Dark then 16#202833# else 16#CFD8E3#);
         Can_Up   : constant Boolean := S.Current > 0;
         Can_Down : constant Boolean := S.Current < S.Layout.maximumValue;
         Bar_Hot  : constant Boolean := View.Scroll_Hover_List = Item;
         Bar_Act  : constant Boolean :=
           View.Scroll_Drag_List = Item or else View.Scroll_Pressed_List = Item;

         procedure Draw_Arrow_Cap (Box : Rect; Up : Boolean; Enabled, Hot, Pressed : Boolean) is
            CX  : constant Natural := Box.x + Box.w / 2;
            CY  : constant Natural := Box.y + Box.h / 2 + (if Pressed then 1 else 0);
            Ink : constant Color := (if Enabled then Colors.text else Colors.muted);
            Rim : constant Color := (if Hot or else Pressed then Colors.accent else Section_Edge);
         begin
            if Box.w < 7 or else Box.h < 7 then
               return;
            end if;
            if Pressed then
               Fill_Rect (C, Box, Btn_Prs);
            elsif Hot then
               Fill_Vertical_Gradient (C, Box, Btn_Hot, Btn_Top);
            else
               Fill_Vertical_Gradient (C, Box, Btn_Top, Btn_Bot);
            end if;
            Stroke_Rect (C, Box, Rim, Rim);
            if not Pressed and then Box.w > 2 and then Box.h > 2 then
               Fill_Rect (C, (Box.x + 1, Box.y + 1, Box.w - 2, 1), Section_Hi);
            end if;
            --  Crisp 7x4 centered directional arrow (exact odd-width symmetry).
            if Up then
               Fill_Rect (C, (CX, CY - 2, 1, 1), Ink);
               Fill_Rect (C, (CX - 1, CY - 1, 3, 1), Ink);
               Fill_Rect (C, (CX - 2, CY, 5, 1), Ink);
               Fill_Rect (C, (CX - 3, CY + 1, 7, 1), Ink);
            else
               Fill_Rect (C, (CX - 3, CY - 1, 7, 1), Ink);
               Fill_Rect (C, (CX - 2, CY, 5, 1), Ink);
               Fill_Rect (C, (CX - 1, CY + 1, 3, 1), Ink);
               Fill_Rect (C, (CX, CY + 2, 1, 1), Ink);
            end if;
         end Draw_Arrow_Cap;
      begin
         if not S.Scrolls or else Is_Empty (S.Bar_Rect) then
            return;
         end if;
         Fill_Rect (C, S.Bar_Rect, Track_Bg);
         Fill_Rect (C, (S.Bar_Rect.x, S.Bar_Rect.y, 1, S.Bar_Rect.h), Section_Edge);
         Draw_Arrow_Cap
           (S.Layout.decrementButton, Up => True, Enabled => Can_Up,
            Hot => Bar_Hot and then View.Scroll_Hover_Part = Scrollbar_Decrement,
            Pressed => Can_Up and then Bar_Act and then View.Scroll_Pressed_Part = Scrollbar_Decrement);
         Draw_Arrow_Cap
           (S.Layout.incrementButton, Up => False, Enabled => Can_Down,
            Hot => Bar_Hot and then View.Scroll_Hover_Part = Scrollbar_Increment,
            Pressed => Can_Down and then Bar_Act and then View.Scroll_Pressed_Part = Scrollbar_Increment);
         if not Is_Empty (S.Layout.thumb) then
            declare
               T_Hot : constant Boolean :=
                 Bar_Hot and then View.Scroll_Hover_Part = Scrollbar_Thumb;
               T_Act : constant Boolean :=
                 View.Scroll_Drag_List = Item
                 or else (Bar_Act and then View.Scroll_Pressed_Part = Scrollbar_Thumb);
               T : constant Rect :=
                 (if S.Layout.thumb.w > 4
                  then (S.Layout.thumb.x + 2, S.Layout.thumb.y, S.Layout.thumb.w - 4, S.Layout.thumb.h)
                  else S.Layout.thumb);
               T_Top : constant Color := (if T_Act then Btn_Prs elsif T_Hot then Btn_Hot else Btn_Top);
               T_Bot : constant Color := (if T_Act then Btn_Bot elsif T_Hot then Btn_Top else Btn_Bot);
               T_Rim : constant Color := (if T_Hot or else T_Act then Colors.accent else Section_Edge);
            begin
               Fill_Vertical_Gradient (C, T, T_Top, T_Bot);
               Stroke_Rect (C, T, T_Rim, T_Rim);
               if T.w > 2 and then T.h > 2 then
                  Fill_Rect (C, (T.x + 1, T.y + 1, T.w - 2, 1), Section_Hi);
               end if;
               if T.w >= 7 and then T.h >= 18 then
                  declare
                     GY : constant Natural := T.y + T.h / 2 - 3;
                     GW : constant Natural := T.w - 4;
                  begin
                     Fill_Rect (C, (T.x + 2, GY, GW, 1), Colors.muted);
                     Fill_Rect (C, (T.x + 2, GY + 3, GW, 1), Colors.muted);
                     Fill_Rect (C, (T.x + 2, GY + 6, GW, 1), Colors.muted);
                  end;
               end if;
            end;
         end if;
      end Draw_List_Scrollbar;

      --  A scrollable list field showing up to Rows rows, as many as fit whole;
      --  Paint_Row draws one row's text, and an integrated vertical scrollbar
      --  appears automatically whenever total rows exceed the viewport.
      generic
         Item : Control;
         Rows : Natural;
         with function Chosen (Line : Natural) return Boolean;
         with function Muted (Line : Natural) return Boolean;
         with function Height_Of (Line : Natural) return Positive;
         with procedure Paint_Row (Line : Natural; Row : Rect; Ink, Back : Color);
      procedure List_Field;
      procedure List_Field is
         List      : constant Rect := B.Bounds (T, Id (Item));
         Scroll    : constant List_Scroll_Info := Scroll_Info (View, Item, List);
         Content_W : constant Natural :=
           (if Scroll.Scrolls and then List.w > Scrollbar_Width + 2
            then List.w - Scrollbar_Width - 1 else List.w);
         Content   : constant Rect := (List.x, List.y, Content_W, List.h);
         Clip      : constant Canvas := With_Clip (C, Content);
         Y         : Natural := First_Row_Y (Item, List);
      begin
         Fill_Rect (C, List, Colors.field);
         for Line in 0 .. Rows - 1 loop
            exit when Line > 0 and then Y + Height_Of (Line) > List.y + List.h;
            declare
               Row : constant Rect := (List.x, Y, Content_W, Height_Of (Line));
               Is_Chosen : constant Boolean := Chosen (Line);
               Back : constant Color := (if Is_Chosen then Colors.selection else Colors.field);
               Ink : constant Color :=
                 (if Is_Chosen then Colors.selectionText elsif Muted (Line) then Colors.muted else Colors.text);
            begin
               if Is_Chosen then Fill_Rect (Clip, Row, Back); end if;
               Paint_Row (Line, Row, Ink, Back);
               Y := Y + Row.h;
            end;
         end loop;
         Draw_List_Scrollbar (Item, Scroll);
         Stroke_Rect (C, List, Colors.shadow, Colors.highlight);
         if View.Focused = Item then
            Focus_Ring (Content, List_Focus_Inset);
         end if;
      end List_Field;
   begin
      Lay_Out (View, Window_Bounds, T);
      Sidebar := B.Bounds (T, Id (Sidebar_Part));
      S1 := B.Bounds (T, Id (Section_1_Part));
      S2 := B.Bounds (T, Id (Section_2_Part));
      S3 := B.Bounds (T, Id (Section_3_Part));
      Page_Hdr := B.Bounds (T, Id (Page_Header_Part));
      Footer := B.Bounds (T, Id (Footer_Part));

      --  Page canvas + recessed sidebar rail + full-height vertical notebook seam
      Fill_Rect (C, Window_Bounds, Colors.face);
      Fill_Rect (C, (Window_Bounds.x, Window_Bounds.y, Sidebar.w, Window_Bounds.h), Colors.panel);
      if Sidebar.w > 0 then
         Fill_Rect (C, (Window_Bounds.x + Sidebar.w - 1, Window_Bounds.y, 1, Window_Bounds.h), Seam_Col);
      end if;

      --  Subtle header divider in the sidebar beneath "Settings"
      declare
         Title_R : constant Rect := B.Bounds (T, Id (Sidebar_Title_Part));
      begin
         if Title_R.h > 0 and then Sidebar.w > 12 then
            Fill_Rect (C, (Window_Bounds.x + M.Space_S, Title_R.y + Title_R.h + M.Space_XS,
                           Sidebar.w - M.Space_S - 6, 1), Section_Edge);
         end if;
      end;

      --  Page header precision rule + accent bar
      if Page_Hdr.w > 24 and then Page_Hdr.h > 2 then
         Fill_Rect (C, (Page_Hdr.x, Page_Hdr.y + Page_Hdr.h - 1, Page_Hdr.w, 1), Section_Edge);
         Fill_Rect (C, (Page_Hdr.x, Page_Hdr.y + Page_Hdr.h - 2, Natural'Min (32, Page_Hdr.w), 2), Colors.accent);
      end if;

      --  Machined section cards behind logical control groups
      Draw_Section_Card (S1);
      Draw_Section_Card (S2);
      Draw_Section_Card (S3);

      --  Clean footer divider rule separating actions from page content
      if Footer.w > 16 and then Footer.h > 2 then
         Fill_Rect (C, (Footer.x, Footer.y, Footer.w, 1), Section_Edge);
      end if;

      Draw_Labels_And_Buttons (T);
      case View.Current_Page is
         when Date_Time =>
            declare
               Inp  : constant Rect := B.Bounds (T, Id (Location_Input));
               List : constant Rect := B.Bounds (T, Id (Zone_List));
               Clip : constant Canvas := With_Clip (C, List);
               function Zone_Of (Line : Natural) return TZ.Time_Zone is
                 (TZ.Time_Zone'Val (TZ.Time_Zone'Pos (View.Zone_Top) + Line));
               function Chosen (Line : Natural) return Boolean is (Zone_Of (Line) = View.Pending_Zone);
               procedure Paint (Line : Natural; Row : Rect; Ink, Back : Color) is
               begin
                  Draw_UI_Text (Clip, Row.x + List_Inset, Text_Top (Row.y), TZ.Name (Zone_Of (Line)), Ink, Back);
               end Paint;
               procedure Zone_Field is new List_Field
                 (Zone_List,
                  TZ.Time_Zone'Pos (TZ.Time_Zone'Last) - TZ.Time_Zone'Pos (View.Zone_Top) + 1,
                  Chosen, Never_Muted, One_Line, Paint);
            begin
               --  Recessed 3D text field for ZIP code or city name
               if Inp.w > 8 and then Inp.h > 8 then
                  declare
                     IClip : constant Canvas := With_Clip (C, Inp);
                     Shown : constant String :=
                       (if View.Location_Query_Len > 0
                        then View.Location_Query (1 .. View.Location_Query_Len)
                             & (if View.Focused = Location_Input then "|" else "")
                        elsif View.Focused = Location_Input then "|"
                        else "e.g. 80202 or Seattle");
                     Ink : constant Color :=
                       (if View.Location_Query_Len > 0 or else View.Focused = Location_Input
                        then Colors.text else Colors.muted);
                  begin
                     Fill_Rect (C, Inp, Colors.field);
                     Stroke_Rect (C, Inp, Colors.shadow, Colors.highlight);
                     if View.Focused = Location_Input then
                        Stroke_Rect (C, (Inp.x + 1, Inp.y + 1, Inp.w - 2, Inp.h - 2),
                                     Colors.accent, Colors.accent);
                     end if;
                     Draw_UI_Text (IClip, Inp.x + List_Inset, Text_Top (Inp.y), Shown, Ink, Colors.field);
                  end;
               end if;
               Zone_Field;
            end;
         when Displays =>
            if View.Displays_Sub = Arrange_Tab then
               declare
                  Area : constant Rect := B.Bounds (T, Id (Diagram_Part));
                  Clipped : constant Canvas := With_Clip (C, Area);
               begin
                  --  Recessed machined arrangement stage
                  Fill_Rect (C, Area, (if Is_Dark then 16#141A22# else 16#D4DCE6#));
                  Stroke_Rect (C, Area, Section_Edge, Section_Hi);
                  for I in 1 .. View.Pending_Layout.Count loop
                     declare
                        R : constant Rect := Tile (View, Area, I);
                        Chosen : constant Boolean := I = View.Selected;
                     begin
                        Fill_Vertical_Gradient (Clipped, R, Colors.activeTitleTop, Colors.activeTitleBottom);
                        Stroke_Rect (Clipped, R, (if Chosen then Colors.highlight else Colors.face), Colors.shadow);
                        if View.Pending_Layout.Items (I).Display = View.Pending_Primary then
                           Fill_Rect (Clipped, (R.x + Primary_Bar_Inset, R.y + Primary_Bar_Inset,
                                                Natural'Max (R.w, 2 * Primary_Bar_Inset) - 2 * Primary_Bar_Inset,
                                                Primary_Bar_Height), Colors.highlight);
                        end if;
                        Draw_UI_Text (Clipped, R.x + M.Text_Inset, R.y + M.Space_M + Primary_Bar_Height,
                                      "Display " & Img (I), Colors.selectionText, Colors.activeTitleTop);
                     end;
                  end loop;
               end;
            else
               declare
                  List : constant Rect := B.Bounds (T, Id (Mode_List));
                  Spans : constant BD.Span_Array := Mode_Spans (View, List);
                  Status_Width : constant Natural := Spans (Column_Index (Status_Column)).Length;
                  Clip : constant Canvas := With_Clip (C, List);
                  function Height_Of (Line : Natural) return Positive is
                    (Mode_Line_Height (View, View.Mode_Top + Line, Status_Width));
                  function Row_Of (Line : Natural) return Mode_Row is (View.Mode_Top + Line);
                  function Chosen (Line : Natural) return Boolean is (Row_Of (Line) = View.Mode_Choice);
                  function Muted (Line : Natural) return Boolean is (not Selectable (View, Row_Of (Line)));
                  procedure Paint (Line : Natural; Row : Rect; Ink, Back : Color) is
                     Mode : constant Mode_Row := Row_Of (Line);
                  begin
                     if Mode = Auto_Row then
                        Draw_UI_Text (Clip, Row.x + List_Inset, Text_Top (Row.y), Auto_Text, Ink, Back);
                     else
                        for Column in Mode_Column range Size_Column .. Clock_Column loop
                           Draw_UI_Text (Clip, Spans (Column_Index (Column)).Offset, Text_Top (Row.y),
                                         Cell_Text (View, Mode, Column), Ink, Back);
                        end loop;
                        declare
                           Notes : constant String := Notes_Text (View, Mode);
                           Shown : Natural := 0;
                           procedure Status_Line (First, Last : Natural) is
                           begin
                              Draw_UI_Text (Clip, Spans (Column_Index (Status_Column)).Offset,
                                            Text_Top (Row.y) + Shown * M.Line_Height, Notes (First .. Last), Ink, Back);
                              Shown := Shown + 1;
                           end Status_Line;
                           procedure Status_Lines is new B.Wrap (Status_Line);
                        begin
                           Status_Lines (Notes, B.Body_Text, Status_Width);
                        end;
                     end if;
                  end Paint;
                  procedure Mode_Field is new List_Field
                    (Mode_List, Last_Row (View) - View.Mode_Top + 1, Chosen, Muted, Height_Of, Paint);
               begin
                  Mode_Field;
                  if List.w > 2 and then List.h > Row_Height then
                     Fill_Vertical_Gradient (Clip, (List.x + 1, List.y + 1, List.w - 2, Row_Height - 2),
                       (if Is_Dark then 16#2D3746# else 16#E5ECF4#),
                       (if Is_Dark then 16#212A36# else 16#D4DFEC#));
                     Fill_Rect (Clip, (List.x + 1, List.y + Row_Height - 1, List.w - 2, 1), Section_Edge);
                  end if;
                  for Column in Mode_Column loop
                     Draw_UI_Text (Clip, Spans (Column_Index (Column)).Offset, Text_Top (List.y),
                                   Column_Title (Column), Colors.text,
                                   (if Is_Dark then 16#27313F# else 16#DDE6F0#));
                  end loop;
               end;
            end if;
         when Appearance =>
            declare
               Preview    : constant Rect := B.Bounds (T, Id (Preview_Part));
               Chosen_Row : constant Wallpaper_Row := Chosen_Wallpaper (View);
               List       : constant Rect := B.Bounds (T, Id (Wallpaper_List));
               Scroll     : constant List_Scroll_Info := Scroll_Info (View, Wallpaper_List, List);
               Content_W  : constant Natural :=
                 (if Scroll.Scrolls and then List.w > Scrollbar_Width + 2
                  then List.w - Scrollbar_Width - 1 else List.w);
               Content    : constant Rect := (List.x, List.y, Content_W, List.h);
               Clip       : constant Canvas := With_Clip (C, Content);
               Cols       : constant Positive := Gallery_Cols (List.w);
               Card_Bg    : constant Color := (if Is_Dark then 16#222A35# else 16#F3F6FA#);
               Card_Hot   : constant Color := (if Is_Dark then 16#2C3644# else 16#FFFFFF#);
               package WC renames CuBit.UI.Window_Chrome;
               --  The active window chrome in miniature, the accent as app colour.
               Window : constant Rect := Miniature_Window (Preview);
               Chrome : constant WC.Palette := WC.Colors (View.Pending.Scheme);
               Inner  : constant Natural := Window.w - Natural'Min (Window.w, 2 * WC.Border_Width);
            begin
               Paint_Wallpaper (C, Preview, View.Pending);

               --  Recessed scrollable wallpaper preview gallery
               Fill_Rect (C, List, Colors.field);
               if Wallpaper_Rows = 0 then
                  Draw_UI_Text (Clip, List.x + List_Inset, Text_Top (List.y), No_Wallpapers,
                                Colors.muted, Colors.field);
               else
                  declare
                     First_Item : constant Positive :=
                       ((View.Wallpaper_Top - 1) / Cols) * Cols + 1;
                     Rel : Natural := 0;
                  begin
                     for Idx in First_Item .. Wallpaper_Rows loop
                        declare
                           Card : constant Rect := Gallery_Card_Rect (List, Cols, Scroll.Scrolls, Rel);
                        begin
                           exit when Rel >= Cols and then Card.y + Card.h > List.y + List.h;
                           declare
                              Is_Chosen : constant Boolean := Idx = Chosen_Row;
                              Is_Hot    : constant Boolean := Idx = View.Gallery_Hover_Item;
                              Thumb     : constant Rect :=
                                (Card.x + 2, Card.y + 2,
                                 (if Card.w > 4 then Card.w - 4 else 0),
                                 Gallery_Thumb_H);
                              Foot      : constant Rect :=
                                (Card.x + 1, Card.y + 2 + Gallery_Thumb_H,
                                 (if Card.w > 2 then Card.w - 2 else 0),
                                 (if Card.h > Gallery_Thumb_H + 3 then Card.h - Gallery_Thumb_H - 3 else 0));
                              Rim       : constant Color :=
                                (if Is_Chosen then Colors.accent
                                 elsif Is_Hot then Colors.highlight
                                 else Section_Edge);
                              Foot_Bg   : constant Color :=
                                (if Is_Chosen then Colors.selection
                                 elsif Is_Hot then Card_Hot
                                 else Card_Bg);
                              Foot_Ink  : constant Color :=
                                (if Is_Chosen then Colors.selectionText else Colors.text);
                              Tile_Pref : constant A.Preferences :=
                                (Scheme   => View.Pending.Scheme,
                                 Kind     => A.Image,
                                 Color    => View.Pending.Color,
                                 Image    => WC_Catalog.Name (Idx),
                                 Position => A.Fill,
                                 others   => <>);
                              Lbl       : constant String := Wallpaper_Label (Idx);
                              Lbl_W     : constant Natural := UI_Text_Width (Lbl);
                              Lbl_X     : constant Natural :=
                                Foot.x + (if Foot.w > Lbl_W + 8 then (Foot.w - Lbl_W) / 2 else 4);
                              Lbl_Y     : constant Natural :=
                                Foot.y + (if Foot.h > UI_Text_Height then (Foot.h - UI_Text_Height) / 2 else 0);
                           begin
                              --  Elevated machined thumbnail card
                              Fill_Rect (Clip, Card, (if Is_Hot then Card_Hot else Card_Bg));
                              if Thumb.w > 0 and then Thumb.h > 0 then
                                 Paint_Wallpaper (Clip, Thumb, Tile_Pref);
                                 Stroke_Rect (Clip, Thumb, Section_Edge, Section_Edge);
                              end if;
                              if Foot.w > 0 and then Foot.h > 0 then
                                 Fill_Rect (Clip, Foot, Foot_Bg);
                                 Draw_UI_Text (With_Clip (Clip, Foot), Lbl_X, Lbl_Y, Lbl, Foot_Ink, Foot_Bg);
                              end if;
                              Stroke_Rect (Clip, Card, Rim, Rim);
                              if Is_Chosen and then Card.w > 4 and then Card.h > 4 then
                                 --  Crisp 2px precision accent border on active wallpaper card.
                                 Stroke_Rect (Clip, (Card.x + 1, Card.y + 1, Card.w - 2, Card.h - 2),
                                              Colors.accent, Colors.accent);
                              end if;
                           end;
                        end;
                        Rel := Rel + 1;
                     end loop;
                  end;
               end if;
               Draw_List_Scrollbar (Wallpaper_List, Scroll);
               Stroke_Rect (C, List, Colors.shadow, Colors.highlight);
               if View.Focused = Wallpaper_List then
                  Focus_Ring (Content, List_Focus_Inset);
               end if;

               Stroke_Rect (C, Preview, Colors.shadow, Colors.highlight);
               Fill_Rect (C, Window, Preview_Colors.face);
               Stroke_Rect (C, Window, Chrome.Active_Border, Chrome.Active_Border);
               Fill_Rect (C, (Window.x + WC.Border_Width, Window.y + WC.Border_Width, Inner, WC.Stripe_Height),
                 Preview_Colors.accent);
               Fill_Rect (C, (Window.x + WC.Border_Width, Window.y + WC.Bar_Top, Inner, WC.Bar_Height),
                 Preview_Colors.titleBar);
               Fill_Rect (C, (Window.x + WC.Border_Width, Window.y + WC.Bar_Top + WC.Bar_Height, Inner,
                 WC.Rule_Height), Chrome.Rule);
               Fill_Rect (C, (Window.x + WC.Tile_Left, Window.y + WC.Bar_Top + (WC.Bar_Height - WC.Tile_Size) / 2,
                 WC.Tile_Size, WC.Tile_Size), Preview_Colors.accent);
               Draw_UI_Text (C, Window.x + WC.Title_Left,
                 Window.y + WC.Bar_Top + (WC.Bar_Height - Natural'Min (WC.Bar_Height, UI_Text_Height)) / 2,
                 "Alloy", Chrome.Active_Title, Preview_Colors.titleBar);
               Draw_Button (C, (Window.x + M.Space_XL, Window.y + WC.Client_Top + M.Space_M,
                                Window.w - Natural'Min (Window.w, 2 * M.Space_XL), M.Control_Height),
                 Preview_Colors, Button_Normal, "Preview");
            end;
         when Input | Power =>
            null;
         when Security =>
            declare
               Chain_Box  : constant Rect := B.Bounds (T, Id (Trust_Chain_Part));
               Chain_Clip : constant Canvas := With_Clip (C, Chain_Box);
            begin
               if View.Trust_Chain.Count > 0 and then Chain_Box.w >= 40 then
                  CuBit.UI.Trust_Chain_View.Draw_Chain
                    (C            => Chain_Clip,
                     X            => Chain_Box.x,
                     Origin_Y     => Integer (Chain_Box.y),
                     Width        => Chain_Box.w,
                     Colors       => Colors,
                     Model        => View.Trust_Chain,
                     Show_Details => View.Show_Trust_Details);
               else
                  Draw_UI_Text_Transparent
                    (Chain_Clip, Chain_Box.x + 6, Chain_Box.y + 8,
                     "System trust chain unavailable.", Colors.muted);
               end if;
            end;
         when Snapshots =>
            declare
               List : constant Rect := B.Bounds (T, Id (Snap_List));
               Clip : constant Canvas := With_Clip (C, List);
               Detail : constant Rect := B.Bounds (T, Id (Snap_Detail_Part));
               Detail_Clip : constant Canvas := With_Clip (C, Detail);
               function Row_Of (Line : Natural) return Natural is (View.Snap_Top + Line);
               function Chosen (Line : Natural) return Boolean is (Row_Of (Line) = View.Snap_Selected);
               procedure Paint_Snap (Line : Natural; Row : Rect; Ink, Back : Color) is
                  R : Snap_Row renames View.Snap_Rows (Row_Of (Line));
               begin
                  Draw_UI_Text (Clip, Row.x + List_Inset, Text_Top (Row.y),
                                R.Text (1 .. R.Length), Ink, Back);
               end Paint_Snap;
               procedure Snap_Field is new List_Field
                 (Snap_List,
                  (if View.Snap_Count = 0 then 0 else View.Snap_Count - View.Snap_Top + 1),
                  Chosen, Never_Muted, One_Line, Paint_Snap);
               Y : Natural := Detail.y + M.Space_S;
            begin
               Snap_Field;
               if View.Snap_Count = 0 then
                  Draw_UI_Text (Clip, List.x + List_Inset, Text_Top (List.y),
                                (if View.Snap_Available then No_Snapshots
                                 else "snapshots.svc unavailable"),
                                Colors.muted, Colors.field);
               end if;
               --  Sunken 3D beveled Diff / Declarative CCL detail field.
               Fill_Rect (C, Detail, Colors.field);
               if View.Snap_Detail_Used = 0 then
                  Draw_UI_Text (Detail_Clip, Detail.x + List_Inset, Y,
                                "Select a snapshot to inspect its diff, or click Export CCL.",
                                Colors.muted, Colors.field);
               else
                  for I in 1 .. View.Snap_Detail_Used loop
                     exit when Y + M.Line_Height > Detail.y + Detail.h;
                     declare
                        Line : Snap_Detail_Line renames View.Snap_Detail (I);
                     begin
                        Draw_UI_Text (Detail_Clip, Detail.x + List_Inset, Y,
                                      Line.Text (1 .. Line.Length), Colors.text, Colors.field);
                     end;
                     Y := Y + M.Line_Height;
                  end loop;
               end if;
               Stroke_Rect (C, Detail, Colors.shadow, Colors.highlight);
            end;
      end case;
   end Render;

   procedure Draw_Canvas (View : State; C : Canvas; Window_Bounds : Rect) is
      use type System.Address;
      package CG renames Client_Canvas_Geometry;

      procedure Paint_Canvas_Wallpaper
        (Canv : Canvas; Bounds : Rect; Style : CuBit.Appearance.Preferences)
      is
         P : constant Rect := Clamp_Rect (Canv, Bounds);
         Num : constant CG.Component := Canv.densityNumerator;
         Den : constant CG.Component := Canv.densityDenominator;
         BX0, BY0, BX1, BY1, PX0, PY0, PX1, PY1 : Natural;
         Shown : Desktop_Backdrop_Style.Backdrop;
      begin
         if Canv.addr = System.Null_Address or else Canv.pitch = 0
           or else Is_Empty (P) or else Bounds.w = 0 or else Bounds.h = 0
         then
            return;
         end if;
         if Canv.originX > CG.Logical_Edge'Last - (Bounds.x + Bounds.w)
           or else Canv.originY > CG.Logical_Edge'Last - (Bounds.y + Bounds.h)
         then
            return;
         end if;
         BX0 := CG.Relative (Canv.originX, Bounds.x, Num, Den);
         BY0 := CG.Relative (Canv.originY, Bounds.y, Num, Den);
         BX1 := CG.Relative (Canv.originX, Bounds.x + Bounds.w, Num, Den);
         BY1 := CG.Relative (Canv.originY, Bounds.y + Bounds.h, Num, Den);
         PX0 := CG.Relative (Canv.originX, P.x, Num, Den);
         PY0 := CG.Relative (Canv.originY, P.y, Num, Den);
         PX1 := CG.Relative (Canv.originX, P.x + P.w, Num, Den);
         PY1 := CG.Relative (Canv.originY, P.y + P.h, Num, Den);
         if BX1 <= BX0 or else BY1 <= BY0 or else PX1 <= PX0 or else PY1 <= PY0
           or else PX0 < BX0 or else PY0 < BY0
         then
            return;
         end if;
         Resolve_Backdrop (Style, Shown);
         Desktop_Wallpaper.Paint
           (Canv.addr + Storage_Offset (BY0 * Canv.pitch + BX0 * 4),
            BX1 - BX0, BY1 - BY0, Canv.pitch,
            PX0 - BX0, PY0 - BY0, PX1 - PX0, PY1 - PY0, Shown);
      end Paint_Canvas_Wallpaper;

      procedure Render_To_Canvas is new Render
        (Fill_Rect              => CuBit.UI.Fill_Rect,
         Stroke_Rect            => CuBit.UI.Stroke_Rect,
         Fill_Vertical_Gradient => CuBit.UI.Fill_Vertical_Gradient,
         Draw_UI_Text           => CuBit.UI.Draw_UI_Text,
         Draw_Button            => CuBit.UI.Draw_Button,
         Draw_Tab               => CuBit.UI.Draw_Tab,
         Paint_Wallpaper        => Paint_Canvas_Wallpaper);
   begin
      Render_To_Canvas (View, C, Window_Bounds);
   end Draw_Canvas;


   procedure Activate (View : in out State; Item : Control; Apply_Requested : out Boolean) is
   begin
      Apply_Requested := False;
      case Item is
         when Appearance_Tab => View.Current_Page := Appearance;
         when Displays_Tab => View.Current_Page := Displays;
         when Input_Tab => View.Current_Page := Input;
         when Date_Time_Tab => View.Current_Page := Date_Time;
         when Power_Tab => View.Current_Page := Power;
         when Security_Tab => View.Current_Page := Security;
         when Snapshots_Tab =>
            View.Current_Page := Snapshots;
            View.Pending_Snap_Action := Snap_Action_Refresh;
            Apply_Requested := True;
         when Pair_OS_Seal =>
            View.Pending_Security_Action := Sec_Pair_OS_Seal;
            Apply_Requested := True;
         when Init_Builder_Key =>
            View.Pending_Security_Action := Sec_Init_Builder_Key;
            Apply_Requested := True;
         when Toggle_Trust_Details =>
            View.Show_Trust_Details := not View.Show_Trust_Details;
         when Mouse_Sens_Down =>
            if View.Pending_Input.Mouse_Sensitivity >= Sensitivity_Min + Sensitivity_Step then
               View.Pending_Input.Mouse_Sensitivity := View.Pending_Input.Mouse_Sensitivity - Sensitivity_Step;
            else
               View.Pending_Input.Mouse_Sensitivity := Sensitivity_Min;
            end if;
            View.Input_Status := Unchanged;
         when Mouse_Sens_Up =>
            if View.Pending_Input.Mouse_Sensitivity <= Sensitivity_Max - Sensitivity_Step then
               View.Pending_Input.Mouse_Sensitivity := View.Pending_Input.Mouse_Sensitivity + Sensitivity_Step;
            else
               View.Pending_Input.Mouse_Sensitivity := Sensitivity_Max;
            end if;
            View.Input_Status := Unchanged;
         when Scroll_Standard =>
            View.Pending_Input.Invert_Scroll := False;
            View.Input_Status := Unchanged;
         when Scroll_Inverted =>
            View.Pending_Input.Invert_Scroll := True;
            View.Input_Status := Unchanged;
         when Touchpad_Sens_Down =>
            if View.Pending_Input.Touchpad_Sensitivity >= Sensitivity_Min + Sensitivity_Step then
               View.Pending_Input.Touchpad_Sensitivity := View.Pending_Input.Touchpad_Sensitivity - Sensitivity_Step;
            else
               View.Pending_Input.Touchpad_Sensitivity := Sensitivity_Min;
            end if;
            View.Input_Status := Unchanged;
         when Touchpad_Sens_Up =>
            if View.Pending_Input.Touchpad_Sensitivity <= Sensitivity_Max - Sensitivity_Step then
               View.Pending_Input.Touchpad_Sensitivity := View.Pending_Input.Touchpad_Sensitivity + Sensitivity_Step;
            else
               View.Pending_Input.Touchpad_Sensitivity := Sensitivity_Max;
            end if;
            View.Input_Status := Unchanged;
         when Two_Finger_Off =>
            View.Pending_Input.Two_Finger_Scroll := False;
            View.Input_Status := Unchanged;
         when Two_Finger_On =>
            View.Pending_Input.Two_Finger_Scroll := True;
            View.Input_Status := Unchanged;
         when Key_Repeat_Off =>
            View.Pending_Input.Key_Repeat_Enabled := False;
            View.Input_Status := Unchanged;
         when Key_Repeat_On =>
            View.Pending_Input.Key_Repeat_Enabled := True;
            View.Input_Status := Unchanged;
         when Repeat_Delay_Down =>
            if View.Pending_Input.Key_Repeat_Delay_Ms >= Repeat_Delay_Min + Repeat_Delay_Step then
               View.Pending_Input.Key_Repeat_Delay_Ms := View.Pending_Input.Key_Repeat_Delay_Ms - Repeat_Delay_Step;
            else
               View.Pending_Input.Key_Repeat_Delay_Ms := Repeat_Delay_Min;
            end if;
            View.Input_Status := Unchanged;
         when Repeat_Delay_Up =>
            if View.Pending_Input.Key_Repeat_Delay_Ms <= Repeat_Delay_Max - Repeat_Delay_Step then
               View.Pending_Input.Key_Repeat_Delay_Ms := View.Pending_Input.Key_Repeat_Delay_Ms + Repeat_Delay_Step;
            else
               View.Pending_Input.Key_Repeat_Delay_Ms := Repeat_Delay_Max;
            end if;
            View.Input_Status := Unchanged;
         when Repeat_Rate_Down =>
            if View.Pending_Input.Key_Repeat_Rate_Hz >= Repeat_Rate_Min + Repeat_Rate_Step then
               View.Pending_Input.Key_Repeat_Rate_Hz := View.Pending_Input.Key_Repeat_Rate_Hz - Repeat_Rate_Step;
            else
               View.Pending_Input.Key_Repeat_Rate_Hz := Repeat_Rate_Min;
            end if;
            View.Input_Status := Unchanged;
         when Repeat_Rate_Up =>
            if View.Pending_Input.Key_Repeat_Rate_Hz <= Repeat_Rate_Max - Repeat_Rate_Step then
               View.Pending_Input.Key_Repeat_Rate_Hz := View.Pending_Input.Key_Repeat_Rate_Hz + Repeat_Rate_Step;
            else
               View.Pending_Input.Key_Repeat_Rate_Hz := Repeat_Rate_Max;
            end if;
            View.Input_Status := Unchanged;
         when Profile_Efficiency =>
            View.Pending_Profile := Efficiency;
            View.Power_Status := Power_Unchanged;
         when Profile_Balanced =>
            View.Pending_Profile := Balanced;
            View.Power_Status := Power_Unchanged;
         when Profile_Performance =>
            View.Pending_Profile := Performance;
            View.Power_Status := Power_Unchanged;
         when Snap_List =>
            if View.Snap_Count > 0 then
               Choose_Snap (View, Moved_Snap (View, 0));
               View.Pending_Snap_Action := Snap_Action_Select;
               Apply_Requested := True;
            end if;
         when Snap_Keep =>
            View.Pending_Snap_Action := Snap_Action_Keep;
            Apply_Requested := True;
         when Snap_Revert_Try =>
            View.Pending_Snap_Action := Snap_Action_Revert_Try;
            Apply_Requested := True;
         when Snap_Record =>
            View.Pending_Snap_Action := Snap_Action_Record;
            Apply_Requested := True;
         when Snap_Rollback =>
            View.Pending_Snap_Action := Snap_Action_Rollback;
            Apply_Requested := True;
         when Snap_Try =>
            View.Pending_Snap_Action := Snap_Action_Try;
            Apply_Requested := True;
         when Snap_Switch =>
            View.Pending_Snap_Action := Snap_Action_Switch;
            Apply_Requested := True;
         when Snap_Star =>
            View.Pending_Snap_Action := Snap_Action_Star;
            Apply_Requested := True;
         when Snap_Export =>
            View.Pending_Snap_Action := Snap_Action_Export;
            Apply_Requested := True;
         when Snap_GC =>
            View.Pending_Snap_Action := Snap_Action_GC;
            Apply_Requested := True;
         when Location_Input =>
            null;
         when Location_Set =>
            Resolve_Pending_Location_Input (View);
         when Auto_TZ_Off =>
            View.Pending_Auto_TZ := False;
            View.Zone_Status := Unchanged;
         when Auto_TZ_On =>
            View.Pending_Auto_TZ := True;
            View.Zone_Status := Unchanged;
            declare
               Matched : TZ.Time_Zone;
               Found   : Boolean := False;
            begin
               TZ.Find (CuBit.Location.TZ_Text (View.Pending_Location), Matched, Found);
               if Found then
                  Choose_Zone (View, Matched);
               end if;
            end;
         when Locale_Prev =>
            declare
               use type CuBit.Locale.Locale_ID;
            begin
               if View.Pending_Locale > CuBit.Locale.Locale_ID'First then
                  View.Pending_Locale := CuBit.Locale.Locale_ID'Pred (View.Pending_Locale);
               else
                  View.Pending_Locale := CuBit.Locale.Locale_ID'Last;
               end if;
               View.Pending_Keyboard := CuBit.Locale.Default_Keyboard_Of (View.Pending_Locale);
               View.Zone_Status := Unchanged;
            end;
         when Locale_Next =>
            declare
               use type CuBit.Locale.Locale_ID;
            begin
               if View.Pending_Locale < CuBit.Locale.Locale_ID'Last then
                  View.Pending_Locale := CuBit.Locale.Locale_ID'Succ (View.Pending_Locale);
               else
                  View.Pending_Locale := CuBit.Locale.Locale_ID'First;
               end if;
               View.Pending_Keyboard := CuBit.Locale.Default_Keyboard_Of (View.Pending_Locale);
               View.Zone_Status := Unchanged;
            end;
         when Keyboard_Prev =>
            declare
               use type CuBit.Locale.Keyboard_Layout;
            begin
               if View.Pending_Keyboard > CuBit.Locale.Keyboard_Layout'First then
                  View.Pending_Keyboard := CuBit.Locale.Keyboard_Layout'Pred (View.Pending_Keyboard);
               else
                  View.Pending_Keyboard := CuBit.Locale.Keyboard_Layout'Last;
               end if;
               View.Zone_Status := Unchanged;
            end;
         when Keyboard_Next =>
            declare
               use type CuBit.Locale.Keyboard_Layout;
            begin
               if View.Pending_Keyboard < CuBit.Locale.Keyboard_Layout'Last then
                  View.Pending_Keyboard := CuBit.Locale.Keyboard_Layout'Succ (View.Pending_Keyboard);
               else
                  View.Pending_Keyboard := CuBit.Locale.Keyboard_Layout'First;
               end if;
               View.Zone_Status := Unchanged;
            end;
         when Zone_List | Mode_List => null;
         when Keep_Mode => View.Answer := Keep_Response;
         when Revert_Mode => View.Answer := Revert_Response;
         when Light => View.Pending.Scheme := A.Alloy_Light;
         when Dark => View.Pending.Scheme := A.Alloy_Dark;
         when Slate => View.Pending.Kind := A.Solid; View.Pending.Color := A.Slate;
         when Ocean => View.Pending.Kind := A.Solid; View.Pending.Color := A.Ocean;
         when Wallpaper_List =>
            if Wallpaper_Rows > 0 then Choose_Wallpaper (View, Moved_Wallpaper (View, 0)); end if;
         when Fill => View.Pending.Position := A.Fill;
         when Fit => View.Pending.Position := A.Fit;
         when Center => View.Pending.Position := A.Center;
         when Apply => Apply_Requested := True;
         when Make_Primary =>
            if View.Selected in 1 .. View.Pending_Layout.Count then
               View.Pending_Primary := View.Pending_Layout.Items (View.Selected).Display;
               View.Layout_Status := Unchanged;
            end if;
         when Scale_Down | Scale_Up =>
            if View.Selected in 1 .. View.Pending_Layout.Count then
               declare
                  package D renames CuBit.Display_Arrangement;
                  Preset : D.Scale_Preset := D.Scale_100;
                  Candidate : L.Layout;
                  Accepted : Boolean;
                  use type G.UI_Scale, D.Scale_Preset;
               begin
                  for P in D.Scale_Preset loop
                     if D.Factor (P) = View.Pending_Layout.Items (View.Selected).Geometry.Scale then
                        Preset := P;
                        exit;
                     end if;
                  end loop;
                  if Item = Scale_Up and Preset < D.Scale_Preset'Last then
                     Preset := D.Scale_Preset'Succ (Preset);
                  elsif Item = Scale_Down and Preset > D.Scale_Preset'First then
                     Preset := D.Scale_Preset'Pred (Preset);
                  end if;
                  D.Rescale (View.Pending_Layout, View.Selected, Preset, Candidate, Accepted);
                  if Accepted then
                     View.Pending_Layout := Candidate;
                     View.Pending_Auto := False;
                     View.Layout_Status := Unchanged;
                  else View.Layout_Status := Scale_Rejected; end if;
               end;
            end if;
         when Scale_Auto =>
            --  Every output back to the scale its size asks for.
            declare
               package D renames CuBit.Display_Arrangement;
               package R renames Desktop_Auto_Scale;
               Candidate : L.Layout;
               Accepted : Boolean;
            begin
               for I in 1 .. View.Pending_Layout.Count loop
                  declare
                     Screen : constant G.Output := View.Pending_Layout.Items (I).Geometry;
                     Rotated : constant Boolean := Screen.Rotation in G.Clockwise_90 | G.Clockwise_270;
                  begin
                     D.Rescale (View.Pending_Layout, I,
                       R.Choose ((if Rotated then Screen.Height else Screen.Width),
                                 (if Rotated then Screen.Width else Screen.Height)),
                       Candidate, Accepted);
                     if Accepted then View.Pending_Layout := Candidate; end if;
                  end;
               end loop;
               View.Pending_Auto := True;
               View.Layout_Status := Unchanged;
            end;
         when Mode_Extend =>
            View.Pending_Mirror := False;
            View.Layout_Status := Unchanged;
         when Mode_Mirror =>
            View.Pending_Mirror := True;
            View.Layout_Status := Unchanged;
         when Subtab_Arrange =>
            View.Displays_Sub := Arrange_Tab;
         when Subtab_Modes =>
            View.Displays_Sub := Monitor_Subtab;
            if View.Selected in 1 .. 2 then
               View.Monitor_Target := View.Selected;
            end if;
            View.Pending_Display_Action := Disp_Action_Select_Target;
            Apply_Requested := True;
         when Select_Disp_1 =>
            View.Monitor_Target := 1;
            View.Pending_Display_Action := Disp_Action_Select_Target;
            Apply_Requested := True;
         when Select_Disp_2 =>
            View.Monitor_Target := 2;
            View.Pending_Display_Action := Disp_Action_Select_Target;
            Apply_Requested := True;
         when Forget_Scene =>
            View.Pending_Display_Action := Disp_Action_Forget_Scene;
            Apply_Requested := True;
         when Disp_Retrain =>
            View.Pending_Display_Action := Disp_Action_Retrain_Link;
            Apply_Requested := True;
         when Disp_Toggle_Power =>
            View.Pending_Display_Action :=
              (if View.External_Powered_Off then Disp_Action_Power_On else Disp_Action_Power_Off);
            Apply_Requested := True;
         when Revert =>
            if View.Current_Page = Date_Time then
               Choose_Zone (View, View.Applied_Zone);
               View.Pending_Location := View.Applied_Location;
               View.Pending_Auto_TZ := View.Applied_Auto_TZ;
               View.Pending_Locale := View.Applied_Locale;
               View.Pending_Keyboard := View.Applied_Keyboard;
               View.Location_Feedback := Line_Of ("");
               declare
                  Seed : constant String :=
                    (if View.Applied_Location.Postal_Len > 0
                     then CuBit.Location.Postal_Text (View.Applied_Location)
                     else CuBit.Location.Name_Text (View.Applied_Location));
                  N : constant Natural := Natural'Min (Seed'Length, View.Location_Query'Length);
               begin
                  View.Location_Query := [others => ' '];
                  if N > 0 then
                     View.Location_Query (1 .. N) := Seed (Seed'First .. Seed'First + N - 1);
                  end if;
                  View.Location_Query_Len := N;
               end;
            elsif View.Current_Page = Displays and then View.Displays_Sub = Monitor_Subtab then
               Choose_Mode (View, (if View.Monitor_View.Saved_Auto then Auto_Row else View.Monitor_View.Saved_Row));
            elsif View.Current_Page = Displays then
               View.Pending_Layout := View.Applied_Layout;
               View.Pending_Primary := View.Applied_Primary;
               View.Pending_Auto := View.Applied_Auto;
               View.Pending_Mirror := View.Applied_Mirror;
               View.Layout_Status := Unchanged;
            elsif View.Current_Page = Input then
               View.Pending_Input := View.Applied_Input;
               View.Input_Status := Unchanged;
            elsif View.Current_Page = Power then
               View.Pending_Profile := View.Applied_Profile;
               View.Power_Status := Power_Unchanged;
            else View.Pending := View.Applied; end if;
         when None => null;
      end case;
   end Activate;

   procedure Pointer
     (View : in out State; Bounds : Rect;
      Pointer : Pointer_State; Apply_Requested : out Boolean)
   is
      T : Layout_Tree;
      Hit : Control := None;
      --  Over a list's rows (not its header), and which row from the top
      --  row shown.
      function Over (Item : Control) return Boolean is
        (Point_In_Rect (Pointer.x, Pointer.y, B.Bounds (T, Id (Item)))
         and then Pointer.y >= First_Row_Y (Item, B.Bounds (T, Id (Item))));
      function Row_At (Item : Control) return Natural is
         Box : constant Rect := B.Bounds (T, Id (Item));
         Width : constant Natural := Status_Width_Of (View, Item, Box);
         Y : Natural := First_Row_Y (Item, Box);
         Line : Natural := 0;
      begin
         while Pointer.y >= Y + Line_Height_Of (View, Item, Line, Width) loop
            Y := Y + Line_Height_Of (View, Item, Line, Width);
            Line := Line + 1;
         end loop;
         return Line;
      end Row_At;
      function Handle_List_Scrollbar (Item : Control) return Boolean is
         Box : constant Rect := B.Bounds (T, Id (Item));
         S   : constant List_Scroll_Info := Scroll_Info (View, Item, Box);
      begin
         if not S.Scrolls or else not Point_In_Rect (Pointer.x, Pointer.y, S.Bar_Rect) then
            return False;
         end if;
         View.Scroll_Hover_List := Item;
         if Point_In_Rect (Pointer.x, Pointer.y, S.Layout.decrementButton) then
            View.Scroll_Hover_Part := Scrollbar_Decrement;
         elsif Point_In_Rect (Pointer.x, Pointer.y, S.Layout.incrementButton) then
            View.Scroll_Hover_Part := Scrollbar_Increment;
         elsif Point_In_Rect (Pointer.x, Pointer.y, S.Layout.thumb) then
            View.Scroll_Hover_Part := Scrollbar_Thumb;
         else
            View.Scroll_Hover_Part := Scrollbar_Track;
         end if;
         if Pointer.pressed then
            View.Focused := Item;
            View.Pressed := None;
            View.Scroll_Pressed_List := Item;
            View.Scroll_Pressed_Part := View.Scroll_Hover_Part;
            case View.Scroll_Hover_Part is
               when Scrollbar_Decrement =>
                  Set_Scroll_Top (View, Item, Integer (S.Current) - 1);
               when Scrollbar_Increment =>
                  Set_Scroll_Top (View, Item, Integer (S.Current) + 1);
               when Scrollbar_Thumb =>
                  View.Scroll_Drag_List := Item;
                  View.Scroll_Drag_Offset := Integer (Pointer.y) - Integer (S.Layout.thumb.y);
               when Scrollbar_Track =>
                  if Pointer.y < S.Layout.thumb.y then
                     Set_Scroll_Top (View, Item, Integer (S.Current) - Integer (S.Page_Size));
                  else
                     Set_Scroll_Top (View, Item, Integer (S.Current) + Integer (S.Page_Size));
                  end if;
               when Scrollbar_None =>
                  null;
            end case;
         elsif Pointer.released then
            View.Scroll_Pressed_List := None;
            View.Scroll_Pressed_Part := Scrollbar_None;
         end if;
         View.Hovered := None;
         return True;
      end Handle_List_Scrollbar;
   begin
      Apply_Requested := False;
      Place (View, Bounds);
      Lay_Out (View, Bounds, T);
      View.Scroll_Hover_List := None;
      View.Scroll_Hover_Part := Scrollbar_None;
      View.Gallery_Hover_Item := 0;

      --  Active scrollbar thumb drag tracks pointer smoothly anywhere in window.
      if View.Scroll_Drag_List /= None then
         if Pointer.released or else not Pointer.down then
            View.Scroll_Drag_List := None;
            View.Scroll_Pressed_List := None;
            View.Scroll_Pressed_Part := Scrollbar_None;
         else
            declare
               Item : constant Control := View.Scroll_Drag_List;
               Box  : constant Rect := B.Bounds (T, Id (Item));
               S    : constant List_Scroll_Info := Scroll_Info (View, Item, Box);
            begin
               if S.Scrolls and then S.Layout.track.h > S.Layout.thumb.h and then S.Layout.maximumValue > 0 then
                  declare
                     Travel : constant Integer := Integer (S.Layout.track.h - S.Layout.thumb.h);
                     Rel_Y  : constant Integer :=
                       Integer'Max (0, Integer'Min (Travel,
                         Integer (Pointer.y) - View.Scroll_Drag_Offset - Integer (S.Layout.track.y)));
                     Target : constant Integer :=
                       (Rel_Y * Integer (S.Layout.maximumValue) + Travel / 2) / Travel;
                  begin
                     Set_Scroll_Top (View, Item, Target);
                  end;
               end if;
            end;
            return;
         end if;
      end if;

      if Pointer.released then
         View.Scroll_Pressed_List := None;
         View.Scroll_Pressed_Part := Scrollbar_None;
      end if;

      if View.Current_Page = Date_Time and then Handle_List_Scrollbar (Zone_List) then
         return;
      elsif View.Current_Page = Appearance and then Handle_List_Scrollbar (Wallpaper_List) then
         return;
      elsif View.Current_Page = Displays and then View.Displays_Sub = Monitor_Subtab
        and then not View.Trial_Open and then Handle_List_Scrollbar (Mode_List)
      then
         return;
      elsif View.Current_Page = Snapshots and then Handle_List_Scrollbar (Snap_List) then
         return;
      end if;
      if View.Current_Page = Date_Time and then Pointer.pressed and then Over (Zone_List) then
         declare
            Index : constant Natural := TZ.Time_Zone'Pos (View.Zone_Top) + Row_At (Zone_List);
         begin
            --  The row shows already (a taller list shows more than
            --  Zone_Rows): choose it without scrolling.
            if Index <= TZ.Time_Zone'Pos (TZ.Time_Zone'Last) then
               View.Pending_Zone := TZ.Time_Zone'Val (Index);
               View.Zone_Status := Unchanged;
            end if;
            View.Focused := Zone_List;
            View.Pressed := None;
            return;
         end;
      end if;
      if View.Current_Page = Appearance and then Over (Wallpaper_List) and then Wallpaper_Rows > 0 then
         declare
            Box        : constant Rect := B.Bounds (T, Id (Wallpaper_List));
            Scroll     : constant List_Scroll_Info := Scroll_Info (View, Wallpaper_List, Box);
            Cols       : constant Positive := Gallery_Cols (Box.w);
            First_Item : constant Positive := ((View.Wallpaper_Top - 1) / Cols) * Cols + 1;
            Hit_Item   : Natural := 0;
            Rel        : Natural := 0;
         begin
            for Idx in First_Item .. Wallpaper_Rows loop
               declare
                  Card : constant Rect := Gallery_Card_Rect (Box, Cols, Scroll.Scrolls, Rel);
               begin
                  exit when Rel >= Cols and then Card.y + Card.h > Box.y + Box.h;
                  if Point_In_Rect (Pointer.x, Pointer.y, Card) then
                     Hit_Item := Idx;
                     exit;
                  end if;
               end;
               Rel := Rel + 1;
            end loop;
            View.Gallery_Hover_Item := Hit_Item;
            if Pointer.pressed then
               if Hit_Item in 1 .. Wallpaper_Rows then
                  Choose_Wallpaper (View, Hit_Item);
               end if;
               View.Focused := Wallpaper_List;
               View.Pressed := None;
               return;
            end if;
         end;
      end if;
      if View.Current_Page = Displays and then View.Displays_Sub = Monitor_Subtab
        and then not View.Trial_Open and then Pointer.pressed and then
        Point_In_Rect (Pointer.x, Pointer.y, B.Bounds (T, Id (Mode_List)))
      then
         if Over (Mode_List) then
            declare
               Row : constant Mode_Row := View.Mode_Top + Row_At (Mode_List);
               Top : constant Mode_Row := View.Mode_Top;
            begin
               Choose_Mode (View, Row);
               --  The row shows already: no scrolling.
               View.Mode_Top := Top;
            end;
         end if;
         View.Focused := Mode_List;
         View.Pressed := None;
         return;
      end if;
      if View.Current_Page = Snapshots and then Pointer.pressed and then Over (Snap_List) then
         declare
            Row : constant Natural := View.Snap_Top + Row_At (Snap_List);
         begin
            if Row in 1 .. View.Snap_Count then
               Choose_Snap (View, Row);
               View.Pending_Snap_Action := Snap_Action_Select;
               Apply_Requested := True;
            end if;
            View.Focused := Snap_List;
            View.Pressed := None;
            return;
         end;
      end if;
      if View.Current_Page = Displays and then View.Displays_Sub = Arrange_Tab then
         declare
            Area : constant Rect := B.Bounds (T, Id (Diagram_Part));
         begin
            if Pointer.pressed and Point_In_Rect (Pointer.x, Pointer.y, Area) then
               for I in 1 .. View.Pending_Layout.Count loop
                  if Point_In_Rect (Pointer.x, Pointer.y, Tile (View, Area, I)) then
                     View.Selected := I;
                     View.Drag_Original := View.Pending_Layout;
                     View.Transform := Projection (View.Pending_Layout, Area);
                     View.Drag_X := Integer (Pointer.x);
                     View.Drag_Y := Integer (Pointer.y);
                     View.Dragging := View.Pending_Layout.Count > 1;
                     View.Pressed := None;
                     return;
                  end if;
               end loop;
            elsif View.Dragging then
               declare
                  X : constant Integer := Integer (View.Drag_Original.Items (View.Selected).Geometry.X) +
                    (Integer (Pointer.x) - View.Drag_X) * View.Transform.Divisor;
                  Y : constant Integer := Integer (View.Drag_Original.Items (View.Selected).Geometry.Y) +
                    (Integer (Pointer.y) - View.Drag_Y) * View.Transform.Divisor;
                  Candidate : L.Layout;
                  Accepted : Boolean;
               begin
                  CuBit.Display_Arrangement.Move (View.Drag_Original, View.Selected,
                    G.Output_Origin (Integer'Max (Integer (G.Output_Origin'First), Integer'Min (Integer (G.Output_Origin'Last), X))),
                    G.Output_Origin (Integer'Max (Integer (G.Output_Origin'First), Integer'Min (Integer (G.Output_Origin'Last), Y))),
                    Candidate, Accepted);
                  if Accepted then View.Pending_Layout := Candidate; View.Layout_Status := Unchanged; end if;
                  if Pointer.released or not Pointer.down then View.Dragging := False; end if;
               end;
               return;
            end if;
         end;
      end if;
      if Point_In_Rect (Pointer.x, Pointer.y, Bounds) then
         Hit := Control_Of (B.Hit (T, Pointer.x, Pointer.y));
         if Hit in Zone_List | Mode_List | Wallpaper_List | Snap_List or else not Visible (View, Hit) then
            Hit := None;
         end if;
      end if;
      View.Hovered := Hit;
      if Pointer.pressed then
         View.Pressed := Hit;
         if Hit /= None then View.Focused := Hit; end if;
      elsif Pointer.released then
         if View.Pressed = Hit then Activate (View, Hit, Apply_Requested); end if;
         View.Pressed := None;
      end if;
   end Pointer;

   procedure Key
     (View : in out State; Pressed : CuBit.Keys.Key; Backwards : Boolean;
      Apply_Requested : out Boolean) is
   begin
      Apply_Requested := False;
      if Pressed = Keys.Escape and then View.Current_Page = Displays
        and then View.Displays_Sub = Monitor_Subtab and then View.Trial_Open
      then
         View.Answer := Revert_Response;
      elsif Pressed = Keys.Escape and then View.Dragging then
         View.Pending_Layout := View.Drag_Original;
         View.Dragging := False;
      elsif View.Current_Page = Displays and then View.Displays_Sub = Monitor_Subtab
        and then View.Trial_Open
        and then View.Focused in Keep_Mode .. Revert_Mode
        and then Pressed in Keys.Left | Keys.Right
      then
         View.Focused := (if Pressed = Keys.Left then Keep_Mode else Revert_Mode);
      elsif View.Focused in Subtab_Arrange .. Subtab_Modes and then Pressed in Keys.Left | Keys.Right then
         View.Focused := (if Pressed = Keys.Left then Subtab_Arrange else Subtab_Modes);
         Activate (View, View.Focused, Apply_Requested);
      elsif View.Focused in Mode_Extend .. Mode_Mirror and then Pressed in Keys.Left | Keys.Right then
         View.Focused := (if Pressed = Keys.Left then Mode_Extend else Mode_Mirror);
         Activate (View, View.Focused, Apply_Requested);
      elsif View.Focused in Select_Disp_1 .. Select_Disp_2 and then Pressed in Keys.Left | Keys.Right then
         View.Focused := (if Pressed = Keys.Left then Select_Disp_1 else Select_Disp_2);
         Activate (View, View.Focused, Apply_Requested);
      elsif View.Focused in Tab_Control and then Pressed in Keys.Up | Keys.Down then
         View.Focused :=
           (if Pressed = Keys.Up
            then (if View.Focused = Tab_Control'First then View.Focused else Control'Pred (View.Focused))
            else (if View.Focused = Tab_Control'Last then View.Focused else Control'Succ (View.Focused)));
         Activate (View, View.Focused, Apply_Requested);
      elsif View.Focused in Profile_Efficiency .. Profile_Performance
        and then Pressed in Keys.Left | Keys.Right
      then
         View.Focused :=
           (if Pressed = Keys.Left
            then (if View.Focused = Profile_Efficiency then View.Focused else Control'Pred (View.Focused))
            else (if View.Focused = Profile_Performance then View.Focused else Control'Succ (View.Focused)));
         Activate (View, View.Focused, Apply_Requested);
      elsif View.Focused in Scroll_Standard .. Scroll_Inverted and then Pressed in Keys.Left | Keys.Right then
         View.Focused := (if Pressed = Keys.Left then Scroll_Standard else Scroll_Inverted);
         Activate (View, View.Focused, Apply_Requested);
      elsif View.Focused in Two_Finger_Off .. Two_Finger_On and then Pressed in Keys.Left | Keys.Right then
         View.Focused := (if Pressed = Keys.Left then Two_Finger_Off else Two_Finger_On);
         Activate (View, View.Focused, Apply_Requested);
      elsif View.Focused in Key_Repeat_Off .. Key_Repeat_On and then Pressed in Keys.Left | Keys.Right then
         View.Focused := (if Pressed = Keys.Left then Key_Repeat_Off else Key_Repeat_On);
         Activate (View, View.Focused, Apply_Requested);
      elsif View.Focused = Zone_List and then
        Pressed in Keys.Up | Keys.Down | Keys.Page_Up | Keys.Page_Down | Keys.Home | Keys.End_Key
      then
         Choose_Zone (View,
           (case Pressed is
              when Keys.Up => Moved (View.Pending_Zone, -1),
              when Keys.Down => Moved (View.Pending_Zone, 1),
              when Keys.Page_Up => Moved (View.Pending_Zone, -Zone_Page (View)),
              when Keys.Page_Down => Moved (View.Pending_Zone, Zone_Page (View)),
              when Keys.Home => TZ.Time_Zone'First,
              when others => TZ.Time_Zone'Last));
      elsif View.Focused = Wallpaper_List and then Wallpaper_Rows > 0 and then
        Pressed in Keys.Left | Keys.Right | Keys.Up | Keys.Down | Keys.Page_Up | Keys.Page_Down | Keys.Home | Keys.End_Key
      then
         declare
            Cols : constant Positive := Wallpaper_Cols (View);
         begin
            Choose_Wallpaper (View,
              (case Pressed is
                 when Keys.Left => Moved_Wallpaper (View, -1),
                 when Keys.Right => Moved_Wallpaper (View, 1),
                 when Keys.Up => Moved_Wallpaper (View, -Integer (Cols)),
                 when Keys.Down => Moved_Wallpaper (View, Integer (Cols)),
                 when Keys.Page_Up => Moved_Wallpaper (View, -Wallpaper_Page (View)),
                 when Keys.Page_Down => Moved_Wallpaper (View, Wallpaper_Page (View)),
                 when Keys.Home => 1,
                 when others => Wallpaper_Rows));
         end;
      elsif View.Focused = Mode_List and then
        Pressed in Keys.Up | Keys.Down | Keys.Page_Up | Keys.Page_Down | Keys.Home | Keys.End_Key
      then
         Choose_Mode (View,
           (case Pressed is
              when Keys.Up => Moved_Mode (View, -1),
              when Keys.Down => Moved_Mode (View, 1),
              when Keys.Page_Up => Moved_Mode (View, -Mode_Page (View)),
              when Keys.Page_Down => Moved_Mode (View, Mode_Page (View)),
              when Keys.Home => Auto_Row,
              when others => Moved_Mode (View, Integer (Last_Row (View)))));
      elsif View.Focused = Snap_List and then View.Snap_Count > 0 and then
        Pressed in Keys.Up | Keys.Down | Keys.Page_Up | Keys.Page_Down | Keys.Home | Keys.End_Key
      then
         Choose_Snap (View,
           (case Pressed is
              when Keys.Up => Moved_Snap (View, -1),
              when Keys.Down => Moved_Snap (View, 1),
              when Keys.Page_Up => Moved_Snap (View, -Snap_Page (View)),
              when Keys.Page_Down => Moved_Snap (View, Snap_Page (View)),
              when Keys.Home => 1,
              when others => View.Snap_Count));
         View.Pending_Snap_Action := Snap_Action_Select;
         Apply_Requested := True;
      elsif View.Current_Page = Date_Time and then View.Focused = Location_Input then
         declare
            procedure Append_Char (Ch : Character) is
            begin
               if View.Location_Query_Len < View.Location_Query'Length then
                  View.Location_Query_Len := View.Location_Query_Len + 1;
                  View.Location_Query (View.Location_Query_Len) := Ch;
               end if;
            end Append_Char;
         begin
            if Pressed = Keys.Backspace then
               if View.Location_Query_Len > 0 then
                  View.Location_Query (View.Location_Query_Len) := ' ';
                  View.Location_Query_Len := View.Location_Query_Len - 1;
               end if;
            elsif Pressed in Keys.Enter | Keys.Keypad_Enter then
               Resolve_Pending_Location_Input (View);
            elsif Pressed = Keys.Tab then
               for Attempt in Control range Appearance_Tab .. Control'Last loop
                  View.Focused :=
                    (if Backwards then (if View.Focused = Appearance_Tab then Control'Last else Control'Pred (View.Focused))
                     else (if View.Focused = Control'Last then Appearance_Tab else Control'Succ (View.Focused)));
                  exit when Visible (View, View.Focused);
               end loop;
            elsif Pressed in Keys.Digit_Key then
               Append_Char (Character'Val (Character'Pos ('0') + (Keys.Key'Pos (Pressed) - Keys.Key'Pos (Keys.Digit_0))));
            elsif Pressed in Keys.Keypad_0 .. Keys.Keypad_9 then
               Append_Char (Character'Val (Character'Pos ('0') + (Keys.Key'Pos (Pressed) - Keys.Key'Pos (Keys.Keypad_0))));
            elsif Pressed in Keys.Letter_Key then
               declare
                  Ch : Character := Keys.Letter_Of (Pressed);
               begin
                  if Backwards then
                     Ch := Character'Val (Character'Pos (Ch) - 32);
                  end if;
                  Append_Char (Ch);
               end;
            elsif Pressed = Keys.Space then
               Append_Char (' ');
            elsif Pressed = Keys.Comma then
               Append_Char (',');
            elsif Pressed = Keys.Minus then
               Append_Char ('-');
            end if;
         end;
      elsif View.Current_Page = Date_Time and then Pressed in Keys.Letter_Key then
         Choose_Zone (View, Next_Starting (View.Pending_Zone, Keys.Letter_Of (Pressed)));
         View.Focused := Zone_List;
      elsif Pressed = Keys.Tab then
         for Attempt in Control range Appearance_Tab .. Control'Last loop
            View.Focused :=
              (if Backwards then (if View.Focused = Appearance_Tab then Control'Last else Control'Pred (View.Focused))
               else (if View.Focused = Control'Last then Appearance_Tab else Control'Succ (View.Focused)));
            exit when Visible (View, View.Focused);
         end loop;
      elsif Pressed in Keys.Enter | Keys.Keypad_Enter | Keys.Space then
         Activate (View, View.Focused, Apply_Requested);
      end if;
   end Key;

   procedure Set_Location
     (View    : in out State;
      Loc     : CuBit.Location.Location_Record;
      Auto_TZ : Boolean)
   is
      Seed : constant String :=
        (if Loc.Postal_Len > 0 then CuBit.Location.Postal_Text (Loc)
         else CuBit.Location.Name_Text (Loc));
      N    : constant Natural := Natural'Min (Seed'Length, View.Location_Query'Length);
   begin
      View.Pending_Location := Loc;
      View.Applied_Location := Loc;
      View.Pending_Auto_TZ := Auto_TZ;
      View.Applied_Auto_TZ := Auto_TZ;
      View.Location_Query := [others => ' '];
      if N > 0 then
         View.Location_Query (1 .. N) := Seed (Seed'First .. Seed'First + N - 1);
      end if;
      View.Location_Query_Len := N;
      View.Location_Feedback := Line_Of ("");
   end Set_Location;

   procedure Apply_Detected_Location
     (View : in out State;
      Loc  : CuBit.Location.Location_Record)
   is
      Seed    : constant String :=
        (if Loc.Postal_Len > 0 then CuBit.Location.Postal_Text (Loc)
         else CuBit.Location.Name_Text (Loc));
      N       : constant Natural := Natural'Min (Seed'Length, View.Location_Query'Length);
      Matched : TZ.Time_Zone;
      Found   : Boolean := False;
   begin
      View.Pending_Location := Loc;
      View.Location_Query := [others => ' '];
      if N > 0 then
         View.Location_Query (1 .. N) := Seed (Seed'First .. Seed'First + N - 1);
      end if;
      View.Location_Query_Len := N;
      if View.Pending_Auto_TZ then
         TZ.Find (CuBit.Location.TZ_Text (Loc), Matched, Found);
         if Found then
            Choose_Zone (View, Matched);
         end if;
      end if;
      View.Location_Feedback :=
        Line_Of ("Detected via Geo-IP: " & CuBit.Location.Summary (Loc), Available => True);
      View.Zone_Status := Unchanged;
   end Apply_Detected_Location;

   procedure Resolve_Pending_Location_Input (View : in out State) is
      Q       : constant String := View.Location_Query (1 .. View.Location_Query_Len);
      Loc     : CuBit.Location.Location_Record;
      OK      : Boolean := False;
      Matched : TZ.Time_Zone;
      Found   : Boolean := False;
   begin
      CuBit.Location.Resolve_Query (Q, Loc, OK);
      if not OK then
         View.Location_Feedback :=
           Line_Of ("Unknown ZIP/city '" & Q & "' - enter a 5-digit US ZIP or city name");
         return;
      end if;
      View.Pending_Location := Loc;
      if View.Pending_Auto_TZ then
         TZ.Find (CuBit.Location.TZ_Text (Loc), Matched, Found);
         if Found then
            Choose_Zone (View, Matched);
         end if;
      end if;
      View.Location_Feedback :=
        Line_Of ("Resolved: " & CuBit.Location.Summary (Loc)
                 & (if View.Pending_Auto_TZ and then Found then " (time zone updated)" else ""),
                 Available => True);
      View.Zone_Status := Unchanged;
   end Resolve_Pending_Location_Input;
end Desktop_Settings;
