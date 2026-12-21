------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
package body CuBit.UI.Tree_Tables.Rows is
   use CuBit.UI.Instrument;

   INSET             : constant := 10;
   INDENT            : constant := 16;
   TRI               : constant := 9;
   SQUARE_SIZE       : constant := 6;
   MARK_EDGE         : constant := 3;
   GAP               : constant := 5;
   HEADING_SEPARATOR : constant Character := '|';

   function Subtree_Last (M : Model; I : Item_Index) return Item_Index is
      Last : Item_Index := I;
   begin
      while Last < Item_Total (M) and then Depth (M, Last + 1) > Depth (M, I) loop
         Last := Last + 1;
      end loop;
      return Last;
   end Subtree_Last;

   function Needs_Scrollbar (V : View; Area : Rect) return Boolean is
      Rows : constant Natural := Rows_In (Area);
   begin
      return Rows > 0 and then V.Visible_Total > Rows and then Area.w > SCROLLBAR_WIDTH + 24;
   end Needs_Scrollbar;

   function Content_Area (V : View; Area : Rect) return Rect is
     (if Needs_Scrollbar (V, Area)
      then (Area.x, Area.y, Area.w - SCROLLBAR_WIDTH, Area.h)
      else Area);

   function Scrollbar_Rect (Area : Rect) return Rect is
     ((Area.x + Area.w - SCROLLBAR_WIDTH,
       Area.y + ROW_HEIGHT,
       SCROLLBAR_WIDTH,
       (if Area.h > ROW_HEIGHT then Area.h - ROW_HEIGHT else 0)));

   procedure Apply_Scroll_From_Y (V : in out View; Area : Rect; Y : Natural; Changed : out Boolean) is
      Rows   : constant Natural := Rows_In (Area);
      Limit  : constant Natural := Max_Top (V, Rows);
      Track  : constant Rect := Scrollbar_Rect (Area);
      Thumb_H : Natural;
      Travel  : Natural;
      Rel_Y   : Integer;
      Next    : Natural;
   begin
      Changed := False;
      if Limit = 0 or else Track.h = 0 then
         return;
      end if;
      Thumb_H := Natural'Max (18, (Track.h * Rows) / Natural'Max (1, V.Visible_Total));
      if Thumb_H >= Track.h then
         return;
      end if;
      Travel := Track.h - Thumb_H;
      Rel_Y := Integer (Y) - Integer (Track.y) - Integer (Thumb_H / 2);
      if Rel_Y <= 0 then
         Next := 0;
      elsif Rel_Y >= Integer (Travel) then
         Next := Limit;
      else
         Next := Natural ((Interfaces.Unsigned_64 (Rel_Y) * Interfaces.Unsigned_64 (Limit))
                          / Interfaces.Unsigned_64 (Travel));
      end if;
      if Next /= V.Top then
         V.Top := Next;
         Changed := True;
      end if;
   end Apply_Scroll_From_Y;

   procedure Refresh (V : in out View; M : Model) is
      I : Natural := 1;
   begin
      V.Visible_Total := 0;
      while I <= Item_Total (M) loop
         V.Visible_Total := V.Visible_Total + 1;
         V.Visible (V.Visible_Total) := I;
         I := (if Expanded (M, I) then I + 1 else Subtree_Last (M, I) + 1);
      end loop;
      if Position (V, V.Selected) = 0 then
         V.Selected := (if V.Visible_Total > 0 then V.Visible (1) else 1);
      end if;
      if V.Page_Rows > 0 then
         V.Top := Natural'Min (V.Top, Max_Top (V, V.Page_Rows));
      else
         V.Top := Natural'Min (V.Top, Natural'Max (V.Visible_Total, 1) - 1);
      end if;
   end Refresh;

   function Column_X (V : View; Area : Rect; C : Column_Index) return Integer is
     (Area.x + Integer (Area.w) * V.Starts (C) / Percent'Last + (if C = 1 then INSET else 0));
   function Column_End (V : View; Area : Rect; C : Column_Index) return Integer is
     (if C = V.Columns then Area.x + Integer (Area.w) - INSET
      else Area.x + Integer (Area.w) * V.Starts (C + 1) / Percent'Last - INSET / 2);

   procedure Draw
     (C : Canvas; Area : Rect; M : Model; V : View; Headings : String; Focused : Boolean;
      Colors : CuBit.UI.Instrument.Palette)
   is
      P        : CuBit.UI.Instrument.Palette renames Colors;
      Rows     : constant Natural := Rows_In (Area);
      Has_Bar  : constant Boolean := Needs_Scrollbar (V, Area);
      Content  : constant Rect := Content_Area (V, Area);
      Limit    : constant Natural := Max_Top (V, Rows);
      Safe_Top : constant Natural := Natural'Min (V.Top, Limit);
      Body_Area : constant Rect :=
        (Content.x, Content.y + ROW_HEIGHT, Content.w,
         (if Content.h > ROW_HEIGHT then Content.h - ROW_HEIGHT else 0));

      function Tone_Color (T : Tone; Selected_Row : Boolean) return CuBit.UI.Color is
        (if Selected_Row and then Focused and then T = Normal then P.Selection_Text
         else (case T is
                  when Normal     => P.Text,
                  when Link       => P.Edge,
                  when Danger     => P.Danger,
                  when Type_Tone  => P.Type_Name,
                  when Kind_Tone  => P.Kind_Enum,
                  when Muted_Tone => P.Muted));
   begin
      if Is_Empty (Area) then
         return;
      end if;

      --  The headings, '|' between columns, clipped per column.
      Fill (C, Area.x, Area.y, Area.w, ROW_HEIGHT, P.Pane_Alt);
      declare
         Start : Positive := Headings'First;
         Col   : Column_Index := 1;
      begin
         for K in Headings'First .. Headings'Last + 1 loop
            if K > Headings'Last or else Headings (K) = HEADING_SEPARATOR then
               declare
                  Left  : constant Integer := Column_X (V, Content, Col);
                  Right : constant Integer := Column_End (V, Content, Col);
                  HClip : constant Canvas := With_Clip
                    (C, (Natural'Max (Left, 0), Area.y, Natural'Max (Right - Left, 0), ROW_HEIGHT));
               begin
                  Sans (HClip, Left, Text_Y (Area.y, ROW_HEIGHT), Headings (Start .. K - 1), P.Dim);
               end;
               exit when Col = V.Columns;
               Col := Col + 1;
               Start := K + 1;
            end if;
         end loop;
      end;

      for Row in 1 .. Rows loop
         declare
            K : constant Natural := Safe_Top + Row;
         begin
            exit when K > V.Visible_Total;
            declare
               I            : constant Item_Index := V.Visible (K);
               Y            : constant Integer := Body_Area.y + (Row - 1) * ROW_HEIGHT;
               TY           : constant Integer := Text_Y (Y, ROW_HEIGHT);
               X            : constant Integer := Column_X (V, Content, 1) + Depth (M, I) * INDENT;
               Hot          : constant Boolean := Marked (M, I);
               Is_Selected  : constant Boolean := (I = V.Selected);
               Is_Hovered   : constant Boolean := (not Is_Selected and then V.Hover_Item = Natural (I));
               Has_Square   : Boolean;
               Square_Color : constant CuBit.UI.Color := Square (M, I, Has_Square);
               Text_X       : constant Integer :=
                 X + TRI + GAP + (if Has_Square then SQUARE_SIZE + GAP + 1 else 0);
            begin
               if Is_Selected then
                  Fill (C, Content.x, Y, Content.w, ROW_HEIGHT,
                        (if Focused then P.Selection else P.Caller_Line));
               elsif Is_Hovered then
                  Fill (C, Content.x, Y, Content.w, ROW_HEIGHT, P.Caller_Line);
               elsif K mod 2 = 0 then
                  Fill (C, Content.x, Y, Content.w, ROW_HEIGHT, P.Pane_Alt);
               end if;
               if Hot then
                  Fill (C, Column_X (V, Content, V.Marked_Column) - INSET / 2, Y,
                        Column_End (V, Content, V.Marked_Column)
                          - Column_X (V, Content, V.Marked_Column) + INSET,
                        ROW_HEIGHT, P.Changed_Fill);
                  Fill (C, Content.x, Y, MARK_EDGE, ROW_HEIGHT, P.Changed);
               end if;
               for Col in 1 .. V.Columns loop
                  declare
                     Left  : constant Integer := (if Col = 1 then Text_X else Column_X (V, Content, Col));
                     Right : constant Integer := Column_End (V, Content, Col);
                     Clip  : constant Canvas := With_Clip
                       (C, (Natural'Max (Left, 0), Natural'Max (Y, 0),
                            Natural'Max (Right - Left, 0), ROW_HEIGHT));
                     Text  : constant String := Fits (Cell (M, I, Col), Right - Left);
                     Note  : constant String := Cell_Note (M, I, Col);
                     T     : constant Tone := Cell_Tone (M, I, Col);
                  begin
                     if Col = 1 then
                        declare
                           Col1_Right : constant Integer := Column_End (V, Content, 1);
                           Col1_Clip  : constant Canvas := With_Clip
                             (C, (Content.x, Natural'Max (Y, 0),
                                  Natural'Max (Col1_Right - Content.x, 0), ROW_HEIGHT));
                        begin
                           if Expandable (M, I) then
                              Triangle (Col1_Clip, X, Y + (ROW_HEIGHT - TRI) / 2, TRI,
                                        Expanded (M, I),
                                        (if Is_Selected and then Focused then P.Selection_Text else P.Muted));
                           end if;
                           if Has_Square then
                              Fill (Col1_Clip, X + TRI + GAP, Y + (ROW_HEIGHT - SQUARE_SIZE) / 2,
                                    SQUARE_SIZE, SQUARE_SIZE, Square_Color);
                           end if;
                        end;
                     end if;
                     Mono (Clip, Left, TY, Text,
                           (if Hot and then Col = V.Marked_Column and then T = Normal then P.Changed
                            elsif Is_Pager (M, I) then P.Dim
                            else Tone_Color (T, Is_Selected)));
                     if Note'Length > 0
                       and then Code_Text_Width (Text) + CHAR_WIDTH + Code_Text_Width (Note) <= Right - Left
                     then
                        Mono (Clip, Left + Code_Text_Width (Text) + CHAR_WIDTH, TY, Note,
                              (if T = Danger then P.Danger else P.Dim));
                     end if;
                  end;
               end loop;
            end;
         end;
      end loop;

      --  Auto-hiding vertical scrollbar when rows overflow the viewport.
      if Has_Bar then
         declare
            Track   : constant Rect := Scrollbar_Rect (Area);
            Thumb_H : constant Natural :=
              Natural'Min (Track.h, Natural'Max (18, (Track.h * Rows) / Natural'Max (1, V.Visible_Total)));
            Travel  : constant Natural := (if Track.h > Thumb_H then Track.h - Thumb_H else 0);
            Thumb_Y : constant Natural :=
              Track.y
              + (if Limit > 0 and then Travel > 0
                 then Natural ((Interfaces.Unsigned_64 (Safe_Top) * Interfaces.Unsigned_64 (Travel))
                               / Interfaces.Unsigned_64 (Limit))
                 else 0);
         begin
            Fill (C, Track.x, Track.y, Track.w, Track.h, P.Pane_Alt);
            Fill (C, Track.x, Track.y, 1, Track.h, P.Rule);
            if Thumb_H > 0 and then Track.w > 4 then
               Fill (C, Track.x + 2, Thumb_Y + 1, Track.w - 4,
                     (if Thumb_H > 2 then Thumb_H - 2 else Thumb_H),
                     (if V.Dragging_Scroll then P.Accent else P.Dim));
            end if;
         end;
      end if;
   end Draw;

   procedure Key (V : in out View; M : Model; Area : Rect; Pressed : CuBit.Keys.Key;
                  Result : out Wish; Item : out Item_Index) is
      package Keys renames CuBit.Keys;
      Rows : constant Natural := Rows_In (Area);
      K    : constant Natural := Position (V, V.Selected);
      Page : constant Positive := Natural'Max (1, Rows - 1);
   begin
      Sync_Viewport (V, Area);
      Result := No_Wish;
      Item := V.Selected;
      if K = 0 then
         return;
      end if;
      case Pressed is
         when Keys.Up =>
            if K > 1 then V.Selected := V.Visible (K - 1); Result := Moved; end if;
         when Keys.Down =>
            if K < V.Visible_Total then V.Selected := V.Visible (K + 1); Result := Moved; end if;
         when Keys.Home =>
            V.Selected := V.Visible (1); Result := Moved;
         when Keys.End_Key =>
            V.Selected := V.Visible (V.Visible_Total); Result := Moved;
         when Keys.Page_Up =>
            V.Selected := V.Visible (Natural'Max (1, K - Page)); Result := Moved;
         when Keys.Page_Down =>
            V.Selected := V.Visible (Natural'Min (V.Visible_Total, K + Page)); Result := Moved;
         when Keys.Right =>
            if Expandable (M, V.Selected) and then not Expanded (M, V.Selected) then
               Result := Expand;
            elsif Expandable (M, V.Selected) and then Expanded (M, V.Selected)
              and then K < V.Visible_Total
              and then Depth (M, V.Visible (K + 1)) > Depth (M, V.Selected)
            then
               V.Selected := V.Visible (K + 1);
               Result := Moved;
            end if;
         when Keys.Left =>
            if Expandable (M, V.Selected) and then Expanded (M, V.Selected) then
               Result := Collapse;
            else
               for J in reverse 1 .. K - 1 loop
                  if Depth (M, V.Visible (J)) < Depth (M, V.Selected) then
                     V.Selected := V.Visible (J);
                     Result := Moved;
                     exit;
                  end if;
               end loop;
            end if;
         when Keys.Enter | Keys.Space =>
            Result := (if Is_Pager (M, V.Selected) then Next_Page
                       elsif Expandable (M, V.Selected) then Toggle else No_Wish);
         when others => null;
      end case;
      if Result = Moved then
         Ensure_Visible (V, Rows);
      end if;
      Item := V.Selected;
   end Key;

   procedure Key (V : in out View; M : Model; Area : Rect; Code : Interfaces.Unsigned_64;
                  Result : out Wish; Item : out Item_Index) is
   begin
      Key (V, M, Area, CuBit.Keys.Key_Of (Code), Result, Item);
   end Key;

   procedure Click
     (V      : in out View;
      M      : Model;
      Area   : Rect;
      X, Y   : Natural;
      Result : out Wish;
      Item   : out Item_Index;
      Now_Ms : Interfaces.Unsigned_64 := 0)
   is
      Rows    : constant Natural := Rows_In (Area);
      Has_Bar : constant Boolean := Needs_Scrollbar (V, Area);
      Content : constant Rect := Content_Area (V, Area);
      Row     : Integer;
   begin
      Sync_Viewport (V, Area);
      Result := No_Wish;
      Item := V.Selected;

      --  Full bounds check (X and Y inside body).
      if X < Area.x or else X >= Area.x + Area.w
        or else Integer (Y) < Area.y + ROW_HEIGHT
        or else Y >= Area.y + Area.h
      then
         return;
      end if;

      --  Scrollbar track/thumb click.
      if Has_Bar and then X >= Content.x + Content.w then
         declare
            Scroll_Changed : Boolean := False;
         begin
            V.Dragging_Scroll := True;
            Apply_Scroll_From_Y (V, Area, Y, Scroll_Changed);
            if Scroll_Changed then
               Result := Moved;
            end if;
            return;
         end;
      end if;

      Row := (Integer (Y) - Area.y - ROW_HEIGHT) / ROW_HEIGHT + 1;
      if Row < 1 or else Row > Rows or else V.Top + Row > V.Visible_Total then
         return;
      end if;

      V.Selected := V.Visible (V.Top + Row);
      Item := V.Selected;
      Ensure_Visible (V, Rows);
      Result := Moved;

      declare
         Disclosure : constant Integer := Column_X (V, Content, 1) + Depth (M, V.Selected) * INDENT;
         Is_Double  : constant Boolean :=
           Expandable (M, V.Selected)
           and then V.Has_Click_Time
           and then V.Last_Click_Item = Natural (V.Selected)
           and then Now_Ms >= V.Last_Click_Ms
           and then Now_Ms - V.Last_Click_Ms <= DOUBLE_CLICK_MS;
         On_Tri     : constant Boolean :=
           Expandable (M, V.Selected)
           and then Integer (X) >= Disclosure - GAP
           and then Integer (X) < Disclosure + TRI + 2 * GAP;
      begin
         if On_Tri or else Is_Double then
            Result := Toggle;
            V.Last_Click_Item := 0;
            V.Has_Click_Time := False;
         elsif Is_Pager (M, V.Selected) then
            Result := Next_Page;
            V.Last_Click_Item := 0;
            V.Has_Click_Time := False;
         else
            V.Last_Click_Item := Natural (V.Selected);
            V.Last_Click_Ms := Now_Ms;
            V.Has_Click_Time := (Now_Ms > 0);
         end if;
      end;
   end Click;

   procedure Pointer_Move
     (V       : in out View;
      Area    : Rect;
      X, Y    : Natural;
      Changed : out Boolean)
   is
      Rows    : constant Natural := Rows_In (Area);
      Content : constant Rect := Content_Area (V, Area);
      Next_H  : Natural := 0;
   begin
      Changed := False;
      if V.Dragging_Scroll then
         Apply_Scroll_From_Y (V, Area, Y, Changed);
         return;
      end if;
      if X >= Content.x and then X < Content.x + Content.w
        and then Integer (Y) >= Content.y + ROW_HEIGHT
        and then Y < Content.y + Content.h
      then
         declare
            Row : constant Integer := (Integer (Y) - Content.y - ROW_HEIGHT) / ROW_HEIGHT + 1;
         begin
            if Row in 1 .. Rows and then V.Top + Row <= V.Visible_Total then
               Next_H := Natural (V.Visible (V.Top + Row));
            end if;
         end;
      end if;
      if Next_H /= V.Hover_Item then
         V.Hover_Item := Next_H;
         Changed := True;
      end if;
   end Pointer_Move;

   procedure Pointer_Release (V : in out View) is
   begin
      V.Dragging_Scroll := False;
   end Pointer_Release;

   procedure Wheel (V : in out View; Steps : Integer) is
      Rows  : constant Natural := (if V.Page_Rows > 0 then V.Page_Rows else 1);
      Limit : constant Natural := Max_Top (V, Rows);
      Next  : Integer;
   begin
      if Steps = 0 or else Limit = 0 then
         return;
      end if;
      Next := Integer (V.Top) - Steps * WHEEL_STEP;
      if Next < 0 then
         Next := 0;
      elsif Next > Integer (Limit) then
         Next := Integer (Limit);
      end if;
      V.Top := Natural (Next);
   end Wheel;

   procedure Wheel (V : in out View; Area : Rect; Steps : Integer; Changed : out Boolean) is
      Before : constant Natural := V.Top;
   begin
      Changed := False;
      if Steps = 0 or else not Point_In_Rect (Area.x, Area.y, Area) then
         return;
      end if;
      Sync_Viewport (V, Area);
      Wheel (V, Steps);
      Changed := (V.Top /= Before);
   end Wheel;
end CuBit.UI.Tree_Tables.Rows;
