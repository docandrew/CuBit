------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Native CuBit.UI interactive power-topology widget implementation.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI_Metrics;

package body CuBit.UI.Power_Topology is

   Viewport_Inset : constant Natural := CuBit.UI_Metrics.Space_S;
   Min_Card_W     : constant Natural := 144;
   Max_Card_W     : constant Natural := 236;
   Min_Card_H     : constant Natural := 56;
   Max_Card_H     : constant Natural := 78;
   Min_Gap_X      : constant Natural := 20;
   Gap_Y          : constant Natural := CuBit.UI_Metrics.Space_M;

   function Make_Text (Value : String) return Label_Text is
      Result : Label_Text;
      Count  : constant Text_Length := Natural'Min (Value'Length, Text_Capacity);
   begin
      Result.Length := Count;
      for I in 1 .. Count loop
         Result.Data (I) := Value (Value'First + I - 1);
      end loop;
      return Result;
   end Make_Text;

   procedure Clear (Graph : out Topology_Graph) is
   begin
      Graph := (Nodes => [others => <>], Node_Total => 0,
                Edges => [others => <>], Edge_Total => 0);
   end Clear;

   procedure Add_Node
     (Graph : in out Topology_Graph;
      Node  : Topology_Node;
      Index : out Natural)
   is
   begin
      if Graph.Node_Total = Maximum_Nodes then
         Index := 0;
         return;
      end if;
      Graph.Node_Total := Graph.Node_Total + 1;
      Graph.Nodes (Graph.Node_Total) := Node;
      Index := Graph.Node_Total;
   end Add_Node;

   procedure Add_Edge
     (Graph : in out Topology_Graph;
      From  : Node_Index;
      To    : Node_Index;
      State : Flow_State)
   is
   begin
      if Graph.Edge_Total = Maximum_Edges
        or else From > Graph.Node_Total
        or else To > Graph.Node_Total
      then
         return;
      end if;
      Graph.Edge_Total := Graph.Edge_Total + 1;
      Graph.Edges (Graph.Edge_Total) := (From => From, To => To, State => State);
   end Add_Edge;

   function Kind_Label (Kind : Node_Kind) return String is
   begin
      case Kind is
         when Utility_Mains    => return "Utility Power";
         when Generator        => return "Generator";
         when Transfer_Switch  => return "Transfer Switch";
         when UPS              => return "UPS";
         when PDU              => return "PDU";
         when AC_Adapter       => return "AC Adapter";
         when PSU              => return "Power Supply";
         when Internal_Battery => return "Internal Battery";
         when External_Battery => return "External Battery";
         when Host             => return "This Machine";
      end case;
   end Kind_Label;

   function State_Label (State : Flow_State) return String is
   begin
      case State is
         when Online     => return "Online";
         when Charging   => return "Charging";
         when On_Battery => return "On Battery";
         when Critical   => return "Critical";
         when Offline    => return "Offline";
         when Stale      => return "Stale";
         when Unknown    => return "Unknown";
      end case;
   end State_Label;

   function Flow_Color (Colors : CuBit.UI.Theme; State : Flow_State) return CuBit.UI.Color is
   begin
      case State is
         when Online     => return Colors.good;
         when Charging   => return Colors.accent;
         when On_Battery => return Colors.accent;
         when Critical   => return Colors.danger;
         when Offline | Stale | Unknown => return Colors.muted;
      end case;
   end Flow_Color;

   function Is_Active_Flow (State : Flow_State) return Boolean is
     (State in Online | Charging | On_Battery | Critical);

   procedure Compute_Layout
     (Graph  : Topology_Graph;
      Bounds : CuBit.UI.Rect;
      Rects  : out Node_Rects)
   is
      Col_Counts : array (Column_Index) of Natural := [others => 0];
      Col_Slot   : array (Column_Index) of Natural := [others => 0];
      Active_Cols : Natural := 0;
      Max_Rows    : Natural := 1;
      Inner_X, Inner_Y, Inner_W, Inner_H : Natural := 0;
      Card_W, Card_H, Step_X : Natural := 0;
      Row_Seen : array (Column_Index) of Natural := [others => 0];
   begin
      Rects := [others => (x => 0, y => 0, w => 0, h => 0)];
      if Graph.Node_Total = 0 or else Bounds.w <= 2 * Viewport_Inset
        or else Bounds.h <= 2 * Viewport_Inset
      then
         return;
      end if;

      for I in 1 .. Graph.Node_Total loop
         declare
            Col : constant Column_Index := Graph.Nodes (I).Column;
         begin
            Col_Counts (Col) := Col_Counts (Col) + 1;
            if Col_Counts (Col) > Max_Rows then
               Max_Rows := Col_Counts (Col);
            end if;
         end;
      end loop;

      for C in Column_Index loop
         if Col_Counts (C) > 0 then
            Active_Cols := Active_Cols + 1;
            Col_Slot (C) := Active_Cols;
         end if;
      end loop;

      if Active_Cols = 0 then
         return;
      end if;

      Inner_X := Bounds.x + Viewport_Inset;
      Inner_Y := Bounds.y + Viewport_Inset;
      Inner_W := Bounds.w - 2 * Viewport_Inset;
      Inner_H := Bounds.h - 2 * Viewport_Inset;

      --  When a multi-stage horizontal layout would squeeze cards narrower
      --  than Min_Card_W (e.g. narrow split pane), stack stages vertically
      --  top-to-bottom so every card keeps full readable width.
      declare
         Min_Horiz_W : constant Natural :=
           Active_Cols * Min_Card_W + (if Active_Cols > 1 then (Active_Cols - 1) * Min_Gap_X else 0);
         Min_Vert_Gap : constant Natural := 16;
         Min_Vert_H   : constant Natural :=
           Active_Cols * 44 + (if Active_Cols > 1 then (Active_Cols - 1) * Min_Vert_Gap else 0);
         Use_Vertical : constant Boolean :=
           Active_Cols > 1 and then Inner_W < Min_Horiz_W and then Inner_H >= Min_Vert_H;
      begin
         if Use_Vertical then
            declare
               Avail_H : constant Natural :=
                 (if Inner_H > (Active_Cols - 1) * Min_Vert_Gap
                  then Inner_H - (Active_Cols - 1) * Min_Vert_Gap
                  else Active_Cols * 44);
               Band_H  : constant Natural := Natural'Min (Max_Card_H, Avail_H / Active_Cols);
               Extra_H : constant Natural :=
                 (if Inner_H > Active_Cols * Band_H then Inner_H - Active_Cols * Band_H else 0);
               Gap_V   : constant Natural :=
                 Natural'Min (26, Natural'Max (Min_Vert_Gap, Extra_H / (Active_Cols - 1)));
               Total_H : constant Natural := Active_Cols * Band_H + (Active_Cols - 1) * Gap_V;
               Start_Y : constant Natural :=
                 Inner_Y + (if Inner_H > Total_H then (Inner_H - Total_H) / 2 else 0);
               Sub_Gap : constant Natural := CuBit.UI_Metrics.Space_S;
            begin
               for I in 1 .. Graph.Node_Total loop
                  declare
                     Col   : constant Column_Index := Graph.Nodes (I).Column;
                     Slot  : constant Natural := Col_Slot (Col);
                     Count : constant Natural := Col_Counts (Col);
                     Idx   : constant Natural := Row_Seen (Col);
                     Avail_W : constant Natural :=
                       (if Count > 1 and then Inner_W > (Count - 1) * Sub_Gap
                        then (Inner_W - (Count - 1) * Sub_Gap) / Count
                        else Inner_W);
                     W     : constant Natural := Natural'Min (Max_Card_W, Avail_W);
                     Row_W : constant Natural := Count * W + (if Count > 1 then (Count - 1) * Sub_Gap else 0);
                     Start_X : constant Natural :=
                       Inner_X + (if Inner_W > Row_W then (Inner_W - Row_W) / 2 else 0);
                     X     : constant Natural := Start_X + Idx * (W + Sub_Gap);
                     Y     : constant Natural := Start_Y + (Slot - 1) * (Band_H + Gap_V);
                  begin
                     Row_Seen (Col) := Idx + 1;
                     Rects (I) := (x => X, y => Y, w => W, h => Band_H);
                  end;
               end loop;
               return;
            end;
         end if;
      end;

      if Active_Cols = 1 then
         Card_W := Natural'Min (Max_Card_W, Natural'Max (Min_Card_W, Inner_W / 2));
         if Card_W > Inner_W then
            Card_W := Inner_W;
         end if;
         Step_X := 0;
      else
         declare
            Avail_Cards : constant Integer :=
              Integer (Inner_W) - Integer ((Active_Cols - 1) * Min_Gap_X);
            Raw_W : constant Natural :=
              (if Avail_Cards > 0 then Natural (Avail_Cards) / Active_Cols else Min_Card_W / 2);
         begin
            Card_W := Natural'Min (Max_Card_W, Raw_W);
            if Card_W < 72 then
               Card_W := Natural'Min (72, Inner_W / Active_Cols);
            end if;
            if Active_Cols > 1 and then Inner_W > Active_Cols * Card_W then
               Step_X := Card_W + (Inner_W - Active_Cols * Card_W) / (Active_Cols - 1);
            else
               Step_X := Card_W + 8;
            end if;
         end;
      end if;

      declare
         Total_Gap_Y : constant Natural := (if Max_Rows > 1 then (Max_Rows - 1) * Gap_Y else 0);
         Raw_H : constant Natural :=
           (if Inner_H > Total_Gap_Y then (Inner_H - Total_Gap_Y) / Max_Rows else Min_Card_H);
      begin
         Card_H := Natural'Min (Max_Card_H, Raw_H);
         if Card_H < 44 then
            Card_H := Natural'Min (44, Inner_H / Max_Rows);
         end if;
      end;

      for I in 1 .. Graph.Node_Total loop
         declare
            Col   : constant Column_Index := Graph.Nodes (I).Column;
            Slot  : constant Natural := Col_Slot (Col);
            Count : constant Natural := Col_Counts (Col);
            Row   : constant Natural := Row_Seen (Col);
            Col_H : constant Natural := Count * Card_H + (if Count > 1 then (Count - 1) * Gap_Y else 0);
            Start_Y : constant Natural :=
              Inner_Y + (if Inner_H > Col_H then (Inner_H - Col_H) / 2 else 0);
            X : constant Natural :=
              (if Active_Cols = 1
               then Inner_X + (if Inner_W > Card_W then (Inner_W - Card_W) / 2 else 0)
               else Inner_X + (Slot - 1) * Step_X);
            Y : constant Natural := Start_Y + Row * (Card_H + Gap_Y);
         begin
            Row_Seen (Col) := Row + 1;
            Rects (I) := (x => X, y => Y, w => Card_W, h => Card_H);
         end;
      end loop;
   end Compute_Layout;

   procedure Draw_H_Segment
     (C      : CuBit.UI.Canvas;
      X1, X2 : Natural;
      Y      : Natural;
      Fill   : CuBit.UI.Color;
      Thick  : Positive;
      Dashed : Boolean)
   is
      Lo : constant Natural := Natural'Min (X1, X2);
      Hi : constant Natural := Natural'Max (X1, X2);
      Pos : Natural := Lo;
   begin
      if Hi <= Lo then
         return;
      end if;
      if not Dashed then
         CuBit.UI.Fill_Rect (C, (x => Lo, y => Y, w => Hi - Lo + 1, h => Thick), Fill);
         return;
      end if;
      while Pos <= Hi loop
         declare
            Seg : constant Natural := Natural'Min (5, Hi - Pos + 1);
         begin
            CuBit.UI.Fill_Rect (C, (x => Pos, y => Y, w => Seg, h => Thick), Fill);
         end;
         Pos := Pos + 8;
      end loop;
   end Draw_H_Segment;

   procedure Draw_V_Segment
     (C      : CuBit.UI.Canvas;
      X      : Natural;
      Y1, Y2 : Natural;
      Fill   : CuBit.UI.Color;
      Thick  : Positive;
      Dashed : Boolean)
   is
      Lo  : constant Natural := Natural'Min (Y1, Y2);
      Hi  : constant Natural := Natural'Max (Y1, Y2);
      Pos : Natural := Lo;
   begin
      if Hi <= Lo then
         return;
      end if;
      if not Dashed then
         CuBit.UI.Fill_Rect (C, (x => X, y => Lo, w => Thick, h => Hi - Lo + 1), Fill);
         return;
      end if;
      while Pos <= Hi loop
         declare
            Seg : constant Natural := Natural'Min (5, Hi - Pos + 1);
         begin
            CuBit.UI.Fill_Rect (C, (x => X, y => Pos, w => Thick, h => Seg), Fill);
         end;
         Pos := Pos + 8;
      end loop;
   end Draw_V_Segment;

   procedure Draw_Arrowhead_Right
     (C    : CuBit.UI.Canvas;
      TipX : Natural;
      TipY : Natural;
      Fill : CuBit.UI.Color)
   is
   begin
      if TipX < 6 or else TipY < 4 then
         return;
      end if;
      for Step in 0 .. 5 loop
         declare
            Half : constant Natural := Step;
            X    : constant Natural := TipX - Step;
         begin
            CuBit.UI.Fill_Rect
              (C,
               (x => X, y => TipY - Half, w => 1, h => 2 * Half + 1),
               Fill);
         end;
      end loop;
   end Draw_Arrowhead_Right;

   procedure Draw_Arrowhead_Down
     (C    : CuBit.UI.Canvas;
      TipX : Natural;
      TipY : Natural;
      Fill : CuBit.UI.Color)
   is
   begin
      if TipX < 4 or else TipY < 6 then
         return;
      end if;
      for Step in 0 .. 5 loop
         declare
            Half : constant Natural := Step;
            Y    : constant Natural := TipY - Step;
         begin
            CuBit.UI.Fill_Rect
              (C,
               (x => TipX - Half, y => Y, w => 2 * Half + 1, h => 1),
               Fill);
         end;
      end loop;
   end Draw_Arrowhead_Down;

   procedure Draw_Edge
     (C      : CuBit.UI.Canvas;
      Colors : CuBit.UI.Theme;
      From_R : CuBit.UI.Rect;
      To_R   : CuBit.UI.Rect;
      State  : Flow_State)
   is
      Active : constant Boolean := Is_Active_Flow (State);
      Fill   : constant CuBit.UI.Color := Flow_Color (Colors, State);
      Thick  : constant Positive := (if Active then 2 else 1);
   begin
      if From_R.w = 0 or else To_R.w = 0 then
         return;
      end if;

      --  Vertical top-to-bottom connector when cards are stacked by stage.
      if To_R.y >= From_R.y + From_R.h + 4 then
         declare
            X1    : constant Natural := From_R.x + From_R.w / 2;
            X2    : constant Natural := To_R.x + To_R.w / 2;
            Y1    : constant Natural := From_R.y + From_R.h + 2;
            Y2    : constant Natural := (if To_R.y > 3 then To_R.y - 3 else To_R.y);
            Mid_Y : Natural;
         begin
            if Y2 <= Y1 + 4 then
               return;
            end if;
            Mid_Y := Y1 + (Y2 - Y1) / 2;

            CuBit.UI.Fill_Rect (C, (x => X1 - 2, y => From_R.y + From_R.h, w => 5, h => 3), Colors.face);
            CuBit.UI.Stroke_Rect (C, (x => X1 - 2, y => From_R.y + From_R.h, w => 5, h => 3), Colors.highlight, Colors.shadow);
            if To_R.y >= 3 then
               CuBit.UI.Fill_Rect (C, (x => X2 - 2, y => To_R.y - 3, w => 5, h => 3), Colors.face);
               CuBit.UI.Stroke_Rect (C, (x => X2 - 2, y => To_R.y - 3, w => 5, h => 3), Colors.highlight, Colors.shadow);
            end if;

            if X1 = X2 then
               Draw_V_Segment (C, X1, Y1, Y2 - 4, Fill, Thick, Dashed => not Active);
            else
               Draw_V_Segment (C, X1, Y1, Mid_Y, Fill, Thick, Dashed => not Active);
               Draw_H_Segment (C, X1, X2, Mid_Y, Fill, Thick, Dashed => not Active);
               Draw_V_Segment (C, X2, Mid_Y, Y2 - 4, Fill, Thick, Dashed => not Active);
            end if;
            Draw_Arrowhead_Down (C, X2, Y2, Fill);
            return;
         end;
      end if;

      declare
         Y1    : constant Natural := From_R.y + From_R.h / 2;
         Y2    : constant Natural := To_R.y + To_R.h / 2;
         X1    : constant Natural := From_R.x + From_R.w + 2;
         X2    : constant Natural := (if To_R.x > 3 then To_R.x - 3 else To_R.x);
         Mid_X : Natural;
      begin
         if X2 <= X1 + 4 then
            return;
         end if;
         Mid_X := X1 + (X2 - X1) / 2;

         --  Small 3D raised port nubs on out-port and in-port edges.
         CuBit.UI.Fill_Rect (C, (x => From_R.x + From_R.w, y => Y1 - 2, w => 3, h => 5), Colors.face);
         CuBit.UI.Stroke_Rect (C, (x => From_R.x + From_R.w, y => Y1 - 2, w => 3, h => 5), Colors.highlight, Colors.shadow);
         if To_R.x >= 3 then
            CuBit.UI.Fill_Rect (C, (x => To_R.x - 3, y => Y2 - 2, w => 3, h => 5), Colors.face);
            CuBit.UI.Stroke_Rect (C, (x => To_R.x - 3, y => Y2 - 2, w => 3, h => 5), Colors.highlight, Colors.shadow);
         end if;

         if Y1 = Y2 then
            Draw_H_Segment (C, X1, X2 - 4, Y1, Fill, Thick, Dashed => not Active);
         else
            Draw_H_Segment (C, X1, Mid_X, Y1, Fill, Thick, Dashed => not Active);
            Draw_V_Segment (C, Mid_X, Y1, Y2, Fill, Thick, Dashed => not Active);
            Draw_H_Segment (C, Mid_X, X2 - 4, Y2, Fill, Thick, Dashed => not Active);
         end if;
         Draw_Arrowhead_Right (C, X2, Y2, Fill);
      end;
   end Draw_Edge;

   procedure Draw_Card
     (C        : CuBit.UI.Canvas;
      Colors   : CuBit.UI.Theme;
      Card     : CuBit.UI.Rect;
      Node     : Topology_Node;
      Selected : Boolean;
      Hovered  : Boolean;
      Focused  : Boolean;
      Icon     : Icon_Object_Access := null)
   is
      Style : constant CuBit.UI.Button_Style :=
        (if Selected then CuBit.UI.Button_Active
         elsif Hovered then CuBit.UI.Button_Hot
         else CuBit.UI.Button_Normal);
      Accent_Fill : constant CuBit.UI.Color := Flow_Color (Colors, Node.State);
      Has_Icon : constant Boolean :=
        Icon /= null and then CuBit.UI.Icons.Is_Loaded (Icon.all) and then Card.w >= 76;
      Icon_Edge : constant Natural :=
        (if Has_Icon then Natural'Min (24, Icon.Max_Edge) else 0);
      Header_X : constant Natural :=
        (if Has_Icon then Card.x + 10 + Icon_Edge + 4 else Card.x + 12);
      Header_W : constant Natural :=
        (if Card.x + Card.w > Header_X + 4 then (Card.x + Card.w) - Header_X - 4 else 0);
      Text_X : constant Natural := Card.x + 12;
      Text_W : constant Natural := (if Card.w > 18 then Card.w - 18 else 0);
      Line_H : constant Natural := CuBit.UI.UI_Text_Height;
      Compact : constant Boolean := Card.h < 64;
      Title_Y : constant Natural := Card.y + (if Compact then 3 else 6);
      Sub_Y   : constant Natural := Title_Y + Line_H + (if Compact then 0 else 2);
      Meter_Y : constant Natural := Sub_Y + Line_H + (if Compact then 2 else 5);
      Title_FG : constant CuBit.UI.Color :=
        (if Selected then Colors.selectionText else Colors.text);
      Sub_FG  : constant CuBit.UI.Color :=
        (if Selected then Colors.selectionText
         elsif Is_Active_Flow (Node.State) then Colors.text
         else Colors.muted);
      Meter_FG : constant CuBit.UI.Color :=
        (if Selected then Colors.selectionText else Colors.muted);
      Card_Clip : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (C, Card);
   begin
      if Card.w < 24 or else Card.h < 24 then
         return;
      end if;

      --  Native 3D beveled button/card frame (raised gradient + bevel).
      CuBit.UI.Draw_Button_Frame (C, Card, Colors, Style);

      --  Left semantic power-flow accent bar inside the card bevel.
      if Card.h > 10 then
         declare
            Bar_Fill : constant CuBit.UI.Color :=
              (if Selected and then Node.State in Charging | On_Battery
               then Colors.selectionText
               else Accent_Fill);
         begin
            CuBit.UI.Fill_Rect
              (Card_Clip,
               (x => Card.x + 4, y => Card.y + 5, w => 4, h => Card.h - 10),
               Bar_Fill);
         end;
      end if;

      --  Selection highlight frame & keyboard focus ring.
      if Selected then
         CuBit.UI.Stroke_Rect
           (Card_Clip,
            (x => Card.x + 1, y => Card.y + 1, w => Card.w - 2, h => Card.h - 2),
            Colors.selection, Colors.selection);
         if Focused then
            CuBit.UI.Draw_Focus_Ring (Card_Clip, Card, Colors);
         end if;
      end if;

      if Has_Icon then
         declare
            Header_H : constant Natural := (Sub_Y + Line_H) - Title_Y;
            Icon_Y   : constant Natural :=
              Title_Y + (if Header_H > Icon_Edge then (Header_H - Icon_Edge) / 2 else 0);
         begin
            CuBit.UI.Icons.Draw_Icon
              (Card_Clip,
               (x => Card.x + 10, y => Icon_Y, w => Icon_Edge, h => Icon_Edge),
               Icon.all,
               Enabled  => Node.State /= Offline,
               Use_Tint => False);
         end;
      end if;

      if Text_W = 0 or else Header_W = 0 then
         return;
      end if;

      --  Line 1: Node title (semibold emphasis).
      CuBit.UI.Draw_Emphasis_Text_Transparent
        (Card_Clip,
         Header_X,
         Title_Y,
         CuBit.UI.Fit_UI_Text (Image (Node.Title), Header_W),
         Title_FG);

      --  Line 2: State / live summary subtitle.
      if Sub_Y + Line_H <= Card.y + Card.h - 4 then
         CuBit.UI.Draw_UI_Text_Transparent
           (Card_Clip,
            Header_X,
            Sub_Y,
            CuBit.UI.Fit_UI_Text (Image (Node.Subtitle), Header_W),
            Sub_FG);
      end if;

      --  Line 3: Optional sunken-well horizontal charge/load bar + label.
      if Node.Has_Meter and then Meter_Y + 9 <= Card.y + Card.h - 4 then
         declare
            Meter_Text : constant String := Image (Node.Meter_Label);
            Label_W    : constant Natural :=
              (if Meter_Text'Length > 0 then CuBit.UI.UI_Text_Width (Meter_Text) + 6 else 0);
            Bar_W      : constant Natural :=
              (if Text_W > Label_W + 16 then Text_W - Label_W else 0);
            Bar_H      : constant Natural := (if Compact then 9 else 10);
            Well       : constant CuBit.UI.Rect :=
              (x => Text_X, y => Meter_Y, w => Bar_W, h => Bar_H);
            Inner_W    : constant Natural := (if Bar_W > 4 then Bar_W - 4 else 0);
            Fill_W     : constant Natural := (Inner_W * Node.Meter_Percent) / 100;
         begin
            if Bar_W >= 16 then
               CuBit.UI.Fill_Rect (Card_Clip, Well, Colors.field);
               CuBit.UI.Stroke_Rect (Card_Clip, Well, Colors.shadow, Colors.highlight);
               if Fill_W > 0 then
                  CuBit.UI.Fill_Rect
                    (Card_Clip,
                     (x => Well.x + 2, y => Well.y + 2, w => Fill_W, h => Bar_H - 4),
                     Accent_Fill);
               end if;
               if Meter_Text'Length > 0 then
                  CuBit.UI.Draw_UI_Text_Transparent
                    (Card_Clip,
                     Well.x + Well.w + 6,
                     (if Meter_Y > 2 then Meter_Y - 2 else Meter_Y),
                     Meter_Text,
                     Meter_FG);
               end if;
            end if;
         end;
      end if;
   end Draw_Card;

   procedure Draw
     (C        : CuBit.UI.Canvas;
      Bounds   : CuBit.UI.Rect;
      Colors   : CuBit.UI.Theme;
      Graph    : Topology_Graph;
      Selected : Natural;
      Hovered  : Natural;
      Focused  : Boolean;
      Rects    : out Node_Rects;
      Icons    : Node_Icon_Lookup := null)
   is
      Clip : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (C, Bounds);
   begin
      Compute_Layout (Graph, Bounds, Rects);
      if CuBit.UI.Is_Empty (Bounds) then
         return;
      end if;

      --  Sunken 3D viewport well for the topology diagram.
      CuBit.UI.Fill_Rect (Clip, Bounds, Colors.field);
      CuBit.UI.Stroke_Rect (Clip, Bounds, Colors.shadow, Colors.highlight);
      if Bounds.w > 2 and then Bounds.h > 2 then
         CuBit.UI.Stroke_Rect
           (Clip,
            (x => Bounds.x + 1, y => Bounds.y + 1, w => Bounds.w - 2, h => Bounds.h - 2),
            Colors.darkShadow, Colors.edge);
      end if;

      if Graph.Node_Total = 0 then
         CuBit.UI.Draw_UI_Text_Transparent
           (Clip,
            Bounds.x + Viewport_Inset,
            Bounds.y + Viewport_Inset,
            "No power topology available.",
            Colors.muted);
         return;
      end if;

      --  Draw directional flow connectors underneath cards.
      for E in 1 .. Graph.Edge_Total loop
         declare
            Edge : constant Topology_Edge := Graph.Edges (E);
         begin
            Draw_Edge (Clip, Colors, Rects (Edge.From), Rects (Edge.To), Edge.State);
         end;
      end loop;

      --  Draw each 3D beveled node card.
      for I in 1 .. Graph.Node_Total loop
         declare
            Node_Icon : constant Icon_Object_Access :=
              (if Icons /= null then Icons (Graph.Nodes (I).Kind) else null);
         begin
            Draw_Card
              (Clip,
               Colors,
               Rects (I),
               Graph.Nodes (I),
               Selected => (I = Selected),
               Hovered  => (I = Hovered),
               Focused  => Focused,
               Icon     => Node_Icon);
         end;
      end loop;
   end Draw;

   procedure Register_Controls
     (Controls : in out CuBit.UI.Controls.Control_Map;
      Base_Id  : CuBit.UI.Controls.Control_ID;
      Bounds   : CuBit.UI.Rect;
      Graph    : Topology_Graph;
      Rects    : Node_Rects)
   is
   begin
      for I in 1 .. Graph.Node_Total loop
         if not CuBit.UI.Is_Empty (Rects (I)) then
            CuBit.UI.Controls.Add_Button
              (Controls,
               Base_Id + CuBit.UI.Controls.Control_ID (I - 1),
               Rects (I),
               Bounds);
         end if;
      end loop;
   end Register_Controls;

   function Hit_Node
     (Graph : Topology_Graph;
      Rects : Node_Rects;
      X, Y  : Natural) return Natural
   is
   begin
      for I in 1 .. Graph.Node_Total loop
         if CuBit.UI.Point_In_Rect (X, Y, Rects (I)) then
            return I;
         end if;
      end loop;
      return 0;
   end Hit_Node;

   function Next_Node
     (Graph     : Topology_Graph;
      Rects     : Node_Rects;
      Current   : Natural;
      Direction : CuBit.UI.Arrow_Direction) return Natural
   is
      Best      : Natural := 0;
      Best_Dist : Natural := Natural'Last;
      Cur_X     : Natural;
      Cur_Y     : Natural;
   begin
      if Graph.Node_Total = 0 then
         return 0;
      end if;
      if Current = 0 or else Current > Graph.Node_Total then
         return 1;
      end if;
      Cur_X := Rects (Current).x + Rects (Current).w / 2;
      Cur_Y := Rects (Current).y + Rects (Current).h / 2;

      for I in 1 .. Graph.Node_Total loop
         if I /= Current and then not CuBit.UI.Is_Empty (Rects (I)) then
            declare
               X_Mid   : constant Natural := Rects (I).x + Rects (I).w / 2;
               Y_Mid   : constant Natural := Rects (I).y + Rects (I).h / 2;
               Primary : Natural := 0;
               Cross   : Natural := 0;
               Match   : Boolean := False;
            begin
               case Direction is
                  when CuBit.UI.Arrow_Left =>
                     if X_Mid < Cur_X then
                        Match := True;
                        Primary := Cur_X - X_Mid;
                        Cross := (if Y_Mid >= Cur_Y then Y_Mid - Cur_Y else Cur_Y - Y_Mid);
                     end if;
                  when CuBit.UI.Arrow_Right =>
                     if X_Mid > Cur_X then
                        Match := True;
                        Primary := X_Mid - Cur_X;
                        Cross := (if Y_Mid >= Cur_Y then Y_Mid - Cur_Y else Cur_Y - Y_Mid);
                     end if;
                  when CuBit.UI.Arrow_Up =>
                     if Y_Mid < Cur_Y then
                        Match := True;
                        Primary := Cur_Y - Y_Mid;
                        Cross := (if X_Mid >= Cur_X then X_Mid - Cur_X else Cur_X - X_Mid);
                     end if;
                  when CuBit.UI.Arrow_Down =>
                     if Y_Mid > Cur_Y then
                        Match := True;
                        Primary := Y_Mid - Cur_Y;
                        Cross := (if X_Mid >= Cur_X then X_Mid - Cur_X else Cur_X - X_Mid);
                     end if;
               end case;
               if Match then
                  declare
                     Score : constant Natural := Primary + Cross * 4;
                  begin
                     if Score < Best_Dist then
                        Best_Dist := Score;
                        Best := I;
                     end if;
                  end;
               end if;
            end;
         end if;
      end loop;

      if Best /= 0 then
         return Best;
      end if;
      return Current;
   end Next_Node;

end CuBit.UI.Power_Topology;
