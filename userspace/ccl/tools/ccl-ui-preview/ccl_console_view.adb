with CCL.Console_Prelude;
with CCL.Held_Texts;
with CCL.Interactive;
with CCL_FS_Watches;
with CuBit.UI_Metrics;
with CuBit.UI.Machined_LUTs;
with CuBit.UI.Trust_Chain_View;
with CuBit.UI.Widgets;
with CCL_Wifi;
with CCL_Secrets;
with CCL.Hints;
with CCL.Highlighting;
with CCL.Image_Store;
with CCL.Literal_Tables;
with CCL.Presentations;
with CCL.Types;
with CCL.Types.Shapes;
with CCL.Units;
with CCL.VM;
with CuBit.Protocols.Stream_Connections;

with CCL_Result_Copy;
package body CCL_Console_View is
   use type CCL.Interfaces.Console.Notation;
   use type CCL.Interfaces.Console.Theme;
   use type CCL.IPC.Ring_Mode;
   use type CCL.IPC.Producers_Mode;
   use type CCL.IPC.Consumers_Mode;
   use type CuBit.Protocols.Stream_Connections.Connector_Direction;
   use type CCL.Language.Views.Surface;
   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;
   use type Interfaces.Integer_64;
   use type CCL.Language.Interpretation_Status;
   use type CCL.Language.Static_Type;
   use type CCL.Highlighting.Token_Class;
   use type CCL.Highlighting.Form_State;
   use type CCL.Presentations.Form;
   use type CCL.Sessions.Watch_Kind;
   use type CCL.VM.Value_Kind;
   package Edit renames CuBit.UI.Editor;
   package HL renames CCL.Highlighting;
   package LUT renames CuBit.UI.Machined_LUTs;
   package NG renames CuBit.UI.Node_Graphs;

   ---------------------------------------------------------------------------
   --  The console's own surfaces, one palette per theme (console.theme):
   --  Midnight, the terminal's dark identity, and Daylight. Every colour is
   --  named here; drawing reads the current theme's.
   ---------------------------------------------------------------------------
   type Palette is record
      Background : Color;
      Header_Top : Color;
      Header_Bottom : Color;
      Card : Color;
      Card_Hover : Color;
      Dock : Color;
      Edge : Color;
      Ink : Color;
      Muted : Color;
      Faint : Color;
      Accent : Color;
      Good : Color;
      Danger : Color;
      Selection : Color;
      Popup : Color;
      Popup_Selected : Color;
      Tooltip : Color;
      Form_Color : Color;
      Operator_Color : Color;
      Host_Color : Color;
      Type_Color : Color;
      Call_Color : Color;
      Number_Color : Color;
      Boolean_Color : Color;
      String_Color : Color;
      Comment_Color : Color;
   end record;
   PALETTES : constant array (CCL.Interfaces.Console.Theme) of Palette :=
     [CCL.Interfaces.Console.Midnight =>
        (
         Background => 16#11161E#,
         Header_Top => 16#1D2532#,
         Header_Bottom => 16#151C26#,
         Card => 16#171E28#,
         Card_Hover => 16#1E2836#,
         Dock => 16#151C26#,
         Edge => 16#2C384A#,
         Ink => 16#DCE5F0#,
         Muted => 16#7D8DA3#,
         Faint => 16#455369#,
         Accent => 16#58B8F6#,
         Good => 16#5FD6A8#,
         Danger => 16#F06E7B#,
         Selection => 16#213D61#,
         Popup => 16#19212E#,
         Popup_Selected => 16#25446B#,
         Tooltip => 16#1E2736#,
         Form_Color => 16#C18CE8#,
         Operator_Color => 16#7AD4F2#,
         Host_Color => 16#58B8F6#,
         Type_Color => 16#F2BF60#,
         Call_Color => 16#7BA6F7#,
         Number_Color => 16#F28D6C#,
         Boolean_Color => 16#F292A6#,
         String_Color => 16#B5DF85#,
         Comment_Color => 16#5E6D85#),
      CCL.Interfaces.Console.Daylight =>
        (
         Background => 16#E7ECF2#,
         Header_Top => 16#F7F9FC#,
         Header_Bottom => 16#E5EBF3#,
         Card => 16#FAFBFD#,
         Card_Hover => 16#EEF4FB#,
         Dock => 16#ECF1F7#,
         Edge => 16#BFCBD9#,
         Ink => 16#19222E#,
         Muted => 16#57657A#,
         Faint => 16#8B99AD#,
         Accent => 16#126CC4#,
         Good => 16#0E865F#,
         Danger => 16#C43445#,
         Selection => 16#CBE0FA#,
         Popup => 16#FAFBFD#,
         Popup_Selected => 16#D4E6FA#,
         Tooltip => 16#F5F8FC#,
         Form_Color => 16#7E3BB8#,
         Operator_Color => 16#0C7290#,
         Host_Color => 16#126CC4#,
         Type_Color => 16#9C6005#,
         Call_Color => 16#2855C2#,
         Number_Color => 16#B85118#,
         Boolean_Color => 16#B52C52#,
         String_Color => 16#317B12#,
         Comment_Color => 16#7A889E#)];
   Current_Theme : CCL.Interfaces.Console.Theme := CCL.Interfaces.Console.Midnight;
   function BACKGROUND return Color is (PALETTES (Current_Theme).Background);
   function HEADER_TOP return Color is (PALETTES (Current_Theme).Header_Top);
   function HEADER_BOTTOM return Color is (PALETTES (Current_Theme).Header_Bottom);
   function CARD return Color is (PALETTES (Current_Theme).Card);
   function CARD_HOVER return Color is (PALETTES (Current_Theme).Card_Hover);
   function DOCK return Color is (PALETTES (Current_Theme).Dock);
   function EDGE return Color is (PALETTES (Current_Theme).Edge);
   function INK return Color is (PALETTES (Current_Theme).Ink);
   function MUTED return Color is (PALETTES (Current_Theme).Muted);
   function FAINT return Color is (PALETTES (Current_Theme).Faint);
   function ACCENT return Color is (PALETTES (Current_Theme).Accent);
   function GOOD return Color is (PALETTES (Current_Theme).Good);
   function DANGER return Color is (PALETTES (Current_Theme).Danger);
   function SELECTION return Color is (PALETTES (Current_Theme).Selection);
   function POPUP return Color is (PALETTES (Current_Theme).Popup);
   function POPUP_SELECTED return Color is (PALETTES (Current_Theme).Popup_Selected);
   function TOOLTIP return Color is (PALETTES (Current_Theme).Tooltip);
   function FORM_COLOR return Color is (PALETTES (Current_Theme).Form_Color);
   function OPERATOR_COLOR return Color is (PALETTES (Current_Theme).Operator_Color);
   function HOST_COLOR return Color is (PALETTES (Current_Theme).Host_Color);
   function TYPE_COLOR return Color is (PALETTES (Current_Theme).Type_Color);
   function CALL_COLOR return Color is (PALETTES (Current_Theme).Call_Color);
   function NUMBER_COLOR return Color is (PALETTES (Current_Theme).Number_Color);
   function BOOLEAN_COLOR return Color is (PALETTES (Current_Theme).Boolean_Color);
   function STRING_COLOR return Color is (PALETTES (Current_Theme).String_Color);
   function COMMENT_COLOR return Color is (PALETTES (Current_Theme).Comment_Color);

   --  Parentheses take their colour from their depth.
   type Rainbow_Index is mod 6;
   RAINBOW : constant array (Rainbow_Index) of Color :=
     [16#FFD866#, 16#C792EA#, 16#5CC8FF#, 16#7EE0B5#, 16#F78C6C#, 16#FF9CAC#];

   function Mark_Color (Item : HL.Mark) return Color is
     (case Item.Class is
         when HL.Whitespace | HL.Name => INK,
         when HL.Comment => COMMENT_COLOR,
         when HL.Delimiter => RAINBOW (Rainbow_Index'Mod (Item.Depth)),
         when HL.Mismatch | HL.Unterminated => DANGER,
         when HL.Special_Form => FORM_COLOR,
         when HL.Operator => OPERATOR_COLOR,
         when HL.Host_Operation => HOST_COLOR,
         when HL.Type_Name => TYPE_COLOR,
         when HL.Call_Name => CALL_COLOR,
         when HL.Number => NUMBER_COLOR,
         when HL.Boolean_Literal => BOOLEAN_COLOR,
         when HL.Text_Literal => STRING_COLOR);

   ---------------------------------------------------------------------------
   --  Geometry
   ---------------------------------------------------------------------------
   function Column_Width return Positive is (Positive'Max (1, Code_Text_Width ("M")));
   function Line_Height return Positive is (Code_Text_Height + 3);
   --  From the UI em (CuBit.UI_Metrics).
   HEADER_HEIGHT  : constant := CuBit.UI_Metrics.Control_Height + CuBit.UI_Metrics.Space_S + 1;
   STATUS_HEIGHT  : constant := CuBit.UI_Metrics.Compact_Row_Height;
   MARGIN         : constant := CuBit.UI_Metrics.Space_L + CuBit.UI_Metrics.Space_XS;
   CARD_PADDING   : constant := CuBit.UI_Metrics.Space_M;
   CARD_GAP       : constant := CuBit.UI_Metrics.Space_M;
   GUTTER         : constant := 4;    --  the status bar on a card's left edge
   PROMPT_COLUMNS : constant := 3;    --  "> " plus breathing room
   MAXIMUM_INPUT_ROWS : constant := 12;
   WHEEL_ROWS     : constant := 3;
   TOOLTIP_PADDING : constant := CuBit.UI_Metrics.Tooltip_Padding + 1;
   POPUP_COLUMNS  : constant := 44;

   type Geometry is record
      Header, Transcript, Dock, Input, Status : Rect;
      Columns : Positive := 1;    --  input text columns
      Card_Columns : Positive := 1;
   end record;

   --  Rows of Text wrapped at Columns, counting line breaks.
   function Row_Count (Text : String; Columns : Positive) return Positive is
      Rows : Positive := 1;
      Column : Natural := 0;
   begin
      for C of Text loop
         if C = ASCII.LF then
            Rows := Rows + 1; Column := 0;
         elsif Column = Columns then
            Rows := Rows + 1; Column := 1;
         else
            Column := Column + 1;
         end if;
      end loop;
      return Rows;
   end Row_Count;

   --  Where the cursor before character Position (1-based, up to
   --  Text'Length + 1) sits in the wrapped text.
   procedure Locate
     (Text : String; Columns : Positive; Position : Positive;
      Row, Column : out Natural)
   is
   begin
      Row := 0; Column := 0;
      for I in 1 .. Natural'Min (Position - 1, Text'Length) loop
         if Text (Text'First + I - 1) = ASCII.LF then
            Row := Row + 1; Column := 0;
         elsif Column = Columns then
            Row := Row + 1; Column := 1;
         else
            Column := Column + 1;
         end if;
      end loop;
      if Column = Columns and then Position <= Text'Length and then
        Text (Text'First + Position - 1) /= ASCII.LF
      then
         Row := Row + 1; Column := 0;
      end if;
   end Locate;

   --  The cursor position nearest to (Row, Column) in the wrapped text.
   function Position_At
     (Text : String; Columns : Positive; Row, Column : Natural) return Positive
   is
      R, C : Natural := 0;
   begin
      for I in 1 .. Text'Length loop
         if R = Row and then (C >= Column or else Text (Text'First + I - 1) = ASCII.LF) then
            return I;
         elsif R > Row then
            return I - 1;
         end if;
         if Text (Text'First + I - 1) = ASCII.LF then
            R := R + 1; C := 0;
         elsif C = Columns then
            R := R + 1; C := 1;
         else
            C := C + 1;
         end if;
      end loop;
      return Text'Length + 1;
   end Position_At;

   SCROLLBAR_WIDTH : constant := 16;
   SCROLLBAR_CONTROL_ID : constant CuBit.UI.Controls.Control_ID := 1;

   function Scrollbar_Theme return CuBit.UI.Theme is
      T : CuBit.UI.Theme :=
        (if Current_Theme = CCL.Interfaces.Console.Daylight
         then CuBit.UI.CuBit_Alloy
         else CuBit.UI.CuBit_Alloy_Dark);
   begin
      T.accent := ACCENT;
      return T;
   end Scrollbar_Theme;

   function Mix_Color (A, B : Color; Weight_A : Natural) return Color is
      WA : constant Natural := Natural'Min (Weight_A, 100);
      WB : constant Natural := 100 - WA;
      AR : constant Natural := Natural ((Interfaces.Unsigned_32 (A) / 65536) mod 256);
      AG : constant Natural := Natural ((Interfaces.Unsigned_32 (A) / 256) mod 256);
      AB : constant Natural := Natural (Interfaces.Unsigned_32 (A) mod 256);
      BR : constant Natural := Natural ((Interfaces.Unsigned_32 (B) / 65536) mod 256);
      BG : constant Natural := Natural ((Interfaces.Unsigned_32 (B) / 256) mod 256);
      BB : constant Natural := Natural (Interfaces.Unsigned_32 (B) mod 256);
      R  : constant Interfaces.Unsigned_32 := Interfaces.Unsigned_32 ((AR * WA + BR * WB) / 100);
      G  : constant Interfaces.Unsigned_32 := Interfaces.Unsigned_32 ((AG * WA + BG * WB) / 100);
      Bl : constant Interfaces.Unsigned_32 := Interfaces.Unsigned_32 ((AB * WA + BB * WB) / 100);
   begin
      return Color (R * 65536 + G * 256 + Bl);
   end Mix_Color;

   --  Precomputed soft penumbra drop shadow for cards, popups and tooltips.
   --  Iterates only the 4 exterior strips (zero interior pixels visited).
   procedure Draw_Soft_Shadow
     (C        : Canvas;
      Area     : Rect;
      Elevated : Boolean := False)
   is
      use type Interfaces.Unsigned_8;
      Light  : constant Boolean := Current_Theme = CCL.Interfaces.Console.Daylight;
      Active : constant Rect := Clamp_Rect (C, (0, 0, C.width, C.height));
      Spread : constant Positive := LUT.Inactive_Shadow_Spread;
      DY     : constant Natural :=
        (if Elevated then LUT.Active_Shadow_Offset_Y else LUT.Inactive_Shadow_Offset_Y);
      Peak   : constant Interfaces.Unsigned_8 :=
        (if Elevated then (if Light then 64 else 120)
         else (if Light then 32 else 74));
      S_Col  : constant Color := 16#080C12#;
      FX     : constant Integer := Integer (Area.x);
      FY     : constant Integer := Integer (Area.y);
      RX1    : constant Integer := FX + Integer (Area.w) - 1;
      BY1    : constant Integer := FY + Integer (Area.h) - 1;
      RY0    : constant Integer := FY + Integer (DY);
      RY1    : constant Integer := RY0 + Integer (Area.h) - 1;
      OX0    : constant Integer := Integer'Max (Integer (Active.x), FX - Spread);
      OY0    : constant Integer := Integer'Max (Integer (Active.y), RY0 - Spread);
      OX1    : constant Integer := Integer'Min (Integer (Active.x + Active.w) - 1, RX1 + Spread);
      OY1    : constant Integer := Integer'Min (Integer (Active.y + Active.h) - 1, RY1 + Spread);

      procedure Blend_Band (X0, Y0, X1, Y1 : Integer) is
         CX0 : constant Integer := Integer'Max (OX0, X0);
         CY0 : constant Integer := Integer'Max (OY0, Y0);
         CX1 : constant Integer := Integer'Min (OX1, X1);
         CY1 : constant Integer := Integer'Min (OY1, Y1);
         DX_Out, DY_Out : Integer;
         Norm, A : Interfaces.Unsigned_8;
      begin
         if CX0 > CX1 or else CY0 > CY1 then
            return;
         end if;
         for PY in CY0 .. CY1 loop
            if PY < RY0 then DY_Out := RY0 - PY;
            elsif PY > RY1 then DY_Out := PY - RY1;
            else DY_Out := 0; end if;
            for PX in CX0 .. CX1 loop
               if PX < FX then DX_Out := FX - PX;
               elsif PX > RX1 then DX_Out := PX - RX1;
               else DX_Out := 0; end if;
               if DX_Out = 0 and then DY_Out > 0 and then DY_Out <= Spread then
                  Norm := LUT.Shadow_Edge_Alpha (False, DY_Out - 1);
               elsif DY_Out = 0 and then DX_Out > 0 and then DX_Out <= Spread then
                  Norm := LUT.Shadow_Edge_Alpha (False, DX_Out - 1);
               elsif DX_Out > 0 and then DY_Out > 0 and then DX_Out <= Spread and then DY_Out <= Spread then
                  Norm := LUT.Shadow_Corner_Alpha (False, DY_Out - 1, DX_Out - 1);
               else
                  Norm := 0;
               end if;
               A := LUT.Scale_Alpha (Norm, Peak);
               if A > 0 then
                  Blend_Pixel (C, Natural (PX), Natural (PY), S_Col, A);
               end if;
            end loop;
         end loop;
      end Blend_Band;
   begin
      if Is_Empty (Area) or else Is_Empty (Active) or else OX0 > OX1 or else OY0 > OY1 then
         return;
      end if;
      Blend_Band (OX0, OY0, OX1, FY - 1);
      Blend_Band (OX0, BY1 + 1, OX1, OY1);
      Blend_Band (OX0, FY, FX - 1, BY1);
      Blend_Band (RX1 + 1, FY, OX1, BY1);
   end Draw_Soft_Shadow;

   --  Precomputed AA rounded machined surface (zero floats, clip-exact).
   procedure Draw_Rounded_Surface
     (C           : Canvas;
      Area        : Rect;
      Radius      : LUT.Corner_Radius;
      Fill_Top    : Color;
      Fill_Bottom : Color;
      Border_Col  : Color;
      Top_Hi      : Color;
      Has_Top_Hi  : Boolean := True)
   is
      R : constant Natural := Natural (Radius);
      W : constant Natural := Area.w;
      H : constant Natural := Area.h;
      use type Interfaces.Unsigned_8;
      procedure Corner_Px (CX, CY : Natural; CR, CC : LUT.Corner_Coord; Row_Fill : Color) is
         Sample : constant LUT.Corner_Sample := LUT.Corner (Radius, CR, CC);
         Fg     : Color;
      begin
         if Sample.Outer = 0 then
            return;
         elsif Sample.Inner = 255 then
            Set_Pixel (C, CX, CY, Row_Fill);
         elsif Sample.Inner = 0 then
            if Sample.Outer = 255 then
               Set_Pixel (C, CX, CY, Border_Col);
            else
               Blend_Pixel (C, CX, CY, Border_Col, Sample.Outer);
            end if;
         else
            --  Pre-mix fill and border inside the covered subpixels, then blend once.
            Fg := Mix_Color (Row_Fill, Border_Col,
                             (Natural (Sample.Inner) * 100) / Natural (Sample.Outer));
            if Sample.Outer = 255 then
               Set_Pixel (C, CX, CY, Fg);
            else
               Blend_Pixel (C, CX, CY, Fg, Sample.Outer);
            end if;
         end if;
      end Corner_Px;
   begin
      if W < 2 * R + 2 or else H < 2 * R + 2 then
         Fill_Rect (C, Area, Fill_Top);
         Stroke_Rect (C, Area, Border_Col, Border_Col);
         return;
      end if;
      --  Horizontal top/bottom border spans
      Fill_Rect (C, (Area.x + R, Area.y, W - 2 * R, 1), Border_Col);
      Fill_Rect (C, (Area.x + R, Area.y + H - 1, W - 2 * R, 1), Border_Col);
      --  Vertical left/right border spans
      Fill_Rect (C, (Area.x, Area.y + R, 1, H - 2 * R), Border_Col);
      Fill_Rect (C, (Area.x + W - 1, Area.y + R, 1, H - 2 * R), Border_Col);
      --  Interior fill (satin vertical gradient or flat)
      if Fill_Top = Fill_Bottom then
         Fill_Rect (C, (Area.x + R, Area.y + 1, W - 2 * R, R - 1), Fill_Top);
         Fill_Rect (C, (Area.x + 1, Area.y + R, W - 2, H - 2 * R), Fill_Top);
         Fill_Rect (C, (Area.x + R, Area.y + H - R, W - 2 * R, R - 1), Fill_Bottom);
      else
         Fill_Vertical_Gradient (C, (Area.x + R, Area.y + 1, W - 2 * R, R - 1), Fill_Top, Fill_Top);
         Fill_Vertical_Gradient (C, (Area.x + 1, Area.y + R, W - 2, H - 2 * R), Fill_Top, Fill_Bottom);
         Fill_Rect (C, (Area.x + R, Area.y + H - R, W - 2 * R, R - 1), Fill_Bottom);
      end if;
      --  Crisp 1px inner top specular highlight
      if Has_Top_Hi and then W > 2 * R + 2 then
         Fill_Rect (C, (Area.x + R, Area.y + 1, W - 2 * R, 1), Top_Hi);
      end if;
      --  Four AA corners
      for Row in 0 .. R - 1 loop
         for Col in 0 .. R - 1 loop
            Corner_Px (Area.x + Col, Area.y + Row, Row, Col, Fill_Top);
            Corner_Px (Area.x + W - 1 - Col, Area.y + Row, Row, Col, Fill_Top);
            Corner_Px (Area.x + Col, Area.y + H - 1 - Row, Row, Col, Fill_Bottom);
            Corner_Px (Area.x + W - 1 - Col, Area.y + H - 1 - Row, Row, Col, Fill_Bottom);
         end loop;
      end loop;
   end Draw_Rounded_Surface;

   function Layout (Bounds : Rect; Input : String) return Geometry is
      G : Geometry;
      CW : constant Positive := Column_Width;
      Inner : constant Natural := (if Bounds.w > 2 * MARGIN then Bounds.w - 2 * MARGIN else 1);
      Card_Inner : constant Natural :=
        (if Inner > SCROLLBAR_WIDTH + 4 then Inner - SCROLLBAR_WIDTH - 4 else 1);
      Rows : Positive;
      Dock_Height : Natural;
      Status_H : Natural;
   begin
      G.Columns := Positive'Max (8, (if Inner > PROMPT_COLUMNS * CW + 2 * CARD_PADDING
                                     then (Inner - PROMPT_COLUMNS * CW - 2 * CARD_PADDING) / CW else 1));
      G.Card_Columns := Positive'Max (8, (if Card_Inner > GUTTER + 2 * CARD_PADDING + 4 * CW
                                          then (Card_Inner - GUTTER - 2 * CARD_PADDING) / CW - 2 else 1));
      Rows := Positive'Min (MAXIMUM_INPUT_ROWS, Row_Count (Input, G.Columns));
      Dock_Height := Rows * Line_Height + 2 * CARD_PADDING + STATUS_HEIGHT + 2;
      G.Header := (Bounds.x, Bounds.y, Bounds.w, Natural'Min (HEADER_HEIGHT, Bounds.h));
      Dock_Height := Natural'Min (Dock_Height, (if Bounds.h > G.Header.h then Bounds.h - G.Header.h else 0));
      Status_H := Natural'Min (STATUS_HEIGHT, Dock_Height);
      G.Dock := (Bounds.x, Bounds.y + Bounds.h - Dock_Height, Bounds.w, Dock_Height);
      G.Transcript := (Bounds.x, Bounds.y + G.Header.h, Bounds.w,
                       (if G.Dock.y > Bounds.y + G.Header.h then G.Dock.y - Bounds.y - G.Header.h else 0));
      G.Input := (Bounds.x + MARGIN + PROMPT_COLUMNS * CW + CARD_PADDING, G.Dock.y + CARD_PADDING + 2,
                  G.Columns * CW, Rows * Line_Height);
      G.Status := (Bounds.x + MARGIN, G.Dock.y + Dock_Height - Status_H,
                   Inner, Status_H);
      return G;
   end Layout;

   function Image (Value : Natural) return String is
     (Natural'Image (Value) (2 .. Natural'Image (Value)'Last));

   --  1234567 -> "1,234,567"
   function Grouped (Value : Natural) return String is
      Digits_Image : constant String := Image (Value);
   begin
      if Digits_Image'Length <= 3 then return Digits_Image; end if;
      return Grouped (Value / 1000) & "," & Digits_Image (Digits_Image'Last - 2 .. Digits_Image'Last);
   end Grouped;

   function Elapsed_Seconds (Milliseconds : Interfaces.Unsigned_64) return String is
     (Natural'Image (Natural (Interfaces.Unsigned_64'Min (Milliseconds / 1_000, 3_600))) & "s");

   function Elapsed_Image (Milliseconds : Interfaces.Unsigned_64) return String is
     (if Milliseconds = 0 then "<1 ms"
      elsif Milliseconds < 10_000 then Image (Natural (Milliseconds)) & " ms"
      else Image (Natural (Interfaces.Unsigned_64'Min (Milliseconds / 1000, 999_999))) & " s");

   function Signature_Image (S : CCL.Catalog.Completion.Suggestion) return String
     renames CCL.Completions.Signature_Image;

   ---------------------------------------------------------------------------
   --  Lifecycle
   ---------------------------------------------------------------------------
   procedure Replace_Catalog (State : in out View_State; Catalog : CCL.Catalog.Interface_Catalog) is
   begin
      CCL.Sessions.Replace_Catalog (State.Session, Catalog);
      State.Visible_Interfaces := CCL.Catalog.Length (Catalog);
   end Replace_Catalog;

   procedure Initialize
     (State : out View_State; Catalog : CCL.Catalog.Interface_Catalog)
   is
      Accepted : Boolean;
   begin
      CCL.Sessions.Initialize (State.Session, Catalog);
      State.Meta := [others => <>];
      Edit.Initialize (State.Input, "", Accepted);
      Edit.Initialize (State.Draft, "", Accepted);
      State.Recalled := 0;
      State.Visible_Interfaces := CCL.Catalog.Length (Catalog);
      State.Scroll := 0;
      State.Scroll_Limit := 0;
      State.Page := 1;
      State.Columns := 80;
      State.Hit_Total := 0;
      State.Pointer_X := 0;
      State.Pointer_Y := 0;
      State.Pointer_Known := False;
      State.Hovered := 0;
      State.Selecting := False;
      State.Candidate_Total := 0;
      State.Matches_Beyond := False;
      State.Selected := 1;
      State.Popup_Open := False;
      State.Prefix_Length := 0;
      State.Signature_Visible := False;
   end Initialize;

   function Example (Index : Example_Index) return String is
     (case Index is
         when 1 => "(+ 20 22)",
         when 2 => "(sort (list 5 3 9 1))",
         when 3 => "(upper (concat ""cubit "" ""console""))",
         when 4 => "(clock.monotonic-ms)",
         when 5 => "(length (logs.recent ""desktop""))",
         when 6 => ":env");

   ---------------------------------------------------------------------------
   --  Completion
   ---------------------------------------------------------------------------
   --  Completion is CCL.Completions' (shared with the Observatory); the
   --  view keeps only which candidate is selected and whether the list shows.
   procedure Refresh_Completion (State : in out View_State; Explicit : Boolean) is
      Text : constant String := Edit.Content (State.Input);
      Cursor : constant Positive := Edit.Cursor (State.Input);
      Found : CCL.Completions.Result;
   begin
      State.Candidate_Total := 0;
      State.Matches_Beyond := False;
      State.Signature_Visible := False;
      State.Prefix_Length := 0;
      if Edit.Selection_First (State.Input) /= Edit.Selection_Last (State.Input) then
         State.Popup_Open := False;
         return;
      end if;
      CCL.Sessions.Complete_At
        (State.Session, Text (Text'First .. Text'First + Cursor - 2),
         (if Cursor <= Text'Length then Text (Text'First + Cursor - 1) else ' '), Found);
      State.Prefix_Length := Found.Prefix_Length;
      State.Matches_Beyond := Found.Beyond;
      State.Signature := Found.Signature;
      State.Signature_Visible := Found.Signature_Visible;
      State.Signature_Origin := Found.Signature_Origin;
      for I in 1 .. Found.Count loop
         State.Candidates (I) :=
           (Suggestion => Found.Candidates (I).Suggestion,
            Origin => (case Found.Candidates (I).Origin is
                          when CCL.Completions.Host_Operation => Host_Candidate,
                          when CCL.Completions.Builtin => Builtin_Candidate,
                          when CCL.Completions.Form => Form_Candidate));
      end loop;
      State.Candidate_Total := Found.Count;
      State.Popup_Open := State.Candidate_Total > 0 and then (Explicit or else State.Prefix_Length > 0);
      if State.Selected > State.Candidate_Total then State.Selected := 1; end if;
   end Refresh_Completion;

   procedure Accept_Candidate (State : in out View_State; Index : Positive) is
      Changed : Boolean;
   begin
      if Index > State.Candidate_Total then return; end if;
      declare
         S : CCL.Catalog.Completion.Suggestion renames State.Candidates (Index).Suggestion;
         Text : constant String := Edit.Content (State.Input);
         Cursor : constant Positive := Edit.Cursor (State.Input);
         Follows_Space : constant Boolean :=
           Cursor <= Text'Length and then Text (Cursor) in ' ' | ')' | ASCII.LF;
      begin
         if S.Length > State.Prefix_Length then
            Edit.Insert (State.Input, S.Name (State.Prefix_Length + 1 .. S.Length), Changed);
         end if;
         if not Follows_Space then Edit.Insert (State.Input, " ", Changed); end if;
      end;
      State.Popup_Open := False;
      State.Recalled := 0;
   end Accept_Candidate;

   ---------------------------------------------------------------------------
   --  Events
   ---------------------------------------------------------------------------
   function Hit_At (State : View_State; X, Y : Natural) return Hit_Count is
   begin
      --  Later regions are drawn on top (popup, tooltip), so search backwards.
      for I in reverse 1 .. State.Hit_Total loop
         if Point_In_Rect (X, Y, State.Hits (I).Area) then return I; end if;
      end loop;
      return 0;
   end Hit_At;

   function Rects_Intersect (A, B : Rect) return Boolean is
     (not Is_Empty (A) and then not Is_Empty (B)
      and then A.x < B.x + B.w and then B.x < A.x + A.w
      and then A.y < B.y + B.h and then B.y < A.y + A.h);

   function Intersect_Rect (A, B : Rect) return Rect is
      L, T, R, Bt : Natural;
   begin
      if not Rects_Intersect (A, B) then
         return (others => 0);
      end if;
      L := Natural'Max (A.x, B.x);
      T := Natural'Max (A.y, B.y);
      R := Natural'Min (A.x + A.w, B.x + B.w);
      Bt := Natural'Min (A.y + A.h, B.y + B.h);
      return (x => L, y => T, w => R - L, h => Bt - T);
   end Intersect_Rect;

   procedure Mark_Damage (State : in out View_State; Area : Rect) is
   begin
      if not Is_Empty (Area) then
         State.Pending_Damage :=
           (if Is_Empty (State.Pending_Damage) then Area
            else Union_Rect (State.Pending_Damage, Area));
      end if;
   end Mark_Damage;

   procedure Invalidate_All (State : in out View_State) is
   begin
      State.Damage_Full := True;
      State.Layout_Dirty := True;
   end Invalidate_All;

   function Take_Damage
     (State : in out View_State; Bounds : CuBit.UI.Rect) return CuBit.UI.Rect
   is
      Result : Rect;
   begin
      if Is_Empty (Bounds) then
         return (others => 0);
      end if;
      if State.Damage_Full or else Bounds /= State.Last_Bounds then
         State.Damage_Full := False;
         State.Pending_Damage := (others => 0);
         return Bounds;
      end if;
      Result := Intersect_Rect (State.Pending_Damage, Bounds);
      State.Pending_Damage := (others => 0);
      return Result;
   end Take_Damage;

   --  Screen-space damage box of node Idx (including shadow, port sockets, and
   --  the convex-hull bounds of every incoming & outgoing Bezier wire).
   function Node_Damage_Rect (State : View_State; Idx : Positive) return Rect is
      Bounds : constant Rect := State.Last_Transcript;
      Count  : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
      Total  : Rect := (others => 0);

      procedure Include_Box (X0, Y0, X1, Y1 : Integer) is
         CL : constant Integer := Integer'Max (Integer (Bounds.x), X0);
         CT : constant Integer := Integer'Max (Integer (Bounds.y), Y0);
         CR : constant Integer := Integer'Min (Integer (Bounds.x + Bounds.w), X1);
         CB : constant Integer := Integer'Min (Integer (Bounds.y + Bounds.h), Y1);
      begin
         if CL < CR and then CT < CB then
            Total := Union_Rect (Total, (Natural (CL), Natural (CT), Natural (CR - CL), Natural (CB - CT)));
         end if;
      end Include_Box;

      procedure Include_Wire (U_Idx, V_Idx : Positive; Dep_Slot : Positive) is
         X1 : constant Integer :=
           NG.World_To_Screen_X (State.Graph_View, Bounds,
             State.Meta (U_Idx).Graph_X + Integer (State.Meta (U_Idx).Graph_W));
         Y1 : constant Integer :=
           NG.World_To_Screen_Y (State.Graph_View, Bounds,
             State.Meta (U_Idx).Graph_Y + Integer (State.Meta (U_Idx).Graph_H) / 2);
         X2 : constant Integer :=
           NG.World_To_Screen_X (State.Graph_View, Bounds, State.Meta (V_Idx).Graph_X);
         Y2 : constant Integer :=
           NG.World_To_Screen_Y (State.Graph_View, Bounds,
             State.Meta (V_Idx).Graph_Y + 42 + (Dep_Slot - 1) * 18);
         DX : constant Integer :=
           (if X2 >= X1 then Integer'Max (16, Integer'Min (160, (X2 - X1) * 45 / 100))
            else Integer'Max (48, Integer'Min (180, (X1 - X2) / 3 + 36)));
         Min_X : constant Integer := Integer'Min (Integer'Min (X1, X2), Integer'Min (X1 + DX, X2 - DX)) - 10;
         Max_X : constant Integer := Integer'Max (Integer'Max (X1, X2), Integer'Max (X1 + DX, X2 - DX)) + 10;
         Min_Y : constant Integer := Integer'Min (Y1, Y2) - 10;
         Max_Y : constant Integer := Integer'Max (Y1, Y2) + 12;
      begin
         Include_Box (Min_X, Min_Y, Max_X, Max_Y);
      end Include_Wire;
   begin
      if Is_Empty (Bounds) or else Idx not in 1 .. Count then
         return Bounds;
      end if;
      declare
         SX : constant Integer := NG.World_To_Screen_X (State.Graph_View, Bounds, State.Meta (Idx).Graph_X);
         SY : constant Integer := NG.World_To_Screen_Y (State.Graph_View, Bounds, State.Meta (Idx).Graph_Y);
         SW : constant Integer := Integer (NG.Scale (State.Graph_View, State.Meta (Idx).Graph_W));
         SH : constant Integer := Integer (NG.Scale (State.Graph_View, State.Meta (Idx).Graph_H));
         E  : CCL.Sessions.Submission;
         Found : Boolean;
      begin
         --  Include node frame + drop shadow (+4) + port sockets (+/-8).
         Include_Box (SX - 8, SY - 8, SX + SW + 12, SY + SH + 12);
         CCL.Sessions.Recall (State.Session, Idx, E, Found);
         if Found and then not E.Deleted and then E.Cell_ID /= CCL.Sessions.No_Cell then
            --  Incoming wires from upstream dependencies
            for D in 1 .. E.Dep_Count loop
               declare
                  U : constant CCL.Sessions.History_Count :=
                    CCL.Sessions.Index_Of_Cell (State.Session, E.Deps (D));
               begin
                  if U in 1 .. Count then
                     Include_Wire (U, Idx, D);
                  end if;
               end;
            end loop;
            --  Outgoing wires to downstream dependents
            for J in 1 .. Count loop
               if J /= Idx then
                  declare
                     DE : CCL.Sessions.Submission;
                     DF : Boolean;
                  begin
                     CCL.Sessions.Recall (State.Session, J, DE, DF);
                     if DF and then not DE.Deleted then
                        for D in 1 .. DE.Dep_Count loop
                           if DE.Deps (D) = E.Cell_ID then
                              Include_Wire (Idx, J, D);
                           end if;
                        end loop;
                     end if;
                  end;
               end if;
            end loop;
         end if;
      end;
      return Total;
   end Node_Damage_Rect;

   procedure Set_Notice (State : in out View_State; Text : String) is
   begin
      State.Notice_Length := Natural'Min (Text'Length, State.Notice'Length);
      State.Notice (1 .. State.Notice_Length) := Text (Text'First .. Text'First + State.Notice_Length - 1);
   end Set_Notice;

   procedure Set_Input (State : in out View_State; Text : String) is
      Accepted : Boolean;
   begin
      Edit.Initialize (State.Input, Text, Accepted);
      State.Recalled := 0;
   end Set_Input;

   --  A result as source that reads back as the same value (the literal a
   --  typed copy carries, too).
   function Result_Source (Outcome : CCL.Language.Interpretation_Result) return String
     renames CCL_Result_Copy.Literal;

   --  The CCL that a table click writes. A row is bound as "row"; the
   --  query wraps the entry's own source, so it reads the same data again.
   ROW_NAME : constant String := "row";
   function Field_Access (Entry_Value : CCL.Sessions.Submission; Column : Positive) return String is
     ("(field " & ROW_NAME & " " &
      CCL.Types.Image (Entry_Value.Outcome.Literal_Shape.Fields (Column).Identifier) & ")");
   function Row_Query
     (Operation : String; Entry_Value : CCL.Sessions.Submission; Body_Text : String) return String
   is
   begin
      return "(" & Operation & " (fn ((" & ROW_NAME & " " &
        CCL.Types.Image (Entry_Value.Outcome.Literal_Shape.Row_Type) & ")) " & Body_Text & ") " &
        Entry_Value.Source (1 .. Entry_Value.Source_Length) & ")";
   end Row_Query;

   function Surface_Of (Value : CCL.Interfaces.Console.Notation) return CCL.Language.Views.Surface is
     (CCL.Language.Views.Surface'Val (CCL.Interfaces.Console.Notation'Pos (Value)));

   --  BASIC text as a cell shows it: without the marker line that tells
   --  the session it is BASIC (the console's notation says so instead).
   function Without_Marker (Text : String) return String is
      Marker : constant String := CCL.Language.Views.BASIC_MARKER;
      First : Natural;
   begin
      if Text'Length < Marker'Length or else
        Text (Text'First .. Text'First + Marker'Length - 1) /= Marker
      then
         return Text;
      end if;
      First := Text'First + Marker'Length;
      while First <= Text'Last and then Text (First) in ASCII.LF | ASCII.CR | ' ' loop
         First := First + 1;
      end loop;
      return Text (First .. Text'Last);
   end Without_Marker;

   --  Text as the session reads it in the console's notation: BASIC typed
   --  without its marker line gets one (commands are the same in both).
   function For_Session (State : View_State; Text : String) return String is
     (if State.Notation = CCL.Interfaces.Console.Basic and then Text'Length > 0 and then
         Text (Text'First) /= ':' and then
         CCL.Language.Views.Detect (Text) = CCL.Language.Views.Lisp
      then CCL.Language.Views.BASIC_MARKER & ASCII.LF & Text else Text);

   --  What an entry runs. Paren-light |> pipelines, typed @path literals,
   --  defaulted fs.* calls, and interactive verbs lower into canonical typed
   --  CCL (CCL.Interactive) so the transcript always shows the exact typed
   --  expression and keeps full table drill-down & replay.
   function Program_For (State : View_State; Text : String) return String is
      Is_Basic : constant Boolean := State.Notation = CCL.Interfaces.Console.Basic;
      Lowered  : constant String :=
        CCL.Interactive.Lower
          (Text,
           Has_Here   => CCL.Sessions.Has_Value (State.Session, "here"),
           Basic_Mode => Is_Basic);
   begin
      if Lowered /= Text then
         return Lowered;
      end if;
      return For_Session (State, Text);
   end Program_For;

   --  Each cell's source in the current notation, converted again only when
   --  the cell or the notation changes.
   procedure Update_Shown (State : in out View_State) is
      Entry_Value : CCL.Sessions.Submission;
      Found, Converted : Boolean;
   begin
      for I in 1 .. CCL.Sessions.Length (State.Session) loop
         CCL.Sessions.Recall (State.Session, I, Entry_Value, Found);
         if Found then
            declare
               Source : constant String := Entry_Value.Source (1 .. Entry_Value.Source_Length);
               S : Shown_Source renames State.Shown (I);
            begin
               if not (S.Valid and then S.Into = State.Notation and then
                       S.Source (1 .. S.Source_Length) = Source)
               then
                  S.Valid := True;
                  S.Into := State.Notation;
                  S.Source_Length := Source'Length;
                  S.Source (1 .. Source'Length) := Source;
                  CCL.Sessions.View_Source
                    (State.Session, Source, Surface_Of (State.Notation), S.Shown, Converted);
                  if not Converted then
                     S.Shown.Length := Source'Length;
                     S.Shown.Data (1 .. Source'Length) := Source;
                  end if;
               end if;
            end;
         end if;
      end loop;
   end Update_Shown;

   --  The cell's source as the transcript shows it.
   function Displayed
     (State : View_State; Index : CCL.Sessions.History_Index;
      Entry_Value : CCL.Sessions.Submission) return String
   is
      S : Shown_Source renames State.Shown (Index);
   begin
      if S.Valid and then S.Into = State.Notation and then
        S.Source (1 .. S.Source_Length) = Entry_Value.Source (1 .. Entry_Value.Source_Length)
      then
         return Without_Marker (S.Shown.Data (1 .. S.Shown.Length));
      end if;
      return Without_Marker (Entry_Value.Source (1 .. Entry_Value.Source_Length));
   end Displayed;

   function Notation (State : View_State) return CCL.Interfaces.Console.Notation is (State.Notation);

   function Cell_Source (State : View_State; Index : Positive) return String is
      Entry_Value : CCL.Sessions.Submission;
      Found : Boolean;
   begin
      if Index > CCL.Sessions.Maximum_History then return ""; end if;
      CCL.Sessions.Recall (State.Session, Index, Entry_Value, Found);
      return (if Found then Displayed (State, Index, Entry_Value) else "");
   end Cell_Source;

   procedure Set_Notation (State : in out View_State; Value : CCL.Interfaces.Console.Notation) is
      Text : constant String := Edit.Content (State.Input);
      Shown : CCL.Language.Views.Text;
      Converted : Boolean;
   begin
      if Value = State.Notation then return; end if;
      --  The input switches too, when it reads as a whole entry.
      if Text'Length > 0 then
         CCL.Sessions.View_Source
           (State.Session, For_Session (State, Text), Surface_Of (Value), Shown, Converted);
         if Converted then Set_Input (State, Without_Marker (Shown.Data (1 .. Shown.Length))); end if;
      end if;
      State.Notation := Value;
      Update_Shown (State);
      Set_Notice (State, (if Value = CCL.Interfaces.Console.Basic then "BASIC notation" else "Lisp notation") &
                  "  |  the same cells, written the other way");
   end Set_Notation;

   function Theme return CCL.Interfaces.Console.Theme is (Current_Theme);
   procedure Set_Theme (Value : CCL.Interfaces.Console.Theme) is
   begin
      Current_Theme := Value;
   end Set_Theme;

   function Statistics (State : View_State) return CCL.Interfaces.Console.Statistics is
      Result : CCL.Interfaces.Console.Statistics;
      Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
      function Ms (Value : Interfaces.Unsigned_64) return Natural is
        (if Value > Interfaces.Unsigned_64 (Natural'Last) then Natural'Last else Natural (Value));
   begin
      Result.Cells := Count;
      for I in 1 .. Count loop
         if State.Meta (I).Live then
            Result.Live := Result.Live + 1;
            Result.Live_Runs := Natural'Min (Natural'Last - State.Meta (I).Runs, Result.Live_Runs) +
                                State.Meta (I).Runs;
         end if;
         Result.Slowest_Ms := Natural'Max (Result.Slowest_Ms, Ms (State.Meta (I).Elapsed_Ms));
      end loop;
      if Count > 0 then Result.Last_Ms := Ms (State.Meta (Count).Elapsed_Ms); end if;
      return Result;
   end Statistics;

   ---------------------------------------------------------------------------
   --  Articles (CCL.Presentations.Article): a lexicon entry as a page.
   --  One layout serves measuring and drawing (Lay_Out_Article), so a
   --  card's height always matches what is drawn.
   ---------------------------------------------------------------------------
   package CP renames CCL.Presentations;
   use type CP.Article_Command;
   ARTICLE_INDENT : constant := 4;   --  columns before a sense's text
   type Article_Style is (Head_Style, Part_Style, Number_Style, Body_Style, Example_Style,
                          Label_Style, Note_Style);

   function Part_Label (Part : CP.Part_Name) return String is
     (case Part is
         when CP.Noun => "noun", when CP.Verb => "verb",
         when CP.Adjective => "adjective", when CP.Adverb => "adverb");
   function Role_Label (Role : CP.Word_Role) return String is
     (case Role is
         when CP.Synonyms => "synonyms", when CP.Antonyms => "antonyms",
         when CP.Related => "related", when CP.Broader => "broader",
         when CP.Forms => "see also", when CP.Suggestions => "did you mean");
   function Command_Name (Command : CP.Article_Command) return String is
     (case Command is
         when CP.Dict_Command => "dict", when CP.Thesaurus_Command => "thesaurus",
         when CP.Synonym_Command => "synonym");
   function Lexicon_Name (Command : CP.Article_Command) return String is
     (case Command is
         when CP.Dict_Command => "dictionary", when CP.Thesaurus_Command => "thesaurus",
         when CP.Synonym_Command => "thesaurus");

   --  The last index of Text's next row from From, at most Width columns,
   --  broken after a space when one is in reach.
   function Row_End (Text : String; From : Positive; Width : Positive) return Natural is
   begin
      if Text'Last - From + 1 <= Width then
         return Text'Last;
      end if;
      for I in reverse From .. From + Width - 1 loop
         if Text (I) = ' ' then return I; end if;
      end loop;
      return From + Width - 1;
   end Row_End;

   generic
      with procedure Put (Row, Column : Natural; Text : String; Style : Article_Style);
      --  A word linking to its entry (Span in the literal), or Next_Page.
      with procedure Put_Link (Row, Column : Natural; Text : String; Span : CP.Literal_Span;
                               Next_Page : Boolean);
   procedure Lay_Out_Article
     (Outcome : CCL.Language.Interpretation_Result; Page : CP.Article_View; Columns : Positive;
      Rows : out Natural);

   procedure Lay_Out_Article
     (Outcome : CCL.Language.Interpretation_Result; Page : CP.Article_View; Columns : Positive;
      Rows : out Natural)
   is
      Row : Natural := 0;
      Width : constant Positive := Positive'Max (8, Columns - ARTICLE_INDENT);
      --  Text wrapped from column Indent, each row at most Width columns.
      procedure Wrapped (Text : String; Indent : Natural; Style : Article_Style) is
         From : Positive := Text'First;
         Last : Natural;
      begin
         if Text'Length = 0 then
            Row := Row + 1;
            return;
         end if;
         while From <= Text'Last loop
            Last := Row_End (Text, From, Width);
            Put (Row, Indent, Text (From .. Last), Style);
            Row := Row + 1;
            From := Last + 1;
         end loop;
      end Wrapped;
   begin
      for L in 1 .. Page.Line_Count loop
         declare
            Line : CP.Article_Line renames Page.Lines (L);
            Text : constant String := CP.Span_Text (Outcome, Line.Text);
         begin
            case Line.Kind is
               when CP.Headword =>
                  Put (Row, 0, Text, Head_Style);
                  Row := Row + 1;
               when CP.Heading =>
                  Put (Row, 0, Part_Label (Line.Part), Part_Style);
                  Row := Row + 1;
               when CP.Numbered =>
                  declare
                     Number : constant String := Image (Line.Number) & ".";
                  begin
                     Put (Row, Natural'Max (0, ARTICLE_INDENT - 1 - Number'Length), Number, Number_Style);
                     Wrapped (Text, ARTICLE_INDENT, Body_Style);
                  end;
               when CP.Example =>
                  Wrapped ("""" & Text & """", ARTICLE_INDENT + 2, Example_Style);
               when CP.Missing =>
                  Wrapped ("""" & Text & """ is not in the " & Lexicon_Name (Page.Command), 0, Body_Style);
               when CP.Words =>
                  declare
                     Label : constant String := Role_Label (Line.Role) & ": ";
                     Start : constant Natural := ARTICLE_INDENT + Label'Length;
                     Column : Natural := Start;
                  begin
                     Put (Row, ARTICLE_INDENT, Label, Label_Style);
                     for K in Line.First_Word .. Line.First_Word + Line.Word_Count - 1 loop
                        declare
                           Word : constant String := CP.Span_Text (Outcome, Page.Words (K));
                           More : constant Boolean := K < Line.First_Word + Line.Word_Count - 1;
                        begin
                           if Column > Start and then Column + Word'Length + 1 > ARTICLE_INDENT + Width then
                              Row := Row + 1;
                              Column := Start;
                           end if;
                           Put_Link (Row, Column, Word, Page.Words (K), False);
                           Column := Column + Word'Length;
                           if More then
                              Put (Row, Column, ",", Label_Style);
                              Column := Column + 2;
                           end if;
                        end;
                     end loop;
                     Row := Row + 1;
                  end;
            end case;
         end;
      end loop;
      --  A page of a longer entry: where it is, and a link to the next.
      if Page.Shown > 0 and then Page.First_Shown + Page.Shown - 1 < Page.Total then
         declare
            Where : constant String :=
              "senses" & Natural'Image (Page.First_Shown) & "-" &
              Image (Page.First_Shown + Page.Shown - 1) & " of" & Natural'Image (Page.Total) & "  ";
         begin
            Put (Row, 0, Where, Note_Style);
            Put_Link (Row, Where'Length, "next page", (1, 0), True);
            Row := Row + 1;
         end;
      end if;
      Rows := Row;
   end Lay_Out_Article;

   function Article_Rows
     (Outcome : CCL.Language.Interpretation_Result; Page : CP.Article_View; Columns : Positive) return Positive
   is
      procedure Put (Row, Column : Natural; Text : String; Style : Article_Style) is null;
      procedure Put_Link (Row, Column : Natural; Text : String; Span : CP.Literal_Span; Next_Page : Boolean) is null;
      procedure Measure is new Lay_Out_Article (Put, Put_Link);
      Rows : Natural;
   begin
      Measure (Outcome, Page, Columns, Rows);
      return Positive'Max (1, Rows);
   end Article_Rows;

   --  The source a link runs: the article's own command on the word, or the
   --  next page of the entry.
   function Link_Source
     (Outcome : CCL.Language.Interpretation_Result; Page : CP.Article_View; Span : CP.Literal_Span;
      Next_Page : Boolean) return String
   is
      Head : constant String :=
        (if Page.Line_Count > 0 then CP.Span_Text (Outcome, Page.Lines (1).Text) else "");
   begin
      if Next_Page then
         return "(lexicon." & (if Page.Command = CP.Thesaurus_Command then "thesaurus" else "dict") &
           "-page (Page_Query """ & Head & """" & Natural'Image (Page.First_Shown + Page.Shown) & "))";
      end if;
      --  A word in the literal is already a CCL string's contents.
      return "(" & Command_Name (Page.Command) & " """ & CP.Span_Text (Outcome, Span) & """)";
   end Link_Source;

   function Find_Stream_Node_Pos (State : View_State; Name : String) return Natural is
   begin
      for I in State.Stream_Nodes'Range loop
         if State.Stream_Nodes (I).Used
           and then State.Stream_Nodes (I).Len = Name'Length
           and then State.Stream_Nodes (I).Name (1 .. State.Stream_Nodes (I).Len) = Name
         then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Stream_Node_Pos;

   procedure Fit_Streams (State : in out View_State) is
      Min_X : Integer := Integer'Last;
      Min_Y : Integer := Integer'Last;
      Max_X : Integer := Integer'First;
      Max_Y : Integer := Integer'First;
      Any_N : Boolean := False;
   begin
      for I in 1 .. State.Stream_Topology.Endpoint_Count loop
         declare
            EP   : CCL_IPC_Bindings.Endpoint_Snapshot renames State.Stream_Topology.Endpoints (I);
            PIdx : constant Natural := Find_Stream_Node_Pos (State, EP.Name (1 .. EP.Name_Len));
         begin
            if PIdx > 0 and then State.Stream_Nodes (PIdx).Pinned then
               Any_N := True;
               Min_X := Integer'Min (Min_X, State.Stream_Nodes (PIdx).X);
               Min_Y := Integer'Min (Min_Y, State.Stream_Nodes (PIdx).Y);
               Max_X := Integer'Max (Max_X, State.Stream_Nodes (PIdx).X + Integer (State.Stream_Nodes (PIdx).W));
               Max_Y := Integer'Max (Max_Y, State.Stream_Nodes (PIdx).Y + Integer (State.Stream_Nodes (PIdx).H));
            end if;
         end;
      end loop;
      if Any_N and then State.Graph_Bounds.w > 0 then
         --  Reserve clean bottom breathing room for any under-card bus rails.
         NG.Fit_Bounds (State.Streams_View, State.Graph_Bounds,
                        Min_X, Min_Y, Max_X, Max_Y + 42, Padding => 26);
      end if;
   end Fit_Streams;

   procedure Tidy_Streams (State : in out View_State; Fit_View : Boolean := True) is
      N : constant Natural := State.Stream_Topology.Endpoint_Count;
      Layout : NG.Layout_Array;
      Pos_Idx : array (1 .. CCL.IPC.Client.MAX_ATTACHED_ENDPOINTS) of Natural := [others => 0];
   begin
      if N = 0 then
         return;
      end if;
      for I in 1 .. N loop
         declare
            EP   : CCL_IPC_Bindings.Endpoint_Snapshot renames State.Stream_Topology.Endpoints (I);
            Name : constant String := EP.Name (1 .. EP.Name_Len);
            PIdx : Natural := Find_Stream_Node_Pos (State, Name);
            In_Cnt, Out_Cnt, Rows : Natural := 0;
         begin
            if PIdx = 0 then
               for K in State.Stream_Nodes'Range loop
                  if not State.Stream_Nodes (K).Used then
                     PIdx := K;
                     exit;
                  end if;
               end loop;
               if PIdx > 0 then
                  State.Stream_Nodes (PIdx) := (others => <>);
                  State.Stream_Nodes (PIdx).Used := True;
                  State.Stream_Nodes (PIdx).Len := Natural'Min (State.Stream_Nodes (PIdx).Name'Length, Name'Length);
                  if State.Stream_Nodes (PIdx).Len > 0 then
                     State.Stream_Nodes (PIdx).Name (1 .. State.Stream_Nodes (PIdx).Len) :=
                       Name (Name'First .. Name'First + State.Stream_Nodes (PIdx).Len - 1);
                  end if;
               end if;
            end if;
            Pos_Idx (I) := PIdx;

            for P in 1 .. EP.Port_Count loop
               if EP.Ports (P).Direction = CuBit.Protocols.Stream_Connections.Inlet then
                  In_Cnt := In_Cnt + 1;
               else
                  Out_Cnt := Out_Cnt + 1;
               end if;
            end loop;
            Rows := Natural'Max (1, In_Cnt + Out_Cnt);

            Layout (I).Active := True;
            Layout (I).Width := 216;
            Layout (I).Height :=
              36 + Rows * 30 + (if In_Cnt > 0 and then Out_Cnt > 0 then 6 else 0) + 26;
            Layout (I).Dep_Count := 0;
         end;
      end loop;

      for E in 1 .. State.Stream_Topology.Edge_Count loop
         declare
            Edge : CCL_IPC_Bindings.Stream_Edge renames State.Stream_Topology.Edges (E);
            Src_I, Dst_I : Natural := 0;
         begin
            for I in 1 .. N loop
               if State.Stream_Topology.Endpoints (I).Slot = Edge.From_Slot then
                  Src_I := I;
               end if;
               if State.Stream_Topology.Endpoints (I).Slot = Edge.To_Slot then
                  Dst_I := I;
               end if;
            end loop;
            if Src_I > 0 and then Dst_I > 0 and then Src_I /= Dst_I
              and then Layout (Dst_I).Dep_Count < NG.Maximum_Node_Deps
            then
               declare
                  Dup : Boolean := False;
               begin
                  for D in 1 .. Layout (Dst_I).Dep_Count loop
                     if Layout (Dst_I).Deps (D) = Src_I then
                        Dup := True;
                        exit;
                     end if;
                  end loop;
                  if not Dup then
                     Layout (Dst_I).Dep_Count := Layout (Dst_I).Dep_Count + 1;
                     Layout (Dst_I).Deps (Layout (Dst_I).Dep_Count) := Src_I;
                  end if;
               end;
            end if;
         end;
      end loop;

      NG.Auto_Layout (Layout, N, Col_Gap => 68, Row_Gap => 34, Margin => 28);

      for I in 1 .. N loop
         if Pos_Idx (I) > 0 then
            State.Stream_Nodes (Pos_Idx (I)).X := Layout (I).X;
            State.Stream_Nodes (Pos_Idx (I)).Y := Layout (I).Y;
            State.Stream_Nodes (Pos_Idx (I)).W := Layout (I).Width;
            State.Stream_Nodes (Pos_Idx (I)).H := Layout (I).Height;
            State.Stream_Nodes (Pos_Idx (I)).Pinned := True;
         end if;
      end loop;

      if Fit_View then
         Fit_Streams (State);
      else
         State.Streams_View.Zoom := NG.Default_Zoom;
      end if;
   end Tidy_Streams;

   procedure Sync_Stream_Topology (State : in out View_State; Force_Layout : Boolean := False) is
      Cur_Ver : constant Interfaces.Unsigned_64 := CCL_IPC_Bindings.Topology_Version;
      Need_Layout : Boolean := Force_Layout;
   begin
      if Cur_Ver = State.Stream_Topology_Ver and then not Force_Layout then
         return;
      end if;
      CCL_IPC_Bindings.Snapshot_Topology (State.Stream_Topology);
      State.Stream_Topology_Ver := State.Stream_Topology.Version;

      --  Prune positions for stopped endpoints.
      for K in State.Stream_Nodes'Range loop
         if State.Stream_Nodes (K).Used then
            declare
               Still_Live : Boolean := False;
               Nm : constant String := State.Stream_Nodes (K).Name (1 .. State.Stream_Nodes (K).Len);
            begin
               for I in 1 .. State.Stream_Topology.Endpoint_Count loop
                  if State.Stream_Topology.Endpoints (I).Name
                       (1 .. State.Stream_Topology.Endpoints (I).Name_Len) = Nm
                  then
                     Still_Live := True;
                     exit;
                  end if;
               end loop;
               if not Still_Live then
                  State.Stream_Nodes (K) := (others => <>);
               end if;
            end;
         end if;
      end loop;

      for I in 1 .. State.Stream_Topology.Endpoint_Count loop
         declare
            EP : CCL_IPC_Bindings.Endpoint_Snapshot renames State.Stream_Topology.Endpoints (I);
            PIdx : constant Natural := Find_Stream_Node_Pos (State, EP.Name (1 .. EP.Name_Len));
         begin
            if PIdx = 0 or else not State.Stream_Nodes (PIdx).Pinned then
               Need_Layout := True;
               exit;
            end if;
         end;
      end loop;

      if Need_Layout and then State.Stream_Topology.Endpoint_Count > 0 then
         Tidy_Streams (State, Fit_View => True);
      end if;
   end Sync_Stream_Topology;

   procedure Handle
     (State : in out View_State; Event : View_Event;
      Submitted, Redraw : out Boolean)
   is
      Changed : Boolean;
      Text : constant String := Edit.Content (State.Input);
      Cursor : constant Positive := Edit.Cursor (State.Input);
      Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
      Row, Column : Natural;
      Edited : Boolean := False;
      Old_Input_Rows : constant Positive := Row_Count (Text, State.Columns);
      Old_Popup_Open : constant Boolean := State.Popup_Open;
      Dock_Only : Boolean := False;
      Partial_Damage_Set : Boolean := False;

      function Recalled_Text
        (Idx : CCL.Sessions.History_Index; Entry_Value : CCL.Sessions.Submission) return String is
      begin
         if State.Meta (Idx).Raw_Length > 0 then
            return State.Meta (Idx).Raw_Input (1 .. State.Meta (Idx).Raw_Length);
         end if;
         return Displayed (State, Idx, Entry_Value);
      end Recalled_Text;

      procedure Recall is
         Entry_Value : CCL.Sessions.Submission;
         Found : Boolean;
      begin
         CCL.Sessions.Recall (State.Session, State.Recalled, Entry_Value, Found);
         if Found and then not Entry_Value.Source_Truncated then
            Edit.Initialize (State.Input, Recalled_Text (State.Recalled, Entry_Value), Changed);
         end if;
      end Recall;

      --  :watch [seconds] and :unwatch: presentation commands, handled here
         --  and never recorded (they change no session state).
      function Watch_Command return Boolean is
         WATCH : constant String := ":watch";
         UNWATCH : constant String := ":unwatch";
         DEFAULT_SECONDS : constant := 1;
         MAXIMUM_SECONDS : constant := 3_600;
         Seconds : Natural := 0;
         Live : Natural := 0;
      begin
         if Text = UNWATCH then
            for M of State.Meta loop
               M.Live := False;
            end loop;
            Set_Notice (State, "Live cells stopped");
            return True;
         elsif Text'Length < WATCH'Length or else Text (Text'First .. Text'First + WATCH'Length - 1) /= WATCH or else
           (Text'Length > WATCH'Length and then Text (Text'First + WATCH'Length) /= ' ')
         then
            return False;
         end if;
         for C of Text (Text'First + WATCH'Length .. Text'Last) loop
            if C in '0' .. '9' then
               Seconds := Natural'Min (MAXIMUM_SECONDS + 1, Seconds * 10 + (Character'Pos (C) - Character'Pos ('0')));
            elsif C /= ' ' then
               Set_Notice (State, ":watch takes whole seconds, as in :watch 5");
               return True;
            end if;
         end loop;
         if Seconds = 0 then Seconds := DEFAULT_SECONDS; end if;
         for M of State.Meta loop
            if M.Live then Live := Live + 1; end if;
         end loop;
         if Count = 0 then
            Set_Notice (State, "Nothing to watch yet: run an expression first");
         elsif Seconds > MAXIMUM_SECONDS then
            Set_Notice (State, "At most one hour between runs");
         elsif not State.Meta (Count).Live and then Live = MAXIMUM_LIVE_CELLS then
            Set_Notice (State, "At most" & Natural'Image (MAXIMUM_LIVE_CELLS) & " live cells; :unwatch stops them");
         else
            State.Meta (Count).Live := True;
            State.Meta (Count).Interval_Ms := Interfaces.Unsigned_64 (Seconds) * 1_000;
            State.Meta (Count).Due_Ms := Now_Ms + State.Meta (Count).Interval_Ms;
            Set_Notice (State, "Entry" & Natural'Image (Count) & " is live, every" & Natural'Image (Seconds) &
                        " s  |  :unwatch or click LIVE to stop");
         end if;
         return True;
      end Watch_Command;

      --  Run Source as an entry (what Enter does with the input).
      procedure Run_Source (Source : String) is
         Outcome : CCL.Language.Interpretation_Result;
         Before : constant CCL.Sessions.History_Count := Count;
         Started : constant Interfaces.Unsigned_64 := Now_Ms;
         Finished : Interfaces.Unsigned_64;
         After : CCL.Sessions.History_Count;
      begin
         Execute (State.Session, Program_For (State, Source), CCL.Sessions.Default_Fuel, Outcome);
         Finished := Now_Ms;
         After := CCL.Sessions.Length (State.Session);
         if After > 0 then
            if After = Before then
               --  The session evicted its oldest entry; keep the meta aligned.
               State.Meta (1 .. CCL.Sessions.Maximum_History - 1) :=
                 State.Meta (2 .. CCL.Sessions.Maximum_History);
            end if;
            declare
               Kept_Raw : constant Natural := Natural'Min (Source'Length, Maximum_Raw_Input);
               Added_Entry : CCL.Sessions.Submission;
               Found_Added : Boolean := False;
               Has_Live_Parent : Boolean := False;
               Auto_Live : Boolean := False;
               Auto_Interval : Interfaces.Unsigned_64 := 0;
               Auto_Due : Interfaces.Unsigned_64 := Interfaces.Unsigned_64'Last;
               Live_Count : Natural := 0;
            begin
               CCL.Sessions.Recall (State.Session, After, Added_Entry, Found_Added);
               for K in 1 .. After - 1 loop
                  if State.Meta (K).Live then
                     Live_Count := Live_Count + 1;
                  end if;
               end loop;
               if Found_Added and then Added_Entry.Cell_ID /= CCL.Sessions.No_Cell
                 and then not Added_Entry.Effectful
                 and then Outcome.Status = CCL.Language.Succeeded
               then
                  for D in 1 .. Added_Entry.Dep_Count loop
                     declare
                        U_Idx : constant CCL.Sessions.History_Count :=
                          CCL.Sessions.Index_Of_Cell (State.Session, Added_Entry.Deps (D));
                     begin
                        if U_Idx > 0 and then State.Meta (U_Idx).Live then
                           Has_Live_Parent := True;
                        end if;
                     end;
                  end loop;
                  if Live_Count < MAXIMUM_LIVE_CELLS then
                     if Added_Entry.Watch = CCL.Sessions.Watch_FS_Path then
                        Auto_Live := True;
                        Auto_Interval := 0;
                        Auto_Due := Interfaces.Unsigned_64'Last;
                        if Added_Entry.Watch_Length > 0 then
                           CCL_FS_Watches.Ensure_Watched
                             (Added_Entry.Watch_Target (1 .. Added_Entry.Watch_Length));
                        end if;
                     elsif Added_Entry.Watch = CCL.Sessions.Watch_Stream then
                        Auto_Live := True;
                        Auto_Interval := 0;
                        Auto_Due := Interfaces.Unsigned_64'Last;
                     elsif Added_Entry.Watch in CCL.Sessions.Watch_Logs | CCL.Sessions.Watch_Processes then
                        Auto_Live := True;
                        Auto_Interval := 2_000;
                        Auto_Due := Finished + 2_000;
                     elsif Has_Live_Parent then
                        Auto_Live := True;
                        Auto_Interval := 0;
                        Auto_Due := Interfaces.Unsigned_64'Last;
                     end if;
                  end if;
               end if;
               State.Meta (After) :=
                 (Elapsed_Ms => (if Finished >= Started then Finished - Started else 0),
                  Fuel_Used => CCL.Sessions.Default_Fuel -
                    Natural'Min (Outcome.Fuel_Remaining, CCL.Sessions.Default_Fuel),
                  Live => Auto_Live,
                  Interval_Ms => Auto_Interval,
                  Due_Ms => Auto_Due,
                  Raw_Length => Kept_Raw,
                  others => <>);
               if Kept_Raw > 0 then
                  State.Meta (After).Raw_Input (1 .. Kept_Raw) :=
                    Source (Source'First .. Source'First + Kept_Raw - 1);
               end if;
            end;
         end if;
         Set_Input (State, "");
         State.Scroll := 0;
         State.Popup_Open := False;
         Submitted := True;
      end Run_Source;

      procedure Clear_Transcript is
      begin
         CCL.Sessions.Clear_History (State.Session);
         State.Meta := [others => <>];
         for S of State.Shown loop
            S.Valid := False;
         end loop;
         State.Scroll := 0;
         State.Scroll_Limit := 0;
         State.Recalled := 0;
         State.Popup_Open := False;
         Set_Notice (State, "Transcript cleared (definitions kept)");
      end Clear_Transcript;

      function Matches_Prefix
        (Idx : CCL.Sessions.History_Index; Prefix : String) return Boolean
      is
         Entry_Value : CCL.Sessions.Submission;
         Found       : Boolean;
      begin
         if Prefix'Length = 0 then
            return True;
         end if;
         CCL.Sessions.Recall (State.Session, Idx, Entry_Value, Found);
         if not Found or else Entry_Value.Source_Truncated then
            return False;
         end if;
         declare
            Shown : constant String := Recalled_Text (Idx, Entry_Value);
         begin
            return Shown'Length >= Prefix'Length
              and then Shown (Shown'First .. Shown'First + Prefix'Length - 1) = Prefix;
         end;
      end Matches_Prefix;

      procedure Submit is
      begin
         if Edit.Length (State.Input) = 0 then return; end if;
         if Watch_Command then
            Set_Input (State, "");
            return;
         end if;
         if Text = ":clear" then
            Set_Input (State, "");
            Clear_Transcript;
            return;
         end if;
         if Text = ":theme" or else Text = ":dark" or else Text = ":light" then
            declare
               Next_T : constant CCL.Interfaces.Console.Theme :=
                 (if Text = ":dark" then CCL.Interfaces.Console.Midnight
                  elsif Text = ":light" then CCL.Interfaces.Console.Daylight
                  elsif Current_Theme = CCL.Interfaces.Console.Midnight
                  then CCL.Interfaces.Console.Daylight
                  else CCL.Interfaces.Console.Midnight);
            begin
               Set_Theme (Next_T);
               Set_Input (State, "");
               Set_Notice
                 (State,
                  (if Next_T = CCL.Interfaces.Console.Midnight
                   then "Theme: Midnight" else "Theme: Daylight"));
               return;
            end;
         end if;
         if Text = ":prelude" or else Text = ":aliases" then
            declare
               Outcome : CCL.Language.Interpretation_Result;
               Before  : constant CCL.Sessions.History_Count := Count;
               After   : CCL.Sessions.History_Count;
            begin
               CCL.Sessions.Note (State.Session, Text, CCL.Console_Prelude.Summary, Outcome);
               After := CCL.Sessions.Length (State.Session);
               if After > 0 then
                  if After = Before then
                     State.Meta (1 .. CCL.Sessions.Maximum_History - 1) :=
                       State.Meta (2 .. CCL.Sessions.Maximum_History);
                  end if;
                  State.Meta (After) := (others => <>);
               end if;
               Set_Input (State, "");
               State.Scroll := 0;
               State.Popup_Open := False;
               Submitted := True;
               return;
            end;
         end if;
         if Text = ":help" then
            declare
               Outcome : CCL.Language.Interpretation_Result;
               Before  : constant CCL.Sessions.History_Count := Count;
               After   : CCL.Sessions.History_Count;
            begin
               CCL.Sessions.Note
                 (State.Session, ":help",
                  "Prelude: ls cd pwd cat ps logs metrics dns wifi power gpu time build run " &
                  "generations storehouse confirm rollback wc sysinfo (pipe: |> lines grep head tail count run promote)  |  " &
                  "Graph: :graph :console :input <val> [as name] :freeze %N :delete %N [cascade] :replace %N <expr> :rewire %Old %New :undo :tidy :fit  |  " &
                  "Session: :watch [s] :files :save :load :env :reset :clear :theme :lisp :basic",
                  Outcome);
               After := CCL.Sessions.Length (State.Session);
               if After > 0 then
                  if After = Before then
                     State.Meta (1 .. CCL.Sessions.Maximum_History - 1) :=
                       State.Meta (2 .. CCL.Sessions.Maximum_History);
                  end if;
                  State.Meta (After) := (others => <>);
               end if;
               Set_Input (State, "");
               State.Scroll := 0;
               State.Popup_Open := False;
               Submitted := True;
               return;
            end;
         end if;
         --  :lisp and :basic switch the notation, like console.notation.
         if Text = ":lisp" or else Text = ":basic" then
            Set_Input (State, "");
            Set_Notation (State, (if Text = ":basic" then CCL.Interfaces.Console.Basic
                                  else CCL.Interfaces.Console.Lisp));
            return;
         end if;
         if Text = ":graph" or else Text = ":console"
           or else Text = ":streams" or else Text = ":patchbay"
         then
            Set_Input (State, "");
            if Text = ":streams" or else Text = ":patchbay" then
               State.Streams_Mode := True;
               State.Graph_Mode := False;
               State.Editing_Node := 0;
               State.Editing_Filter := False;
               Set_Notice
                 (State,
                  "Live Streams Patchbay (drag Outlet -> Inlet to splice, hover wire for datatype, click wire to disconnect)");
            elsif Text = ":graph" then
               State.Graph_Mode := True;
               State.Streams_Mode := False;
               State.Editing_Node := 0;
               State.Editing_Filter := False;
               Set_Notice (State, "2D Node-Graph view (scroll to zoom, drag nodes/canvas, click [%N] to reference)");
            else
               State.Graph_Mode := False;
               State.Streams_Mode := False;
               State.Editing_Node := 0;
               State.Editing_Filter := False;
               Set_Notice (State, "Console view");
            end if;
            return;
         end if;
         if Text = ":tidy" then
            Set_Input (State, "");
            if State.Streams_Mode then
               Sync_Stream_Topology (State, Force_Layout => True);
               Set_Notice (State, "Streams organized into left-to-right patchbay layout");
            else
               Tidy_Graph (State, Fit_View => False);
               Set_Notice (State, "Graph organized into layered DAG layout (100%)");
            end if;
            return;
         end if;
         if Text = ":fit" then
            Set_Input (State, "");
            if State.Streams_Mode then
               Sync_Stream_Topology (State);
               Fit_Streams (State);
               Set_Notice (State, "Streams fitted to viewport (" & Image (State.Streams_View.Zoom) & "%)");
            else
               Tidy_Graph (State, Fit_View => True);
               Set_Notice (State, "Graph fitted to viewport (" & Image (State.Graph_View.Zoom) & "%)");
            end if;
            return;
         end if;
         if Text = ":undo" then
            Set_Input (State, "");
            declare
               Undone : Boolean;
               Msg    : String (1 .. 120);
               Len    : Natural;
               Cur_N  : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
            begin
               CCL.Sessions.Undo (State.Session, Undone, Msg, Len);
               if Undone then
                  for K in 1 .. Cur_N loop
                     declare
                        CE : CCL.Sessions.Submission;
                        CF : Boolean;
                     begin
                        CCL.Sessions.Recall (State.Session, K, CE, CF);
                        if CF and then not CE.Deleted and then not CE.Frozen_Snapshot
                          and then not CE.Effectful
                        then
                           State.Shown (K).Valid := False;
                           State.Meta (K).Run_Requested := True;
                           State.Meta (K).Due_Ms := 1;
                        end if;
                     end;
                  end loop;
                  Set_Notice (State, Msg (1 .. Len) & " — graph restored");
               else
                  Set_Notice (State, "Nothing to undo");
               end if;
            end;
            return;
         end if;
         if (Text'Length > 8 and then Text (Text'First .. Text'First + 7) = ":delete ")
           or else (Text'Length > 5 and then Text (Text'First .. Text'First + 4) = ":del ")
         then
            declare
               Start_P : constant Natural :=
                 (if Text'Length > 8 and then Text (Text'First .. Text'First + 7) = ":delete "
                  then Text'First + 8 else Text'First + 5);
               Rest : constant String := Text (Start_P .. Text'Last);
               P    : Natural := Rest'First;
               ID   : Natural := 0;
               Casc : Boolean := False;
               Del_C, Orph_C : Natural := 0;
            begin
               while P <= Rest'Last and then Rest (P) = ' ' loop P := P + 1; end loop;
               if P <= Rest'Last and then Rest (P) = '%' then P := P + 1; end if;
               while P <= Rest'Last and then Rest (P) in '0' .. '9' loop
                  ID := ID * 10 + (Character'Pos (Rest (P)) - Character'Pos ('0'));
                  P := P + 1;
               end loop;
               while P <= Rest'Last and then Rest (P) = ' ' loop P := P + 1; end loop;
               if P <= Rest'Last and then Rest (P .. Rest'Last) = "cascade" then
                  Casc := True;
               end if;
               Set_Input (State, "");
               if ID = 0 then
                  Set_Notice (State, "Usage: :delete %N [cascade]");
                  return;
               end if;
               CCL.Sessions.Delete_Cell (State.Session, ID, Casc, Del_C, Orph_C);
               if Del_C = 0 then
                  Set_Notice (State, "Cell %" & Image (ID) & " not found");
                  return;
               end if;
               if State.Selected_Node > 0 then
                  declare
                     SE : CCL.Sessions.Submission; SF : Boolean;
                  begin
                     CCL.Sessions.Recall (State.Session, State.Selected_Node, SE, SF);
                     if not SF or else SE.Deleted then State.Selected_Node := 0; end if;
                  end;
               end if;
               for K in 1 .. CCL.Sessions.Length (State.Session) loop
                  declare
                     CE : CCL.Sessions.Submission; CF : Boolean;
                  begin
                     CCL.Sessions.Recall (State.Session, K, CE, CF);
                     if CF and then not CE.Deleted
                       and then CCL.Sessions.Deleted_Dependency (State.Session, CE) /= CCL.Sessions.No_Cell
                     then
                        State.Meta (K).Run_Requested := True;
                        State.Meta (K).Due_Ms := 1;
                     end if;
                  end;
               end loop;
               if Casc and then Del_C > 1 then
                  Set_Notice (State, "Deleted %" & Image (ID) & " and" & Natural'Image (Del_C - 1) &
                                     " dependent(s) — :undo to restore");
               elsif Orph_C > 0 then
                  Set_Notice (State, "Deleted %" & Image (ID) & " (" & Image (Orph_C) &
                                     " dependent orphaned) — :undo to restore");
               else
                  Set_Notice (State, "Deleted %" & Image (ID) & " — :undo to restore");
               end if;
               return;
            end;
         end if;
         if Text'Length > 9 and then Text (Text'First .. Text'First + 8) = ":replace " then
            declare
               Rest : constant String := Text (Text'First + 9 .. Text'Last);
               P    : Natural := Rest'First;
               ID   : Natural := 0;
               Target_Idx : CCL.Sessions.History_Count := 0;
               Started : Boolean := False;
               Msg : String (1 .. 120);
               Msg_Len : Natural := 0;
            begin
               while P <= Rest'Last and then Rest (P) = ' ' loop P := P + 1; end loop;
               if P <= Rest'Last and then Rest (P) = '%' then P := P + 1; end if;
               while P <= Rest'Last and then Rest (P) in '0' .. '9' loop
                  ID := ID * 10 + (Character'Pos (Rest (P)) - Character'Pos ('0'));
                  P := P + 1;
               end loop;
               while P <= Rest'Last and then Rest (P) = ' ' loop P := P + 1; end loop;
               Set_Input (State, "");
               if ID = 0 or else P > Rest'Last then
                  Set_Notice (State, "Usage: :replace %N <new-expression>");
                  return;
               end if;
               declare
                  Expr_Raw : constant String := Rest (P .. Rest'Last);
                  Lowered  : constant String := CCL.Interactive.Lower
                    (Expr_Raw,
                     Has_Here => CCL.Sessions.Has_Value (State.Session, "here"),
                     Basic_Mode => State.Notation = CCL.Interfaces.Console.Basic);
               begin
                  CCL.Sessions.Begin_Replace (State.Session, ID, Lowered, Target_Idx, Started, Msg, Msg_Len);
                  if Started and then Target_Idx > 0 then
                     State.Shown (Target_Idx).Valid := False;
                     declare
                        Keep : constant Natural := Natural'Min (Expr_Raw'Length, Maximum_Raw_Input);
                     begin
                        State.Meta (Target_Idx).Raw_Input := [others => ' '];
                        State.Meta (Target_Idx).Raw_Input (1 .. Keep) :=
                          Expr_Raw (Expr_Raw'First .. Expr_Raw'First + Keep - 1);
                        State.Meta (Target_Idx).Raw_Length := Keep;
                     end;
                     State.Meta (Target_Idx).Run_Requested := True;
                     State.Meta (Target_Idx).Due_Ms := 1;
                     Set_Notice (State, "Evaluating replacement for %" & Image (ID) & "...");
                  else
                     Set_Notice (State, Msg (1 .. Msg_Len));
                  end if;
               end;
               return;
            end;
         end if;
         if Text'Length > 8 and then Text (Text'First .. Text'First + 7) = ":rewire " then
            declare
               Rest : constant String := Text (Text'First + 8 .. Text'Last);
               P    : Natural := Rest'First;
               Old_ID, New_ID : Natural := 0;
               Rewired : Natural := 0;
               OK : Boolean := False;
               Msg : String (1 .. 120);
               Msg_Len : Natural := 0;
            begin
               while P <= Rest'Last and then Rest (P) = ' ' loop P := P + 1; end loop;
               if P <= Rest'Last and then Rest (P) = '%' then P := P + 1; end if;
               while P <= Rest'Last and then Rest (P) in '0' .. '9' loop
                  Old_ID := Old_ID * 10 + (Character'Pos (Rest (P)) - Character'Pos ('0'));
                  P := P + 1;
               end loop;
               while P <= Rest'Last and then Rest (P) = ' ' loop P := P + 1; end loop;
               if P <= Rest'Last and then Rest (P) = '%' then P := P + 1; end if;
               while P <= Rest'Last and then Rest (P) in '0' .. '9' loop
                  New_ID := New_ID * 10 + (Character'Pos (Rest (P)) - Character'Pos ('0'));
                  P := P + 1;
               end loop;
               Set_Input (State, "");
               if Old_ID = 0 or else New_ID = 0 then
                  Set_Notice (State, "Usage: :rewire %Old %New");
                  return;
               end if;
               CCL.Sessions.Rewire_Cell (State.Session, Old_ID, New_ID, Rewired, OK, Msg, Msg_Len);
               Set_Notice (State, Msg (1 .. Msg_Len));
               if OK then
                  for K in 1 .. CCL.Sessions.Length (State.Session) loop
                     declare
                        CE : CCL.Sessions.Submission; CF : Boolean;
                     begin
                        CCL.Sessions.Recall (State.Session, K, CE, CF);
                        if CF and then not CE.Deleted and then not CE.Frozen_Snapshot then
                           State.Shown (K).Valid := False;
                           if CE.Effectful then
                              State.Meta (K).Stale := True;
                           else
                              State.Meta (K).Run_Requested := True;
                              State.Meta (K).Due_Ms := 1;
                           end if;
                        end if;
                     end;
                  end loop;
               end if;
               return;
            end;
         end if;
         if Text'Length > 7 and then Text (Text'First .. Text'First + 6) = ":input " then
            declare
               Expr : constant String := Text (Text'First + 7 .. Text'Last);
            begin
               Run_Source (Expr);
               declare
                  Now_Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
               begin
                  if Now_Count > 0 then
                     State.Meta (Now_Count).Is_Input := True;
                     State.Selected_Node := Now_Count;
                     Set_Notice (State, "Created live Input node %" & Image (Now_Count) & " (click box to edit live)");
                  end if;
               end;
               return;
            end;
         end if;
         Run_Source (Text);
         if CCL_Wifi.Passphrase_Requested then
            State.Secret_Entry := True;
            State.Secret_For := Wifi_Passphrase;
            State.Secret_Length := 0;
         elsif CCL_Secrets.Value_Requested then
            State.Secret_Entry := True;
            State.Secret_For := Store_Secret;
            State.Secret_Length := 0;
         end if;
      end Submit;

      procedure Move_Row (Delta_Rows : Integer) is
      begin
         Locate (Text, State.Columns, Cursor, Row, Column);
         Edit.Place_Cursor
           (State.Input,
            Position_At (Text, State.Columns, Natural (Integer (Row) + Delta_Rows), Column),
            Event.Shift);
      end Move_Row;

      procedure Line_Edge (To_End : Boolean) is
      begin
         Locate (Text, State.Columns, Cursor, Row, Column);
         Edit.Place_Cursor
           (State.Input,
            Position_At (Text, State.Columns, Row, (if To_End then Natural'Last else 0)),
            Event.Shift);
      end Line_Edge;

      procedure Scroll_By (Pixels : Integer) is
      begin
         State.Scroll := Natural'Max (0, Natural'Min (State.Scroll_Limit, Integer (State.Scroll) + Pixels));
      end Scroll_By;

      procedure Place_From_Pointer (Extend : Boolean) is
         G_Input : Rect := (others => 0);
      begin
         for I in 1 .. State.Hit_Total loop
            if State.Hits (I).Kind = Input_Hit then G_Input := State.Hits (I).Area; end if;
         end loop;
         if Is_Empty (G_Input) then return; end if;
         Edit.Place_Cursor
           (State.Input,
            Position_At (Text, State.Columns,
              (if Event.Y > G_Input.y then (Event.Y - G_Input.y) / Line_Height else 0),
              (if Event.X > G_Input.x then (Event.X - G_Input.x + Column_Width / 2) / Column_Width else 0)),
            Extend);
      end Place_From_Pointer;
      --  Secret entry: only characters, Backspace, Enter and Escape count.
      procedure Secret_Key is
         Result : CCL_Wifi.Control_Result;
         use type CCL_Wifi.Control_Result;
      begin
         case Event.Kind is
            when Text_Input =>
               if Event.Character_Value in ' ' .. '~' and then State.Secret_Length < SECRET_CHARACTERS then
                  State.Secret_Length := State.Secret_Length + 1;
                  State.Secret (State.Secret_Length) := Event.Character_Value;
               end if;
            when Backspace =>
               if State.Secret_Length > 0 then
                  State.Secret (State.Secret_Length) := ' ';
                  State.Secret_Length := State.Secret_Length - 1;
               end if;
            when Enter | Run =>
               if State.Secret_For = Store_Secret then
                  declare
                     Stored : CCL_Secrets.Store_Result;
                     use type CCL_Secrets.Store_Result;
                  begin
                     CCL_Secrets.Store_Value (State.Secret (1 .. State.Secret_Length), Stored);
                     Set_Notice (State, (if Stored = CCL_Secrets.Stored then "Secret stored with secrets.svc"
                                         else "Secret not stored: " & CCL_Secrets.Explain (Stored)));
                  end;
               else
                  CCL_Wifi.Store_Passphrase (State.Secret (1 .. State.Secret_Length), Result);
                  Set_Notice (State, (if Result = CCL_Wifi.Done then "Passphrase stored with wifi.svc"
                                      else "Passphrase not stored: " & CCL_Wifi.Explain (Result)));
               end if;
               State.Secret := [others => ' '];
               State.Secret_Length := 0;
               State.Secret_Entry := False;
            when Escape =>
               if State.Secret_For = Store_Secret then
                  CCL_Secrets.Cancel_Value;
               else
                  CCL_Wifi.Cancel_Passphrase;
               end if;
               State.Secret := [others => ' '];
               State.Secret_Length := 0;
               State.Secret_Entry := False;
               Set_Notice (State, "Secret entry cancelled");
            when others =>
               null;
         end case;
      end Secret_Key;
      procedure Commit_Node_Edit (Idx : CCL.Sessions.History_Index; New_Src : String) is
         Edited_OK : Boolean := False;
      begin
         if New_Src'Length = 0 then
            return;
         end if;
         CCL.Sessions.Edit_Source (State.Session, Idx, New_Src, Edited_OK);
         if Edited_OK then
            State.Shown (Idx).Valid := False;
            declare
               Keep : constant Natural := Natural'Min (New_Src'Length, Maximum_Raw_Input);
            begin
               State.Meta (Idx).Raw_Input := [others => ' '];
               State.Meta (Idx).Raw_Input (1 .. Keep) := New_Src (New_Src'First .. New_Src'First + Keep - 1);
               State.Meta (Idx).Raw_Length := Keep;
            end;
            State.Meta (Idx).Run_Requested := True;
            State.Meta (Idx).Due_Ms := 1;
            Set_Notice (State, "Updated %" & Image (Idx) & " — propagating live across graph");
         else
            Set_Notice (State, "Could not update %" & Image (Idx));
         end if;
      end Commit_Node_Edit;

      procedure Step_Int_Node (Idx : CCL.Sessions.History_Index; Delta_Val : Integer) is
         E : CCL.Sessions.Submission;
         Found : Boolean;
      begin
         CCL.Sessions.Recall (State.Session, Idx, E, Found);
         if not Found or else E.Outcome.Status /= CCL.Language.Succeeded
           or else not E.Outcome.Has_Value
           or else E.Outcome.Has_Text or else E.Outcome.Has_Character
           or else E.Outcome.Has_List or else E.Outcome.Has_Literal
           or else E.Outcome.Result_Value.Kind /= CCL.VM.Integer_Value
         then
            return;
         end if;
         declare
            use type Interfaces.Integer_64;
            Next_Val : constant Interfaces.Integer_64 := E.Outcome.Result_Value.Integer + Interfaces.Integer_64 (Delta_Val);
            Img : constant String := Interfaces.Integer_64'Image (Next_Val);
            Clean : constant String := (if Img (Img'First) = ' ' then Img (Img'First + 1 .. Img'Last) else Img);
         begin
            Commit_Node_Edit (Idx, Clean);
         end;
      end Step_Int_Node;

      procedure Start_Inline_Edit (Idx : CCL.Sessions.History_Index; As_Filter : Boolean) is
         E : CCL.Sessions.Submission;
         Found : Boolean;
      begin
         State.Editing_Node := Idx;
         State.Editing_Filter := As_Filter;
         State.Selected_Node := Idx;
         if As_Filter then
            State.Meta (Idx).Filter_Open := True;
            Set_Notice (State, "Filtering %" & Image (Idx) & " — type to filter, Enter to apply, Esc to clear");
            return;
         end if;
         CCL.Sessions.Recall (State.Session, Idx, E, Found);
         if Found then
            declare
               Raw_Src : constant String := E.Source (1 .. E.Source_Length);
               Prefix  : constant String :=
                 (if E.Alias_Length > 0
                  then "(define " & E.Alias (1 .. E.Alias_Length) & " "
                  else "");
               Cur : constant String :=
                 (if Prefix'Length > 0
                    and then Raw_Src'Length > Prefix'Length + 1
                    and then Raw_Src (Raw_Src'First .. Raw_Src'First + Prefix'Length - 1) = Prefix
                    and then Raw_Src (Raw_Src'Last) = ')'
                  then Raw_Src (Raw_Src'First + Prefix'Length .. Raw_Src'Last - 1)
                  else Raw_Src);
               Keep : constant Natural := Natural'Min (Cur'Length, State.Node_Edit_Buf'Last);
            begin
               State.Node_Edit_Buf := [others => ' '];
               State.Node_Edit_Buf (1 .. Keep) := Cur (Cur'First .. Cur'First + Keep - 1);
               State.Node_Edit_Len := Keep;
            end;
         else
            State.Node_Edit_Len := 0;
         end if;
         Set_Notice (State, "Editing %" & Image (Idx) & " inline — Enter to apply live, Esc to cancel");
      end Start_Inline_Edit;

      procedure Node_Edit_Key is
         Idx : constant CCL.Sessions.History_Index := State.Editing_Node;
      begin
         case Event.Kind is
            when Text_Input =>
               if Event.Character_Value in ' ' .. '~' then
                  if State.Editing_Filter then
                     if State.Meta (Idx).Filter_Length < Maximum_Filter_Text then
                        State.Meta (Idx).Filter_Length := State.Meta (Idx).Filter_Length + 1;
                        State.Meta (Idx).Filter_Text (State.Meta (Idx).Filter_Length) := Event.Character_Value;
                     end if;
                  else
                     if State.Node_Edit_Len < State.Node_Edit_Buf'Last then
                        State.Node_Edit_Len := State.Node_Edit_Len + 1;
                        State.Node_Edit_Buf (State.Node_Edit_Len) := Event.Character_Value;
                     end if;
                  end if;
               end if;
            when Backspace =>
               if State.Editing_Filter then
                  if State.Meta (Idx).Filter_Length > 0 then
                     State.Meta (Idx).Filter_Length := State.Meta (Idx).Filter_Length - 1;
                  end if;
               else
                  if State.Node_Edit_Len > 0 then
                     State.Node_Edit_Len := State.Node_Edit_Len - 1;
                  end if;
               end if;
            when Enter | Run =>
               if State.Editing_Filter then
                  State.Editing_Node := 0;
                  State.Editing_Filter := False;
               else
                  declare
                     Src : constant String := State.Node_Edit_Buf (1 .. State.Node_Edit_Len);
                  begin
                     State.Editing_Node := 0;
                     State.Editing_Filter := False;
                     Commit_Node_Edit (Idx, Src);
                     Submitted := True;
                  end;
               end if;
            when Escape =>
               if State.Editing_Filter then
                  State.Meta (Idx).Filter_Length := 0;
                  State.Meta (Idx).Filter_Open := False;
               end if;
               State.Editing_Node := 0;
               State.Editing_Filter := False;
               Set_Notice (State, "Inline edit closed");
            when others =>
               null;
         end case;
      end Node_Edit_Key;
   begin
      Submitted := False;
      Redraw := True;
      if State.Secret_Entry then
         Secret_Key;
         Invalidate_All (State);
         return;
      end if;
      if State.Editing_Node > 0
        and then Event.Kind in Text_Input | Backspace | Delete | Enter | Run | Escape
      then
         declare
            Edit_Idx : constant CCL.Sessions.History_Index := State.Editing_Node;
         begin
            Node_Edit_Key;
            if Event.Kind in Text_Input | Backspace and then State.Graph_Mode then
               Mark_Damage (State, Node_Damage_Rect (State, Edit_Idx));
               Mark_Damage (State, State.Last_Tooltip);
            else
               Invalidate_All (State);
            end if;
         end;
         return;
      end if;
      if Event.Kind in Text_Input | Backspace | Delete | Escape then
         State.Notice_Length := 0;
      end if;
      case Event.Kind is
         when No_Event => Redraw := False;
         when Text_Input =>
            if Event.Control then
               if Event.Character_Value in 'l' | 'L' then
                  Clear_Transcript;
               elsif Event.Character_Value in 'u' | 'U' then
                  Set_Input (State, "");
                  State.Popup_Open := False;
               elsif Event.Character_Value in 'z' | 'Z' and then Edit.Content (State.Input)'Length = 0 then
                  declare
                     Undone : Boolean;
                     Msg    : String (1 .. 120);
                     Len    : Natural;
                  begin
                     CCL.Sessions.Undo (State.Session, Undone, Msg, Len);
                     if Undone then
                        for K in 1 .. Count loop
                           declare
                              CE : CCL.Sessions.Submission; CF : Boolean;
                           begin
                              CCL.Sessions.Recall (State.Session, K, CE, CF);
                              if CF and then not CE.Deleted and then not CE.Frozen_Snapshot
                                and then not CE.Effectful
                              then
                                 State.Shown (K).Valid := False;
                                 State.Meta (K).Run_Requested := True;
                                 State.Meta (K).Due_Ms := 1;
                              end if;
                           end;
                        end loop;
                        Set_Notice (State, Msg (1 .. Len) & " — graph restored");
                     else
                        Set_Notice (State, "Nothing to undo");
                     end if;
                  end;
               end if;
            elsif Event.Character_Value in ' ' .. '~' then
               Edit.Insert (State.Input, [1 => Event.Character_Value], Changed);
               Edited := True;
               Dock_Only := True;
            end if;
         when Backspace =>
            Edit.Backspace (State.Input, Changed);
            Edited := True;
            Dock_Only := True;
         when Delete =>
            if State.Graph_Mode and then State.Selected_Node in 1 .. Count
              and then Edit.Content (State.Input)'Length = 0
            then
               declare
                  SE : CCL.Sessions.Submission; SF : Boolean;
                  Del_C, Orph_C : Natural := 0;
               begin
                  CCL.Sessions.Recall (State.Session, State.Selected_Node, SE, SF);
                  if SF and then not SE.Deleted and then SE.Cell_ID /= CCL.Sessions.No_Cell then
                     CCL.Sessions.Delete_Cell (State.Session, SE.Cell_ID, False, Del_C, Orph_C);
                     State.Selected_Node := 0;
                     for K in 1 .. Count loop
                        declare
                           CE : CCL.Sessions.Submission; CF : Boolean;
                        begin
                           CCL.Sessions.Recall (State.Session, K, CE, CF);
                           if CF and then not CE.Deleted
                             and then CCL.Sessions.Deleted_Dependency (State.Session, CE) /= CCL.Sessions.No_Cell
                           then
                              State.Meta (K).Run_Requested := True;
                              State.Meta (K).Due_Ms := 1;
                           end if;
                        end;
                     end loop;
                     if Orph_C > 0 then
                        Set_Notice (State, "Deleted %" & Image (SE.Cell_ID) & " (" & Image (Orph_C) &
                                           " dependent orphaned) — Undo or Ctrl+Z to restore");
                     else
                        Set_Notice (State, "Deleted %" & Image (SE.Cell_ID) & " — Undo or Ctrl+Z to restore");
                     end if;
                  end if;
               end;
            else
               Edit.Delete_Forward (State.Input, Changed);
               Edited := True;
               Dock_Only := True;
            end if;
         when Left | Right =>
            Edit.Move (State.Input,
              (if Event.Kind = Left then
                 (if Event.Control then Edit.Move_Word_Left else Edit.Move_Left)
               else (if Event.Control then Edit.Move_Word_Right else Edit.Move_Right)),
              Event.Shift);
            Edited := True;
            Dock_Only := True;
         when Home | End_Key =>
            if Event.Control then
               Edit.Move (State.Input, (if Event.Kind = Home then Edit.Move_Start else Edit.Move_End), Event.Shift);
            else
               Line_Edge (To_End => Event.Kind = End_Key);
            end if;
            Edited := True;
            Dock_Only := True;
         when Up | Down =>
            Locate (Text, State.Columns, Cursor, Row, Column);
            if State.Popup_Open then
               if Event.Kind = Up then
                  State.Selected := (if State.Selected = 1 then State.Candidate_Total else State.Selected - 1);
               else
                  State.Selected := (if State.Selected >= State.Candidate_Total then 1 else State.Selected + 1);
               end if;
            elsif Event.Kind = Up and then Row > 0 then
               Move_Row (-1);
            elsif Event.Kind = Down and then Row + 1 < Row_Count (Text, State.Columns) then
               Move_Row (1);
            elsif Event.Kind = Up and then Count > 0 then
               declare
                  Start_Idx : Natural;
                  Found_Idx : Natural := 0;
               begin
                  if State.Recalled = 0 then
                     State.Draft := State.Input;
                     Start_Idx := Count;
                  else
                     Start_Idx := State.Recalled - 1;
                  end if;
                  declare
                     Prefix : constant String := Edit.Content (State.Draft);
                  begin
                     for K in reverse 1 .. Start_Idx loop
                        if Matches_Prefix (K, Prefix) then
                           Found_Idx := K;
                           exit;
                        end if;
                     end loop;
                  end;
                  if Found_Idx > 0 then
                     State.Recalled := Found_Idx;
                     Recall;
                  end if;
               end;
            elsif Event.Kind = Down and then State.Recalled > 0 then
               declare
                  Found_Idx : Natural := 0;
                  Prefix    : constant String := Edit.Content (State.Draft);
               begin
                  for K in State.Recalled + 1 .. Count loop
                     if Matches_Prefix (K, Prefix) then
                        Found_Idx := K;
                        exit;
                     end if;
                  end loop;
                  if Found_Idx > 0 then
                     State.Recalled := Found_Idx;
                     Recall;
                  else
                     State.Recalled := 0;
                     State.Input := State.Draft;
                  end if;
               end;
            end if;
         when Page_Up => Scroll_By (State.Page);
         when Page_Down => Scroll_By (-State.Page);
         when Wheel_Up =>
            if State.Streams_Mode then
               if Event.Shift then
                  State.Streams_View.Pan_X := State.Streams_View.Pan_X + 56;
               else
                  NG.Zoom_At (State.Streams_View, State.Graph_Bounds, State.Pointer_X, State.Pointer_Y, NG.Zoom_Step);
                  Set_Notice (State, "Zoom " & Image (State.Streams_View.Zoom) & "%");
               end if;
            elsif State.Graph_Mode then
               if Event.Shift then
                  State.Graph_View.Pan_X := State.Graph_View.Pan_X + 56;
               else
                  NG.Zoom_At (State.Graph_View, State.Graph_Bounds, State.Pointer_X, State.Pointer_Y, NG.Zoom_Step);
                  Set_Notice (State, "Zoom " & Image (State.Graph_View.Zoom) & "%");
               end if;
            else
               Scroll_By (WHEEL_ROWS * Line_Height);
            end if;
         when Wheel_Down =>
            if State.Streams_Mode then
               if Event.Shift then
                  State.Streams_View.Pan_X := State.Streams_View.Pan_X - 56;
               else
                  NG.Zoom_At (State.Streams_View, State.Graph_Bounds, State.Pointer_X, State.Pointer_Y, -NG.Zoom_Step);
                  Set_Notice (State, "Zoom " & Image (State.Streams_View.Zoom) & "%");
               end if;
            elsif State.Graph_Mode then
               if Event.Shift then
                  State.Graph_View.Pan_X := State.Graph_View.Pan_X - 56;
               else
                  NG.Zoom_At (State.Graph_View, State.Graph_Bounds, State.Pointer_X, State.Pointer_Y, -NG.Zoom_Step);
                  Set_Notice (State, "Zoom " & Image (State.Graph_View.Zoom) & "%");
               end if;
            else
               Scroll_By (-WHEEL_ROWS * Line_Height);
            end if;
         when Toggle_Notation =>
            Set_Notation (State, (if State.Notation = CCL.Interfaces.Console.Lisp
                                  then CCL.Interfaces.Console.Basic else CCL.Interfaces.Console.Lisp));
            Redraw := True;
         when Enter =>
            if State.Popup_Open and then not Event.Shift then
               Accept_Candidate (State, State.Selected);
               Edited := True;
            elsif Event.Shift or else
              (not Event.Control and then HL.Balance (Text) = HL.Open_Forms)
            then
               --  Continue the form on a new line, indented by its depth.
               Edit.Insert (State.Input, ASCII.LF &
                 String'(1 .. 2 * Natural'Min (HL.Open_Depth (Text (Text'First .. Text'First + Cursor - 2)), 16) => ' '),
                 Changed);
               Edited := True;
            else
               Submit;
            end if;
         when Run => Submit;
         when Tab =>
            if State.Popup_Open then
               Accept_Candidate (State, State.Selected);
            else
               Refresh_Completion (State, Explicit => True);
               if State.Candidate_Total = 1 then
                  Accept_Candidate (State, 1);
               elsif State.Candidate_Total = 0 then
                  Edit.Insert (State.Input, "  ", Changed);
               end if;
            end if;
            Edited := True;
         when Complete => Refresh_Completion (State, Explicit => True);
         when Escape =>
            if State.Popup_Open then
               State.Popup_Open := False;
            else
               Set_Input (State, "");
               State.Signature_Visible := False;
            end if;
            Dock_Only := True;
         when Select_All =>
            Edit.Select_All (State.Input);
            Dock_Only := True;
         when Pointer_Move =>
            State.Pointer_X := Event.X; State.Pointer_Y := Event.Y;
            State.Pointer_Known := True;
            if State.Scroll_Active or else Point_In_Rect (Event.X, Event.Y, State.Scroll_Bounds) then
               Redraw := True;
               Mark_Damage (State, State.Scroll_Bounds);
               Partial_Damage_Set := True;
            elsif State.Selecting then
               Place_From_Pointer (Extend => True);
               Dock_Only := True;
            else
               declare
                  Prev_Hovered : constant Hit_Count := State.Hovered;
                  Now_Hovered  : constant Hit_Count := Hit_At (State, Event.X, Event.Y);
               begin
                  Redraw := Now_Hovered /= Prev_Hovered;
                  State.Hovered := Now_Hovered;
                  Partial_Damage_Set := True;
                  if Redraw then
                     Mark_Damage (State, State.Last_Tooltip);
                     if State.Streams_Mode then
                        Mark_Damage (State, State.Last_Transcript);
                     end if;
                     if Prev_Hovered in 1 .. State.Hit_Total then
                        Mark_Damage (State, Inflate_Rect (State.Hits (Prev_Hovered).Area, 4));
                        if State.Graph_Mode and then State.Hits (Prev_Hovered).Item in 1 .. Count then
                           Mark_Damage (State, Node_Damage_Rect (State, State.Hits (Prev_Hovered).Item));
                        elsif not State.Graph_Mode and then State.Hits (Prev_Hovered).Item in 1 .. Count then
                           Mark_Damage (State, State.Last_Transcript);
                        end if;
                     end if;
                     if Now_Hovered in 1 .. State.Hit_Total then
                        Mark_Damage (State, Inflate_Rect (State.Hits (Now_Hovered).Area, 4));
                        if State.Graph_Mode and then State.Hits (Now_Hovered).Item in 1 .. Count then
                           Mark_Damage (State, Node_Damage_Rect (State, State.Hits (Now_Hovered).Item));
                        elsif not State.Graph_Mode and then State.Hits (Now_Hovered).Item in 1 .. Count then
                           Mark_Damage (State, State.Last_Transcript);
                        end if;
                        if State.Hits (Now_Hovered).Kind not in Input_Hit | Completion_Hit
                          and then not Is_Empty (State.Last_Bounds)
                        then
                           declare
                              Band_T : constant Natural :=
                                Natural (Integer'Max (Integer (State.Last_Bounds.y), Integer (Event.Y) - 44));
                              Band_B : constant Natural :=
                                Natural (Integer'Min (Integer (State.Last_Bounds.y + State.Last_Bounds.h),
                                                      Integer (Event.Y) + 64));
                           begin
                              if Band_B > Band_T then
                                 Mark_Damage (State, (State.Last_Bounds.x, Band_T,
                                                      State.Last_Bounds.w, Band_B - Band_T));
                              end if;
                           end;
                        end if;
                     end if;
                  end if;
               end;
            end if;
         when Pointer_Down =>
            State.Pointer_X := Event.X; State.Pointer_Y := Event.Y;
            State.Pointer_Known := True;
            if State.Scroll_Limit > 0 and then Point_In_Rect (Event.X, Event.Y, State.Scroll_Bounds) then
               State.Scroll_Down := True;
               State.Scroll_Pressed := True;
               State.Scroll_Active := True;
               State.Popup_Open := False;
               Redraw := True;
               return;
            end if;
            declare
               Target : constant Hit_Count := Hit_At (State, Event.X, Event.Y);
               Entry_Value : CCL.Sessions.Submission;
               Found : Boolean;
            begin
               if Target = 0 then
                  State.Popup_Open := False;
                  State.Editing_Node := 0;
                  State.Editing_Filter := False;
                  if State.Streams_Mode then
                     State.Panning := True;
                     State.Pan_Start_X := Integer (Event.X) - State.Streams_View.Pan_X;
                     State.Pan_Start_Y := Integer (Event.Y) - State.Streams_View.Pan_Y;
                  elsif State.Graph_Mode then
                     State.Selected_Node := 0;
                     State.Selected_Set := [others => False];
                     State.Panning := True;
                     State.Pan_Start_X := Integer (Event.X) - State.Graph_View.Pan_X;
                     State.Pan_Start_Y := Integer (Event.Y) - State.Graph_View.Pan_Y;
                  end if;
               else
                  declare
                     H : constant Hit := State.Hits (Target);
                  begin
                     if H.Kind not in Node_Edit_Hit | Node_Input_Field_Hit | Node_Filter_Hit then
                        State.Editing_Node := 0;
                        State.Editing_Filter := False;
                     end if;
                     case H.Kind is
                        when Mode_Toggle_Hit =>
                           declare
                              Target_Graph : constant Boolean :=
                                (if H.Item = 1 then True
                                 elsif H.Item = 0 then False
                                 else not State.Graph_Mode);
                           begin
                              if State.Streams_Mode or else State.Graph_Mode /= Target_Graph then
                                 State.Streams_Mode := False;
                                 State.Graph_Mode := Target_Graph;
                                 State.Popup_Open := False;
                                 Set_Notice
                                   (State,
                                    (if State.Graph_Mode
                                     then "Node-Graph view (wheel to zoom, drag cards/canvas, click [%N] to reference)"
                                     else "Console view"));
                              end if;
                           end;
                        when Streams_Toggle_Hit =>
                           if not State.Streams_Mode then
                              State.Streams_Mode := True;
                              State.Graph_Mode := False;
                              Sync_Stream_Topology (State, Force_Layout => True);
                              State.Popup_Open := False;
                              Set_Notice
                                (State,
                                 "Live Streams Patchbay (drag Outlet -> Inlet to splice, hover wire for datatype, click wire to disconnect)");
                           end if;
                        when Graph_Zoom_In_Hit =>
                           if State.Streams_Mode then
                              NG.Zoom_At
                                (State.Streams_View, State.Graph_Bounds,
                                 State.Graph_Bounds.x + State.Graph_Bounds.w / 2,
                                 State.Graph_Bounds.y + State.Graph_Bounds.h / 2,
                                 NG.Zoom_Step);
                              Set_Notice (State, "Zoom " & Image (State.Streams_View.Zoom) & "%");
                           else
                              NG.Zoom_At
                                (State.Graph_View, State.Graph_Bounds,
                                 State.Graph_Bounds.x + State.Graph_Bounds.w / 2,
                                 State.Graph_Bounds.y + State.Graph_Bounds.h / 2,
                                 NG.Zoom_Step);
                              Set_Notice (State, "Zoom " & Image (State.Graph_View.Zoom) & "%");
                           end if;
                        when Graph_Zoom_Out_Hit =>
                           if State.Streams_Mode then
                              NG.Zoom_At
                                (State.Streams_View, State.Graph_Bounds,
                                 State.Graph_Bounds.x + State.Graph_Bounds.w / 2,
                                 State.Graph_Bounds.y + State.Graph_Bounds.h / 2,
                                 -NG.Zoom_Step);
                              Set_Notice (State, "Zoom " & Image (State.Streams_View.Zoom) & "%");
                           else
                              NG.Zoom_At
                                (State.Graph_View, State.Graph_Bounds,
                                 State.Graph_Bounds.x + State.Graph_Bounds.w / 2,
                                 State.Graph_Bounds.y + State.Graph_Bounds.h / 2,
                                 -NG.Zoom_Step);
                              Set_Notice (State, "Zoom " & Image (State.Graph_View.Zoom) & "%");
                           end if;
                        when Graph_Zoom_Reset_Hit =>
                           if State.Streams_Mode then
                              State.Streams_View.Zoom := NG.Default_Zoom;
                           else
                              State.Graph_View.Zoom := NG.Default_Zoom;
                           end if;
                           Set_Notice (State, "Zoom 100%");
                        when Graph_Tidy_Hit =>
                           if State.Streams_Mode then
                              Sync_Stream_Topology (State, Force_Layout => True);
                              Set_Notice (State, "Streams organized into left-to-right patchbay layout");
                           else
                              Tidy_Graph (State);
                              Set_Notice (State, "Graph organized into layered DAG layout");
                           end if;
                        when Graph_Fit_Hit =>
                           if State.Streams_Mode then
                              Sync_Stream_Topology (State);
                              Fit_Streams (State);
                              Set_Notice (State, "Fitted streams (" & Image (State.Streams_View.Zoom) & "%)");
                           else
                              declare
                                 Min_X : Integer := Integer'Last;
                                 Min_Y : Integer := Integer'Last;
                                 Max_X : Integer := Integer'First;
                                 Max_Y : Integer := Integer'First;
                                 Any_Node : Boolean := False;
                              begin
                                 for K in 1 .. Count loop
                                    if State.Meta (K).Graph_Pinned then
                                       Any_Node := True;
                                       Min_X := Integer'Min (Min_X, State.Meta (K).Graph_X);
                                       Min_Y := Integer'Min (Min_Y, State.Meta (K).Graph_Y);
                                       Max_X := Integer'Max (Max_X, State.Meta (K).Graph_X + Integer (State.Meta (K).Graph_W));
                                       Max_Y := Integer'Max (Max_Y, State.Meta (K).Graph_Y + Integer (State.Meta (K).Graph_H));
                                    end if;
                                 end loop;
                                 if Any_Node and then State.Graph_Bounds.w > 0 then
                                    NG.Fit_Bounds (State.Graph_View, State.Graph_Bounds, Min_X, Min_Y, Max_X, Max_Y);
                                    Set_Notice (State, "Fitted graph (" & Image (State.Graph_View.Zoom) & "%)");
                                 else
                                    Tidy_Graph (State);
                                 end if;
                              end;
                           end if;
                        when Graph_Add_Input_Hit =>
                           Run_Source ("10");
                           declare
                              Now_Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
                           begin
                              if Now_Count > 0 then
                                 State.Meta (Now_Count).Is_Input := True;
                                 State.Selected_Node := Now_Count;
                                 Start_Inline_Edit (Now_Count, As_Filter => False);
                              end if;
                           end;
                        when Node_Edit_Hit | Node_Input_Field_Hit =>
                           if H.Item in 1 .. Count then
                              Start_Inline_Edit (H.Item, As_Filter => False);
                           end if;
                        when Node_Step_Dec_Hit =>
                           if H.Item in 1 .. Count then
                              State.Selected_Node := H.Item;
                              Step_Int_Node (H.Item, -1);
                           end if;
                        when Node_Step_Inc_Hit =>
                           if H.Item in 1 .. Count then
                              State.Selected_Node := H.Item;
                              Step_Int_Node (H.Item, 1);
                           end if;
                        when Node_Filter_Hit =>
                           if H.Item in 1 .. Count then
                              if State.Meta (H.Item).Filter_Open and then State.Editing_Node = H.Item and then State.Editing_Filter then
                                 State.Editing_Node := 0;
                                 State.Editing_Filter := False;
                              else
                                 Start_Inline_Edit (H.Item, As_Filter => True);
                              end if;
                           end if;
                        when Node_Table_Toggle_Hit =>
                           if H.Item in 1 .. Count then
                              State.Meta (H.Item).Table_Expanded := not State.Meta (H.Item).Table_Expanded;
                           end if;
                        when Node_Table_Header_Hit =>
                           if H.Item in 1 .. Count and then H.Column in 1 .. Maximum_Table_Columns then
                              if State.Meta (H.Item).Sort_Column = H.Column then
                                 State.Meta (H.Item).Sort_Descending := not State.Meta (H.Item).Sort_Descending;
                              else
                                 State.Meta (H.Item).Sort_Column := H.Column;
                                 State.Meta (H.Item).Sort_Descending := False;
                              end if;
                              Set_Notice (State, "Sorted %" & Image (H.Item) & " column" & Natural'Image (H.Column) &
                                (if State.Meta (H.Item).Sort_Descending then " (desc)" else " (asc)"));
                           end if;
                        when Col_Resize_Hit =>
                           if H.Item in 1 .. Count and then H.Column in 1 .. Maximum_Table_Columns then
                              State.Resize_Item := H.Item;
                              State.Resize_Col := H.Column;
                              State.Resize_Start_X := Integer (Event.X);
                              State.Resize_Start_W := Natural'Max (36, H.First);
                           end if;
                        when Node_Resize_Hit =>
                           if H.Item in 1 .. Count then
                              State.Selected_Node := H.Item;
                              State.Resize_Node := H.Item;
                              State.Meta (H.Item).Graph_Pinned := True;
                              State.Meta (H.Item).Size_Pinned := True;
                              State.Node_Resize_Start_X := Integer (Event.X);
                              State.Node_Resize_Start_Y := Integer (Event.Y);
                              State.Node_Resize_Orig_W := State.Meta (H.Item).Graph_W;
                              State.Node_Resize_Orig_H := State.Meta (H.Item).Graph_H;
                           end if;
                        when Node_Expand_Hit =>
                           if H.Item in 1 .. Count then
                              State.Selected_Node := H.Item;
                              State.Meta (H.Item).Expanded := not State.Meta (H.Item).Expanded;
                              State.Meta (H.Item).Size_Pinned := False;
                              Set_Notice (State, (if State.Meta (H.Item).Expanded
                                                  then "Expanded %" & Image (H.Item) & " (click again or drag corner to resize)"
                                                  else "Restored %" & Image (H.Item) & " compact size"));
                           end if;
                        when Node_Delete_Hit =>
                           if H.Item in 1 .. Count and then H.First > 0 then
                              declare
                                 Del_C, Orph_C : Natural := 0;
                              begin
                                 CCL.Sessions.Delete_Cell (State.Session, H.First, False, Del_C, Orph_C);
                                 if State.Selected_Node = H.Item then
                                    State.Selected_Node := 0;
                                 end if;
                                 if State.Editing_Node = H.Item then
                                    State.Editing_Node := 0;
                                    State.Editing_Filter := False;
                                 end if;
                                 for K in 1 .. Count loop
                                    declare
                                       CE : CCL.Sessions.Submission; CF : Boolean;
                                    begin
                                       CCL.Sessions.Recall (State.Session, K, CE, CF);
                                       if CF and then not CE.Deleted
                                         and then CCL.Sessions.Deleted_Dependency (State.Session, CE) /= CCL.Sessions.No_Cell
                                       then
                                          State.Meta (K).Run_Requested := True;
                                          State.Meta (K).Due_Ms := 1;
                                       end if;
                                    end;
                                 end loop;
                                 if Orph_C > 0 then
                                    Set_Notice (State, "Deleted %" & Image (H.First) & " (" & Image (Orph_C) &
                                                       " dependent orphaned) — click Undo or :undo to restore");
                                 else
                                    Set_Notice (State, "Deleted %" & Image (H.First) & " — click Undo or :undo to restore");
                                 end if;
                              end;
                           end if;
                        when Graph_Undo_Hit =>
                           declare
                              Undone : Boolean;
                              Msg    : String (1 .. 120);
                              Len    : Natural;
                           begin
                              CCL.Sessions.Undo (State.Session, Undone, Msg, Len);
                              if Undone then
                                 for K in 1 .. Count loop
                                    declare
                                       CE : CCL.Sessions.Submission; CF : Boolean;
                                    begin
                                       CCL.Sessions.Recall (State.Session, K, CE, CF);
                                       if CF and then not CE.Deleted and then not CE.Frozen_Snapshot
                                         and then not CE.Effectful
                                       then
                                          State.Shown (K).Valid := False;
                                          State.Meta (K).Run_Requested := True;
                                          State.Meta (K).Due_Ms := 1;
                                       end if;
                                    end;
                                 end loop;
                                 Set_Notice (State, Msg (1 .. Len) & " — graph restored");
                              else
                                 Set_Notice (State, "Nothing to undo");
                              end if;
                           end;
                        when Cell_Ref_Hit | Dep_Chip_Hit =>
                           if H.First > 0 then
                              declare
                                 Ref : constant String := "%" & Image (H.First);
                                 Cur : constant String := Edit.Content (State.Input);
                                 Need_Space : constant Boolean :=
                                   Cur'Length > 0 and then Cur (Cur'Last) not in ' ' | '(' | '[' | ASCII.LF;
                              begin
                                 Edit.Insert (State.Input, (if Need_Space then " " & Ref else Ref), Changed);
                                 Set_Notice (State, "Inserted " & Ref & " at cursor");
                              end;
                           end if;
                        when Run_Cell_Hit =>
                           if H.Item in 1 .. Count then
                              State.Meta (H.Item).Run_Requested := True;
                              State.Meta (H.Item).Due_Ms := 1;
                              Set_Notice (State, "Running %" & Image (H.First) & "...");
                           end if;
                        when Freeze_Cell_Hit =>
                           if H.First > 0 then
                              Run_Source (":freeze %" & Image (H.First));
                              Set_Notice (State, "Frozen snapshot of %" & Image (H.First) & " created");
                           end if;
                        when Graph_Node_Hit =>
                           if H.Item in 1 .. Count then
                              if Event.Shift or else Event.Control then
                                 State.Selected_Set (H.Item) := not State.Selected_Set (H.Item);
                                 State.Selected_Node :=
                                   (if State.Selected_Set (H.Item) then H.Item else State.Selected_Node);
                              else
                                 if not State.Selected_Set (H.Item) then
                                    State.Selected_Set := [others => False];
                                    State.Selected_Set (H.Item) := True;
                                 end if;
                                 State.Selected_Node := H.Item;
                              end if;
                              State.Drag_Node := H.Item;
                              declare
                                 WX : constant Integer := NG.Screen_To_World_X (State.Graph_View, State.Graph_Bounds, Integer (Event.X));
                                 WY : constant Integer := NG.Screen_To_World_Y (State.Graph_View, State.Graph_Bounds, Integer (Event.Y));
                              begin
                                 if not State.Meta (H.Item).Graph_Pinned then
                                    State.Meta (H.Item).Graph_X :=
                                      NG.Screen_To_World_X (State.Graph_View, State.Graph_Bounds, Integer (H.Area.x));
                                    State.Meta (H.Item).Graph_Y :=
                                      NG.Screen_To_World_Y (State.Graph_View, State.Graph_Bounds, Integer (H.Area.y));
                                    State.Meta (H.Item).Graph_Pinned := True;
                                 end if;
                                 State.Drag_Offset_X := WX - State.Meta (H.Item).Graph_X;
                                 State.Drag_Offset_Y := WY - State.Meta (H.Item).Graph_Y;
                              end;
                           end if;
                        when Stream_Node_Hit =>
                           if H.Item in State.Stream_Nodes'Range and then State.Stream_Nodes (H.Item).Used then
                              State.Drag_Stream_Node := H.Item;
                              declare
                                 WX : constant Integer :=
                                   NG.Screen_To_World_X (State.Streams_View, State.Graph_Bounds, Integer (Event.X));
                                 WY : constant Integer :=
                                   NG.Screen_To_World_Y (State.Streams_View, State.Graph_Bounds, Integer (Event.Y));
                              begin
                                 State.Drag_Offset_X := WX - State.Stream_Nodes (H.Item).X;
                                 State.Drag_Offset_Y := WY - State.Stream_Nodes (H.Item).Y;
                              end;
                           end if;
                        when Stream_Outlet_Hit =>
                           State.Wire_Dragging := True;
                           State.Wire_From_Slot := CCL.IPC.Client.Endpoint_Slot (H.Item);
                           State.Wire_From_Port := CCL.IPC.Port_Index (H.Column);
                           State.Wire_From_X := Integer (H.Area.x) + Integer (H.Area.w) / 2;
                           State.Wire_From_Y := Integer (H.Area.y) + Integer (H.Area.h) / 2;
                           Set_Notice (State, "Drag to a matching green Inlet socket to splice live");
                        when Stream_Inlet_Hit =>
                           Set_Notice (State, "Drag from an Outlet socket to splice into this Inlet");
                        when Stream_Wire_Hit =>
                           if H.Item in 1 .. State.Stream_Topology.Edge_Count then
                              declare
                                 OK  : Boolean;
                                 Msg : String (1 .. 120);
                                 Len : Natural;
                              begin
                                 CCL_IPC_Bindings.Unsplice_Edge (H.Item, OK, Msg, Len);
                                 if Len > 0 then
                                    Set_Notice (State, Msg (1 .. Len));
                                 end if;
                                 if OK then
                                    Sync_Stream_Topology (State);
                                 end if;
                              end;
                           end if;
                        when Example_Hit => Set_Input (State, Example (H.Item));
                        when Source_Hit | Name_Hit | Badge_Hit =>
                           CCL.Sessions.Recall (State.Session, H.Item, Entry_Value, Found);
                           if Found and then not Entry_Value.Source_Truncated then
                              Set_Input (State, Displayed (State, H.Item, Entry_Value));
                           end if;
                        when Result_Hit =>
                           CCL.Sessions.Recall (State.Session, H.Item, Entry_Value, Found);
                           if Found and then Entry_Value.Outcome.Status = CCL.Language.Succeeded then
                              Edit.Insert (State.Input, Result_Source (Entry_Value.Outcome), Changed);
                           end if;
                        when Cell_Hit =>
                           CCL.Sessions.Recall (State.Session, H.Item, Entry_Value, Found);
                           if Found and then H.Last <= CCL.Held_Texts.Length (Entry_Value.Outcome.Literal) then
                              if Event.Control and then H.Column > 0 then
                                 --  Drill down: keep the rows whose field equals this cell.
                                 Set_Input (State, Row_Query
                                   ("where", Entry_Value,
                                    "(= " & Field_Access (Entry_Value, H.Column) & " " &
                                    CCL.Held_Texts.Slice (Entry_Value.Outcome.Literal, H.First, H.Last) & ")"));
                              else
                                 Edit.Insert (State.Input, CCL.Held_Texts.Slice (Entry_Value.Outcome.Literal, H.First, H.Last), Changed);
                              end if;
                           end if;
                        when Header_Hit =>
                           --  Sort the rows by this field.
                           CCL.Sessions.Recall (State.Session, H.Item, Entry_Value, Found);
                           if Found then
                              Set_Input (State, Row_Query
                                ("sort-by", Entry_Value, Field_Access (Entry_Value, H.Column)));
                           end if;
                        when Link_Hit | Page_Hit =>
                           --  Follow the link: the article's command on the word.
                           CCL.Sessions.Recall (State.Session, H.Item, Entry_Value, Found);
                           if Found then
                              declare
                                 Shown : CCL.Presentations.Presentation;
                              begin
                                 CCL.Presentations.Describe (Entry_Value.Outcome, Shown);
                                 if Shown.Kind = CCL.Presentations.Article then
                                    Run_Source (Link_Source (Entry_Value.Outcome, Shown.Page,
                                                             (H.First, H.Last), H.Kind = Page_Hit));
                                 end if;
                              end;
                           end if;
                        when Completion_Hit => Accept_Candidate (State, H.Item);
                        when Live_Hit =>
                           if H.Item in 1 .. Count then
                              if State.Meta (H.Item).Interval_Ms > 0 and then not State.Meta (H.Item).Frozen
                                and then State.Meta (H.Item).Interval_Ms /= 2_000
                              then
                                 --  Explicit :watch cell: click stops live watch.
                                 State.Meta (H.Item).Live := False;
                                 Set_Notice (State, "Entry" & Natural'Image (H.Item) & " is no longer live");
                              else
                                 State.Meta (H.Item).Frozen := not State.Meta (H.Item).Frozen;
                                 if not State.Meta (H.Item).Frozen then
                                    State.Meta (H.Item).Due_Ms := 1;
                                 end if;
                                 Set_Notice
                                   (State,
                                    (if State.Meta (H.Item).Frozen
                                     then "Cell frozen (click FROZEN to resume live updates)"
                                     else "Cell live (event-driven reactive updates resumed)"));
                              end if;
                           end if;
                        when Stream_Toggle_Hit =>
                           State.Meta (H.Item).Stream_Expanded :=
                             not State.Meta (H.Item).Stream_Expanded;
                           Set_Notice
                             (State,
                              (if State.Meta (H.Item).Stream_Expanded
                               then "Expanded stream card #" & Image (H.Item)
                               else "Collapsed stream card #" & Image (H.Item)));
                        when Input_Hit =>
                           Place_From_Pointer (Extend => Event.Shift);
                           State.Selecting := True;
                        when No_Hit => null;
                     end case;
                  end;
               end if;
               Edited := True;
            end;
         when Pointer_Drag =>
            State.Pointer_X := Event.X; State.Pointer_Y := Event.Y; State.Pointer_Known := True;
            if State.Scroll_Active then
               State.Scroll_Down := True;
               Redraw := True;
               Mark_Damage (State, State.Last_Transcript);
               Partial_Damage_Set := True;
            elsif State.Resize_Item > 0 and then State.Resize_Col in 1 .. Maximum_Table_Columns then
               declare
                  DX : constant Integer := Integer (Event.X) - State.Resize_Start_X;
                  Scaled_DX : constant Integer :=
                    (if State.Graph_Mode then (DX * 100) / Integer (State.Graph_View.Zoom) else DX);
                  New_W : constant Integer :=
                    Integer'Max (36, Integer'Min (360, Integer (State.Resize_Start_W) + Scaled_DX));
               begin
                  State.Meta (State.Resize_Item).Col_Widths (State.Resize_Col) := Natural (New_W);
                  Redraw := True;
                  if State.Graph_Mode then
                     Mark_Damage (State, Node_Damage_Rect (State, State.Resize_Item));
                  else
                     Mark_Damage (State, State.Last_Transcript);
                  end if;
                  Mark_Damage (State, State.Last_Tooltip);
                  Partial_Damage_Set := True;
               end;
            elsif State.Resize_Node > 0 then
               declare
                  DX : constant Integer := Integer (Event.X) - State.Node_Resize_Start_X;
                  DY : constant Integer := Integer (Event.Y) - State.Node_Resize_Start_Y;
                  Z  : constant Integer := Integer (State.Graph_View.Zoom);
                  NW : constant Integer :=
                    Integer'Max (220, Integer'Min (920, Integer (State.Node_Resize_Orig_W) + (DX * 100) / Z));
                  NH : constant Integer :=
                    Integer'Max (96, Integer'Min (640, Integer (State.Node_Resize_Orig_H) + (DY * 100) / Z));
               begin
                  Mark_Damage (State, Node_Damage_Rect (State, State.Resize_Node));
                  State.Meta (State.Resize_Node).Graph_W := Positive (NW);
                  State.Meta (State.Resize_Node).Graph_H := Positive (NH);
                  Mark_Damage (State, Node_Damage_Rect (State, State.Resize_Node));
                  Mark_Damage (State, State.Last_Tooltip);
                  Redraw := True;
                  Partial_Damage_Set := True;
               end;
            elsif State.Wire_Dragging then
               Mark_Damage (State, State.Last_Transcript);
               Mark_Damage (State, State.Last_Tooltip);
               Redraw := True;
               Partial_Damage_Set := True;
            elsif State.Drag_Stream_Node in State.Stream_Nodes'Range
              and then State.Stream_Nodes (State.Drag_Stream_Node).Used
            then
               State.Stream_Nodes (State.Drag_Stream_Node).X :=
                 NG.Screen_To_World_X (State.Streams_View, State.Graph_Bounds, Integer (Event.X)) - State.Drag_Offset_X;
               State.Stream_Nodes (State.Drag_Stream_Node).Y :=
                 NG.Screen_To_World_Y (State.Streams_View, State.Graph_Bounds, Integer (Event.Y)) - State.Drag_Offset_Y;
               Mark_Damage (State, State.Last_Transcript);
               Mark_Damage (State, State.Last_Tooltip);
               Redraw := True;
               Partial_Damage_Set := True;
            elsif State.Drag_Node > 0 then
               Mark_Damage (State, Node_Damage_Rect (State, State.Drag_Node));
               State.Meta (State.Drag_Node).Graph_X :=
                 NG.Screen_To_World_X (State.Graph_View, State.Graph_Bounds, Integer (Event.X)) - State.Drag_Offset_X;
               State.Meta (State.Drag_Node).Graph_Y :=
                 NG.Screen_To_World_Y (State.Graph_View, State.Graph_Bounds, Integer (Event.Y)) - State.Drag_Offset_Y;
               Mark_Damage (State, Node_Damage_Rect (State, State.Drag_Node));
               Mark_Damage (State, State.Last_Tooltip);
               Redraw := True;
               Partial_Damage_Set := True;
            elsif State.Panning then
               if State.Streams_Mode then
                  State.Streams_View.Pan_X := Integer (Event.X) - State.Pan_Start_X;
                  State.Streams_View.Pan_Y := Integer (Event.Y) - State.Pan_Start_Y;
               else
                  State.Graph_View.Pan_X := Integer (Event.X) - State.Pan_Start_X;
                  State.Graph_View.Pan_Y := Integer (Event.Y) - State.Pan_Start_Y;
               end if;
               Mark_Damage (State, State.Last_Transcript);
               Mark_Damage (State, State.Last_Tooltip);
               Redraw := True;
               Partial_Damage_Set := True;
            elsif State.Selecting then
               Place_From_Pointer (Extend => True);
               Dock_Only := True;
            else
               Redraw := False;
            end if;
         when Pointer_Up =>
            State.Pointer_X := Event.X; State.Pointer_Y := Event.Y; State.Pointer_Known := True;
            if State.Wire_Dragging then
               declare
                  Drop : constant Hit_Count := Hit_At (State, Event.X, Event.Y);
                  OK   : Boolean;
                  Msg  : String (1 .. 120);
                  Len  : Natural;
               begin
                  if Drop > 0 and then State.Hits (Drop).Kind = Stream_Inlet_Hit then
                     CCL_IPC_Bindings.Splice_Ports
                       (From_Slot => State.Wire_From_Slot,
                        From_Port => State.Wire_From_Port,
                        To_Slot   => CCL.IPC.Client.Endpoint_Slot (State.Hits (Drop).Item),
                        To_Port   => CCL.IPC.Port_Index (State.Hits (Drop).Column),
                        OK        => OK,
                        Message   => Msg,
                        Msg_Len   => Len);
                     if OK and then Len > 0 then
                        Sync_Stream_Topology (State);
                        Set_Notice (State, "Spliced: " & Msg (1 .. Len));
                     elsif Len > 0 then
                        Set_Notice (State, Msg (1 .. Len));
                     end if;
                  else
                     Set_Notice (State, "Splice cancelled");
                  end if;
               end;
               State.Wire_Dragging := False;
               Invalidate_All (State);
               Redraw := True;
               Partial_Damage_Set := True;
            elsif State.Scroll_Active or else State.Scroll_Down then
               State.Scroll_Down := False;
               State.Scroll_Released := True;
               State.Scroll_Active := False;
               Mark_Damage (State, State.Scroll_Bounds);
               Redraw := True;
               Partial_Damage_Set := True;
            else
               Redraw := False;
               Partial_Damage_Set := True;
            end if;
            State.Drag_Node := 0;
            State.Drag_Stream_Node := 0;
            State.Resize_Node := 0;
            State.Resize_Item := 0;
            State.Resize_Col := 0;
            State.Panning := False;
            State.Selecting := False;
      end case;
      if Edited and then Event.Kind not in Up | Down then
         if Event.Kind in Text_Input | Backspace | Delete then State.Recalled := 0; end if;
         Refresh_Completion (State, Explicit => False);
      end if;
      if Redraw then
         if Dock_Only then
            declare
               New_Rows : constant Positive := Row_Count (Edit.Content (State.Input), State.Columns);
            begin
               if New_Rows /= Old_Input_Rows or else Is_Empty (State.Last_Bounds) then
                  Invalidate_All (State);
               else
                  Mark_Damage (State, State.Last_Dock);
                  if Old_Popup_Open and then not Is_Empty (State.Last_Popup) then
                     Mark_Damage (State, State.Last_Popup);
                  end if;
                  if State.Popup_Open then
                     declare
                        Pop_Top : constant Natural :=
                          (if State.Last_Dock.y > 280 then State.Last_Dock.y - 280 else State.Last_Bounds.y);
                     begin
                        Mark_Damage (State, (State.Last_Bounds.x, Pop_Top, State.Last_Bounds.w,
                                             State.Last_Dock.y - Pop_Top));
                     end;
                  end if;
                  if not Is_Empty (State.Last_Tooltip) then
                     Mark_Damage (State, State.Last_Tooltip);
                  end if;
               end if;
            end;
         elsif not Partial_Damage_Set then
            Invalidate_All (State);
         end if;
      end if;
   end Handle;

   ---------------------------------------------------------------------------
   --  Drawing
   ---------------------------------------------------------------------------
   procedure Add_Hit (State : in out View_State; Item : Hit) is
   begin
      if State.Hit_Total < Maximum_Hits and then not Is_Empty (Item.Area) then
         State.Hit_Total := State.Hit_Total + 1;
         State.Hits (State.Hit_Total) := Item;
         State.Hit_Sections (State.Hit_Total) := State.Active_Section;
      end if;
   end Add_Hit;

   procedure Clear_Section_Hits (State : in out View_State; Sec : Hit_Section) is
      Write_Idx : Hit_Count := 0;
   begin
      for I in 1 .. State.Hit_Total loop
         if State.Hit_Sections (I) /= Sec then
            Write_Idx := Write_Idx + 1;
            if Write_Idx /= I then
               State.Hits (Write_Idx) := State.Hits (I);
               State.Hit_Sections (Write_Idx) := State.Hit_Sections (I);
            end if;
         end if;
      end loop;
      State.Hit_Total := Write_Idx;
   end Clear_Section_Hits;

   procedure Clear_Canvas_Node_Hits (State : in out View_State; Node_Idx : Positive) is
      Write_Idx : Hit_Count := 0;
   begin
      for I in 1 .. State.Hit_Total loop
         if not (State.Hit_Sections (I) = Sec_Canvas and then State.Hits (I).Item = Node_Idx) then
            Write_Idx := Write_Idx + 1;
            if Write_Idx /= I then
               State.Hits (Write_Idx) := State.Hits (I);
               State.Hit_Sections (Write_Idx) := State.Hit_Sections (I);
            end if;
         end if;
      end loop;
      State.Hit_Total := Write_Idx;
   end Clear_Canvas_Node_Hits;

   --  Draws Text wrapped at Columns from (X, Y), coloured by its marks (or
   --  in Plain when Plain_Only), skipping rows outside [Top, Bottom). Host
   --  operation names become Name_Hit regions for entry Item when Item > 0.
   procedure Draw_Text_Block
     (State : in out View_State; C : Canvas; X : Natural; Y : Integer;
      Text : String; Columns : Positive; Background : Color;
      Top, Bottom : Integer; Plain : Color := INK; Plain_Only : Boolean := False;
      Item : Natural := 0)
   is
      Marks : HL.Mark_Map (1 .. Text'Length);
      CW : constant Positive := Column_Width;
      LH : constant Positive := Line_Height;
      Row, Column : Natural := 0;
      Run_First : Positive := 1;
      Run_Column : Natural := 0;
      Run_Length : Natural := 0;
      Run_Color : Color := Plain;
      Run_Class : HL.Token_Class := HL.Whitespace;

      procedure Flush is
         Row_Y : constant Integer := Y + Row * LH;
      begin
         if Run_Length > 0 and then Row_Y >= Top - LH and then Row_Y < Bottom and then Row_Y >= 0 then
            Draw_Code_Text (C, X + Run_Column * CW, Natural (Row_Y),
              Text (Text'First + Run_First - 1 .. Text'First + Run_First + Run_Length - 2),
              Run_Color, Background);
            if Item > 0 and then Run_Class = HL.Host_Operation then
               Add_Hit (State, (Name_Hit, (X + Run_Column * CW, Natural (Row_Y), Run_Length * CW, LH),
                                Item, Run_First, Run_First + Run_Length - 1, 0));
            end if;
         end if;
         Run_Length := 0;
      end Flush;
   begin
      if Plain_Only then
         Marks := [others => (HL.Name, 0)];
      else
         HL.Classify (Text, Marks);
      end if;
      for I in 1 .. Text'Length loop
         declare
            Ch : constant Character := Text (Text'First + I - 1);
            Shade : constant Color := (if Plain_Only then Plain else Mark_Color (Marks (I)));
         begin
            if Ch = ASCII.LF then
               Flush;
               Row := Row + 1; Column := 0;
            else
               if Column = Columns then
                  Flush;
                  Row := Row + 1; Column := 0;
               end if;
               if Run_Length > 0 and then (Shade /= Run_Color or else Marks (I).Class /= Run_Class) then
                  Flush;
               end if;
               if Run_Length = 0 then
                  Run_First := I; Run_Column := Column; Run_Color := Shade; Run_Class := Marks (I).Class;
               end if;
               Run_Length := Run_Length + 1;
               Column := Column + 1;
            end if;
         end;
      end loop;
      Flush;
   end Draw_Text_Block;

   --  Machined Alloy semantic badge pill (2px AA corners + subtle semantic tint).
   procedure Draw_Pill (C : Canvas; Area : Rect; Label : String; Ink, Border, Fill : Color) is
      Light : constant Boolean := Current_Theme = CCL.Interfaces.Console.Daylight;
      Tinted : constant Color := Mix_Color (Ink, Fill, (if Light then 10 else 14));
      Rim    : constant Color := Mix_Color (Border, Ink, (if Light then 55 else 45));
      Hi     : constant Color := (if Light then 16#FFFFFF# else Mix_Color (16#FFFFFF#, Tinted, 10));
   begin
      Draw_Rounded_Surface (C, Area, Radius => 2, Fill_Top => Tinted, Fill_Bottom => Fill,
                            Border_Col => Rim, Top_Hi => Hi, Has_Top_Hi => Light);
      Draw_UI_Text_Transparent (C, Area.x + (Area.w - UI_Text_Width (Label)) / 2,
        Area.y + (Area.h - UI_Text_Height) / 2, Label, Ink);
   end Draw_Pill;

   --  A zigzag under one character cell: the diagnostic's position.
   procedure Draw_Squiggle (C : Canvas; X, Y, Width : Natural) is
   begin
      for I in 0 .. Width - 1 loop
         Set_Pixel (C, X + I, Y + (if (I / 2) mod 2 = 0 then 0 else 1), DANGER);
      end loop;
   end Draw_Squiggle;

   function Pill_Width (Label : String) return Natural is (UI_Text_Width (Label) + 16);

   ---------------------------------------------------------------------------
   --  Tables: a record, or a list of them, laid out under its field names.
   ---------------------------------------------------------------------------
   COLUMN_GAP : constant := 2;            --  characters between columns
   MINIMUM_COLUMN : constant := 4;
   type Width_Array is array (CCL.Types.Component_Index) of Natural;
   type Table_View is record
      Cells : CCL.Literal_Tables.Table;
      Shape : CCL.Types.Shapes.Row_Shape;
      Shown : Natural := 0;
      Widths : Width_Array := [others => 0];
   end record;

   --  The result as a table fitting Columns characters, when it has rows.
   --  A table cell as shown: its literal, in its column type's unit
   --  (CCL.Units): sizes, times and modes as people read them.
   function Cell_Text
     (Outcome : CCL.Language.Interpretation_Result; View : Table_View; Row, Column : Positive)
      return String
   is
      Cell : constant CCL.Literal_Tables.Span := CCL.Literal_Tables.Cell (View.Cells, Row, Column);
      Length : constant Natural := CCL.Held_Texts.Length (Outcome.Literal);
   begin
      if Cell.First not in 1 .. Length or else Cell.Last not in 1 .. Length then return ""; end if;
      declare
         Type_Str : constant String := CCL.Types.Image (View.Shape.Fields (Column).Type_Name);
         Raw      : constant String := CCL.Held_Texts.Slice (Outcome.Literal, Cell.First, Cell.Last);
         Human    : constant String := CCL.Units.Humanize (CCL.Units.Unit_Of (Type_Str), Raw);
         Prefix   : constant String := Type_Str & ".";
      begin
         --  For enum columns whose literal carries its own redundant type
         --  prefix (e.g. Run_State.Sending -> Sending), display the member
         --  name cleanly; Cell_Hit still inserts the canonical literal span.
         if Human'Length > Prefix'Length
           and then Human (Human'First .. Human'First + Prefix'Length - 1) = Prefix
         then
            return Human (Human'First + Prefix'Length .. Human'Last);
         end if;
         return Human;
      end;
   end Cell_Text;

   procedure Tabulate
     (Outcome : CCL.Language.Interpretation_Result; Columns : Positive;
      View : out Table_View; Found : out Boolean)
   is
      Shown : CCL.Presentations.Presentation;
      Total : Natural := 0;
   begin
      View := (others => <>);
      CCL.Presentations.Describe (Outcome, Shown);
      Found := Shown.Kind = CCL.Presentations.Table;
      if not Found then return; end if;
      View.Shape := Shown.Shape;
      View.Cells := Shown.Cells;
      --  A card shows every row: a result is as long as its value.
      View.Shown := CCL.Literal_Tables.Rows (View.Cells);
      for C in 1 .. View.Shape.Count loop
         View.Widths (C) := Natural'Max (MINIMUM_COLUMN, View.Shape.Fields (C).Identifier.Length);
         for R in 1 .. View.Shown loop
            View.Widths (C) := Natural'Max (View.Widths (C), Cell_Text (Outcome, View, R, C)'Length);
         end loop;
         Total := Total + View.Widths (C) + COLUMN_GAP;
      end loop;
      --  Narrow the widest column until the table fits.
      while Total > Columns loop
         declare
            Widest : CCL.Types.Component_Index := 1;
         begin
            for C in 2 .. View.Shape.Count loop
               if View.Widths (C) > View.Widths (Widest) then Widest := C; end if;
            end loop;
            exit when View.Widths (Widest) <= MINIMUM_COLUMN;
            View.Widths (Widest) := View.Widths (Widest) - 1;
            Total := Total - 1;
         end;
      end loop;
   end Tabulate;

   ---------------------------------------------------------------------------
   --  Pictures: an Image result, drawn from its stored pixels.
   ---------------------------------------------------------------------------
   MAXIMUM_PICTURE_HEIGHT : constant := 280;
   MAXIMUM_PICTURE_SCALE : constant := 8;
   PICTURE_FRAME : constant := 1;

   --  The size an image is shown at within Available pixels of width:
   --  whole-number enlargement while it fits, else reduction.
   procedure Picture_Size
     (Width, Height, Available : Natural; Shown_Width, Shown_Height : out Natural;
      Maximum_Height : Positive := MAXIMUM_PICTURE_HEIGHT)
   is
      Scale : Positive := 1;
   begin
      Shown_Width := 0;
      Shown_Height := 0;
      if Width = 0 or else Height = 0 then return; end if;
      while Scale < MAXIMUM_PICTURE_SCALE and then Width * (Scale + 1) <= Available and then
        Height * (Scale + 1) <= Maximum_Height
      loop
         Scale := Scale + 1;
      end loop;
      Shown_Width := Width * Scale;
      Shown_Height := Height * Scale;
      if Shown_Width > Available then
         Shown_Height := Natural'Max (1, Shown_Height * Available / Shown_Width);
         Shown_Width := Available;
      end if;
      if Shown_Height > Maximum_Height then
         Shown_Width := Natural'Max (1, Shown_Width * Maximum_Height / Shown_Height);
         Shown_Height := Maximum_Height;
      end if;
   end Picture_Size;

   --  Galleries: thumbnails in rows, each in a box, captioned.
   THUMB_WIDTH : constant := 160;
   THUMB_HEIGHT : constant := 120;
   THUMB_GAP : constant := 12;
   function Thumbs_Per_Row (Available : Natural) return Positive is
     (Positive'Max (1, (Available + THUMB_GAP) / (THUMB_WIDTH + THUMB_GAP)));
   function Gallery_Rows (Item : CCL.Presentations.Presentation; Columns : Positive) return Positive is
      Per_Row : constant Positive := Thumbs_Per_Row (Columns * Column_Width);
      Lines : constant Natural := (Item.Picture_Count + Per_Row - 1) / Per_Row;
   begin
      return Positive'Max (1, (Lines * (THUMB_HEIGHT + Line_Height + THUMB_GAP) + Line_Height - 1) / Line_Height);
   end Gallery_Rows;

   --  A picture's rows in a card: the image, then its caption.
   function Picture_Rows (Item : CCL.Presentations.Presentation; Columns : Positive) return Positive is
      Shown_Width, Shown_Height : Natural;
   begin
      Picture_Size (Item.Image_Width, Item.Image_Height, Columns * Column_Width, Shown_Width, Shown_Height);
      return (Shown_Height + 2 * PICTURE_FRAME + Line_Height - 1) / Line_Height + 1;
   end Picture_Rows;

   --  Rows the result area of a card takes.
   function Is_Vertical_Record (View : Table_View) return Boolean is
     (View.Shown = 1 and then View.Shape.Count > 5);

   function To_Chain_Model
     (Outcome : CCL.Language.Interpretation_Result;
      Chain   : CCL.Presentations.Trust_Chain_View)
      return CuBit.UI.Trust_Chain_View.Chain_Model
   is
      package TCV renames CuBit.UI.Trust_Chain_View;
      Model : TCV.Chain_Model;
      function Map_Status (S : CCL.Presentations.Chain_Status) return TCV.Card_Status is
        (case S is
           when CCL.Presentations.Status_Trusted        => TCV.Trusted,
           when CCL.Presentations.Status_Needs_Approval => TCV.Needs_Approval,
           when CCL.Presentations.Status_Dev_Build      => TCV.Dev_Build,
           when CCL.Presentations.Status_Blocked        => TCV.Blocked);
   begin
      for I in 1 .. Chain.Link_Count loop
         declare
            L : CCL.Presentations.Chain_Link_View renames Chain.Links (I);
         begin
            TCV.Set_Card
              (Model       => Model,
               Index       => I,
               Subject     => CCL.Presentations.Span_Text (Outcome, L.Subject),
               Relation    => CCL.Presentations.Span_Text (Outcome, L.Relation),
               Summary     => CCL.Presentations.Span_Text (Outcome, L.Summary),
               Fingerprint => CCL.Presentations.Span_Text (Outcome, L.Fingerprint),
               Technical   => CCL.Presentations.Span_Text (Outcome, L.Technical),
               Status      => Map_Status (L.Status));
         end;
      end loop;
      return Model;
   end To_Chain_Model;

   function Trust_Chain_Rows
     (Outcome : CCL.Language.Interpretation_Result;
      Chain   : CCL.Presentations.Trust_Chain_View) return Positive
   is
      LH : constant Positive := Line_Height;
      Px : constant Natural :=
        CuBit.UI.Trust_Chain_View.Measure_Height (To_Chain_Model (Outcome, Chain), Show_Details => True);
   begin
      return Positive'Max (1, (Px + LH + 4) / LH);
   end Trust_Chain_Rows;

   function Result_Rows
     (Outcome : CCL.Language.Interpretation_Result; Columns : Positive) return Positive
   is
      View : Table_View;
      Found : Boolean;
      Shown : CCL.Presentations.Presentation;
   begin
      CCL.Presentations.Describe (Outcome, Shown);
      if Shown.Kind = CCL.Presentations.Article then
         return Article_Rows (Outcome, Shown.Page, Columns);
      elsif Shown.Kind = CCL.Presentations.Trust_Chain then
         return Trust_Chain_Rows (Outcome, Shown.Chain);
      elsif Shown.Kind = CCL.Presentations.Picture then
         return Picture_Rows (Shown, Columns);
      elsif Shown.Kind = CCL.Presentations.Gallery then
         return Gallery_Rows (Shown, Columns);
      end if;
      Tabulate (Outcome, Columns, View, Found);
      if Found then
         if Is_Vertical_Record (View) then
            return View.Shape.Count;
         end if;
         return 1 + View.Shown + (if CCL.Literal_Tables.Total (View.Cells) > View.Shown then 1 else 0);
      end if;
      return Row_Count (CCL.Sessions.Result_Value_Image (Outcome), Columns);
   end Result_Rows;

   procedure Draw_Frame
     (State : in out View_State; Canvas : CuBit.UI.Canvas;
      Bounds : CuBit.UI.Rect)
   is
      Text : constant String := Edit.Content (State.Input);
      G : constant Geometry := Layout (Bounds, Text);
      C : constant CuBit.UI.Canvas := With_Clip (Canvas, Bounds);
      CW : constant Positive := Column_Width;
      LH : constant Positive := Line_Height;
      Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
      Card_X : constant Natural := Bounds.x + MARGIN;
      Card_W : constant Natural :=
        (if Bounds.w > 2 * MARGIN + SCROLLBAR_WIDTH + 4
         then Bounds.w - 2 * MARGIN - SCROLLBAR_WIDTH - 4
         elsif Bounds.w > 2 * MARGIN then Bounds.w - 2 * MARGIN else 1);
      Text_X : constant Natural := Card_X + GUTTER + CARD_PADDING;
      Previous_Hover : constant Hit := (if State.Hovered in 1 .. State.Hit_Total
                                        then State.Hits (State.Hovered) else (others => <>));

      --  Source columns beside the type badge, which sits at the top right.
      function Source_Columns (Outcome : CCL.Language.Interpretation_Result) return Positive is
        (Positive'Max (8, G.Card_Columns -
           (if CCL.Sessions.Result_Type_Image (Outcome)'Length = 0 then 0
            else Pill_Width (CCL.Sessions.Result_Type_Image (Outcome)) / CW + 2)));

      --  Machined Alloy 3D button chip via CuBit.UI.Draw_Button_Frame.
      procedure Draw_Bevel_Chip
        (Target : CuBit.UI.Canvas; Area : Rect; Label : String; Ink : Color; Hovered : Boolean)
      is
         T : constant CuBit.UI.Theme := Scrollbar_Theme;
      begin
         if Area.w < 4 or else Area.h < 4 then return; end if;
         Draw_Button_Frame (Target, Area, T, (if Hovered then Button_Hot else Button_Normal));
         Draw_UI_Text_Transparent
           (Target, Area.x + (Area.w - UI_Text_Width (Label)) / 2,
            Area.y + (Area.h - UI_Text_Height) / 2, Label, Ink);
      end Draw_Bevel_Chip;

      --  Whether entry I is an auto-followed background stream window card
      --  that supports compact collapse / full expansion.
      function Is_Stream_Card
        (I : CCL.Sessions.History_Index; Entry_Value : CCL.Sessions.Submission) return Boolean
      is
         Src : constant String := Entry_Value.Source (1 .. Entry_Value.Source_Length);
      begin
         return State.Meta (I).Live and then State.Meta (I).Interval_Ms = 0
           and then Src'Length >= 8 and then Src (Src'First .. Src'First + 7) = "(window ";
      end Is_Stream_Card;

      function Card_Header_Height (Entry_Value : CCL.Sessions.Submission) return Natural is
        (if Entry_Value.Cell_ID /= CCL.Sessions.No_Cell then LH + 4 else 0);

      function Card_Height (I : CCL.Sessions.History_Index; Entry_Value : CCL.Sessions.Submission)
        return Positive
      is
         Full_Rows : constant Positive :=
           Result_Rows (Entry_Value.Outcome, Positive'Max (1, G.Card_Columns - 2));
         Shown_Rows : constant Positive :=
           (if Is_Stream_Card (I, Entry_Value) and then not State.Meta (I).Stream_Expanded
            then Positive'Min (3, Full_Rows) else Full_Rows);
      begin
         return 2 * CARD_PADDING + Card_Header_Height (Entry_Value) +
           LH * (Row_Count (Displayed (State, I, Entry_Value),
                            Source_Columns (Entry_Value.Outcome)) + Shown_Rows) + 4;
      end Card_Height;

      procedure Draw_Header is
         Stats : constant String :=
           Image (Natural (State.Visible_Interfaces)) &
           (if State.Visible_Interfaces = 1 then " interface  " else " interfaces  ") &
           Image (CCL.Sessions.Kept_Definitions (State.Session)) & " definitions  " &
           Image (CCL.Sessions.Kept_Values (State.Session)) & " values  " &
           "fuel " & Grouped (CCL.Sessions.Default_Fuel) & "  " &
           (if State.Notation = CCL.Interfaces.Console.Basic then "BASIC" else "Lisp");
         Brand_X : constant Natural := Bounds.x + MARGIN;
         Y : constant Natural := G.Header.y + (G.Header.h - UI_Text_Height) / 2;
         Seg_Console_W : constant Natural := UI_Text_Width ("Console") + 16;
         Seg_Graph_W : constant Natural := UI_Text_Width ("Graph") + 16;
         Seg_Streams_W : constant Natural := UI_Text_Width ("Streams") + 16;
         Toggle_W : constant Natural := Seg_Console_W + Seg_Graph_W + Seg_Streams_W;
         Toggle_X : constant Natural :=
           Brand_X + 18 + UI_Text_Width ("CCL console");
         Btn_Y : constant Natural := G.Header.y + (G.Header.h - (LH + 2)) / 2;
         Btn_H : constant Natural := LH + 2;
         Console_Area : constant Rect := (Toggle_X, Btn_Y, Seg_Console_W, Btn_H);
         Graph_Area : constant Rect := (Toggle_X + Seg_Console_W, Btn_Y, Seg_Graph_W, Btn_H);
         Streams_Area : constant Rect :=
           (Toggle_X + Seg_Console_W + Seg_Graph_W, Btn_Y, Seg_Streams_W, Btn_H);
         Console_Hov : constant Boolean :=
           Previous_Hover.Kind = Mode_Toggle_Hit and then Previous_Hover.Item = 0;
         Graph_Hov : constant Boolean :=
           Previous_Hover.Kind = Mode_Toggle_Hit and then Previous_Hover.Item = 1;
         Streams_Hov : constant Boolean := Previous_Hover.Kind = Streams_Toggle_Hit;
         T : constant CuBit.UI.Theme := Scrollbar_Theme;
         Bar_X : Natural := Toggle_X + Toggle_W + 8;
         Max_Bar_X : constant Natural := Bounds.x + Bounds.w - MARGIN;
      begin
         Fill_Vertical_Gradient (C, G.Header, HEADER_TOP, HEADER_BOTTOM);
         Fill_Rect (C, (G.Header.x, G.Header.y, G.Header.w, 1),
                    (if Current_Theme = CCL.Interfaces.Console.Daylight then 16#FFFFFF#
                     else Mix_Color (16#FFFFFF#, HEADER_TOP, 10)));
         Fill_Rect (C, (G.Header.x, G.Header.y + G.Header.h - 1, G.Header.w, 1), EDGE);
         --  The mark: a crisp precision accent stripe, then the name.
         Fill_Rect (C, (Brand_X, G.Header.y + 9, 3, G.Header.h - 18), ACCENT);
         Draw_Styled_Text_Transparent (C, Brand_X + 11, Y, "CCL", ACCENT, Emphasis_Face, Body_Size);
         Draw_UI_Text_Transparent (C, Brand_X + 11 + Emphasis_Text_Width ("CCL "), Y, "console", INK);
         if Toggle_X + Toggle_W + MARGIN < Bounds.x + Bounds.w then
            --  3D-beveled 3-segment mode selector [ Console | Graph | Streams ] (UI-065.1).
            Draw_Segment
              (C, Console_Area, T, "Console",
               selected => not State.Graph_Mode and then not State.Streams_Mode,
               hot => Console_Hov, active => False,
               isFirst => True, isLast => False);
            Draw_Segment
              (C, Graph_Area, T, "Graph",
               selected => State.Graph_Mode, hot => Graph_Hov, active => False,
               isFirst => False, isLast => False);
            Draw_Segment
              (C, Streams_Area, T, "Streams",
               selected => State.Streams_Mode, hot => Streams_Hov, active => False,
               isFirst => False, isLast => True);
            --  Register the inactive segment first so test lookup for Mode_Toggle
            --  occurrence 1 lands on the switch-mode segment.
            if State.Graph_Mode then
               Add_Hit (State, (Mode_Toggle_Hit, Console_Area, 0, 0, 0, 0));
               Add_Hit (State, (Mode_Toggle_Hit, Graph_Area, 1, 0, 0, 0));
            else
               Add_Hit (State, (Mode_Toggle_Hit, Graph_Area, 1, 0, 0, 0));
               Add_Hit (State, (Mode_Toggle_Hit, Console_Area, 0, 0, 0, 0));
            end if;
            Add_Hit (State, (Streams_Toggle_Hit, Streams_Area, 0, 0, 0, 0));
         end if;
         --  Subtle machined divider between mode selector and action tools.
         if Bar_X + 8 < Max_Bar_X then
            Fill_Rect (C, (Bar_X, Btn_Y + 2, 1, (if Btn_H > 4 then Btn_H - 4 else Btn_H)), EDGE);
            Bar_X := Bar_X + 7;
         end if;
         --  Undo toolbar button (always available in Console and Graph views!).
         if Bar_X + 24 < Max_Bar_X then
            declare
               Can_U : constant Boolean := CCL.Sessions.Can_Undo (State.Session);
               UR    : constant Rect := (Bar_X, Btn_Y, 24, Btn_H);
            begin
               NG.Draw_Icon_Button
                 (C, UR, T, NG.Icon_Undo,
                  (if Can_U then TYPE_COLOR else MUTED),
                  Previous_Hover.Kind = Graph_Undo_Hit);
               Add_Hit (State, (Graph_Undo_Hit, UR, 0, 0, 0, 0));
               Bar_X := Bar_X + 28;
            end;
         end if;
         --  First-class Node-Graph / Streams Patchbay toolbar.
         if State.Graph_Mode or else State.Streams_Mode then
            declare
               procedure Tool_Icon_Btn (W : Natural; Icon : NG.Node_Icon; Accent_Col : Color; Kind : Hit_Kind) is
                  R : constant Rect := (Bar_X, Btn_Y, W, Btn_H);
               begin
                  if Bar_X + W < Max_Bar_X then
                     NG.Draw_Icon_Button (C, R, T, Icon, Accent_Col, Previous_Hover.Kind = Kind);
                     Add_Hit (State, (Kind, R, 0, 0, 0, 0));
                     Bar_X := Bar_X + W + 4;
                  end if;
               end Tool_Icon_Btn;
               Active_Zoom : constant NG.Zoom_Percent :=
                 (if State.Streams_Mode then State.Streams_View.Zoom else State.Graph_View.Zoom);
               Zoom_Lbl : constant String := Image (Active_Zoom) & "%";
               Zoom_W   : constant Natural := Pill_Width (Zoom_Lbl) + 4;
            begin
               if State.Graph_Mode then
                  Tool_Icon_Btn (24, NG.Icon_Input,
                                 (if Current_Theme = CCL.Interfaces.Console.Daylight
                                  then 16#09729B# else 16#52C4E0#), Graph_Add_Input_Hit);
               end if;
               Tool_Icon_Btn (24, NG.Icon_Tidy, GOOD, Graph_Tidy_Hit);
               Tool_Icon_Btn (22, NG.Icon_Zoom_Out, INK, Graph_Zoom_Out_Hit);
               if Bar_X + Zoom_W < Max_Bar_X then
                  Draw_Bevel_Chip
                    (C, (Bar_X, Btn_Y, Zoom_W, Btn_H), Zoom_Lbl, ACCENT,
                     Previous_Hover.Kind = Graph_Zoom_Reset_Hit);
                  Add_Hit (State, (Graph_Zoom_Reset_Hit, (Bar_X, Btn_Y, Zoom_W, Btn_H), 0, 0, 0, 0));
                  Bar_X := Bar_X + Zoom_W + 4;
               end if;
               Tool_Icon_Btn (22, NG.Icon_Zoom_In, INK, Graph_Zoom_In_Hit);
               Tool_Icon_Btn (24, NG.Icon_Fit, TYPE_COLOR, Graph_Fit_Hit);
            end;
         end if;
         if Bounds.x + Bounds.w > Bar_X + UI_Text_Width (Stats) + MARGIN + 16 then
            Draw_UI_Text_Transparent
              (C, Bounds.x + Bounds.w - MARGIN - UI_Text_Width (Stats), Y, Stats, MUTED);
         end if;
      end Draw_Header;

      procedure Draw_Welcome (Top : Natural) is
         Y : Natural := Top + 18;
      begin
         Draw_UI_Text_Transparent (C, Card_X, Y, "Everything CCL, at your fingertips.", INK);
         Y := Y + UI_Text_Height + 6;
         Draw_UI_Text_Transparent (C, Card_X, Y,
           "Type an expression and press Enter. Click an example to try it.", MUTED);
         Y := Y + UI_Text_Height + 14;
         for I in Example_Index loop
            declare
               Sample : constant String := Example (I);
               Area : constant Rect := (Card_X, Y, Natural'Min (Card_W, (Sample'Length + 4) * CW), LH + 8);
               Hovered : constant Boolean :=
                 Previous_Hover.Kind = Example_Hit and then Previous_Hover.Item = I;
            begin
               exit when Y + Area.h > G.Transcript.y + G.Transcript.h;
               declare
                  Bg_C : constant Color := (if Hovered then CARD_HOVER else CARD);
                  Rim  : constant Color := (if Hovered then ACCENT else EDGE);
                  Hi   : constant Color :=
                    (if Current_Theme = CCL.Interfaces.Console.Daylight then 16#FFFFFF#
                     else Mix_Color (16#FFFFFF#, Bg_C, 8));
               begin
                  Draw_Rounded_Surface (C, Area, Radius => 2, Fill_Top => Bg_C, Fill_Bottom => Bg_C,
                                        Border_Col => Rim, Top_Hi => Hi);
                  Fill_Rect (C, (Area.x + 2, Area.y + 3, 2, (if Area.h > 6 then Area.h - 6 else 1)),
                             (if Hovered then ACCENT else FAINT));
                  Draw_Text_Block (State, C, Area.x + 2 * CW, Y + 4, Sample, Card_W / CW,
                    Bg_C, Area.y, Area.y + Area.h);
               end;
               Add_Hit (State, (Example_Hit, Area, I, 0, 0, 0));
               Y := Y + Area.h + 6;
            end;
         end loop;
         Y := Y + 12;
         if Y + 3 * (UI_Text_Height + 4) < G.Transcript.y + G.Transcript.h then
            Draw_UI_Text_Transparent (C, Card_X, Y,
              "Enter runs a complete form; an open form continues on a new line.", MUTED);
            Y := Y + UI_Text_Height + 4;
            Draw_UI_Text_Transparent (C, Card_X, Y,
              "Tab or Ctrl+Space completes. Up recalls history. Click a past entry to edit it,", MUTED);
            Y := Y + UI_Text_Height + 4;
            Draw_UI_Text_Transparent (C, Card_X, Y,
              "or its result to insert the value. :env :reset :ps :cd :ls :files :save :load", MUTED);
         end if;
      end Draw_Welcome;

      procedure Draw_Transcript is
         TC : constant CuBit.UI.Canvas := With_Clip (C, G.Transcript);
         Top : constant Integer := G.Transcript.y;
         Bottom : constant Integer := G.Transcript.y + G.Transcript.h;
         Heights : array (1 .. CCL.Sessions.Maximum_History) of Natural := [others => 0];
         Total : Natural := CARD_GAP;
         Y : Integer;
         Entry_Value : CCL.Sessions.Submission;
         Found : Boolean;

         function Lower_Char (Ch : Character) return Character is
           (if Ch in 'A' .. 'Z' then Character'Val (Character'Pos (Ch) + 32) else Ch);

         function Contains_CI (Haystack, Needle : String) return Boolean is
         begin
            if Needle'Length = 0 then
               return True;
            elsif Needle'Length > Haystack'Length then
               return False;
            end if;
            for I in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
               declare
                  Match : Boolean := True;
               begin
                  for K in 0 .. Needle'Length - 1 loop
                     if Lower_Char (Haystack (I + K)) /= Lower_Char (Needle (Needle'First + K)) then
                        Match := False;
                        exit;
                     end if;
                  end loop;
                  if Match then
                     return True;
                  end if;
               end;
            end loop;
            return False;
         end Contains_CI;

         function Parse_Int_Safe (S : String; Valid : out Boolean) return Interfaces.Integer_64 is
            use type Interfaces.Integer_64;
            Neg : Boolean := False;
            Idx : Integer := S'First;
            Acc : Interfaces.Integer_64 := 0;
         begin
            Valid := False;
            if S'Length = 0 then return 0; end if;
            if S (Idx) = '-' then
               Neg := True;
               Idx := Idx + 1;
            end if;
            if Idx > S'Last then return 0; end if;
            for K in Idx .. S'Last loop
               if S (K) not in '0' .. '9' then
                  return 0;
               end if;
               if Acc > (Interfaces.Integer_64'Last - 9) / 10 then
                  return 0;
               end if;
               Acc := Acc * 10 + Interfaces.Integer_64 (Character'Pos (S (K)) - Character'Pos ('0'));
            end loop;
            Valid := True;
            return (if Neg then -Acc else Acc);
         end Parse_Int_Safe;

         --  Header (3D beveled, resizable dividers, sortable), then rows
         --  (filtered & sorted in place when active), zebra-striped with
         --  pixel-exact left/right justification and column clipping.
         procedure Draw_Table
           (C : CuBit.UI.Canvas; X : Natural; Y : Integer;
            Outcome : CCL.Language.Interpretation_Result; View : Table_View;
            Fill : Color; Item : Positive)
         is
            CELL_PAD : constant Natural := 8;
            Total_Width : Natural := 0;
            Col_Px : array (1 .. Maximum_Table_Columns) of Natural := [others => 48];
            function Col_Count return Natural is
              (Natural'Min (View.Shape.Count, Maximum_Table_Columns));
            function Column_X (Column : Positive) return Natural is
               Offset : Natural := 0;
            begin
               for K in 1 .. Column - 1 loop
                  Offset := Offset + Col_Px (K);
               end loop;
               return X + Offset;
            end Column_X;
            function Visible (Row_Y : Integer) return Boolean is
              (Row_Y >= Top and then Row_Y + LH <= Bottom and then Row_Y >= 0);
            function Fit_Header (Text : String; Max_Px : Natural) return String is
               Len : Natural := Text'Length;
            begin
               if Max_Px = 0 or else Len = 0 then
                  return "";
               end if;
               if Styled_Text_Width (Text, Emphasis_Face, Body_Size) <= Max_Px then
                  return Text;
               end if;
               while Len > 1 loop
                  declare
                     Cand : constant String := Text (Text'First .. Text'First + Len - 2) & "~";
                  begin
                     if Styled_Text_Width (Cand, Emphasis_Face, Body_Size) <= Max_Px then
                        return Cand;
                     end if;
                  end;
                  Len := Len - 1;
               end loop;
               return Text (Text'First .. Text'First);
            end Fit_Header;
            Order : array (1 .. Positive'Max (1, View.Shown)) of Positive := [others => 1];
            Shown_Count : Natural := 0;
            Filter_Str : constant String :=
              (if Item in State.Meta'Range and then State.Meta (Item).Filter_Length > 0
               then State.Meta (Item).Filter_Text (1 .. State.Meta (Item).Filter_Length)
               else "");
            Sort_Col : constant Natural :=
              (if Item in State.Meta'Range then State.Meta (Item).Sort_Column else 0);
            Sort_Desc : constant Boolean :=
              (if Item in State.Meta'Range then State.Meta (Item).Sort_Descending else False);
            Grid_Line : constant Color := Mix_Color (EDGE, Fill, 38);
            Hdr_LH    : constant Natural := Natural'Max (12, Styled_Line_Height (Emphasis_Face, Body_Size));
            Hdr_TY    : constant Natural := (if LH > Hdr_LH then (LH - Hdr_LH) / 2 else 0);
         begin
            --  Wide single records (e.g. 5-W Effective_Authority) render as a
            --  crisp 2-column vertical key-value card so values never squash.
            if Is_Vertical_Record (View) then
               declare
                  Card_Px  : constant Natural := Positive'Max (1, G.Card_Columns - 2) * CW;
                  Key_Cols : Natural := 10;
                  Key_Px   : Natural;
                  Val_X    : Natural;
                  Val_Px   : Natural;
               begin
                  for K in 1 .. View.Shape.Count loop
                     if View.Shape.Fields (K).Identifier.Length > Key_Cols then
                        Key_Cols := View.Shape.Fields (K).Identifier.Length;
                     end if;
                  end loop;
                  Key_Px := Natural'Min (160, (Key_Cols + 2) * CW);
                  Val_X := X + Key_Px + 8;
                  Val_Px := (if Card_Px > Key_Px + 12 then Card_Px - Key_Px - 12 else 64);
                  for K in 1 .. View.Shape.Count loop
                     declare
                        Row_Y : constant Integer := Y + (K - 1) * LH;
                        Shade : constant Color := (if K mod 2 = 0 then CARD_HOVER else Fill);
                        FName : constant String := CCL.Types.Image (View.Shape.Fields (K).Identifier);
                        Cell  : constant CCL.Literal_Tables.Span := CCL.Literal_Tables.Cell (View.Cells, 1, K);
                        Human : constant String := Cell_Text (Outcome, View, 1, K);
                        Max_C : constant Positive := Positive'Max (1, Val_Px / CW);
                        Fits  : constant Boolean := Human'Length <= Max_C;
                        Take  : constant Natural := (if Fits then Human'Length else Max_C - 1);
                        Text  : constant String :=
                          Human (Human'First .. Human'First + Take - 1) & (if Fits then "" else "~");
                     begin
                        if Visible (Row_Y) then
                           if K mod 2 = 0 then
                              Fill_Rect (C, (X, Natural (Row_Y), Card_Px, LH), Shade);
                           end if;
                           Draw_Styled_Text_Transparent (C, X + 4, Natural (Row_Y) + Hdr_TY, FName, ACCENT, Emphasis_Face, Body_Size);
                           Draw_Text_Block (State, C, Val_X, Row_Y, Text, Positive'Max (1, Text'Length),
                             Shade, Top, Bottom);
                           Add_Hit (State, (Cell_Hit, (Val_X, Natural (Row_Y), Val_Px, LH),
                                            Item, Cell.First, Cell.Last, K));
                        end if;
                     end;
                  end loop;
               end;
               return;
            end if;

            --  Each column reserves symmetric CELL_PAD on both sides (2*CELL_PAD = 16px
            --  <= COLUMN_GAP * CW = 20px), so contiguous columns always fit the card
            --  while keeping a clean 16px visual gutter between adjacent columns.
            declare
               Has_Manual : Boolean := False;
               Avail_Px   : constant Natural := Positive'Max (1, G.Card_Columns - 2) * CW;
            begin
               for K in 1 .. Col_Count loop
                  if Item in State.Meta'Range and then State.Meta (Item).Col_Widths (K) >= 36 then
                     Col_Px (K) := State.Meta (Item).Col_Widths (K);
                     Has_Manual := True;
                  else
                     declare
                        Field_Name : constant String := CCL.Types.Image (View.Shape.Fields (K).Identifier);
                        Hdr_Need   : constant Natural :=
                          Styled_Text_Width (Field_Name, Emphasis_Face, Body_Size) + 2 * CELL_PAD +
                          (if Sort_Col = K then 14 else 0);
                        Data_Need  : constant Natural := View.Widths (K) * CW + 2 * CELL_PAD;
                     begin
                        Col_Px (K) := Natural'Max (44, Natural'Max (Data_Need, Hdr_Need));
                     end;
                  end if;
                  Total_Width := Total_Width + Col_Px (K);
               end loop;
               --  When columns were auto-sized and header minimums pushed the
               --  table slightly past the card's inner width, trim the widest
               --  columns cleanly so the grid stays inside its card frame.
               while not Has_Manual and then Col_Count > 0 and then Total_Width > Avail_Px loop
                  declare
                     Widest : Positive := 1;
                  begin
                     for K in 2 .. Col_Count loop
                        if Col_Px (K) > Col_Px (Widest) then
                           Widest := K;
                        end if;
                     end loop;
                     exit when Col_Px (Widest) <= 44;
                     declare
                        Trim : constant Natural :=
                          Natural'Min (Total_Width - Avail_Px, Col_Px (Widest) - 44);
                     begin
                        Col_Px (Widest) := Col_Px (Widest) - Trim;
                        Total_Width := Total_Width - Trim;
                     end;
                  end;
               end loop;
            end;

            --  Filter rows live if Filter_Str is non-empty.
            for R in 1 .. View.Shown loop
               declare
                  Keep : Boolean := (Filter_Str'Length = 0);
               begin
                  if not Keep then
                     for K in 1 .. Col_Count loop
                        if Contains_CI (Cell_Text (Outcome, View, R, K), Filter_Str) then
                           Keep := True;
                           exit;
                        end if;
                     end loop;
                  end if;
                  if Keep and then Shown_Count < Order'Last then
                     Shown_Count := Shown_Count + 1;
                     Order (Shown_Count) := R;
                  end if;
               end;
            end loop;

            --  Stable insertion sort when Sort_Col is active.
            if Sort_Col in 1 .. Col_Count and then Shown_Count > 1 then
               for A in 2 .. Shown_Count loop
                  declare
                     Key_Row : constant Positive := Order (A);
                     Key_Str : constant String := Cell_Text (Outcome, View, Key_Row, Sort_Col);
                     Key_Num_OK : Boolean;
                     Key_Num : constant Interfaces.Integer_64 := Parse_Int_Safe (Key_Str, Key_Num_OK);
                     B : Natural := A - 1;
                     function Comes_Before (Left_Row : Positive) return Boolean is
                        use type Interfaces.Integer_64;
                        L_Str : constant String := Cell_Text (Outcome, View, Left_Row, Sort_Col);
                        L_OK  : Boolean;
                        L_Num : constant Interfaces.Integer_64 := Parse_Int_Safe (L_Str, L_OK);
                        Cmp   : Integer := 0;
                     begin
                        if Key_Num_OK and then L_OK then
                           Cmp := (if L_Num < Key_Num then -1 elsif L_Num > Key_Num then 1 else 0);
                        else
                           Cmp := (if L_Str < Key_Str then -1 elsif L_Str > Key_Str then 1 else 0);
                        end if;
                        return (if Sort_Desc then Cmp < 0 else Cmp > 0);
                     end Comes_Before;
                  begin
                     while B >= 1 and then Comes_Before (Order (B)) loop
                        Order (B + 1) := Order (B);
                        B := B - 1;
                     end loop;
                     Order (B + 1) := Key_Row;
                  end;
               end loop;
            end if;

            if Visible (Y) then
               Fill_Vertical_Gradient (C, (X, Natural (Y), Natural'Max (1, Total_Width), LH),
                                       HEADER_TOP, HEADER_BOTTOM);
               for K in 1 .. Col_Count loop
                  declare
                     CX         : constant Natural := Column_X (K);
                     W          : constant Natural := Col_Px (K);
                     Is_Num     : constant Boolean := View.Shape.Fields (K).Numeric;
                     Show_Sort  : constant Boolean := Sort_Col = K and then W >= 24;
                     Sort_Pad   : constant Natural := (if Show_Sort then 14 else 0);
                     Inner_W    : constant Natural := (if W > 2 * CELL_PAD then W - 2 * CELL_PAD else 0);
                     Hdr_Avail  : constant Natural := (if Inner_W > Sort_Pad then Inner_W - Sort_Pad else 0);
                     Field_Name : constant String := CCL.Types.Image (View.Shape.Fields (K).Identifier);
                     Shown_Name : constant String := Fit_Header (Field_Name, Hdr_Avail);
                     Name_Px    : constant Natural :=
                       (if Shown_Name'Length > 0
                        then Styled_Text_Width (Shown_Name, Emphasis_Face, Body_Size) else 0);
                     Name_X     : constant Natural :=
                       (if Is_Num and then W >= CELL_PAD + Sort_Pad + Name_Px
                        then CX + W - CELL_PAD - Sort_Pad - Name_Px
                        else CX + CELL_PAD);
                     Cell_Clip  : constant CuBit.UI.Canvas :=
                       CuBit.UI.With_Clip (C, (CX, Natural (Y), W, LH));
                  begin
                     if Shown_Name'Length > 0 then
                        Draw_Styled_Text_Transparent
                          (Cell_Clip, Name_X, Natural (Y) + Hdr_TY, Shown_Name, INK, Emphasis_Face, Body_Size);
                     end if;
                     if Show_Sort then
                        NG.Draw_Icon (Cell_Clip, CX + W - CELL_PAD - 11, Natural (Y) + (if LH > 12 then (LH - 12) / 2 else 0),
                          (if Sort_Desc then NG.Icon_Sort_Desc else NG.Icon_Sort_Asc), ACCENT);
                     end if;
                     Add_Hit (State, (Header_Hit, (CX, Natural (Y), (if W > 6 then W - 6 else W), LH),
                                      Item, 0, 0, K));
                     --  Draggable 3D column resize divider handle at right edge of column.
                     if K < Col_Count then
                        Fill_Rect (C, (CX + W - 1, Natural (Y) + 3, 1, (if LH > 6 then LH - 6 else LH)), EDGE);
                        Add_Hit (State, (Col_Resize_Hit, (CX + W - 4, Natural (Y), 8, LH), Item, W, 0, K));
                     end if;
                  end;
               end loop;
               Fill_Rect (C, (X, Natural (Y) + LH - 1, Natural'Max (1, Total_Width), 1), EDGE);
            end if;
            for Row_Idx in 1 .. Shown_Count loop
               declare
                  R : constant Positive := Order (Row_Idx);
                  Row_Y : constant Integer := Y + Row_Idx * LH;
                  Shade : constant Color := (if Row_Idx mod 2 = 0 then CARD_HOVER else Fill);
               begin
                  if Visible (Row_Y) then
                     if Row_Idx mod 2 = 0 then
                        Fill_Rect (C, (X, Natural (Row_Y), Natural'Max (1, Total_Width), LH), Shade);
                     end if;
                     for K in 1 .. Col_Count loop
                        declare
                           CX        : constant Natural := Column_X (K);
                           W         : constant Natural := Col_Px (K);
                           Inner_W   : constant Natural := (if W > 2 * CELL_PAD then W - 2 * CELL_PAD else 0);
                           Max_Ch    : constant Positive := Positive'Max (1, Inner_W / CW);
                           Cell      : constant CCL.Literal_Tables.Span := CCL.Literal_Tables.Cell (View.Cells, R, K);
                           Human     : constant String := Cell_Text (Outcome, View, R, K);
                           Length    : constant Natural := Human'Length;
                           Fits      : constant Boolean := Length <= Max_Ch;
                           Shown     : constant Natural :=
                             (if Fits then Length elsif Max_Ch > 1 then Max_Ch - 1 else 1);
                           Text      : constant String :=
                             (if Length = 0 then ""
                              elsif Fits then Human
                              elsif Max_Ch > 1 then Human (Human'First .. Human'First + Shown - 1) & "~"
                              else "~");
                           Text_Px   : constant Natural := Text'Length * CW;
                           Cell_X    : constant Natural :=
                             (if View.Shape.Fields (K).Numeric and then W >= Text_Px + CELL_PAD
                              then CX + W - CELL_PAD - Text_Px
                              else CX + CELL_PAD);
                           Cell_Clip : constant CuBit.UI.Canvas :=
                             CuBit.UI.With_Clip (C, (CX, Natural (Row_Y), W, LH));
                        begin
                           if Text'Length > 0 then
                              Draw_Text_Block (State, Cell_Clip, Cell_X, Row_Y, Text, Positive'Max (1, Text'Length),
                                Shade, Top, Bottom);
                           end if;
                           if K < Col_Count then
                              Fill_Rect (C, (CX + W - 1, Natural (Row_Y), 1, LH), Grid_Line);
                           end if;
                           Add_Hit (State, (Cell_Hit, (CX, Natural (Row_Y), W, LH),
                                            Item, Cell.First, Cell.Last, K));
                        end;
                     end loop;
                  end if;
               end;
            end loop;
            if CCL.Literal_Tables.Total (View.Cells) > Shown_Count and then Visible (Y + (Shown_Count + 1) * LH) then
               Draw_UI_Text_Transparent (C, X, Natural (Y + (Shown_Count + 1) * LH) + 1,
                 (if Filter_Str'Length > 0
                  then Image (Shown_Count) & " / " & Image (CCL.Literal_Tables.Total (View.Cells)) &
                       " matching """ & Filter_Str & """"
                  else "+" & Image (CCL.Literal_Tables.Total (View.Cells) - Shown_Count) & " more rows"),
                 MUTED);
            end if;
         end Draw_Table;

         --  A lexicon entry as a page (Lay_Out_Article): its words are links
         --  that run the same command on them, underlined under the pointer.
         procedure Draw_Article
           (C : CuBit.UI.Canvas; X : Natural; Y : Integer;
            Outcome : CCL.Language.Interpretation_Result; Page : CCL.Presentations.Article_View;
            Columns : Positive; Fill : Color; Entry_Index : Positive)
         is
            function Visible (Row_Y : Integer) return Boolean is
              (Row_Y >= Top and then Row_Y + LH <= Bottom and then Row_Y >= 0);
            procedure Put (Row, Column : Natural; Text : String; Style : Article_Style) is
               Row_Y : constant Integer := Y + Row * LH;
               Hue : constant Color :=
                 (case Style is
                     when Head_Style => ACCENT, when Part_Style => TYPE_COLOR,
                     when Number_Style | Example_Style | Label_Style | Note_Style => MUTED,
                     when Body_Style => INK);
            begin
               if Visible (Row_Y) then
                  if Style = Head_Style then
                     Draw_UI_Text (C, X + Column * CW, Natural (Row_Y) + 1, Text, Hue, Fill);
                  else
                     Draw_Code_Text (C, X + Column * CW, Natural (Row_Y), Text, Hue, Fill);
                  end if;
               end if;
            end Put;
            procedure Put_Link (Row, Column : Natural; Text : String; Span : CCL.Presentations.Literal_Span;
                                Next_Page : Boolean) is
               Row_Y : constant Integer := Y + Row * LH;
               Area : constant Rect := (X + Column * CW, Natural (Integer'Max (0, Row_Y)), Text'Length * CW, LH);
               Hovered : constant Boolean :=
                 Previous_Hover.Kind in Link_Hit | Page_Hit and then Previous_Hover.Item = Entry_Index and then
                 Previous_Hover.Area = Area;
            begin
               if Visible (Row_Y) then
                  Draw_Code_Text (C, Area.x, Area.y, Text, HOST_COLOR, Fill);
                  if Hovered then
                     Fill_Rect (C, (Area.x, Area.y + LH - 3, Area.w, 1), HOST_COLOR);
                  end if;
                  Add_Hit (State, ((if Next_Page then Page_Hit else Link_Hit), Area, Entry_Index,
                                   Span.First, Span.Last, 0));
               end if;
            end Put_Link;
            procedure Draw is new Lay_Out_Article (Put, Put_Link);
            Rows : Natural;
         begin
            Draw (Outcome, Page, Columns, Rows);
         end Draw_Article;

         --  The image at (X, Y), framed, then a caption; expired pixels are
         --  said to be so, never shown as something else.
         procedure Draw_Picture
           (C : CuBit.UI.Canvas; X : Natural; Y : Integer;
            Item : CCL.Presentations.Presentation; Available : Positive; Entry_Index : Positive)
         is
            Shown_Width, Shown_Height : Natural;
            Known : constant Boolean := CCL.Image_Store.Known (Item.Image);
            Image_Top : constant Integer := Y + PICTURE_FRAME;
            Caption_Y : Integer;
         begin
            Picture_Size (Item.Image_Width, Item.Image_Height, Available, Shown_Width, Shown_Height);
            Caption_Y := Image_Top + Shown_Height + PICTURE_FRAME + 2;
            if Shown_Width = 0 then return; end if;
            for DY in 0 .. Shown_Height - 1 loop
               declare
                  Row_Y : constant Integer := Image_Top + DY;
                  Source_Y : constant Natural := DY * Item.Image_Height / Shown_Height;
               begin
                  if Row_Y >= Top and then Row_Y < Bottom and then Row_Y >= 0 then
                     if not Known then
                        Fill_Rect (C, (X, Natural (Row_Y), Shown_Width, 1),
                          (if (DY / 6) mod 2 = 0 then CARD_HOVER else CARD));
                     else
                        declare
                           Run_Start : Natural := 0;
                           Run_Colour : Color := CCL.Image_Store.Pixel_At (Item.Image, 0, Source_Y);
                        begin
                           --  Runs of one colour as single fills.
                           for DX in 1 .. Shown_Width loop
                              declare
                                 Colour : constant Color :=
                                   (if DX < Shown_Width
                                    then CCL.Image_Store.Pixel_At (Item.Image, DX * Item.Image_Width / Shown_Width, Source_Y)
                                    else not Run_Colour);
                              begin
                                 if Colour /= Run_Colour then
                                    Fill_Rect (C, (X + Run_Start, Natural (Row_Y), DX - Run_Start, 1),
                                               Run_Colour);
                                    Run_Start := DX;
                                    Run_Colour := Colour;
                                 end if;
                              end;
                           end loop;
                        end;
                     end if;
                  end if;
               end;
            end loop;
            if Image_Top >= Top and then Image_Top + Shown_Height <= Bottom and then Y >= 0 then
               Stroke_Rect (C, (X - PICTURE_FRAME, Natural (Y), Shown_Width + 2 * PICTURE_FRAME,
                                Shown_Height + 2 * PICTURE_FRAME), EDGE, EDGE);
               Add_Hit (State, (Result_Hit, (X, Natural (Image_Top), Shown_Width, Shown_Height),
                                Entry_Index, 0, 0, 0));
            end if;
            if Caption_Y >= Top and then Caption_Y + LH <= Bottom then
               Draw_UI_Text_Transparent (C, X, Natural (Caption_Y),
                 (if Known then Image (Item.Image_Width) & " x " & Image (Item.Image_Height) & " pixels" &
                    (if Shown_Width /= Item.Image_Width then
                       "  |  shown at " & Image (Shown_Width) & " x " & Image (Shown_Height) else "")
                  else "image expired: no longer in this process's image store"),
                 (if Known then MUTED else DANGER));
            end if;
         end Draw_Picture;

         --  Each picture fitted into a thumbnail box; a click inserts it.
         procedure Draw_Gallery
           (C : CuBit.UI.Canvas; X : Natural; Y : Integer;
            Item : CCL.Presentations.Presentation; Available : Positive; Entry_Index : Positive)
         is
            Per_Row : constant Positive := Thumbs_Per_Row (Available);
         begin
            for K in 1 .. Item.Picture_Count loop
               declare
                  P : CCL.Presentations.Picture_Entry renames Item.Pictures (K);
                  Box_X : constant Natural := X + ((K - 1) mod Per_Row) * (THUMB_WIDTH + THUMB_GAP);
                  Box_Y : constant Integer := Y + ((K - 1) / Per_Row) * (THUMB_HEIGHT + LH + THUMB_GAP);
                  Shown_Width, Shown_Height : Natural;
                  Known : constant Boolean := CCL.Image_Store.Known (P.Image);
               begin
                  Picture_Size (P.Width, P.Height, THUMB_WIDTH, Shown_Width, Shown_Height, THUMB_HEIGHT);
                  if Box_Y >= Top and then Box_Y + THUMB_HEIGHT + LH <= Bottom and then Shown_Width > 0 then
                     Fill_Rect (C, (Box_X, Natural (Box_Y), THUMB_WIDTH, THUMB_HEIGHT), BACKGROUND);
                     declare
                        Left : constant Natural := Box_X + (THUMB_WIDTH - Shown_Width) / 2;
                        Up : constant Natural := Natural (Box_Y) + (THUMB_HEIGHT - Shown_Height) / 2;
                     begin
                        for DY in 0 .. Shown_Height - 1 loop
                           for DX in 0 .. Shown_Width - 1 loop
                              Set_Pixel (C, Left + DX, Up + DY,
                                (if Known then CCL.Image_Store.Pixel_At
                                   (P.Image, DX * P.Width / Shown_Width, DY * P.Height / Shown_Height)
                                 elsif (DY / 6) mod 2 = 0 then CARD_HOVER else CARD));
                           end loop;
                        end loop;
                     end;
                     Stroke_Rect (C, (Box_X, Natural (Box_Y), THUMB_WIDTH, THUMB_HEIGHT), EDGE, EDGE);
                     Draw_UI_Text_Transparent (C, Box_X, Natural (Box_Y) + THUMB_HEIGHT + 2,
                       (if Known then Image (P.Width) & " x " & Image (P.Height) else "expired"),
                       (if Known then MUTED else DANGER));
                     --  The whole element, "(Image w h id)": from before its first
                     --  field to after its last. Column 0: an element, not a field.
                     Add_Hit (State, (Cell_Hit, (Box_X, Natural (Box_Y), THUMB_WIDTH, THUMB_HEIGHT),
                                      Entry_Index,
                                      Natural'Max (1, CCL.Literal_Tables.Cell (Item.Cells, K, 1).First - (Item.Shape.Row_Type.Length + 2)),
                                      CCL.Literal_Tables.Cell (Item.Cells, K, Item.Shape.Count).Last + 1, 0));
                  end if;
               end;
            end loop;
         end Draw_Gallery;

         procedure Draw_Trust_Chain
           (C           : CuBit.UI.Canvas;
            X           : Natural;
            Y           : Integer;
            Outcome     : CCL.Language.Interpretation_Result;
            Chain       : CCL.Presentations.Trust_Chain_View;
            Available_W : Positive)
         is
            Model : constant CuBit.UI.Trust_Chain_View.Chain_Model :=
              To_Chain_Model (Outcome, Chain);
            H     : constant Natural :=
              CuBit.UI.Trust_Chain_View.Measure_Height (Model, Show_Details => True);
            Th    : CuBit.UI.Theme := CuBit.UI.Current_Theme;
         begin
            Th.panel      := CARD_HOVER;
            Th.face       := CARD_HOVER;
            Th.field      := BACKGROUND;
            Th.highlight  := Scale_Color (EDGE, 155, 100);
            Th.shadow     := BACKGROUND;
            Th.darkShadow := BACKGROUND;
            Th.text       := INK;
            Th.muted      := MUTED;
            if Y + H > Top and then Y < Bottom then
               CuBit.UI.Trust_Chain_View.Draw_Chain
                 (C            => C,
                  X            => X,
                  Origin_Y     => Y,
                  Width        => Available_W,
                  Colors       => Th,
                  Model        => Model,
                  Show_Details => True);
            end if;
         end Draw_Trust_Chain;
      begin
         Fill_Rect (C, G.Transcript, BACKGROUND);
         if Count = 0 then
            State.Scroll_Limit := 0;
            Draw_Welcome (G.Transcript.y);
            return;
         end if;
         for I in 1 .. Count loop
            CCL.Sessions.Recall (State.Session, I, Entry_Value, Found);
            if Found and then not Entry_Value.Deleted then
               Heights (I) := Card_Height (I, Entry_Value);
               Total := Total + Heights (I) + CARD_GAP;
            else
               Heights (I) := 0;
            end if;
         end loop;
         State.Scroll_Limit := (if Total > G.Transcript.h then Total - G.Transcript.h else 0);
         State.Scroll := Natural'Min (State.Scroll, State.Scroll_Limit);
         --  Top-anchored while it fits; otherwise the newest entry sits just
         --  above the input unless scrolled back.
         Y := Top + CARD_GAP - (State.Scroll_Limit - State.Scroll);
         for I in 1 .. Count loop
            if Heights (I) > 0 and then Y + Heights (I) > Top and then Y < Bottom then
               CCL.Sessions.Recall (State.Session, I, Entry_Value, Found);
               if Found and then not Entry_Value.Deleted then
                  declare
                     Outcome : CCL.Language.Interpretation_Result renames Entry_Value.Outcome;
                     Source : constant String := Displayed (State, I, Entry_Value);
                     Ok : constant Boolean := Outcome.Status = CCL.Language.Succeeded;
                     Hovered : constant Boolean :=
                       Previous_Hover.Kind in Source_Hit | Result_Hit | Name_Hit | Badge_Hit and then
                       Previous_Hover.Item = I;
                     Fill : constant Color := (if Hovered then CARD_HOVER else CARD);
                     Wrap : constant Positive := Source_Columns (Outcome);
                     Source_Rows : constant Positive := Row_Count (Source, Wrap);
                     Hdr_H : constant Natural := Card_Header_Height (Entry_Value);
                     Source_Y : constant Integer := Y + CARD_PADDING + Hdr_H;
                     Result_Y : constant Integer := Source_Y + Source_Rows * LH + 4;
                     Type_Label : constant String := CCL.Sessions.Result_Type_Image (Outcome);
                     Value : constant String := CCL.Sessions.Result_Value_Image (Outcome);
                     Cost : constant String :=
                       Elapsed_Image (State.Meta (I).Elapsed_Ms) & "  " &
                       Grouped (State.Meta (I).Fuel_Used) & " fuel";
                     Card_Top : constant Natural := Natural (Integer'Max (Top, Y));
                     Table : Table_View;
                     Tabular : Boolean;
                     Shown : CCL.Presentations.Presentation;
                     Card_Bottom : constant Natural := Natural (Integer'Min (Bottom, Y + Heights (I)));
                     Hovered_Cell : CCL.Sessions.Cell_Number := CCL.Sessions.No_Cell;
                     Is_Upstream_Glow : Boolean := False;
                     Is_Downstream_Glow : Boolean := False;
                  begin
                     --  Hover dependency glow: highlight connected upstream/downstream cards.
                     if Previous_Hover.Kind in Source_Hit | Result_Hit | Name_Hit | Badge_Hit |
                       Cell_Ref_Hit | Dep_Chip_Hit | Live_Hit | Run_Cell_Hit | Stream_Toggle_Hit
                     then
                        if Previous_Hover.Kind = Dep_Chip_Hit and then Previous_Hover.First > 0 then
                           Hovered_Cell := Previous_Hover.First;
                        elsif Previous_Hover.Item in 1 .. Count then
                           declare
                              HE : CCL.Sessions.Submission;
                              HF : Boolean;
                           begin
                              CCL.Sessions.Recall (State.Session, Previous_Hover.Item, HE, HF);
                              if HF and then HE.Cell_ID /= CCL.Sessions.No_Cell then
                                 Hovered_Cell := HE.Cell_ID;
                                 if Entry_Value.Cell_ID /= CCL.Sessions.No_Cell
                                   and then CCL.Sessions.Has_Dependency (HE, Entry_Value.Cell_ID)
                                 then
                                    Is_Upstream_Glow := True;
                                 end if;
                              end if;
                           end;
                        end if;
                        if Hovered_Cell /= CCL.Sessions.No_Cell
                          and then Entry_Value.Cell_ID /= CCL.Sessions.No_Cell
                        then
                           if Previous_Hover.Kind = Dep_Chip_Hit
                             and then Entry_Value.Cell_ID = Hovered_Cell
                           then
                              Is_Upstream_Glow := True;
                           elsif CCL.Sessions.Has_Dependency (Entry_Value, Hovered_Cell) then
                              Is_Downstream_Glow := True;
                           end if;
                        end if;
                     end if;
                     if Card_Bottom > Card_Top then
                        declare
                           Card_R : constant Rect := (Card_X, Card_Top, Card_W, Card_Bottom - Card_Top);
                           Light_C : constant Boolean := Current_Theme = CCL.Interfaces.Console.Daylight;
                           Card_Rim : constant Color :=
                             (if Is_Upstream_Glow then ACCENT
                              elsif Is_Downstream_Glow then TYPE_COLOR
                              elsif State.Meta (I).Stale then TYPE_COLOR
                              else EDGE);
                           Card_Hi : constant Color :=
                             (if Light_C then 16#FFFFFF# else Mix_Color (16#FFFFFF#, Fill, 10));
                           Rail_Col : constant Color :=
                             (if not Ok then DANGER
                              elsif Entry_Value.Frozen_Snapshot then FORM_COLOR
                              elsif State.Meta (I).Stale then TYPE_COLOR
                              elsif Is_Upstream_Glow then ACCENT
                              else GOOD);
                           Hdr_Strip_H : constant Natural := Card_Header_Height (Entry_Value);
                        begin
                           Draw_Soft_Shadow (TC, Card_R, Elevated => False);
                           Draw_Rounded_Surface
                             (TC, Card_R, Radius => 3,
                              Fill_Top => Fill,
                              Fill_Bottom => (if Light_C then Mix_Color (Fill, BACKGROUND, 94) else Fill),
                              Border_Col => Card_Rim,
                              Top_Hi => Card_Hi);
                           --  Subtle machined card header band separating [%N] metadata from code body
                           if Hdr_Strip_H > 0 and then Y >= Top and then Card_R.h > Hdr_Strip_H + CARD_PADDING + 4 then
                              declare
                                 Band_H : constant Natural := Hdr_Strip_H + CARD_PADDING - 2;
                                 Band_C : constant Color :=
                                   (if Light_C then Mix_Color (HEADER_BOTTOM, Fill, 45)
                                    else Mix_Color (HEADER_TOP, Fill, 55));
                              begin
                                 Fill_Rect (TC, (Card_R.x + 3, Card_R.y + 2, Card_R.w - 6, Band_H), Band_C);
                                 Fill_Rect (TC, (Card_R.x + 1, Card_R.y + 2 + Band_H, Card_R.w - 2, 1),
                                            Mix_Color (EDGE, Fill, 55));
                              end;
                           end if;
                           --  Inset precision semantic status rail (tucked cleanly inside the 3px corners)
                           if Card_R.h > 8 then
                              Fill_Rect (TC, (Card_R.x + 2, Card_R.y + 3, 3, Card_R.h - 6), Rail_Col);
                           end if;
                        end;
                     end if;
                     --  Source, highlighted.
                     Draw_Text_Block (State, TC, Text_X, Source_Y, Source, Wrap,
                       Fill, Top, Bottom, Item => I);
                     if Card_Bottom > Card_Top then
                        Add_Hit (State, (Source_Hit,
                          (Card_X, Natural'Max (Card_Top, Natural (Integer'Max (0, Source_Y))),
                           Card_W, Natural'Max (0, Integer'Min (Card_Bottom, Result_Y) -
                                     Integer'Max (Card_Top, Source_Y))), I, 0, 0, 0));
                     end if;
                     --  A diagnostic's position, underlined in the source.
                     if not Ok and then Outcome.Diagnostic_Position in 1 .. Source'Length then
                        declare
                           Row, Column : Natural;
                           Mark_Y : Integer;
                        begin
                           Locate (Source, Wrap, Outcome.Diagnostic_Position, Row, Column);
                           Mark_Y := Source_Y + (Row + 1) * LH - 2;
                           if Mark_Y in Top .. Bottom - 2 then
                              Draw_Squiggle (TC, Text_X + Column * CW, Mark_Y, CW);
                           end if;
                        end;
                     end if;
                     --  The result, its type as a badge, and what it cost.
                     if Result_Y >= Top - LH and then Result_Y < Bottom and then Result_Y >= 0 then
                        Draw_Code_Text (TC, Text_X, Natural (Result_Y), (if Ok then "=" else "!"),
                          (if Ok then ACCENT else DANGER), Fill);
                     end if;
                     CCL.Presentations.Describe (Outcome, Shown);
                     Tabulate (Outcome, Positive'Max (1, G.Card_Columns - 2), Table, Tabular);
                     if Shown.Kind = CCL.Presentations.Article then
                        Draw_Article (TC, Text_X + 2 * CW, Result_Y, Outcome, Shown.Page,
                          Positive'Max (1, G.Card_Columns - 2), Fill, I);
                     elsif Shown.Kind = CCL.Presentations.Trust_Chain then
                        Draw_Trust_Chain (TC, Text_X + 2 * CW, Result_Y, Outcome, Shown.Chain,
                          Positive'Max (1, G.Card_Columns - 2) * CW);
                     elsif Shown.Kind = CCL.Presentations.Picture then
                        Draw_Picture (TC, Text_X + 2 * CW, Result_Y, Shown,
                          Positive'Max (1, G.Card_Columns - 2) * CW, I);
                     elsif Shown.Kind = CCL.Presentations.Gallery then
                        Draw_Gallery (TC, Text_X + 2 * CW, Result_Y, Shown,
                          Positive'Max (1, G.Card_Columns - 2) * CW, I);
                     elsif Tabular then
                        Draw_Table (TC, Text_X + 2 * CW, Result_Y, Outcome, Table, Fill, I);
                     else
                        declare
                           Clip_Bottom : constant Integer :=
                             (if Is_Stream_Card (I, Entry_Value)
                                and then not State.Meta (I).Stream_Expanded
                              then Integer'Min (Bottom, Result_Y + 3 * LH)
                              else Bottom);
                        begin
                           Draw_Text_Block (State, TC, Text_X + 2 * CW, Result_Y, Value,
                             Positive'Max (1, G.Card_Columns - 2), Fill, Top, Clip_Bottom,
                             Plain => (if Ok then STRING_COLOR else DANGER),
                             Plain_Only => not Ok or else
                               (CCL.Sessions.Result_Type (Outcome) = CCL.Language.String_Type and then
                                not Outcome.Has_List and then not Outcome.Has_Literal));
                        end;
                     end if;
                     if Ok and then not Tabular and then
                       Shown.Kind not in CCL.Presentations.Picture | CCL.Presentations.Gallery |
                                         CCL.Presentations.Article | CCL.Presentations.Trust_Chain and then
                       Result_Y + LH > Top and then Result_Y < Bottom
                     then
                        Add_Hit (State, (Result_Hit,
                          (Text_X, Natural (Integer'Max (Top, Result_Y)),
                           Card_W - (Text_X - Card_X),
                           Natural (Integer'Max (1, Integer'Min (Card_Bottom, Y + Heights (I)) -
                                                    Integer'Max (Top, Result_Y)))), I, 0, 0, 0));
                     end if;
                     declare
                        Badge_W : constant Natural := Pill_Width (Type_Label);
                        Meta : constant String :=
                          (if Tabular and then Table.Shape.Many
                           then Grouped (CCL.Literal_Tables.Total (Table.Cells)) &
                                (if CCL.Literal_Tables.Total (Table.Cells) = 1 then " row  " else " rows  ")
                           else "") & Cost;
                        Meta_W : constant Natural := UI_Text_Width (Meta);
                        Used_Columns : Natural := 0;
                        Right : constant Natural := Card_X + Card_W - CARD_PADDING;
                        Right_Cursor : Natural := Right;
                        Left_Cursor : Natural := Text_X;
                        Badge_Y : constant Integer := Y + CARD_PADDING;
                     begin
                        --  Left of card header strip: clickable 3D [%N alias] badge + <- %D chips.
                        if Entry_Value.Cell_ID /= CCL.Sessions.No_Cell
                          and then Badge_Y >= Top and then Badge_Y + LH <= Bottom
                        then
                           declare
                              Ref_Lbl : constant String :=
                                "%" & Image (Entry_Value.Cell_ID) &
                                (if Entry_Value.Alias_Length > 0
                                 then " " & Entry_Value.Alias (1 .. Entry_Value.Alias_Length)
                                 else "");
                              Ref_W : constant Natural := Pill_Width (Ref_Lbl) + 4;
                              Ref_Area : constant Rect := (Left_Cursor, Natural (Badge_Y), Ref_W, LH);
                              Ref_Hov : constant Boolean :=
                                Previous_Hover.Kind = Cell_Ref_Hit and then Previous_Hover.Item = I;
                           begin
                              Draw_Bevel_Chip (TC, Ref_Area, Ref_Lbl, ACCENT, Ref_Hov);
                              Add_Hit (State, (Cell_Ref_Hit, Ref_Area, I, Entry_Value.Cell_ID, 0, 0));
                              Left_Cursor := Left_Cursor + Ref_W + 6;
                           end;
                           for D in 1 .. Entry_Value.Dep_Count loop
                              declare
                                 Dep_Lbl : constant String := "<- %" & Image (Entry_Value.Deps (D));
                                 Dep_W : constant Natural := Pill_Width (Dep_Lbl) + 2;
                                 Dep_Area : constant Rect := (Left_Cursor, Natural (Badge_Y), Dep_W, LH);
                                 Dep_Hov : constant Boolean :=
                                   Previous_Hover.Kind = Dep_Chip_Hit
                                   and then Previous_Hover.Item = I
                                   and then Previous_Hover.First = Entry_Value.Deps (D);
                              begin
                                 exit when Left_Cursor + Dep_W + 60 > Right;
                                 Draw_Bevel_Chip (TC, Dep_Area, Dep_Lbl, MUTED, Dep_Hov);
                                 Add_Hit (State, (Dep_Chip_Hit, Dep_Area, I, Entry_Value.Deps (D), 0, 0));
                                 Left_Cursor := Left_Cursor + Dep_W + 4;
                              end;
                           end loop;
                        end if;

                        --  Right of card header strip: Type badge, PINNED / Stale-Run / Freeze / explicit LIVE, +Expand.
                        if Type_Label'Length > 0 and then Badge_Y >= Top and then
                          Badge_Y + LH <= Bottom and then Right_Cursor > Badge_W
                        then
                           Right_Cursor := Right_Cursor - Badge_W;
                           Draw_Pill (TC, (Right_Cursor, Natural (Badge_Y), Badge_W, LH),
                             Type_Label, TYPE_COLOR, FAINT, Fill);
                           Add_Hit (State, (Badge_Hit, (Right_Cursor, Natural (Badge_Y), Badge_W, LH), I, 0, 0, 0));
                           if Right_Cursor > 6 then Right_Cursor := Right_Cursor - 6; end if;
                        end if;
                        if Entry_Value.Frozen_Snapshot and then Badge_Y >= Top and then Badge_Y + LH <= Bottom then
                           declare
                              Pin_W : constant Natural := Pill_Width ("PINNED");
                           begin
                              if Right_Cursor > Left_Cursor + Pin_W + 4 then
                                 Right_Cursor := Right_Cursor - Pin_W;
                                 Draw_Pill (TC, (Right_Cursor, Natural (Badge_Y), Pin_W, LH),
                                   "PINNED", FORM_COLOR, FORM_COLOR, Fill);
                                 if Right_Cursor > 6 then Right_Cursor := Right_Cursor - 6; end if;
                              end if;
                           end;
                        elsif Entry_Value.Effectful and then Entry_Value.Cell_ID /= CCL.Sessions.No_Cell
                          and then Badge_Y >= Top and then Badge_Y + LH <= Bottom
                        then
                           declare
                              Run_Lbl : constant String :=
                                (if State.Meta (I).Stale then "Stale - Run" else "Run");
                              Run_W : constant Natural := Pill_Width (Run_Lbl) + 4;
                              Run_Hov : constant Boolean :=
                                Previous_Hover.Kind = Run_Cell_Hit and then Previous_Hover.Item = I;
                           begin
                              if Right_Cursor > Left_Cursor + Run_W + 4 then
                                 Right_Cursor := Right_Cursor - Run_W;
                                 Draw_Bevel_Chip
                                   (TC, (Right_Cursor, Natural (Badge_Y), Run_W, LH),
                                    Run_Lbl, (if State.Meta (I).Stale then TYPE_COLOR else INK), Run_Hov);
                                 Add_Hit (State, (Run_Cell_Hit,
                                   (Right_Cursor, Natural (Badge_Y), Run_W, LH),
                                   I, Entry_Value.Cell_ID, 0, 0));
                                 if Right_Cursor > 6 then Right_Cursor := Right_Cursor - 6; end if;
                              end if;
                           end;
                        elsif Ok and then Entry_Value.Cell_ID /= CCL.Sessions.No_Cell
                          and then Badge_Y >= Top and then Badge_Y + LH <= Bottom
                        then
                           --  Live by default: show compact [Freeze] chip to snapshot value into an immutable cell.
                           declare
                              Frz_W : constant Natural := Pill_Width ("Freeze") + 4;
                              Frz_Hov : constant Boolean :=
                                Previous_Hover.Kind = Freeze_Cell_Hit and then Previous_Hover.Item = I;
                           begin
                              if Right_Cursor > Left_Cursor + Frz_W + 4 then
                                 Right_Cursor := Right_Cursor - Frz_W;
                                 Draw_Bevel_Chip
                                   (TC, (Right_Cursor, Natural (Badge_Y), Frz_W, LH),
                                    "Freeze", MUTED, Frz_Hov);
                                 Add_Hit (State, (Freeze_Cell_Hit,
                                   (Right_Cursor, Natural (Badge_Y), Frz_W, LH),
                                   I, Entry_Value.Cell_ID, 0, 0));
                                 if Right_Cursor > 6 then Right_Cursor := Right_Cursor - 6; end if;
                              end if;
                           end;
                        end if;
                        --  Explicit timer :watch or stream cards still show LIVE / +Expand controls.
                        if State.Meta (I).Live and then Badge_Y >= Top and then Badge_Y + LH <= Bottom then
                           if State.Meta (I).Interval_Ms > 0 then
                              declare
                                 Label : constant String :=
                                   (if State.Meta (I).Frozen then "PAUSED"
                                    else "LIVE" & Elapsed_Seconds (State.Meta (I).Interval_Ms) &
                                      (if State.Meta (I).Runs > 0 then " x" & Image (State.Meta (I).Runs) else ""));
                                 Live_W : constant Natural := Pill_Width (Label) + 4;
                                 Live_Hov : constant Boolean :=
                                   Previous_Hover.Kind = Live_Hit and then Previous_Hover.Item = I;
                              begin
                                 if Right_Cursor > Left_Cursor + Live_W + 4 then
                                    Right_Cursor := Right_Cursor - Live_W;
                                    Draw_Bevel_Chip
                                      (TC, (Right_Cursor, Natural (Badge_Y), Live_W, LH),
                                       Label, (if State.Meta (I).Frozen then MUTED else GOOD), Live_Hov);
                                    Add_Hit (State, (Live_Hit, (Right_Cursor, Natural (Badge_Y), Live_W, LH), I, 0, 0, 0));
                                    if Right_Cursor > 6 then Right_Cursor := Right_Cursor - 6; end if;
                                 end if;
                              end;
                           end if;
                           if Is_Stream_Card (I, Entry_Value) then
                              declare
                                 Toggle_Lbl : constant String :=
                                   (if State.Meta (I).Stream_Expanded then "- Collapse" else "+ Expand");
                                 Toggle_W   : constant Natural := Pill_Width (Toggle_Lbl) + 4;
                                 Toggle_Hov : constant Boolean :=
                                   Previous_Hover.Kind = Stream_Toggle_Hit
                                   and then Previous_Hover.Item = I;
                              begin
                                 if Right_Cursor > Left_Cursor + Toggle_W + 4 then
                                    Right_Cursor := Right_Cursor - Toggle_W;
                                    Draw_Bevel_Chip
                                      (TC, (Right_Cursor, Natural (Badge_Y), Toggle_W, LH),
                                       Toggle_Lbl, INK, Toggle_Hov);
                                    Add_Hit
                                      (State,
                                       (Stream_Toggle_Hit,
                                        (Right_Cursor, Natural (Badge_Y), Toggle_W, LH), I, 0, 0, 0));
                                 end if;
                              end;
                           end if;
                        end if;
                        if Tabular then
                           for K in 1 .. Table.Shape.Count loop
                              Used_Columns := Used_Columns + Table.Widths (K) + COLUMN_GAP;
                           end loop;
                        else
                           Used_Columns := Value'Length;
                        end if;
                        if Result_Y >= Top and then Result_Y + LH <= Bottom and then Right > Meta_W and then
                          Used_Columns * CW + 2 * CW + Meta_W + 3 * CW < Card_W
                        then
                           Draw_UI_Text_Transparent (TC, Right - Meta_W, Natural (Result_Y) + 1, Meta, MUTED);
                        end if;
                     end;
                  end;
               end if;
            end if;
            Y := Y + Heights (I) + CARD_GAP;
         end loop;
         --  How far back the view is, when it is not following the newest.
         if State.Scroll > 0 and then G.Transcript.h > 40 then
            declare
               Label : constant String := "scrolled back - End or Page Down to return";
               W : constant Natural := Pill_Width (Label);
            begin
               Draw_Pill (TC, (G.Transcript.x + (G.Transcript.w - W) / 2,
                 G.Transcript.y + G.Transcript.h - LH - 8, W, LH + 2), Label, ACCENT, ACCENT, POPUP);
            end;
         end if;
         --  Standard CuBit.UI themed 3D beveled vertical scrollbar.
         if G.Transcript.w > SCROLLBAR_WIDTH + 4 and then G.Transcript.h >= 36 then
            declare
               Bar_Bounds : constant Rect :=
                 (x => G.Transcript.x + G.Transcript.w - SCROLLBAR_WIDTH - 2,
                  y => G.Transcript.y + 2,
                  w => SCROLLBAR_WIDTH,
                  h => G.Transcript.h - 4);
               Pos : Natural :=
                 (if State.Scroll_Limit > 0 then State.Scroll_Limit - State.Scroll else 0);
               Bar_Result : CuBit.UI.Widget_Result;
            begin
               State.Scroll_Bounds := Bar_Bounds;
               CuBit.UI.State.Begin_Frame (State.Scroll_UI);
               CuBit.UI.State.Set_Pointer
                 (State.Scroll_UI, State.Pointer_X, State.Pointer_Y,
                  down => State.Scroll_Down,
                  pressed => State.Scroll_Pressed,
                  released => State.Scroll_Released,
                  enabled => State.Pointer_Known);
               CuBit.UI.Controls.Clear (State.Scroll_Controls);
               CuBit.UI.Widgets.Vertical_Scrollbar
                 (TC, State.Scroll_UI, State.Scroll_Controls,
                  SCROLLBAR_CONTROL_ID, Bar_Bounds, Bar_Bounds,
                  Scrollbar_Theme, 0, State.Scroll_Limit, Pos, Bar_Result,
                  pageSize => Positive'Max (1, G.Transcript.h));
               CuBit.UI.State.Finish_Frame (State.Scroll_UI);
               State.Scroll_Pressed := False;
               State.Scroll_Released := False;
               if State.Scroll_Limit > 0 then
                  State.Scroll := State.Scroll_Limit - Natural'Min (Pos, State.Scroll_Limit);
               else
                  State.Scroll := 0;
               end if;
            end;
         else
            State.Scroll_Bounds := (others => 0);
            State.Scroll_Pressed := False;
            State.Scroll_Released := False;
         end if;
      end Draw_Transcript;

      --  First-class 2D Node-Graph Canvas over CuBit.UI.Node_Graphs.
      procedure Draw_Graph is
         Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
         GC : constant CuBit.UI.Canvas := With_Clip (C, G.Transcript);
         T : constant CuBit.UI.Theme := Scrollbar_Theme;
         Layout_Nodes : NG.Layout_Array;
         Has_Node : array (1 .. CCL.Sessions.Maximum_History) of Boolean := [others => False];
         Is_Tab   : array (1 .. CCL.Sessions.Maximum_History) of Boolean := [others => False];
         Metrics  : array (1 .. CCL.Sessions.Maximum_History) of NG.Node_Metrics;

         function Lower_Ch (Ch : Character) return Character is
           (if Ch in 'A' .. 'Z' then Character'Val (Character'Pos (Ch) + 32) else Ch);

         function Match_CI (Haystack, Needle : String) return Boolean is
         begin
            if Needle'Length = 0 then return True;
            elsif Needle'Length > Haystack'Length then return False; end if;
            for I in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
               declare
                  OK : Boolean := True;
               begin
                  for K in 0 .. Needle'Length - 1 loop
                     if Lower_Ch (Haystack (I + K)) /= Lower_Ch (Needle (Needle'First + K)) then
                        OK := False; exit;
                     end if;
                  end loop;
                  if OK then return True; end if;
               end;
            end loop;
            return False;
         end Match_CI;

         function Parse_I64 (S : String; OK : out Boolean) return Interfaces.Integer_64 is
            use type Interfaces.Integer_64;
            Neg : Boolean := False;
            Idx : Integer := S'First;
            Acc : Interfaces.Integer_64 := 0;
         begin
            OK := False;
            if S'Length = 0 then return 0; end if;
            if S (Idx) = '-' then Neg := True; Idx := Idx + 1; end if;
            if Idx > S'Last then return 0; end if;
            for K in Idx .. S'Last loop
               if S (K) not in '0' .. '9' or else Acc > (Interfaces.Integer_64'Last - 9) / 10 then
                  return 0;
               end if;
               Acc := Acc * 10 + Interfaces.Integer_64 (Character'Pos (S (K)) - Character'Pos ('0'));
            end loop;
            OK := True;
            return (if Neg then -Acc else Acc);
         end Parse_I64;

         Light_Mode : constant Boolean := Current_Theme = CCL.Interfaces.Console.Daylight;

         --  Theme-aware 3D sunken text field (high-contrast in both Midnight & Daylight).
         procedure Draw_Node_Edit_Box
           (Target      : CuBit.UI.Canvas;
            R           : Rect;
            Text_Val    : String;
            Placeholder : String;
            Focused     : Boolean;
            Hot         : Boolean)
         is
            Bg_Top : constant Color := (if Light_Mode then 16#FFFFFF# else 16#0E141C#);
            Bg_Bot : constant Color := (if Light_Mode then 16#F7F9FC# else 16#131B26#);
            Rim_C  : constant Color :=
              (if Focused then ACCENT elsif Hot then (if Light_Mode then 16#6C849E# else 16#5C7591#)
               elsif Light_Mode then 16#ABB8C8# else 16#334357#);
            In_Top : constant Color :=
              (if Light_Mode then 16#E5ECF4# else 16#090D13#);
            Txt_C  : constant Color := (if Light_Mode then 16#15202E# else 16#F0F6FC#);
            Ph_C   : constant Color := (if Light_Mode then 16#6C7D92# else 16#78899E#);
            Max_W  : constant Natural := (if R.w > 16 then R.w - 16 else 0);
            Code_H : constant Natural := Natural'Max (12, Code_Text_Height);
            TY     : constant Natural := R.y + (if R.h > Code_H then (R.h - Code_H) / 2 else 0);
         begin
            Draw_Rounded_Surface
              (Target, R, Radius => 2,
               Fill_Top => Bg_Top, Fill_Bottom => Bg_Bot,
               Border_Col => Rim_C, Top_Hi => In_Top);
            if Text_Val'Length > 0 then
               declare
                  Fit_S : constant String := Fit_Code_Text (Text_Val, Max_W);
               begin
                  Draw_Code_Text_Transparent (Target, R.x + 8, TY, Fit_S, Txt_C);
                  if Focused then
                     declare
                        CX : constant Natural := Natural'Min (R.x + R.w - 5, R.x + 8 + Fit_S'Length * CW);
                     begin
                        Fill_Rect (Target, (CX, R.y + 4, 2, (if R.h > 8 then R.h - 8 else R.h)), ACCENT);
                     end;
                  end if;
               end;
            else
               if Placeholder'Length > 0 then
                  Draw_Styled_Text_Transparent
                    (Target, R.x + 8, TY, Fit_UI_Text (Placeholder, Max_W), Ph_C, Interface_Face, Body_Size);
               end if;
               if Focused then
                  Fill_Rect (Target, (R.x + 8, R.y + 4, 2, (if R.h > 8 then R.h - 8 else R.h)), ACCENT);
               end if;
            end if;
         end Draw_Node_Edit_Box;

         --  Clean display formatting for table cells (keeps raw CCL literal for copy/filter).
         function Pretty_Cell (Raw : String) return String is
            S : constant String :=
              (if Raw'Length >= 2 and then Raw (Raw'First) = '"' and then Raw (Raw'Last) = '"'
               then Raw (Raw'First + 1 .. Raw'Last - 1)
               else Raw);
            Dot : Natural := 0;
         begin
            --  Strip enum type prefix like File_Kind.File -> File (only for
            --  capitalized identifiers without spaces, never numeric decimals).
            if Raw'Length > 0 and then Raw (Raw'First) in 'A' .. 'Z' then
               for K in S'Range loop
                  exit when S (K) = ' ';
                  if S (K) = '.' then
                     Dot := K;
                  end if;
               end loop;
               if Dot > S'First and then Dot < S'Last then
                  declare
                     Short : constant String := S (Dot + 1 .. S'Last);
                  begin
                     if Short = "Directory" then return "Dir"; end if;
                     return Short;
                  end;
               end if;
            end if;
            return S;
         end Pretty_Cell;

         --  Draw code text wrapped cleanly across up to Max_Lines lines inside a node body.
         procedure Draw_Wrapped_Code
           (Target    : CuBit.UI.Canvas;
            X, Y      : Natural;
            Text      : String;
            Max_Chars : Positive;
            Max_Lines : Positive;
            Col       : Color;
            Lines_Out : out Natural)
         is
            Pos : Integer := Text'First;
            Cur_Y : Natural := Y;
         begin
            Lines_Out := 0;
            while Pos <= Text'Last and then Lines_Out < Max_Lines loop
               while Pos <= Text'Last and then Text (Pos) in ASCII.LF | ASCII.CR loop
                  Pos := Pos + 1;
               end loop;
               exit when Pos > Text'Last;
               declare
                  Rem_Len : constant Natural := Text'Last - Pos + 1;
                  Take : Natural := Natural'Min (Rem_Len, Max_Chars);
               begin
                  --  Prefer breaking at a space when more lines remain.
                  if Rem_Len > Max_Chars and then Lines_Out + 1 < Max_Lines then
                     for Back in reverse Pos + Max_Chars / 2 .. Pos + Take - 1 loop
                        if Text (Back) = ' ' then
                           Take := Back - Pos;
                           exit;
                        end if;
                     end loop;
                  end if;
                  declare
                     Chunk : String (1 .. Take);
                  begin
                     for K in 0 .. Take - 1 loop
                        declare
                           Ch : constant Character := Text (Pos + K);
                        begin
                           Chunk (K + 1) := (if Ch in ASCII.LF | ASCII.CR | ASCII.HT then ' ' else Ch);
                        end;
                     end loop;
                     if Lines_Out + 1 = Max_Lines and then Pos + Take <= Text'Last and then Take >= 3 then
                        Chunk (Take - 2 .. Take) := "...";
                     end if;
                     Draw_Code_Text_Transparent (Target, X, Cur_Y, Chunk, Col);
                  end;
                  Pos := Pos + Take;
                  while Pos <= Text'Last and then Text (Pos) = ' ' loop
                     Pos := Pos + 1;
                  end loop;
                  Cur_Y := Cur_Y + 16;
                  Lines_Out := Lines_Out + 1;
               end;
            end loop;
         end Draw_Wrapped_Code;

         --  Render a rich resizable, sortable, filterable 3D table inside a node body
         --  (drawn at clean 100% logical scale onto M.Node_Canvas; hits mapped via To_Screen).
         procedure Draw_Node_Table
           (M : NG.Node_Metrics; Idx : Positive; Outcome : CCL.Language.Interpretation_Result)
         is
            Body_R : constant Rect := M.Body_Area;
            TV : Table_View;
            OK : Boolean := False;
            Row_Y : Natural := Body_R.y;
            Body_Bot : constant Natural := Body_R.y + Body_R.h;
            Filter_Str : constant String :=
              (if State.Meta (Idx).Filter_Length > 0
               then State.Meta (Idx).Filter_Text (1 .. State.Meta (Idx).Filter_Length)
               else "");
            Sort_Col : constant Natural := State.Meta (Idx).Sort_Column;
            Sort_Desc : constant Boolean := State.Meta (Idx).Sort_Descending;
            Col_Px : array (1 .. Maximum_Table_Columns) of Natural := [others => 64];
            Col_Base : array (1 .. Maximum_Table_Columns) of Natural := [others => 64];
            Shown_Count : Natural := 0;
            NC : constant CuBit.UI.Canvas := With_Clip (M.Node_Canvas, Body_R);
         begin
            Tabulate (Outcome, Positive'Max (16, Body_R.w / CW), TV, OK);
            if not OK or else TV.Shape.Count = 0 then
               return;
            end if;
            declare
               Order : array (1 .. Positive'Max (1, TV.Shown)) of Positive := [others => 1];
               Cols : constant Positive := Positive'Min (TV.Shape.Count, Maximum_Table_Columns);
            begin
               --  Inline live filter bar when open.
               if State.Meta (Idx).Filter_Open and then Row_Y + 22 < Body_Bot then
                  declare
                     FR : constant Rect := (Body_R.x, Row_Y, Body_R.w, 20);
                     Focused_F : constant Boolean :=
                       State.Editing_Node = Idx and then State.Editing_Filter;
                  begin
                     Draw_Node_Edit_Box
                       (NC, FR, Filter_Str, "filter rows...", Focused_F,
                        Previous_Hover.Kind = Node_Filter_Hit and then Previous_Hover.Item = Idx);
                     Add_Hit (State, (Node_Filter_Hit, NG.To_Screen (M, FR, G.Transcript), Idx, 0, 0, 0));
                     Row_Y := Row_Y + 23;
                  end;
               end if;

               --  Smart content-measured default column widths in 100% logical coordinates.
               for K in 1 .. Cols loop
                  declare
                     H_Len : constant Natural := CCL.Types.Image (TV.Shape.Fields (K).Identifier)'Length + 2;
                     Max_C : Natural := H_Len;
                  begin
                     for R in 1 .. Natural'Min (TV.Shown, 8) loop
                        declare
                           CL : constant Natural := Pretty_Cell (Cell_Text (Outcome, TV, R, K))'Length;
                        begin
                           if CL > Max_C then Max_C := CL; end if;
                        end;
                     end loop;
                     Col_Base (K) := Natural'Max (44, Natural'Min (156, Max_C * CW + 14));
                  end;
                  if State.Meta (Idx).Col_Widths (K) >= 36 then
                     Col_Px (K) := State.Meta (Idx).Col_Widths (K);
                  else
                     Col_Px (K) := Col_Base (K);
                  end if;
               end loop;

               for R in 1 .. TV.Shown loop
                  declare
                     Keep : Boolean := (Filter_Str'Length = 0);
                  begin
                     if not Keep then
                        for K in 1 .. Cols loop
                           if Match_CI (Cell_Text (Outcome, TV, R, K), Filter_Str) then
                              Keep := True; exit;
                           end if;
                        end loop;
                     end if;
                     if Keep and then Shown_Count < Order'Last then
                        Shown_Count := Shown_Count + 1;
                        Order (Shown_Count) := R;
                     end if;
                  end;
               end loop;

               if Sort_Col in 1 .. Cols and then Shown_Count > 1 then
                  for A in 2 .. Shown_Count loop
                     declare
                        KR : constant Positive := Order (A);
                        KS : constant String := Cell_Text (Outcome, TV, KR, Sort_Col);
                        KN_OK : Boolean;
                        KN : constant Interfaces.Integer_64 := Parse_I64 (KS, KN_OK);
                        B : Natural := A - 1;
                        function Swap_Needed (LR : Positive) return Boolean is
                           use type Interfaces.Integer_64;
                           LS : constant String := Cell_Text (Outcome, TV, LR, Sort_Col);
                           LN_OK : Boolean;
                           LN : constant Interfaces.Integer_64 := Parse_I64 (LS, LN_OK);
                           Cmp : Integer := 0;
                        begin
                           if KN_OK and then LN_OK then
                              Cmp := (if LN < KN then -1 elsif LN > KN then 1 else 0);
                           else
                              Cmp := (if LS < KS then -1 elsif LS > KS then 1 else 0);
                           end if;
                           return (if Sort_Desc then Cmp < 0 else Cmp > 0);
                        end Swap_Needed;
                     begin
                        while B >= 1 and then Swap_Needed (Order (B)) loop
                           Order (B + 1) := Order (B);
                           B := B - 1;
                        end loop;
                        Order (B + 1) := KR;
                     end;
                  end loop;
               end if;

               --  Machined table header with sortable columns and draggable dividers.
               declare
                  Hdr_LH  : constant Natural := Natural'Max (12, Styled_Line_Height (Emphasis_Face, Body_Size));
                  Hdr_H   : constant Natural := Natural'Max (21, Hdr_LH + 4);
                  Code_H  : constant Natural := Natural'Max (12, Code_Text_Height);
                  Row_H   : constant Natural := Natural'Max (19, Code_H + 4);
                  Foot_H  : constant Natural := 15;
                  Tab_Top : constant Natural := Row_Y;
                  Tab_Bot : constant Natural := (if Body_Bot > Foot_H then Body_Bot - Foot_H else Body_Bot);
                  Tab_Rim : constant Color := (if Light_Mode then 16#B8C5D4# else 16#2D3A4C#);
                  Inner_X : constant Natural := Body_R.x + 1;
                  Inner_W : constant Natural := (if Body_R.w > 2 then Body_R.w - 2 else Body_R.w);
               begin
                  if Row_Y + Hdr_H <= Tab_Bot and then Inner_W >= 12 then
                     Fill_Vertical_Gradient
                       (NC, (Inner_X, Row_Y + 1, Inner_W, Hdr_H - 1),
                        (if Light_Mode then 16#E4ECF5# else 16#283444#),
                        (if Light_Mode then 16#D2DEEC# else 16#1D2735#));
                     Fill_Rect
                       (NC, (Inner_X, Row_Y + 1, Inner_W, 1),
                        (if Light_Mode then 16#FFFFFF# else 16#3A4B61#));
                     Fill_Rect (NC, (Inner_X, Row_Y + Hdr_H, Inner_W, 1), Tab_Rim);
                     declare
                        CX : Natural := Inner_X;
                        Div_X : array (1 .. Maximum_Table_Columns) of Natural := [others => 0];
                        Hdr_TY : constant Natural := Row_Y + (if Hdr_H > Hdr_LH then (Hdr_H - Hdr_LH) / 2 else 0);
                     begin
                        for K in 1 .. Cols loop
                           exit when CX >= Inner_X + Inner_W;
                           declare
                              W        : constant Natural := Natural'Min (Col_Px (K), Inner_X + Inner_W - CX);
                              Is_Num   : constant Boolean := TV.Shape.Fields (K).Numeric;
                              Show_Srt : constant Boolean := Sort_Col = K and then W >= 24;
                              Sort_Pad : constant Natural := (if Show_Srt then 14 else 0);
                              Col_Name : constant String := CCL.Types.Image (TV.Shape.Fields (K).Identifier);
                              Fit_N    : constant String :=
                                Fit_UI_Text (Col_Name, (if W > 14 + Sort_Pad then W - 14 - Sort_Pad else 0));
                              Name_Px  : constant Natural :=
                                (if Fit_N'Length > 0
                                 then Styled_Text_Width (Fit_N, Emphasis_Face, Body_Size) else 0);
                              Name_X   : constant Natural :=
                                (if Is_Num and then W >= 7 + Sort_Pad + Name_Px
                                 then CX + W - 7 - Sort_Pad - Name_Px
                                 else CX + 7);
                              H_Clip   : constant CuBit.UI.Canvas :=
                                CuBit.UI.With_Clip (NC, (CX, Row_Y, W, Hdr_H));
                           begin
                              if W >= 16 then
                                 if Fit_N'Length > 0 then
                                    Draw_Styled_Text_Transparent (H_Clip, Name_X, Hdr_TY, Fit_N, INK, Emphasis_Face, Body_Size);
                                 end if;
                                 if Show_Srt then
                                    NG.Draw_Icon (H_Clip, CX + W - 16, Row_Y + (Hdr_H - 12) / 2,
                                      (if Sort_Desc then NG.Icon_Sort_Desc else NG.Icon_Sort_Asc), ACCENT);
                                 end if;
                                 Add_Hit (State, (Node_Table_Header_Hit,
                                          NG.To_Screen (M, (CX + 4, Row_Y, W - 8, Hdr_H), G.Transcript),
                                          Idx, 0, 0, K));
                              end if;
                              if K < Cols and then CX + W < Inner_X + Inner_W then
                                 Fill_Rect
                                   (NC, (CX + W - 1, Row_Y + 4, 1, (if Hdr_H > 8 then Hdr_H - 8 else Hdr_H)),
                                    (if Light_Mode then 16#9DB0C4# else 16#495D75#));
                                 Div_X (K) := CX + W;
                              end if;
                              CX := CX + W;
                           end;
                        end loop;
                        --  Add resize dividers AFTER all headers so resize handles always win hover/drag!
                        for K in 1 .. Cols - 1 loop
                           if Div_X (K) >= 4 then
                              Add_Hit (State, (Col_Resize_Hit,
                                       NG.To_Screen (M, (Div_X (K) - 4, Row_Y, 8, Hdr_H), G.Transcript),
                                       Idx, (if State.Meta (Idx).Col_Widths (K) >= 36
                                             then State.Meta (Idx).Col_Widths (K) else Col_Base (K)), 0, K));
                           end if;
                        end loop;
                     end;
                     Row_Y := Row_Y + Hdr_H + 1;
                  end if;

                  --  Alternating tinted data rows with comfortable horizontal & vertical breathing room.
                  for Row_Idx in 1 .. Shown_Count loop
                     exit when Row_Y + Row_H > Tab_Bot;
                     declare
                        R : constant Positive := Order (Row_Idx);
                        Shade : constant Color :=
                          (if Light_Mode then
                             (if Row_Idx mod 2 = 0 then 16#EFF4FA# else 16#FFFFFF#)
                           else
                             (if Row_Idx mod 2 = 0 then 16#1E2836# else 16#161E28#));
                        CX : Natural := Inner_X;
                        Cell_TY : constant Natural := Row_Y + (if Row_H > Code_H then (Row_H - Code_H) / 2 else 0);
                     begin
                        Fill_Rect (NC, (Inner_X, Row_Y, Inner_W, Row_H), Shade);
                        for K in 1 .. Cols loop
                           exit when CX >= Inner_X + Inner_W;
                           declare
                              W       : constant Natural := Natural'Min (Col_Px (K), Inner_X + Inner_W - CX);
                              Raw_Val : constant String := Cell_Text (Outcome, TV, R, K);
                              Val     : constant String := Pretty_Cell (Raw_Val);
                              Fit_V   : constant String := Fit_Code_Text (Val, (if W > 14 then W - 14 else 0));
                              Val_Px  : constant Natural := Fit_V'Length * CW;
                              Val_X   : constant Natural :=
                                (if TV.Shape.Fields (K).Numeric and then W >= Val_Px + 7
                                 then CX + W - 7 - Val_Px
                                 else CX + 7);
                              Col_Ink : constant Color :=
                                (if TV.Shape.Fields (K).Numeric then TYPE_COLOR
                                 elsif Raw_Val = "true" then GOOD
                                 elsif Raw_Val = "false" then DANGER
                                 else INK);
                              C_Clip  : constant CuBit.UI.Canvas :=
                                CuBit.UI.With_Clip (NC, (CX, Row_Y, W, Row_H));
                              Row_Div : constant Color := Mix_Color (Tab_Rim, Shade, 42);
                           begin
                              if W >= 16 and then Fit_V'Length > 0 then
                                 Draw_Code_Text_Transparent (C_Clip, Val_X, Cell_TY, Fit_V, Col_Ink);
                              end if;
                              if K < Cols and then CX + W < Inner_X + Inner_W then
                                 Fill_Rect (NC, (CX + W - 1, Row_Y, 1, Row_H), Row_Div);
                              end if;
                              CX := CX + W;
                           end;
                        end loop;
                        Row_Y := Row_Y + Row_H;
                     end;
                  end loop;

                  --  Crisp 1px recessed frame around the table box
                  if Row_Y > Tab_Top + 4 and then Body_R.w >= 8 then
                     Stroke_Rect (NC, (Body_R.x, Tab_Top, Body_R.w, Row_Y - Tab_Top + 1), Tab_Rim, Tab_Rim);
                  end if;

                  --  Compact footer row count cleanly tucked below the framed table.
                  if Body_Bot >= 14 then
                     declare
                        Foot_LH : constant Natural := Natural'Max (10, Styled_Line_Height (Interface_Face, Superscript_Size));
                        Foot : constant String :=
                          Image (Shown_Count) & " / " & Image (CCL.Literal_Tables.Total (TV.Cells)) &
                          (if Filter_Str'Length > 0 then " filtered" else " rows");
                     begin
                        Draw_Styled_Text_Transparent
                          (NC, Body_R.x + 2, Body_Bot - Foot_LH, Foot, MUTED, Interface_Face, Superscript_Size);
                     end;
                  end if;
               end;
            end;
         end Draw_Node_Table;
      begin
         State.Graph_Bounds := G.Transcript;
         State.Scroll_Bounds := (others => 0);
         State.Scroll_Limit := 0;

         --  Precision CAD drafting background via CuBit.UI.Node_Graphs.
         if Light_Mode then
            NG.Draw_Background (GC, G.Transcript, State.Graph_View, 16#E7ECF2#, 16#C3CFDD#, 16#8699B0#);
         else
            NG.Draw_Background (GC, G.Transcript, State.Graph_View, 16#11161E#, 16#232D3D#, 16#41536C#);
         end if;

         if Count = 0 then
            Draw_Styled_Text_Transparent
              (GC, G.Transcript.x + 28, G.Transcript.y + 28,
               "Empty CCL Node Graph", INK, Emphasis_Face, Body_Size);
            Draw_UI_Text_Transparent
              (GC, G.Transcript.x + 28, G.Transcript.y + 52,
               "Type an expression below (e.g. ls @system/work) or click the cyan Input icon to add a live node.", MUTED);
            return;
         end if;

         --  Pass 1: classify nodes (cached Tabulate), compute dynamic sizes & cached Auto_Layout.
         declare
            Size_Changed : Boolean := False;
            Need_Layout  : constant Boolean :=
              State.Layout_Dirty or else Count /= State.Last_Layout_Count;
            Active_Clip  : constant Rect := Clamp_Rect (GC, G.Transcript);
            Full_Graph   : constant Boolean :=
              Active_Clip.x <= G.Transcript.x and then Active_Clip.y <= G.Transcript.y
              and then Active_Clip.x + Active_Clip.w >= G.Transcript.x + G.Transcript.w
              and then Active_Clip.y + Active_Clip.h >= G.Transcript.y + G.Transcript.h;
         begin
         for I in 1 .. Count loop
            declare
               E : CCL.Sessions.Submission;
               Found : Boolean;
            begin
               CCL.Sessions.Recall (State.Session, I, E, Found);
               if Found and then not E.Deleted and then E.Cell_ID /= CCL.Sessions.No_Cell then
                  Has_Node (I) := True;
                  declare
                     TV : Table_View;
                     Tab_OK : Boolean := False;
                     Tab_Rows : Natural := 0;
                     Old_W : constant Positive := State.Meta (I).Graph_W;
                     Old_H : constant Positive := State.Meta (I).Graph_H;
                  begin
                     if not State.Meta (I).Tab_Cache_Valid then
                        if E.Outcome.Status = CCL.Language.Succeeded then
                           Tabulate (E.Outcome, 48, TV, Tab_OK);
                        end if;
                        State.Meta (I).Is_Tab_Cached := Tab_OK and then TV.Shape.Count > 0;
                        State.Meta (I).Tab_Rows_Cached :=
                          (if State.Meta (I).Is_Tab_Cached then Natural'Min (TV.Shown, 6) else 0);
                        State.Meta (I).Tab_Cache_Valid := True;
                     end if;
                     Is_Tab (I) := State.Meta (I).Is_Tab_Cached;
                     Tab_Rows := State.Meta (I).Tab_Rows_Cached;
                     if not State.Meta (I).Size_Pinned then
                        if State.Meta (I).Is_Input then
                           State.Meta (I).Graph_W := (if State.Meta (I).Expanded then 372 else 316);
                           State.Meta (I).Graph_H := (if State.Meta (I).Expanded then 136 else 112);
                        elsif Is_Tab (I) and then State.Meta (I).Table_Expanded then
                           State.Meta (I).Graph_W := (if State.Meta (I).Expanded then 576 else 476);
                           State.Meta (I).Graph_H :=
                             (if State.Meta (I).Expanded then 274
                              else Natural'Max (172, 102 + Tab_Rows * 20 + (if State.Meta (I).Filter_Open then 26 else 0)));
                        elsif State.Editing_Node = I and then not State.Editing_Filter then
                           State.Meta (I).Graph_W := 360;
                           State.Meta (I).Graph_H := 132;
                        else
                           State.Meta (I).Graph_W := (if State.Meta (I).Expanded then 444 else 332);
                           State.Meta (I).Graph_H := (if State.Meta (I).Expanded then 180 else 136);
                        end if;
                        if State.Meta (I).Graph_W /= Old_W or else State.Meta (I).Graph_H /= Old_H then
                           Size_Changed := True;
                        end if;
                     end if;
                  end;
                  if Need_Layout or else Size_Changed or else not State.Meta (I).Graph_Pinned then
                     Layout_Nodes (I).Active := True;
                     Layout_Nodes (I).Width := State.Meta (I).Graph_W;
                     Layout_Nodes (I).Height := State.Meta (I).Graph_H;
                     Layout_Nodes (I).Dep_Count := Natural'Min (E.Dep_Count, NG.Maximum_Node_Deps);
                     for D in 1 .. Layout_Nodes (I).Dep_Count loop
                        Layout_Nodes (I).Deps (D) :=
                          CCL.Sessions.Index_Of_Cell (State.Session, E.Deps (D));
                     end loop;
                  end if;
               end if;
            end;
         end loop;

         if Need_Layout or else Size_Changed then
            NG.Auto_Layout (Layout_Nodes, Count, Col_Gap => 58, Row_Gap => 22, Margin => 24);
            for I in 1 .. Count loop
               if Has_Node (I) and then not State.Meta (I).Graph_Pinned then
                  State.Meta (I).Graph_X := Layout_Nodes (I).X;
                  State.Meta (I).Graph_Y := Layout_Nodes (I).Y;
               end if;
            end loop;
            State.Layout_Dirty := False;
            State.Last_Layout_Count := Count;
         end if;

         --  Keep the 2D uniform spatial grid synchronized with live node AABBs.
         for I in 1 .. Count loop
            if Has_Node (I) then
               Node_Grid.Upsert
                 (State.Spatial_Index, I,
                  State.Meta (I).Graph_X - 12,
                  State.Meta (I).Graph_Y - 12,
                  State.Meta (I).Graph_X + Integer (State.Meta (I).Graph_W) + 16,
                  State.Meta (I).Graph_Y + Integer (State.Meta (I).Graph_H) + 16);
            else
               Node_Grid.Remove (State.Spatial_Index, I);
            end if;
         end loop;

         --  Pass 2: draw smooth cubic Bezier curves between upstream outputs and downstream inputs.
         for I in 1 .. Count loop
            if Has_Node (I) then
               declare
                  E : CCL.Sessions.Submission;
                  Found : Boolean;
               begin
                  CCL.Sessions.Recall (State.Session, I, E, Found);
                  if Found then
                     for D in 1 .. E.Dep_Count loop
                        declare
                           U : constant CCL.Sessions.History_Count :=
                             CCL.Sessions.Index_Of_Cell (State.Session, E.Deps (D));
                        begin
                           if U in 1 .. Count and then Has_Node (U) then
                              declare
                                 X1 : constant Integer :=
                                   NG.World_To_Screen_X (State.Graph_View, G.Transcript,
                                     State.Meta (U).Graph_X + Integer (State.Meta (U).Graph_W));
                                 Y1 : constant Integer :=
                                   NG.World_To_Screen_Y (State.Graph_View, G.Transcript,
                                     State.Meta (U).Graph_Y + Integer (State.Meta (U).Graph_H) / 2);
                                 X2 : constant Integer :=
                                   NG.World_To_Screen_X (State.Graph_View, G.Transcript,
                                     State.Meta (I).Graph_X);
                                 Y2 : constant Integer :=
                                   NG.World_To_Screen_Y (State.Graph_View, G.Transcript,
                                     State.Meta (I).Graph_Y + 42 + (D - 1) * 18);
                                 Hot : constant Boolean :=
                                   Previous_Hover.Item = I or else Previous_Hover.Item = U
                                   or else State.Selected_Node = I or else State.Selected_Node = U
                                   or else State.Selected_Set (I) or else State.Selected_Set (U);
                                 Wire_Col : constant Color :=
                                   (if Hot then ACCENT
                                    elsif Light_Mode then
                                      (if State.Meta (I).Stale then 16#B8640A#
                                       elsif State.Meta (U).Is_Input then 16#09729B#
                                       elsif E.Frozen_Snapshot then 16#6C42BF#
                                       elsif State.Meta (I).Live and then not State.Meta (I).Frozen then 16#0C7D5A#
                                       else 16#1D5FB8#)
                                    else
                                      (if State.Meta (I).Stale then 16#F5AE4E#
                                       elsif State.Meta (U).Is_Input then 16#52C4E0#
                                       elsif E.Frozen_Snapshot then 16#B189FA#
                                       elsif State.Meta (I).Live and then not State.Meta (I).Frozen then 16#5FD6A8#
                                       else 16#64AAFA#));
                              begin
                                 NG.Draw_Bezier_Wire (GC, G.Transcript, X1, Y1, X2, Y2, Wire_Col, Hot);
                              end;
                           end if;
                        end;
                     end loop;
                  end if;
               end;
            end if;
         end loop;

         --  Pass 3: draw first-class 3D beveled toolkit node containers & rich widgets.
         --  Selected node draws last so active/resized/dragged node windows always float on top!
         for Layer_Pass in 1 .. 2 loop
         for I in 1 .. Count loop
            if Has_Node (I)
              and then ((Layer_Pass = 1 and then I /= State.Selected_Node)
                        or else (Layer_Pass = 2 and then I = State.Selected_Node))
            then
               declare
                  E : CCL.Sessions.Submission;
                  Found : Boolean;
               begin
                  CCL.Sessions.Recall (State.Session, I, E, Found);
                  if Found then
                     declare
                        Ok : constant Boolean := E.Outcome.Status = CCL.Language.Succeeded;
                        Missing_Dep : constant CCL.Sessions.Cell_Number :=
                          CCL.Sessions.Deleted_Dependency (State.Session, E);
                        Is_Orphan : constant Boolean := Missing_Dep /= CCL.Sessions.No_Cell;
                        Is_Stream : constant Boolean := Is_Stream_Card (I, E);
                        Tone : constant NG.Node_Tone :=
                          (if Is_Orphan then NG.Tone_Stale
                           elsif not Ok then NG.Tone_Error
                           elsif State.Meta (I).Is_Input then NG.Tone_Input
                           elsif E.Frozen_Snapshot then NG.Tone_Frozen
                           elsif State.Meta (I).Stale then NG.Tone_Stale
                           elsif Is_Stream then NG.Tone_Stream
                           elsif State.Meta (I).Live and then not State.Meta (I).Frozen then NG.Tone_Live
                           else NG.Tone_Neutral);
                        Icon : constant NG.Node_Icon :=
                          (if Is_Orphan then NG.Icon_Error
                           elsif not Ok then NG.Icon_Error
                           elsif State.Meta (I).Is_Input then NG.Icon_Input
                           elsif E.Frozen_Snapshot then NG.Icon_Frozen
                           elsif State.Meta (I).Stale then NG.Icon_Stale
                           elsif Is_Tab (I) then NG.Icon_Table
                           elsif Is_Stream then NG.Icon_Stream
                           elsif E.Effectful then NG.Icon_Process
                           else NG.Icon_Live);
                        Badge : constant String := "%" & Image (E.Cell_ID);
                        Title : constant String :=
                          (if E.Alias_Length > 0 then E.Alias (1 .. E.Alias_Length)
                           elsif State.Meta (I).Is_Input then "input"
                           else "");
                        Type_Lbl : constant String :=
                          (if Is_Orphan then "orphaned (%" & Image (Missing_Dep) & " deleted)"
                           else CCL.Sessions.Result_Type_Image (E.Outcome));
                        Btn_Count : constant Natural :=
                          2 + --  Delete (x) + Expand/Restore button on every node
                          (if E.Effectful or else (not E.Frozen_Snapshot and then Ok) then 1 else 0) +
                          (if not E.Frozen_Snapshot then 1 else 0) +
                          (if Is_Tab (I) then 2 else 0);
                        Node_Hov : constant Boolean := Previous_Hover.Item = I;
                        Selected : constant Boolean :=
                          State.Selected_Node = I or else State.Selected_Set (I);
                     begin
                        NG.Draw_Node_Container
                          (GC, G.Transcript, State.Graph_View,
                           State.Meta (I).Graph_X, State.Meta (I).Graph_Y,
                           State.Meta (I).Graph_W, State.Meta (I).Graph_H,
                           Tone, Icon, Badge, Title, Type_Lbl, T,
                           Selected => Selected, Hovered => Node_Hov,
                           Right_Reserve => Btn_Count * 23 + 6,
                           Metrics => Metrics (I));
                        if Metrics (I).Visible then
                           if not Full_Graph then
                              Clear_Canvas_Node_Hits (State, I);
                           end if;
                           declare
                              M : NG.Node_Metrics renames Metrics (I);
                              HR : constant Rect := M.Header;
                              BR : constant Rect := M.Body_Area;
                              Act_X : Natural := HR.x + HR.w - 6;
                              Btn_H : constant Natural := Natural'Min (20, (if HR.h > 4 then HR.h - 4 else HR.h));
                              Btn_Y : constant Natural := HR.y + (if HR.h > Btn_H then (HR.h - Btn_H) / 2 else 0);
                              procedure Header_Action (Kind : Hit_Kind; Act_Icon : NG.Node_Icon; Col : Color) is
                              begin
                                 if Act_X >= HR.x + 82 then
                                    Act_X := Act_X - 20;
                                    declare
                                       AR : constant Rect := (Act_X, Btn_Y, 19, Btn_H);
                                    begin
                                       NG.Draw_Icon_Button
                                         (M.Node_Canvas, AR, T, Act_Icon, Col,
                                          Previous_Hover.Kind = Kind and then Previous_Hover.Item = I);
                                       Add_Hit (State, (Kind, NG.To_Screen (M, AR, G.Transcript), I, E.Cell_ID, 0, 0));
                                    end;
                                    Act_X := Act_X - 3;
                                 end if;
                              end Header_Action;
                           begin
                              --  Drag handle on full header behind action icons.
                              Add_Hit (State, (Graph_Node_Hit, NG.To_Screen (M, HR, G.Transcript), I, E.Cell_ID, 0, 0));
                              --  Clickable [%N] badge area on left of header inserts %N.
                              if HR.w >= 58 then
                                 Add_Hit (State, (Cell_Ref_Hit,
                                          NG.To_Screen (M, (HR.x + 24, HR.y, 40, HR.h), G.Transcript),
                                          I, E.Cell_ID, 0, 0));
                              end if;
                              --  Theme-aware crisp CVIF header action buttons!
                              Header_Action (Node_Delete_Hit, NG.Icon_Delete, DANGER);
                              Header_Action (Node_Expand_Hit, NG.Icon_Expand,
                                (if State.Meta (I).Expanded then ACCENT
                                 elsif Light_Mode then 16#495A6D# else 16#9BB2C9#));
                              if E.Effectful then
                                 Header_Action (Run_Cell_Hit, NG.Icon_Run,
                                   (if State.Meta (I).Stale then
                                      (if Light_Mode then 16#B8640A# else 16#F5AE4E#)
                                    else GOOD));
                              elsif not E.Frozen_Snapshot and then Ok then
                                 Header_Action (Freeze_Cell_Hit, NG.Icon_Pin,
                                   (if Light_Mode then 16#6C42BF# else 16#B189FA#));
                              end if;
                              if not E.Frozen_Snapshot then
                                 Header_Action (Node_Edit_Hit, NG.Icon_Edit, ACCENT);
                              end if;
                              if Is_Tab (I) then
                                 Header_Action (Node_Filter_Hit, NG.Icon_Filter,
                                   (if Light_Mode then 16#09729B# else 16#52C4E0#));
                                 Header_Action (Node_Table_Toggle_Hit, NG.Icon_Table,
                                   (if Light_Mode then 16#1D5FB8# else 16#64AAFA#));
                              end if;

                              --  Node body toolkit widgets (all drawn at 100% logical scale onto M.Node_Canvas!).
                              if BR.w >= 24 and then BR.h >= 20 then
                                 declare
                                    BC : constant CuBit.UI.Canvas := With_Clip (M.Node_Canvas, BR);
                                    Max_Ch : constant Positive := Positive'Max (8, (BR.w - 8) / CW);
                                    Is_Int : constant Boolean :=
                                      Ok and then E.Outcome.Has_Value
                                      and then not E.Outcome.Has_Text and then not E.Outcome.Has_Character
                                      and then not E.Outcome.Has_List and then not E.Outcome.Has_Literal
                                      and then E.Outcome.Result_Value.Kind = CCL.VM.Integer_Value;
                                 begin
                                    if State.Editing_Node = I and then not State.Editing_Filter then
                                       --  Inline live expression / value editor (theme-aware 3D sunken field).
                                       declare
                                          Cur_S : constant String := State.Node_Edit_Buf (1 .. State.Node_Edit_Len);
                                          ER : constant Rect := (BR.x, BR.y + 4, BR.w, Natural'Min (24, BR.h - 4));
                                       begin
                                          Draw_Node_Edit_Box (BC, ER, Cur_S, "", True, False);
                                          Add_Hit (State, (Node_Input_Field_Hit,
                                                   NG.To_Screen (M, ER, G.Transcript), I, E.Cell_ID, 0, 0));
                                          if BR.h >= 46 then
                                             Draw_Styled_Text_Transparent
                                               (BC, BR.x + 2, BR.y + 32,
                                                "Enter: apply & update graph live   Esc: cancel",
                                                MUTED, Interface_Face, Superscript_Size);
                                          end if;
                                       end;
                                    elsif State.Meta (I).Is_Input then
                                       --  Interactive live Input node: sunken field + optional [-] [+] integer steppers!
                                       declare
                                          Val_S : constant String := CCL.Sessions.Result_Value_Image (E.Outcome);
                                          Step_Room : constant Natural := (if Is_Int and then BR.w >= 110 then 52 else 0);
                                          FR : constant Rect :=
                                            (BR.x, BR.y + 6, (if BR.w > Step_Room then BR.w - Step_Room else BR.w),
                                             Natural'Min (24, BR.h - 8));
                                       begin
                                          Draw_Node_Edit_Box
                                            (BC, FR, Val_S, "", False,
                                             Previous_Hover.Kind = Node_Input_Field_Hit and then Previous_Hover.Item = I);
                                          Add_Hit (State, (Node_Input_Field_Hit,
                                                   NG.To_Screen (M, FR, G.Transcript), I, E.Cell_ID, 0, 0));
                                          if Step_Room > 0 then
                                             declare
                                                Dec_R : constant Rect := (FR.x + FR.w + 4, FR.y, 22, FR.h);
                                                Inc_R : constant Rect := (FR.x + FR.w + 28, FR.y, 22, FR.h);
                                             begin
                                                NG.Draw_Icon_Button (BC, Dec_R, T, NG.Icon_Zoom_Out,
                                                  (if Light_Mode then 16#09729B# else 16#52C4E0#),
                                                  Previous_Hover.Kind = Node_Step_Dec_Hit and then Previous_Hover.Item = I);
                                                Add_Hit (State, (Node_Step_Dec_Hit,
                                                         NG.To_Screen (M, Dec_R, G.Transcript), I, E.Cell_ID, 0, 0));
                                                NG.Draw_Icon_Button (BC, Inc_R, T, NG.Icon_Zoom_In,
                                                  (if Light_Mode then 16#09729B# else 16#52C4E0#),
                                                  Previous_Hover.Kind = Node_Step_Inc_Hit and then Previous_Hover.Item = I);
                                                Add_Hit (State, (Node_Step_Inc_Hit,
                                                         NG.To_Screen (M, Inc_R, G.Transcript), I, E.Cell_ID, 0, 0));
                                             end;
                                          end if;
                                          if BR.h >= 46 then
                                             Draw_Styled_Text_Transparent
                                               (BC, BR.x + 2, BR.y + 36,
                                                "Click box to edit live" & (if Is_Int then "  |  -/+ step" else ""),
                                                MUTED, Interface_Face, Superscript_Size);
                                          end if;
                                       end;
                                    elsif Is_Tab (I) and then State.Meta (I).Table_Expanded and then BR.h >= 38 then
                                       --  Rich interactive 3D Data Grid node!
                                       Draw_Node_Table (M, I, E.Outcome);
                                    else
                                       --  Multi-line wrapped expression & styled typed value readout!
                                       declare
                                          Full_Src : constant String := Displayed (State, I, E);
                                          Full_Val : constant String := CCL.Sessions.Result_Value_Image (E.Outcome);
                                          Src_Max_Lines : constant Positive :=
                                            (if BR.h >= 120 then 4 elsif BR.h >= 84 then 3 elsif BR.h >= 62 then 2 else 1);
                                          Src_Used : Natural := 0;
                                          Rule_Y   : Natural;
                                          Val_Y    : Natural;
                                       begin
                                          Draw_Wrapped_Code
                                            (BC, BR.x + 2, BR.y + 2, Full_Src, Max_Ch, Src_Max_Lines, MUTED, Src_Used);
                                          Rule_Y := BR.y + 6 + Positive'Max (1, Src_Used) * 16;
                                          Val_Y  := Rule_Y + 5;
                                          if Rule_Y + 4 < BR.y + BR.h then
                                             Fill_Rect
                                               (BC, (BR.x, Rule_Y, BR.w, 1),
                                                (if Light_Mode then 16#CBD6E2# else 16#2D3A4C#));
                                          end if;
                                          if Val_Y + 14 <= BR.y + BR.h then
                                             if Ok and then Full_Val'Length <= 24 then
                                                Draw_Styled_Text_Transparent
                                                  (BC, BR.x + 2, Val_Y, Full_Val,
                                                   (if Is_Int then TYPE_COLOR else GOOD),
                                                   Emphasis_Face, Body_Size);
                                             else
                                                declare
                                                   Val_Lines : constant Positive :=
                                                     Positive'Max (1, (BR.y + BR.h - Val_Y) / 15);
                                                   Val_Used : Natural := 0;
                                                begin
                                                   Draw_Wrapped_Code
                                                     (BC, BR.x + 2, Val_Y, Full_Val, Max_Ch, Val_Lines,
                                                      (if Ok then STRING_COLOR else DANGER), Val_Used);
                                                end;
                                             end if;
                                          end if;
                                       end;
                                    end if;
                                 end;
                              end if;
                              --  Bottom-right 3D window resize grip hit (on top so corner drag always wins!).
                              if not Is_Empty (M.Resize_Grip) then
                                 Add_Hit (State, (Node_Resize_Hit,
                                          NG.To_Screen (M, M.Resize_Grip, G.Transcript), I, E.Cell_ID, 0, 0));
                              end if;

                              --  Right-edge clickable output port socket.
                              NG.Draw_Port (GC, G.Transcript, M.Out_Port_X, M.Out_Port_Y,
                                (if Selected or else Node_Hov then ACCENT else GOOD),
                                Previous_Hover.Kind = Cell_Ref_Hit and then Previous_Hover.Item = I);
                              if M.Out_Port_X >= Integer (G.Transcript.x) + 8
                                and then M.Out_Port_X + 8 <= Integer (G.Transcript.x + G.Transcript.w)
                                and then M.Out_Port_Y >= Integer (G.Transcript.y) + 8
                                and then M.Out_Port_Y + 8 <= Integer (G.Transcript.y + G.Transcript.h)
                              then
                                 Add_Hit (State, (Cell_Ref_Hit,
                                          (Natural (M.Out_Port_X - 8), Natural (M.Out_Port_Y - 8), 16, 16),
                                          I, E.Cell_ID, 0, 0));
                              end if;
                           end;
                        elsif Metrics (I).Out_Port_X + 5 > Integer (Active_Clip.x)
                          and then Metrics (I).Out_Port_X - 5 < Integer (Active_Clip.x + Active_Clip.w)
                          and then Metrics (I).Out_Port_Y + 5 > Integer (Active_Clip.y)
                          and then Metrics (I).Out_Port_Y - 5 < Integer (Active_Clip.y + Active_Clip.h)
                        then
                           --  Right-edge port socket still overlaps the repair clip even though body is outside.
                           NG.Draw_Port (GC, G.Transcript, Metrics (I).Out_Port_X, Metrics (I).Out_Port_Y,
                             (if Selected or else Node_Hov then ACCENT else GOOD),
                             Previous_Hover.Kind = Cell_Ref_Hit and then Previous_Hover.Item = I);
                        end if;
                     end;
                  end if;
               end;
            end if;
         end loop;
         end loop;
         end;
      end Draw_Graph;

      --  Live CCL.IPC Streams Patchbay: renders attached services & spawned
      --  processes with typed Inlet/Outlet sockets, glowing Bezier splice wires,
      --  wire-hover datatype inspection, and interactive drag-to-splice wiring.
      procedure Draw_Streams_Graph is
         GC : constant CuBit.UI.Canvas := With_Clip (C, G.Transcript);
         T  : constant CuBit.UI.Theme := Scrollbar_Theme;
         Light_Mode : constant Boolean := Current_Theme = CCL.Interfaces.Console.Daylight;
         Bg_Col     : constant Color := (if Light_Mode then 16#EBF0F6# else 16#0B1018#);
         Grid_Col   : constant Color := (if Light_Mode then 16#D4DEE9# else 16#182232#);
         Major_Col  : constant Color := (if Light_Mode then 16#BCCAD9# else 16#24334A#);

         function Mode_Color (M : CCL.IPC.Ring_Mode; Hot : Boolean := False) return Color is
         begin
            case M is
               when CCL.IPC.Realtime  => return (if Hot then 16#9EEAFF# else 16#48D6FF#);
               when CCL.IPC.Lossless  => return (if Hot then 16#86EFAC# else 16#3EE08A#);
               when CCL.IPC.Broadcast => return (if Hot then 16#D8B4FE# else 16#A78BFA#);
            end case;
         end Mode_Color;

         function Endpoint_Index_For_Slot
           (Slot : CCL.IPC.Client.Endpoint_Slot) return Natural
         is
         begin
            for I in 1 .. State.Stream_Topology.Endpoint_Count loop
               if State.Stream_Topology.Endpoints (I).Slot = Slot then
                  return I;
               end if;
            end loop;
            return 0;
         end Endpoint_Index_For_Slot;

         function Port_Index_For_Num
           (Ep_Idx : Positive; Port_Num : CCL.IPC.Port_Index) return Natural
         is
         begin
            for P in 1 .. State.Stream_Topology.Endpoints (Ep_Idx).Port_Count loop
               if State.Stream_Topology.Endpoints (Ep_Idx).Ports (P).Port_Num = Port_Num then
                  return P;
               end if;
            end loop;
            return 0;
         end Port_Index_For_Num;

         type Port_Coord_Grid is
           array (1 .. CCL.IPC.Client.MAX_ATTACHED_ENDPOINTS,
                  1 .. CCL_IPC_Bindings.MAX_TOPOLOGY_PORTS) of Integer;
         Port_SX : Port_Coord_Grid := [others => [others => 0]];
         Port_SY : Port_Coord_Grid := [others => [others => 0]];
         Node_Pos_Map : array (1 .. CCL.IPC.Client.MAX_ATTACHED_ENDPOINTS) of Natural := [others => 0];
      begin
         State.Graph_Bounds := G.Transcript;
         Sync_Stream_Topology (State);

         NG.Draw_Background (GC, G.Transcript, State.Streams_View, Bg_Col, Grid_Col, Major_Col);

         if State.Stream_Topology.Endpoint_Count = 0 then
            declare
               Empty_Txt : constant String :=
                 "No live stream endpoints attached yet. Type 'spawn osc vst-osc.app' below.";
               EX : constant Natural :=
                 G.Transcript.x + (if G.Transcript.w > UI_Text_Width (Empty_Txt)
                                   then (G.Transcript.w - UI_Text_Width (Empty_Txt)) / 2 else 16);
               EY : constant Natural := G.Transcript.y + G.Transcript.h / 2;
            begin
               Draw_UI_Text_Transparent (GC, EX, EY, Empty_Txt, MUTED);
            end;
            return;
         end if;

         --  Pass 1: Resolve world positions and screen-space socket centers for every port.
         --  Each port has its own full-width recessed lane (Inlets bay, 6px divider, Outlets bay)
         --  so port names and datatypes align on one clean line with zero overlap.
         declare
            Max_Bottom_World : Integer := Integer'First;
            Bus_Lane_Count   : Natural := 0;
         begin
            for I in 1 .. State.Stream_Topology.Endpoint_Count loop
               declare
                  EP      : CCL_IPC_Bindings.Endpoint_Snapshot renames State.Stream_Topology.Endpoints (I);
                  PIdx    : constant Natural := Find_Stream_Node_Pos (State, EP.Name (1 .. EP.Name_Len));
                  In_Cnt  : Natural := 0;
                  In_Row  : Natural := 0;
                  Out_Row : Natural := 0;
               begin
                  Node_Pos_Map (I) := PIdx;
                  if PIdx > 0 then
                     declare
                        N  : Stream_Node_Pos renames State.Stream_Nodes (PIdx);
                        SX : constant Integer := NG.World_To_Screen_X (State.Streams_View, G.Transcript, N.X);
                        EX : constant Integer := NG.World_To_Screen_X (State.Streams_View, G.Transcript, N.X + Integer (N.W));
                     begin
                        Max_Bottom_World := Integer'Max (Max_Bottom_World, N.Y + Integer (N.H));
                        for P in 1 .. EP.Port_Count loop
                           if EP.Ports (P).Direction = CuBit.Protocols.Stream_Connections.Inlet then
                              In_Cnt := In_Cnt + 1;
                           end if;
                        end loop;
                        for P in 1 .. EP.Port_Count loop
                           if EP.Ports (P).Direction = CuBit.Protocols.Stream_Connections.Inlet then
                              In_Row := In_Row + 1;
                              Port_SX (I, P) := SX;
                              Port_SY (I, P) :=
                                NG.World_To_Screen_Y
                                  (State.Streams_View, G.Transcript,
                                   N.Y + 36 + (In_Row - 1) * 30 + 13);
                           else
                              Out_Row := Out_Row + 1;
                              Port_SX (I, P) := EX;
                              Port_SY (I, P) :=
                                NG.World_To_Screen_Y
                                  (State.Streams_View, G.Transcript,
                                   N.Y + 36 + (if In_Cnt > 0 then In_Cnt * 30 + 6 else 0)
                                   + (Out_Row - 1) * 30 + 13);
                           end if;
                        end loop;
                     end;
                  end if;
               end;
            end loop;

            --  Pass 2: Draw glowing cubic Bezier patch cords (with graceful draped
            --  under-card arcs for skip-column cables so no cable hides behind a card).
            for E in 1 .. State.Stream_Topology.Edge_Count loop
               declare
                  Conn  : CCL_IPC_Bindings.Stream_Edge renames State.Stream_Topology.Edges (E);
                  Src_I : constant Natural := Endpoint_Index_For_Slot (Conn.From_Slot);
                  Dst_I : constant Natural := Endpoint_Index_For_Slot (Conn.To_Slot);
                  Src_P : constant Natural := (if Src_I > 0 then Port_Index_For_Num (Src_I, Conn.From_Port) else 0);
                  Dst_P : constant Natural := (if Dst_I > 0 then Port_Index_For_Num (Dst_I, Conn.To_Port) else 0);
               begin
                  if Src_I > 0 and then Dst_I > 0 and then Src_P > 0 and then Dst_P > 0
                    and then Node_Pos_Map (Src_I) > 0 and then Node_Pos_Map (Dst_I) > 0
                  then
                     declare
                        use Interfaces;
                        N_Src : Stream_Node_Pos renames State.Stream_Nodes (Node_Pos_Map (Src_I));
                        N_Dst : Stream_Node_Pos renames State.Stream_Nodes (Node_Pos_Map (Dst_I));
                        X1    : constant Integer := Port_SX (Src_I, Src_P);
                        Y1    : constant Integer := Port_SY (Src_I, Src_P);
                        X2    : constant Integer := Port_SX (Dst_I, Dst_P);
                        Y2    : constant Integer := Port_SY (Dst_I, Dst_P);
                        Hot   : constant Boolean :=
                          Previous_Hover.Kind = Stream_Wire_Hit and then Previous_Hover.Item = E;
                        WCol  : constant Color := Mode_Color (Conn.Mode, Hot);
                        Use_Dip : Boolean := N_Dst.X < N_Src.X + Integer (N_Src.W) + 8;
                        Dip_SY  : Integer := 0;
                        Mid_X   : Integer := (X1 + X2) / 2;
                        Mid_Y   : Integer := (Y1 + Y2) / 2;

                        procedure Sample_Arc_Hits
                          (AX, AY, BX, BY, C1X, C1Y, C2X, C2Y : Integer)
                        is
                           P0X : constant Integer_64 := Integer_64 (AX);
                           P0Y : constant Integer_64 := Integer_64 (AY);
                           P1X : constant Integer_64 := Integer_64 (C1X);
                           P1Y : constant Integer_64 := Integer_64 (C1Y);
                           P2X : constant Integer_64 := Integer_64 (C2X);
                           P2Y : constant Integer_64 := Integer_64 (C2Y);
                           P3X : constant Integer_64 := Integer_64 (BX);
                           P3Y : constant Integer_64 := Integer_64 (BY);
                        begin
                           for Step in 1 .. 9 loop
                              declare
                                 T1 : constant Integer_64 := Integer_64 (Step);
                                 U1 : constant Integer_64 := 10 - T1;
                                 PX : constant Integer :=
                                   Integer ((U1 * U1 * U1 * P0X + 3 * U1 * U1 * T1 * P1X +
                                             3 * U1 * T1 * T1 * P2X + T1 * T1 * T1 * P3X) / 1_000);
                                 PY : constant Integer :=
                                   Integer ((U1 * U1 * U1 * P0Y + 3 * U1 * U1 * T1 * P1Y +
                                             3 * U1 * T1 * T1 * P2Y + T1 * T1 * T1 * P3Y) / 1_000);
                                 HX : constant Integer := Integer'Max (Integer (G.Transcript.x), PX - 9);
                                 HY : constant Integer := Integer'Max (Integer (G.Transcript.y), PY - 9);
                              begin
                                 if HX < Integer (G.Transcript.x + G.Transcript.w)
                                   and then HY < Integer (G.Transcript.y + G.Transcript.h)
                                   and then PX + 9 > Integer (G.Transcript.x)
                                   and then PY + 9 > Integer (G.Transcript.y)
                                 then
                                    Add_Hit (State, (Stream_Wire_Hit, (Natural (HX), Natural (HY), 18, 18), E, 0, 0, 0));
                                 end if;
                              end;
                           end loop;
                        end Sample_Arc_Hits;
                     begin
                        if not Use_Dip then
                           for K in 1 .. State.Stream_Topology.Endpoint_Count loop
                              if K /= Src_I and then K /= Dst_I and then Node_Pos_Map (K) > 0 then
                                 declare
                                    NK : Stream_Node_Pos renames State.Stream_Nodes (Node_Pos_Map (K));
                                 begin
                                    if NK.X + Integer (NK.W) > N_Src.X + Integer (N_Src.W) + 4
                                      and then NK.X < N_Dst.X - 4
                                    then
                                       Use_Dip := True;
                                       exit;
                                    end if;
                                 end;
                              end if;
                           end loop;
                        end if;

                        if Use_Dip then
                           Bus_Lane_Count := Bus_Lane_Count + 1;
                           Dip_SY := NG.World_To_Screen_Y
                             (State.Streams_View, G.Transcript,
                              Max_Bottom_World + 24 + (Bus_Lane_Count - 1) * 18);
                           Mid_Y := Dip_SY;
                        end if;

                        NG.Draw_Bezier_Wire
                          (C          => GC,
                           Bounds     => G.Transcript,
                           X1         => X1,
                           Y1         => Y1,
                           X2         => X2,
                           Y2         => Y2,
                           Wire_Color => WCol,
                           Hot        => Hot,
                           Show_Ports => False,
                           Dip_Y      => Dip_SY);

                        if Dip_SY /= 0 then
                           declare
                              Apex_X : constant Integer := (X1 + X2) / 2;
                              Span_1 : constant Integer := Integer'Max (24, abs (Apex_X - X1) * 45 / 100);
                              Span_2 : constant Integer := Integer'Max (24, abs (X2 - Apex_X) * 45 / 100);
                              Dir    : constant Integer := (if X2 >= X1 then 1 else -1);
                           begin
                              Sample_Arc_Hits (X1, Y1, Apex_X, Dip_SY, X1 + 22, Y1, Apex_X - Dir * Span_1, Dip_SY);
                              Sample_Arc_Hits (Apex_X, Dip_SY, X2, Y2, Apex_X + Dir * Span_2, Dip_SY, X2 - 22, Y2);
                           end;
                        else
                           declare
                              DX : constant Integer :=
                                (if X2 >= X1 then Integer'Max (22, Integer'Min (160, (X2 - X1) * 48 / 100))
                                 else Integer'Max (48, Integer'Min (180, (X1 - X2) / 3 + 36)));
                           begin
                              Sample_Arc_Hits (X1, Y1, X2, Y2, X1 + DX, Y1, X2 - DX, Y2);
                           end;
                        end if;

                        --  Compact datatype pill along long unobstructed cables at high zoom.
                        if not Hot and then State.Streams_View.Zoom >= 85 and then Conn.Type_Len > 0 then
                           declare
                              Tag : constant String := Conn.Type_Name (1 .. Conn.Type_Len);
                              PW  : constant Natural := UI_Text_Width (Tag) + 12;
                              PH  : constant Natural := UI_Text_Height + 4;
                              PX  : constant Integer := Mid_X - Integer (PW) / 2;
                              PY  : constant Integer := Mid_Y - Integer (PH) - 6;
                           begin
                              if (Use_Dip or else X2 - X1 > Integer (PW) + 24)
                                and then PX >= Integer (G.Transcript.x)
                                and then PY >= Integer (G.Transcript.y)
                                and then PX + Integer (PW) <= Integer (G.Transcript.x + G.Transcript.w)
                                and then PY + Integer (PH) <= Integer (G.Transcript.y + G.Transcript.h)
                              then
                                 declare
                                    PR : constant Rect := (Natural (PX), Natural (PY), PW, PH);
                                 begin
                                    Fill_Rect (GC, PR, (if Light_Mode then 16#FFFFFF# else 16#0E1724#));
                                    Stroke_Rect (GC, PR, WCol, EDGE);
                                    Draw_UI_Text_Transparent (GC, PR.x + 6, PR.y + 2, Tag, WCol);
                                    Add_Hit (State, (Stream_Wire_Hit, PR, E, 0, 0, 0));
                                 end;
                              end if;
                           end;
                        end if;
                     end;
                  end if;
               end;
            end loop;
         end;

         --  Pass 3: Draw 3D beveled Studio Rack Endpoint Cards + full-width recessed
         --  port strips + metallic jack sockets + sunken footer bar.
         for I in 1 .. State.Stream_Topology.Endpoint_Count loop
            declare
               EP   : CCL_IPC_Bindings.Endpoint_Snapshot renames State.Stream_Topology.Endpoints (I);
               PIdx : constant Natural := Node_Pos_Map (I);
            begin
               if PIdx > 0 then
                  declare
                     N      : Stream_Node_Pos renames State.Stream_Nodes (PIdx);
                     Name_S : constant String := EP.Name (1 .. EP.Name_Len);
                     Prog_S : constant String := EP.Program (1 .. EP.Program_Len);
                     Badge  : constant String :=
                       (if EP.Pid > 0
                        then "PID " & Image (Natural (EP.Pid mod 16_777_216))
                        else "SVC");
                     Tone   : constant NG.Node_Tone :=
                       (if Name_S = "mixer" then NG.Tone_Live
                        elsif Name_S = "usb-audio" then NG.Tone_Input
                        elsif EP.Pid > 0 then NG.Tone_Stream
                        else NG.Tone_Neutral);
                     Icon   : constant NG.Node_Icon :=
                       (if EP.Pid > 0 then NG.Icon_Process else NG.Icon_Stream);
                     Hov    : constant Boolean :=
                       Previous_Hover.Kind = Stream_Node_Hit and then Previous_Hover.Item = PIdx;
                     M      : NG.Node_Metrics;
                  begin
                     NG.Draw_Node_Container
                       (C        => GC,
                        Bounds   => G.Transcript,
                        V        => State.Streams_View,
                        World_X  => N.X,
                        World_Y  => N.Y,
                        World_W  => N.W,
                        World_H  => N.H,
                        Tone     => Tone,
                        Icon     => Icon,
                        Badge    => Badge,
                        Title    => Name_S,
                        Type_Tag => Prog_S,
                        Colors   => T,
                        Selected => State.Drag_Stream_Node = PIdx,
                        Hovered  => Hov,
                        Metrics  => M);

                     if M.Visible then
                        declare
                           Hdr_Scr : constant Rect := NG.To_Screen (M, M.Header, G.Transcript);
                           In_Cnt  : Natural := 0;
                           Out_Cnt : Natural := 0;
                           In_Row  : Natural := 0;
                           Out_Row : Natural := 0;
                        begin
                           for P in 1 .. EP.Port_Count loop
                              if EP.Ports (P).Direction = CuBit.Protocols.Stream_Connections.Inlet then
                                 In_Cnt := In_Cnt + 1;
                              else
                                 Out_Cnt := Out_Cnt + 1;
                              end if;
                           end loop;
                           if not Is_Empty (Hdr_Scr) then
                              Add_Hit (State, (Stream_Node_Hit, Hdr_Scr, PIdx, I, 0, 0));
                           end if;

                           --  Subtle horizontal divider between Inlet bay and Outlet bay
                           if In_Cnt > 0 and then Out_Cnt > 0 and then M.Body_Area.w > 12 then
                              declare
                                 Div_Y : constant Natural := M.Body_Area.y + 5 + In_Cnt * 30 + 1;
                              begin
                                 Fill_Rect
                                   (M.Node_Canvas,
                                    (M.Body_Area.x + 6, Div_Y, M.Body_Area.w - 12, 1),
                                    (if Light_Mode then 16#CBD6E2# else 16#263447#));
                              end;
                           end if;

                           --  Draw full-width recessed channel strips for each port + metallic jacks.
                           for P in 1 .. EP.Port_Count loop
                              declare
                                 Pt      : CCL_IPC_Bindings.Port_Snapshot renames EP.Ports (P);
                                 Pt_Name : constant String := Pt.Name (1 .. Pt.Name_Len);
                                 Ty_Name : constant String := Pt.Type_Name (1 .. Pt.Type_Len);
                                 PX      : constant Integer := Port_SX (I, P);
                                 PY      : constant Integer := Port_SY (I, P);
                                 Is_In   : constant Boolean :=
                                   Pt.Direction = CuBit.Protocols.Stream_Connections.Inlet;
                                 Compat  : constant Boolean :=
                                   State.Wire_Dragging and then Is_In
                                   and then CCL_IPC_Bindings.Ports_Compatible
                                              (State.Wire_From_Slot, State.Wire_From_Port,
                                               EP.Slot, Pt.Port_Num);
                                 Sock_Hot : constant Boolean :=
                                   Compat
                                   or else (Is_In and then Previous_Hover.Kind = Stream_Inlet_Hit
                                            and then Previous_Hover.Item = Natural (EP.Slot)
                                            and then Previous_Hover.Column = Natural (Pt.Port_Num))
                                   or else ((not Is_In) and then Previous_Hover.Kind = Stream_Outlet_Hit
                                            and then Previous_Hover.Item = Natural (EP.Slot)
                                            and then Previous_Hover.Column = Natural (Pt.Port_Num))
                                   or else (State.Wire_Dragging and then not Is_In
                                            and then State.Wire_From_Slot = EP.Slot
                                            and then State.Wire_From_Port = Pt.Port_Num);
                                 Sock_Col : constant Color :=
                                   (if State.Wire_Dragging and then Is_In then
                                      (if Compat then 16#3EE08A# else 16#7A3B44#)
                                    else Mode_Color (Pt.Mode, Sock_Hot));
                                 Row_Y   : Natural;
                                 Strip_R : Rect;
                                 Strip_Top : constant Color :=
                                   (if Compat then 16#122E24#
                                    elsif Sock_Hot then (if Light_Mode then 16#E3EEF9# else 16#1A2738#)
                                    elsif Light_Mode then 16#ECF2F8# else 16#101722#);
                                 Strip_Bot : constant Color :=
                                   (if Compat then 16#183D2F#
                                    elsif Sock_Hot then (if Light_Mode then 16#EEF5FC# else 16#1F2F44#)
                                    elsif Light_Mode then 16#F6F9FC# else 16#141D2A#);
                                 Bev_Dark  : constant Color := (if Light_Mode then 16#B8C6D6# else 16#090D14#);
                                 Bev_Hi    : constant Color := (if Light_Mode then 16#FFFFFF# else 16#263448#);
                                 Ty_Col    : constant Color :=
                                   (if Compat then 16#86EFAC#
                                    elsif Light_Mode then 16#4B5F74#
                                    else Mode_Color (Pt.Mode, False));
                                 Text_Y    : Natural;
                                 Ty_Y      : Natural;
                              begin
                                 if Is_In then
                                    In_Row := In_Row + 1;
                                    Row_Y := M.Body_Area.y + 5 + (In_Row - 1) * 30;
                                 else
                                    Out_Row := Out_Row + 1;
                                    Row_Y := M.Body_Area.y + 5
                                      + (if In_Cnt > 0 then In_Cnt * 30 + 6 else 0)
                                      + (Out_Row - 1) * 30;
                                 end if;

                                 Strip_R := (M.Body_Area.x + 4, Row_Y,
                                             (if M.Body_Area.w > 8 then M.Body_Area.w - 8 else M.Body_Area.w),
                                             26);
                                 Fill_Vertical_Gradient (M.Node_Canvas, Strip_R, Strip_Top, Strip_Bot);
                                 Stroke_Rect (M.Node_Canvas, Strip_R, Bev_Dark, Bev_Hi);

                                 --  3px glowing LED accent bar on socket side of the recessed strip
                                 if Is_In then
                                    Fill_Rect (M.Node_Canvas, (Strip_R.x + 1, Strip_R.y + 2, 3, Strip_R.h - 4), Sock_Col);
                                 elsif Strip_R.w > 4 then
                                    Fill_Rect (M.Node_Canvas, (Strip_R.x + Strip_R.w - 4, Strip_R.y + 2, 3, Strip_R.h - 4), Sock_Col);
                                 end if;

                                 Text_Y := Strip_R.y + 6;
                                 Ty_Y   := Strip_R.y + 7;

                                 if Is_In then
                                    Draw_Styled_Text_Transparent
                                      (M.Node_Canvas, Strip_R.x + 9, Text_Y,
                                       Pt_Name, (if Compat then 16#86EFAC# else INK),
                                       Emphasis_Face, Body_Size);
                                    if Ty_Name'Length > 0 then
                                       declare
                                          NW    : constant Natural := Emphasis_Text_Width (Pt_Name);
                                          Max_W : constant Natural :=
                                            (if Strip_R.w > NW + 24 then Strip_R.w - NW - 24 else 24);
                                          Fit_T : constant String := Fit_UI_Text (Ty_Name, Max_W);
                                          TW    : constant Natural :=
                                            Styled_Text_Width (Fit_T, Interface_Face, Superscript_Size);
                                          TX    : constant Natural :=
                                            (if Strip_R.x + Strip_R.w > TW + 8
                                             then Strip_R.x + Strip_R.w - TW - 8
                                             else Strip_R.x + NW + 14);
                                       begin
                                          Draw_Styled_Text_Transparent
                                            (M.Node_Canvas, TX, Ty_Y, Fit_T, Ty_Col,
                                             Interface_Face, Superscript_Size);
                                       end;
                                    end if;
                                 else
                                    declare
                                       NW : constant Natural := Emphasis_Text_Width (Pt_Name);
                                       RX : constant Natural :=
                                         (if Strip_R.x + Strip_R.w > NW + 10
                                          then Strip_R.x + Strip_R.w - NW - 10
                                          else Strip_R.x + 8);
                                    begin
                                       Draw_Styled_Text_Transparent
                                         (M.Node_Canvas, RX, Text_Y, Pt_Name, INK,
                                          Emphasis_Face, Body_Size);
                                       if Ty_Name'Length > 0 then
                                          declare
                                             Max_W : constant Natural :=
                                               (if Strip_R.w > NW + 24 then Strip_R.w - NW - 24 else 24);
                                             Fit_T : constant String := Fit_UI_Text (Ty_Name, Max_W);
                                          begin
                                             Draw_Styled_Text_Transparent
                                               (M.Node_Canvas, Strip_R.x + 8, Ty_Y, Fit_T, Ty_Col,
                                                Interface_Face, Superscript_Size);
                                          end;
                                       end if;
                                    end;
                                 end if;

                                 NG.Draw_Port (GC, G.Transcript, PX, PY, Sock_Col, Hot => Sock_Hot);
                                 if PX + 12 > Integer (G.Transcript.x)
                                   and then PY + 12 > Integer (G.Transcript.y)
                                   and then PX - 12 < Integer (G.Transcript.x + G.Transcript.w)
                                   and then PY - 12 < Integer (G.Transcript.y + G.Transcript.h)
                                 then
                                    declare
                                       SX0 : constant Natural :=
                                         Natural (Integer'Max (Integer (G.Transcript.x), PX - 12));
                                       SY0 : constant Natural :=
                                         Natural (Integer'Max (Integer (G.Transcript.y), PY - 12));
                                    begin
                                       Add_Hit
                                         (State,
                                          ((if Is_In then Stream_Inlet_Hit else Stream_Outlet_Hit),
                                           (SX0, SY0, 24, 24),
                                           Natural (EP.Slot), I, P, Natural (Pt.Port_Num)));
                                    end;
                                 end if;
                              end;
                           end loop;

                           --  Clean recessed footer bar inside card body (ops + port summary),
                           --  flush-aligned with the port channel strips above it.
                           if M.Body_Area.h > 24 and then M.Body_Area.w > 24 then
                              declare
                                 FY : constant Natural := M.Body_Area.y + M.Body_Area.h - 20;
                                 FR : constant Rect := (4, FY, N.W - 6, 22);
                                 Foot_Ink : constant Color :=
                                   (if Light_Mode then 16#526478# else 16#869EB8#);
                                 Port_Sum : constant String :=
                                   (if In_Cnt > 0 and then Out_Cnt > 0 then
                                      Image (In_Cnt) & " in / " & Image (Out_Cnt) & " out"
                                    elsif In_Cnt > 0 then Image (In_Cnt) & " in"
                                    else Image (Out_Cnt) & " out");
                                 SW : constant Natural :=
                                   Styled_Text_Width (Port_Sum, Interface_Face, Superscript_Size);
                                 SX_Right : constant Natural :=
                                   (if FR.x + FR.w > SW + 10 then FR.x + FR.w - SW - 10 else FR.x + 60);
                              begin
                                 Fill_Rect (M.Node_Canvas, FR, (if Light_Mode then 16#E4ECF5# else 16#0F1620#));
                                 Fill_Rect (M.Node_Canvas, (FR.x, FR.y, FR.w, 1),
                                            (if Light_Mode then 16#C4D0DE# else 16#27364A#));
                                 Draw_Styled_Text_Transparent
                                   (M.Node_Canvas, FR.x + 8, FR.y + 5,
                                    Image (EP.Op_Count) & " ops", Foot_Ink,
                                    Interface_Face, Superscript_Size);
                                 Draw_Styled_Text_Transparent
                                   (M.Node_Canvas, SX_Right, FR.y + 5,
                                    Port_Sum, Foot_Ink,
                                    Interface_Face, Superscript_Size);
                              end;
                           end if;
                        end;
                     end if;
                  end;
               end if;
            end;
         end loop;

         --  Pass 4: Live dragging Bezier wire from active Outlet socket to cursor.
         if State.Wire_Dragging then
            declare
               Drop_H   : constant Hit_Count := Hit_At (State, State.Pointer_X, State.Pointer_Y);
               Cable_Col : Color := 16#48D6FF#;
            begin
               if Drop_H > 0 and then State.Hits (Drop_H).Kind = Stream_Inlet_Hit then
                  if CCL_IPC_Bindings.Ports_Compatible
                       (State.Wire_From_Slot, State.Wire_From_Port,
                        CCL.IPC.Client.Endpoint_Slot (State.Hits (Drop_H).Item),
                        CCL.IPC.Port_Index (State.Hits (Drop_H).Column))
                  then
                     Cable_Col := 16#3EE08A#;
                  else
                     Cable_Col := 16#F06464#;
                  end if;
               end if;
               NG.Draw_Bezier_Wire
                 (GC, G.Transcript,
                  State.Wire_From_X, State.Wire_From_Y,
                  Integer (State.Pointer_X), Integer (State.Pointer_Y),
                  Cable_Col, Hot => True, Show_Ports => True);
            end;
         end if;
      end Draw_Streams_Graph;

      procedure Draw_Dock is
         Marks : HL.Mark_Map (1 .. Text'Length);
         Cursor : constant Positive := Edit.Cursor (State.Input);
         Selection_First : constant Positive := Edit.Selection_First (State.Input);
         Selection_Last : constant Positive := Edit.Selection_Last (State.Input);
         Rows : constant Positive := Row_Count (Text, G.Columns);
         Cursor_Row, Cursor_Column : Natural;
         First_Row : Natural := 0;
         Visible_Rows : constant Positive := Positive'Max (1, G.Input.h / LH);
         State_Of_Form : constant HL.Form_State := HL.Balance (Text);
         Partner : Natural := 0;

         function Cell (Position : Positive) return Rect is
            R, Col : Natural;
         begin
            Locate (Text, G.Columns, Position, R, Col);
            if R < First_Row or else R >= First_Row + Visible_Rows then return (others => 0); end if;
            return (G.Input.x + Col * CW, G.Input.y + (R - First_Row) * LH, CW, LH);
         end Cell;
         Light_D : constant Boolean := Current_Theme = CCL.Interfaces.Console.Daylight;
         Well_H  : constant Natural :=
           (if G.Status.y > G.Dock.y + 8 then G.Status.y - G.Dock.y - 8 else 0);
         Well_R  : constant Rect :=
           (Bounds.x + MARGIN, G.Dock.y + 4,
            (if Bounds.w > 2 * MARGIN then Bounds.w - 2 * MARGIN else Bounds.w), Well_H);
         Well_Bg : constant Color := (if Light_D then 16#FFFFFF# else 16#0D1219#);
         Well_Rim : constant Color :=
           (if State_Of_Form = HL.Malformed then DANGER
            elsif Text'Length > 0 then Mix_Color (ACCENT, EDGE, 55)
            else EDGE);
         Well_Top : constant Color := (if Light_D then 16#E8EEF5# else 16#080B10#);
      begin
         Fill_Rect (C, G.Dock, DOCK);
         Fill_Rect (C, (G.Dock.x, G.Dock.y, G.Dock.w, 1), EDGE);
         Fill_Rect (C, (G.Dock.x, G.Dock.y + 1, G.Dock.w, 1),
                    (if Light_D then 16#FFFFFF# else Mix_Color (16#FFFFFF#, DOCK, 8)));
         if Well_R.w >= 16 and then Well_R.h >= 12 then
            Draw_Rounded_Surface
              (C, Well_R, Radius => 3,
               Fill_Top => Well_Bg, Fill_Bottom => Well_Bg,
               Border_Col => Well_Rim, Top_Hi => Well_Top);
         end if;
         HL.Classify (Text, Marks);
         Locate (Text, G.Columns, Cursor, Cursor_Row, Cursor_Column);
         if Cursor_Row >= Visible_Rows then First_Row := Cursor_Row - Visible_Rows + 1; end if;
         --  The prompt: accent while the entry is complete, muted while open.
         Draw_Code_Text (C, Bounds.x + MARGIN + CW / 2 + 4, G.Input.y, ">",
           (if State_Of_Form = HL.Open_Forms then MUTED
            elsif State_Of_Form = HL.Malformed then DANGER else ACCENT), Well_Bg);
         for R in 1 .. Natural'Min (Rows, Visible_Rows) - 1 loop
            Draw_Code_Text (C, Bounds.x + MARGIN + CW / 2 + 4, G.Input.y + R * LH, ".", FAINT, Well_Bg);
         end loop;
         --  The partner of a parenthesis at or just before the caret.
         for Probe in reverse Natural'Max (1, Cursor - 1) .. Natural'Min (Cursor, Text'Length) loop
            if Marks (Probe).Class = HL.Delimiter then
               declare
                  Depth : constant HL.Nesting_Depth := Marks (Probe).Depth;
                  Opening : constant Boolean := Text (Text'First + Probe - 1) = '(';
                  Scan : Natural := Probe;
               begin
                  loop
                     Scan := (if Opening then Scan + 1 else Scan - 1);
                     exit when Scan = 0 or else Scan > Text'Length;
                     if Marks (Scan).Class = HL.Delimiter and then Marks (Scan).Depth = Depth and then
                       Text (Text'First + Scan - 1) /= Text (Text'First + Probe - 1)
                     then
                        Partner := Scan;
                        exit;
                     end if;
                  end loop;
                  if Partner > 0 then
                     Stroke_Rect (C, Cell (Probe), FAINT, FAINT);
                     Stroke_Rect (C, Cell (Partner), FAINT, FAINT);
                  end if;
               end;
               exit;
            end if;
         end loop;
         --  Text, selection and caret.
         declare
            IC : constant CuBit.UI.Canvas := With_Clip (C, G.Input);
         begin
            declare
               R, Col : Natural := 0;
            begin
               for I in 1 .. Text'Length loop
                  declare
                     Selected : constant Boolean := I >= Selection_First and then I < Selection_Last;
                     Ch : constant Character := Text (Text'First + I - 1);
                  begin
                     if Ch = ASCII.LF then
                        R := R + 1; Col := 0;
                     else
                        if Col = G.Columns then R := R + 1; Col := 0; end if;
                        if R >= First_Row and then R < First_Row + Visible_Rows then
                           Draw_Code_Text (IC, G.Input.x + Col * CW, G.Input.y + (R - First_Row) * LH + 1,
                             [1 => Ch], Mark_Color (Marks (I)), (if Selected then SELECTION else Well_Bg));
                        end if;
                        Col := Col + 1;
                     end if;
                  end;
               end loop;
            end;
            if State.Secret_Entry then
               --  Stars only: the passphrase itself is never drawn.
               Fill_Rect (IC, G.Input, Well_Bg);
               Draw_Code_Text (IC, G.Input.x, G.Input.y + 1,
                 (if State.Secret_For = Store_Secret
                  then "value for secret """ & CCL_Secrets.Requested_Name & """: "
                  else "passphrase for """ & CCL_Wifi.Requested_SSID & """: ")
                 & [1 .. State.Secret_Length => '*'], ACCENT, Well_Bg);
            elsif Text'Length = 0 then
               Draw_Code_Text (IC, G.Input.x, G.Input.y + 1, "an expression, or :env", FAINT, Well_Bg);
            end if;
            --  Ghost text: the rest of the selected completion.
            if State.Popup_Open and then State.Selected <= State.Candidate_Total then
               declare
                  S : CCL.Catalog.Completion.Suggestion renames State.Candidates (State.Selected).Suggestion;
                  Caret : constant Rect := Cell (Cursor);
               begin
                  if S.Length > State.Prefix_Length and then not Is_Empty (Caret) and then
                    (Cursor > Text'Length or else Text (Text'First + Cursor - 1) = ASCII.LF)
                  then
                     Draw_Code_Text (IC, Caret.x, Caret.y + 1,
                       S.Name (State.Prefix_Length + 1 .. S.Length), FAINT, Well_Bg);
                  end if;
               end;
            end if;
            declare
               Caret : constant Rect := Cell (Cursor);
            begin
               if not Is_Empty (Caret) then
                  Fill_Rect (IC, (Caret.x, Caret.y + 1, 2, LH - 2), ACCENT);
               end if;
            end;
         end;
         Add_Hit (State, (Input_Hit, (G.Input.x, G.Input.y, G.Input.w, G.Input.h), 0, 0, 0, 0));
         --  Status: what Enter will do, or the call being written.
         declare
            Y : constant Natural := G.Status.y + (G.Status.h - UI_Text_Height) / 2;
            Depth : constant Natural := HL.Open_Depth (Text);
            Hint : constant String :=
              (if State.Notice_Length > 0 then State.Notice (1 .. State.Notice_Length)
               elsif State.Popup_Open and then State.Selected <= State.Candidate_Total then
                 "Enter or Tab accepts " &
                 State.Candidates (State.Selected).Suggestion.Name
                   (1 .. State.Candidates (State.Selected).Suggestion.Length) &
                 "  |  Up/Down choose  |  Esc closes"
               elsif State.Signature_Visible
               then CCL.Completions.Describe (State.Signature, State.Signature_Origin)
               else (case State_Of_Form is
                       when HL.Empty => "Enter runs  |  Shift+Enter new line  |  Tab completes  |  Up recalls",
                       when HL.Complete => "Enter runs",
                       when HL.Open_Forms => Image (Depth) & " open form" &
                         (if Depth = 1 then "" else "s") & "  |  Enter continues  |  Ctrl+Enter runs anyway",
                       when HL.Malformed => "unbalanced  |  Enter shows the diagnostic"));
            Position : constant String :=
              "Ln " & Image (Cursor_Row + 1) & ", Col " & Image (Cursor_Column + 1) &
              "  |  " & Image (Text'Length) & "/" & Image (Edit.MAX_TEXT_LENGTH);
         begin
            Fill_Rect (C, (G.Status.x, G.Status.y, G.Status.w, 1), EDGE);
            Draw_UI_Text_Transparent (C, G.Status.x, Y + 1, Hint,
              (if State.Signature_Visible then HOST_COLOR
               elsif State_Of_Form = HL.Malformed then DANGER else MUTED));
            if G.Status.w > UI_Text_Width (Hint) + UI_Text_Width (Position) + 24 then
              Draw_UI_Text_Transparent
                (C, G.Status.x + G.Status.w - UI_Text_Width (Position), Y + 1, Position, FAINT);
            end if;
         end;
      end Draw_Dock;

      procedure Draw_Popup is
         Caret_Row, Caret_Column : Natural;
         Rows : constant Natural := State.Candidate_Total + (if State.Matches_Beyond then 1 else 0);
         Detail : constant Boolean :=
           State.Selected <= State.Candidate_Total and then
           State.Candidates (State.Selected).Origin = Host_Candidate;
         H : constant Natural := Rows * LH + (if Detail then LH + 6 else 0) + 8;
         W : constant Natural := POPUP_COLUMNS * CW;
         X, Y : Natural;
      begin
         if not State.Popup_Open or else State.Candidate_Total = 0 then return; end if;
         Locate (Text, G.Columns, Edit.Cursor (State.Input), Caret_Row, Caret_Column);
         X := Natural'Min (G.Input.x + Natural'Max (0, Caret_Column - Integer (State.Prefix_Length)) * CW,
                           (if Bounds.x + Bounds.w > W + MARGIN then Bounds.x + Bounds.w - W - MARGIN else Bounds.x));
         Y := (if G.Dock.y > H + Bounds.y + 4 then G.Dock.y - H - 4 else Bounds.y);
         State.Last_Popup :=
           ((if X > 6 then X - 6 else 0), (if Y > 4 then Y - 4 else 0), W + 14, H + 16);
         Draw_Soft_Shadow (C, (X, Y, W, H), Elevated => True);
         Draw_Rounded_Surface
           (C, (X, Y, W, H), Radius => 3,
            Fill_Top => POPUP, Fill_Bottom => POPUP, Border_Col => EDGE,
            Top_Hi => (if Current_Theme = CCL.Interfaces.Console.Daylight then 16#FFFFFF#
                       else Mix_Color (16#FFFFFF#, POPUP, 14)));
         for I in 1 .. State.Candidate_Total loop
            declare
               Item : Candidate renames State.Candidates (I);
               Row_Y : constant Natural := Y + 4 + (I - 1) * LH;
               Fill : constant Color := (if I = State.Selected then POPUP_SELECTED else POPUP);
               Name : constant String := Item.Suggestion.Name (1 .. Item.Suggestion.Length);
               Tag : constant String :=
                 (case Item.Origin is
                     when Host_Candidate => "service",
                     when Builtin_Candidate => "built-in",
                     when Form_Candidate => "form");
            begin
               Fill_Rect (C, (X + 2, Row_Y, W - 4, LH), Fill);
               Draw_Code_Text (C, X + CW, Row_Y + 1, Name (Name'First .. Name'First + State.Prefix_Length - 1),
                 ACCENT, Fill);
               Draw_Code_Text (C, X + CW + State.Prefix_Length * CW, Row_Y + 1,
                 Name (Name'First + State.Prefix_Length .. Name'Last),
                 (case Item.Origin is
                     when Host_Candidate => HOST_COLOR,
                     when Builtin_Candidate => OPERATOR_COLOR,
                     when Form_Candidate => FORM_COLOR), Fill);
               Draw_UI_Text_Transparent (C, X + W - CW - UI_Text_Width (Tag), Row_Y + 2, Tag, MUTED);
               Add_Hit (State, (Completion_Hit, (X + 2, Row_Y, W - 4, LH), I, 0, 0, 0));
            end;
         end loop;
         if State.Matches_Beyond then
            Draw_UI_Text_Transparent (C, X + CW, Y + 4 + State.Candidate_Total * LH + 2,
              "more - keep typing to narrow", MUTED);
         end if;
         if Detail then
            Fill_Rect (C, (X + 2, Y + H - LH - 6, W - 4, 1), EDGE);
            Draw_Code_Text (C, X + CW, Y + H - LH - 2,
              CCL.Completions.Describe
                (State.Candidates (State.Selected).Suggestion,
                 (case State.Candidates (State.Selected).Origin is
                     when Host_Candidate => CCL.Completions.Host_Operation,
                     when Builtin_Candidate => CCL.Completions.Builtin,
                     when Form_Candidate => CCL.Completions.Form)), INK, POPUP);
         end if;
      end Draw_Popup;

      procedure Draw_Tooltip is
         H : Hit;
         Entry_Value : CCL.Sessions.Submission;
         Found : Boolean;
         Operation : CCL.Catalog.Resolved_Operation;
      begin
         if State.Hovered not in 1 .. State.Hit_Total or else not State.Pointer_Known then return; end if;
         H := State.Hits (State.Hovered);
         CCL.Sessions.Recall (State.Session, Natural'Max (1, Natural'Min (H.Item, CCL.Sessions.Maximum_History)),
           Entry_Value, Found);
         declare
            Name : constant String :=
              (if H.Kind = Name_Hit and then Found and then
                  H.Last <= Displayed (State, H.Item, Entry_Value)'Length
               then Displayed (State, H.Item, Entry_Value) (H.First .. H.Last) else "");
            function Described return String is
               S : CCL.Catalog.Completion.Suggestion;
               Known : Boolean;
            begin
               CCL.Sessions.Describe (State.Session, Name, Operation, Known);
               if not Known and then CCL.Hints.Hint (Name)'Length > 0 then
                  return CCL.Hints.Hint (Name);
               elsif not Known or else Name'Length > S.Name'Length then
                  return Name & ": not in this session's catalog";
               end if;
               S.Name (1 .. Name'Length) := Name;
               S.Length := Name'Length;
               S.Contract := Operation;
               return Signature_Image (S);
            end Described;
            function Cell_Tip return String is
               Shape : CCL.Types.Shapes.Row_Shape renames Entry_Value.Outcome.Literal_Shape;
               Maximum_Value : constant := 72;
            begin
               if not Found or else H.Column not in 1 .. Shape.Count or else
                 H.Last > CCL.Held_Texts.Length (Entry_Value.Outcome.Literal)
               then
                  return "";
               end if;
               declare
                  Value : constant String := CCL.Held_Texts.Slice (Entry_Value.Outcome.Literal, H.First, H.Last);
               begin
                  return CCL.Types.Image (Shape.Fields (H.Column).Identifier) & " : " &
                    CCL.Types.Image (Shape.Fields (H.Column).Type_Name) & " = " &
                    (if Value'Length > Maximum_Value
                     then Value (Value'First .. Value'First + Maximum_Value - 1) & "~" else Value) &
                    "  |  click to insert";
               end;
            end Cell_Tip;
            function Stream_Mode_Name (M : CCL.IPC.Ring_Mode) return String is
              (case M is
                  when CCL.IPC.Realtime  => "Realtime",
                  when CCL.IPC.Lossless  => "Lossless",
                  when CCL.IPC.Broadcast => "Broadcast");
            function Stream_Wire_Tip return String is
            begin
               if H.Item not in 1 .. State.Stream_Topology.Edge_Count then
                  return "";
               end if;
               declare
                  E : CCL_IPC_Bindings.Stream_Edge renames State.Stream_Topology.Edges (H.Item);
               begin
                  return E.From_Name (1 .. E.From_Name_Len) & "." &
                    E.From_Port_Name (1 .. E.From_Port_Len) & " -> " &
                    E.To_Name (1 .. E.To_Name_Len) & "." &
                    E.To_Port_Name (1 .. E.To_Port_Len) &
                    "  |  Stream<" & E.Type_Name (1 .. E.Type_Len) & "> (" &
                    Stream_Mode_Name (E.Mode) & ", " & Image (Natural (E.Pages)) &
                    "p)  |  click to disconnect";
               end;
            end Stream_Wire_Tip;
            function Stream_Port_Tip (Is_Inlet : Boolean) return String is
            begin
               if H.First not in 1 .. State.Stream_Topology.Endpoint_Count then
                  return "";
               end if;
               declare
                  EP : CCL_IPC_Bindings.Endpoint_Snapshot renames State.Stream_Topology.Endpoints (H.First);
               begin
                  if H.Last not in 1 .. EP.Port_Count then
                     return "";
                  end if;
                  declare
                     Pt : CCL_IPC_Bindings.Port_Snapshot renames EP.Ports (H.Last);
                     Mult : constant String :=
                       (if Is_Inlet then
                          (if Pt.Producers = CCL.IPC.Multiple_Producers then "Multiple_Producers"
                           else "Single_Producer")
                        else
                          (if Pt.Consumers = CCL.IPC.Multiple_Consumers then "Multiple_Consumers"
                           else "Single_Consumer"));
                  begin
                     return EP.Name (1 .. EP.Name_Len) & "." & Pt.Name (1 .. Pt.Name_Len) &
                       "  |  " & (if Is_Inlet then "Inlet " else "Outlet ") &
                       "Stream<" & Pt.Type_Name (1 .. Pt.Type_Len) & "> (" &
                       Stream_Mode_Name (Pt.Mode) & ", " & Mult & ")" &
                       (if Is_Inlet then "  |  drop outlet wire here"
                        else "  |  drag to an inlet to splice");
                  end;
               end;
            end Stream_Port_Tip;
            function Stream_Node_Tip return String is
            begin
               if H.First not in 1 .. State.Stream_Topology.Endpoint_Count then
                  return "Drag header to reposition node";
               end if;
               declare
                  EP : CCL_IPC_Bindings.Endpoint_Snapshot renames State.Stream_Topology.Endpoints (H.First);
               begin
                  return EP.Name (1 .. EP.Name_Len) & " (" & EP.Program (1 .. EP.Program_Len) & ")" &
                    "  |  " & Image (EP.Op_Count) & " ops, " & Image (EP.Port_Count) &
                    " ports  |  drag header to reposition";
               end;
            end Stream_Node_Tip;
            Tip : constant String :=
              (case H.Kind is
                  when Cell_Hit =>
                    (if H.Column = 0 then "Click to insert this image"
                     else Cell_Tip & "  |  Ctrl+click: rows with this value"),
                  when Header_Hit => "Click to sort the rows by this field",
                  when Cell_Ref_Hit => "Click to insert %" & Image (H.First) & " at cursor",
                  when Dep_Chip_Hit => "Depends on %" & Image (H.First) & "  |  click to insert %" & Image (H.First),
                  when Mode_Toggle_Hit =>
                    (if H.Item = 0 then "Linear Console view"
                     else "2D Node-Graph view over this live cell DAG"),
                  when Streams_Toggle_Hit =>
                    "Live Streams Patchbay (inspect & wire typed Inlet/Outlet streams)",
                  when Stream_Wire_Hit => Stream_Wire_Tip,
                  when Stream_Inlet_Hit => Stream_Port_Tip (Is_Inlet => True),
                  when Stream_Outlet_Hit => Stream_Port_Tip (Is_Inlet => False),
                  when Stream_Node_Hit => Stream_Node_Tip,
                  when Run_Cell_Hit =>
                    (if H.Item in 1 .. CCL.Sessions.Length (State.Session) and then State.Meta (H.Item).Stale
                     then "Upstream input changed; click to re-run effectful cell %" & Image (H.First)
                     else "Click to re-run effectful cell %" & Image (H.First)),
                  when Freeze_Cell_Hit =>
                    "Snapshot %" & Image (H.First) & "'s current value into a new immutable cell (:freeze %" & Image (H.First) & ")",
                  when Graph_Node_Hit => "Drag header to move node  |  scroll wheel to zoom canvas",
                  when Graph_Zoom_In_Hit => "Zoom in (+10%)",
                  when Graph_Zoom_Out_Hit => "Zoom out (-10%)",
                  when Graph_Zoom_Reset_Hit => "Reset zoom to 100%",
                  when Graph_Tidy_Hit => "Reorganize nodes into clean left-to-right DAG layout (:tidy)",
                  when Graph_Fit_Hit => "Fit entire node graph inside viewport (:fit)",
                  when Graph_Add_Input_Hit => "Add a live editable Input node (:input)",
                  when Node_Edit_Hit | Node_Input_Field_Hit => "Click to edit value/expression inline and update graph live",
                  when Node_Step_Dec_Hit => "Decrement integer input (-1) and propagate live",
                  when Node_Step_Inc_Hit => "Increment integer input (+1) and propagate live",
                  when Node_Filter_Hit => "Filter rows live inside this node",
                  when Node_Table_Toggle_Hit => "Expand or collapse rich table grid view",
                  when Node_Table_Header_Hit => "Click to sort this column ascending/descending",
                  when Col_Resize_Hit => "Drag to resize column width",
                  when Node_Resize_Hit => "Drag corner to resize node window",
                  when Node_Expand_Hit => "Expand or restore node size to inspect full contents",
                  when Node_Delete_Hit => "Delete %" & Image (H.First) & " (orphans dependents safely — click Undo or :undo to restore)",
                  when Graph_Undo_Hit =>
                    (if CCL.Sessions.Can_Undo (State.Session)
                     then "Undo last delete or inline edit (:undo / Ctrl+Z)"
                     else "Nothing to undo"),
                  when Live_Hit => "Live reactive cell; click to freeze/resume",
                  when Name_Hit => Described,
                  when Badge_Hit => "Result type " & CCL.Sessions.Result_Type_Image (Entry_Value.Outcome) &
                                    "  |  click to edit the entry",
                  when Source_Hit => "Click to edit this entry again",
                  when Result_Hit => "Click to insert this value at the caret",
                  when Example_Hit => "Click to put this in the input",
                  when others => "");
            Tip_W  : constant Natural := UI_Text_Width (Tip) + 2 * TOOLTIP_PADDING + 8;
            Height : constant Natural := UI_Text_Height + 2 * TOOLTIP_PADDING;
            X      : constant Natural := Natural'Min (State.Pointer_X + 14,
              (if Bounds.x + Bounds.w > Tip_W + 6 then Bounds.x + Bounds.w - Tip_W - 6 else Bounds.x));
            Y      : constant Natural :=
              (if State.Pointer_Y + 22 + Height < Bounds.y + Bounds.h then State.Pointer_Y + 22
               elsif State.Pointer_Y > Height + 10 then State.Pointer_Y - Height - 10 else State.Pointer_Y);
            T_Theme : constant CuBit.UI.Theme := Scrollbar_Theme;
            Tip_Accent : Color := 16#69B2FF#;
         begin
            if Tip'Length = 0 then
               State.Last_Tooltip := (others => 0);
               return;
            end if;
            if H.Kind = Stream_Wire_Hit and then H.Item in 1 .. State.Stream_Topology.Edge_Count then
               case State.Stream_Topology.Edges (H.Item).Mode is
                  when CCL.IPC.Realtime  => Tip_Accent := 16#48D6FF#;
                  when CCL.IPC.Lossless  => Tip_Accent := 16#3EE08A#;
                  when CCL.IPC.Broadcast => Tip_Accent := 16#A78BFA#;
               end case;
            elsif (H.Kind = Stream_Inlet_Hit or else H.Kind = Stream_Outlet_Hit)
              and then H.First in 1 .. State.Stream_Topology.Endpoint_Count
              and then H.Last in 1 .. State.Stream_Topology.Endpoints (H.First).Port_Count
            then
               case State.Stream_Topology.Endpoints (H.First).Ports (H.Last).Mode is
                  when CCL.IPC.Realtime  => Tip_Accent := 16#48D6FF#;
                  when CCL.IPC.Lossless  => Tip_Accent := 16#3EE08A#;
                  when CCL.IPC.Broadcast => Tip_Accent := 16#A78BFA#;
               end case;
            end if;
            State.Last_Tooltip :=
              ((if X > 5 then X - 5 else 0), (if Y > 3 then Y - 3 else 0), Tip_W + 12, Height + 12);
            if not Rects_Intersect (Clamp_Rect (C, Bounds), State.Last_Tooltip) then
               return;
            end if;
            Draw_Soft_Shadow (C, (X, Y, Tip_W, Height), Elevated => False);
            Draw_Rounded_Surface
              (C, (X, Y, Tip_W, Height), Radius => 2,
               Fill_Top => (if Current_Theme = CCL.Interfaces.Console.Daylight then 16#FFFFFF# else 16#1D2838#),
               Fill_Bottom => (if Current_Theme = CCL.Interfaces.Console.Daylight then 16#EBF1F8# else 16#131B27#),
               Border_Col => EDGE,
               Top_Hi => (if Current_Theme = CCL.Interfaces.Console.Daylight then T_Theme.highlight
                          else Mix_Color (T_Theme.highlight, TOOLTIP, 12)));
            Fill_Rect (C, (X + 1, Y + 2, 3, (if Height > 4 then Height - 4 else 1)), Tip_Accent);
            Draw_UI_Text_Transparent (C, X + TOOLTIP_PADDING + 5, Y + TOOLTIP_PADDING - 1, Tip,
              (if H.Kind = Name_Hit then HOST_COLOR else INK));
         end;
      end Draw_Tooltip;
      Repair : constant Rect := Clamp_Rect (C, Bounds);
      Full_Bounds : constant Boolean :=
        (Repair.x <= Bounds.x and then Repair.y <= Bounds.y
         and then Repair.x + Repair.w >= Bounds.x + Bounds.w
         and then Repair.y + Repair.h >= Bounds.y + Bounds.h)
        or else Bounds /= State.Last_Bounds
        or else G.Dock /= State.Last_Dock;
   begin
      if Is_Empty (Repair) then
         return;
      end if;
      State.Last_Bounds := Bounds;
      State.Last_Header := G.Header;
      State.Last_Transcript := G.Transcript;
      State.Last_Dock := G.Dock;
      State.Columns := G.Columns;
      State.Page := Positive'Max (Line_Height, (G.Transcript.h * 3) / 4);

      if Full_Bounds then
         State.Hit_Total := 0;
         Fill_Rect (C, Bounds, BACKGROUND);
      end if;

      if State.Streams_Mode then
         State.Graph_Bounds := G.Transcript;
         Sync_Stream_Topology (State);
      end if;

      if Full_Bounds or else Rects_Intersect (Repair, G.Header) then
         if not Full_Bounds then Clear_Section_Hits (State, Sec_Header); end if;
         State.Active_Section := Sec_Header;
         Draw_Header;
      end if;

      if Full_Bounds or else Rects_Intersect (Repair, G.Transcript) then
         State.Active_Section := Sec_Canvas;
         if State.Streams_Mode then
            if not Full_Bounds then Clear_Section_Hits (State, Sec_Canvas); end if;
            Draw_Streams_Graph;
         elsif State.Graph_Mode then
            if not Full_Bounds
              and then Repair.x <= G.Transcript.x and then Repair.y <= G.Transcript.y
              and then Repair.x + Repair.w >= G.Transcript.x + G.Transcript.w
              and then Repair.y + Repair.h >= G.Transcript.y + G.Transcript.h
            then
               Clear_Section_Hits (State, Sec_Canvas);
            end if;
            Draw_Graph;
         else
            if not Full_Bounds then Clear_Section_Hits (State, Sec_Canvas); end if;
            Draw_Transcript;
         end if;
      end if;

      if Full_Bounds or else Rects_Intersect (Repair, G.Dock) then
         if not Full_Bounds then Clear_Section_Hits (State, Sec_Dock); end if;
         State.Active_Section := Sec_Dock;
         Draw_Dock;
      end if;

      if not Full_Bounds then Clear_Section_Hits (State, Sec_Overlay); end if;
      State.Last_Popup := (others => 0);
      State.Active_Section := Sec_Overlay;
      Draw_Popup;

      --  The hover was found in the previous frame's regions; find it again
      --  in this frame's so the tooltip and its target agree.
      if State.Pointer_Known
        and then State.Drag_Node = 0 and then State.Drag_Stream_Node = 0
        and then not State.Wire_Dragging
        and then State.Resize_Node = 0
        and then State.Resize_Item = 0 and then not State.Panning
      then
         State.Hovered := Hit_At (State, State.Pointer_X, State.Pointer_Y);
         if State.Hovered > 0 and then State.Hits (State.Hovered).Kind in Input_Hit | Completion_Hit then
            State.Last_Tooltip := (others => 0);
         elsif State.Hovered > 0 then
            Draw_Tooltip;
         else
            State.Last_Tooltip := (others => 0);
         end if;
      else
         State.Last_Tooltip := (others => 0);
      end if;
   end Draw_Frame;

   procedure Draw
     (State : in out View_State; Canvas : CuBit.UI.Canvas;
      Bounds : CuBit.UI.Rect) is
   begin
      Update_Shown (State);
      Draw_Frame (State, Canvas, Bounds);
   end Draw;

   procedure Refresh (State : in out View_State; Redraw : out Boolean) is
      Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
      Outcome : CCL.Language.Interpretation_Result;
      Reevaluated : Boolean;
      Now : Interfaces.Unsigned_64 := Now_Ms;
      Changed : array (1 .. CCL.Sessions.Maximum_History) of Boolean := [others => False];
      Propagated : array (1 .. CCL.Sessions.Maximum_History) of Boolean := [others => False];
      Any_New : Boolean := False;
   begin
      Redraw := False;
      --  Pass 1: evaluate due live root cells and any explicitly requested [Stale - Run] cells.
      for I in 1 .. Count loop
         declare
            M : Entry_Meta renames State.Meta (I);
            Run_Explicit : constant Boolean := M.Run_Requested;
            Run_Live : constant Boolean := M.Live and then not M.Frozen and then Now >= M.Due_Ms;
            Old_Entry : CCL.Sessions.Submission;
            Found_Old : Boolean;
         begin
            if Run_Explicit or else Run_Live then
               CCL.Sessions.Recall (State.Session, I, Old_Entry, Found_Old);
               M.Run_Requested := False;
               if CCL.Sessions.Has_Pending_Replace (State.Session, I) then
                  Reevaluate (State.Session, I, CCL.Sessions.Default_Fuel, Outcome, Reevaluated);
                  declare
                     Accepted : Boolean := False;
                     R_Msg : String (1 .. 120);
                     R_Len : Natural := 0;
                     Finished : constant Interfaces.Unsigned_64 := Now_Ms;
                  begin
                     if not Reevaluated then
                        Outcome := (Status => CCL.Language.Parse_Failed, others => <>);
                     end if;
                     CCL.Sessions.Finalize_Replace (State.Session, I, Outcome, Accepted, R_Msg, R_Len);
                     Set_Notice (State, R_Msg (1 .. R_Len));
                     State.Shown (I).Valid := False;
                     if Accepted then
                        M.Stale := False;
                        M.Tab_Cache_Valid := False;
                        M.Runs := M.Runs + 1;
                        M.Elapsed_Ms := (if Finished >= Now then Finished - Now else 0);
                        M.Fuel_Used := CCL.Sessions.Default_Fuel -
                          Natural'Min (Outcome.Fuel_Remaining, CCL.Sessions.Default_Fuel);
                        Changed (I) := True;
                        Any_New := True;
                     end if;
                     Now := Finished;
                  end;
                  Invalidate_All (State);
                  Redraw := True;
               else
                  Reevaluate (State.Session, I, CCL.Sessions.Default_Fuel, Outcome, Reevaluated);
                  declare
                     Finished : constant Interfaces.Unsigned_64 := Now_Ms;
                  begin
                     if Reevaluated then
                        M.Stale := False;
                        M.Tab_Cache_Valid := False;
                        M.Runs := M.Runs + 1;
                        M.Elapsed_Ms := (if Finished >= Now then Finished - Now else 0);
                        M.Fuel_Used := CCL.Sessions.Default_Fuel -
                          Natural'Min (Outcome.Fuel_Remaining, CCL.Sessions.Default_Fuel);
                        M.Due_Ms := (if M.Interval_Ms = 0 then Interfaces.Unsigned_64'Last
                                     else Finished + M.Interval_Ms);
                        if Run_Explicit or else not Found_Old
                          or else not CCL.Sessions.Same_Outcome_Value (Old_Entry.Outcome, Outcome)
                        then
                           Changed (I) := True;
                           Any_New := True;
                           if State.Graph_Mode then
                              Mark_Damage (State, Node_Damage_Rect (State, I));
                           else
                              Mark_Damage (State, State.Last_Transcript);
                           end if;
                        end if;
                     elsif not Run_Explicit then
                        M.Live := False;
                        Set_Notice (State, "Entry" & Natural'Image (I) &
                                    " cannot be live: only expressions re-run");
                        Invalidate_All (State);
                     end if;
                     Now := Finished;
                  end;
                  Redraw := True;
               end if;
            end if;
         end;
      end loop;

      --  Pass 2: O(|V_dirty| + |E_dirty|) diamond-safe Kahn topological
      --  propagation via CCL.DAG_Scheduler with value-equality early cut-off!
      if Any_New then
         declare
            Roots : DAG.Node_List (1 .. CCL.Sessions.Maximum_History) := [others => 1];
            Root_Count : DAG.Node_Count := 0;
            Order : DAG.Node_List (1 .. CCL.Sessions.Maximum_History) := [others => 1];
            Order_Count : DAG.Node_Count := 0;
            Added : Boolean;
         begin
            DAG.Clear (State.DAG_Index);
            for J in 1 .. Count loop
               if Changed (J) then
                  Root_Count := Root_Count + 1;
                  Roots (Root_Count) := J;
               end if;
               declare
                  E : CCL.Sessions.Submission;
                  Found : Boolean;
               begin
                  CCL.Sessions.Recall (State.Session, J, E, Found);
                  if Found and then not E.Deleted then
                     for D in 1 .. E.Dep_Count loop
                        declare
                           U : constant CCL.Sessions.History_Count :=
                             CCL.Sessions.Index_Of_Cell (State.Session, E.Deps (D));
                        begin
                           if U in 1 .. Count then
                              DAG.Add_Dependency (State.DAG_Index, U, J, Added);
                           end if;
                        end;
                     end loop;
                  end if;
               end;
            end loop;

            DAG.Plan_Downstream (State.DAG_Index, Roots, Root_Count, Order, Order_Count);

            for K in 1 .. Order_Count loop
               declare
                  J : constant CCL.Sessions.History_Index := Order (K);
                  E : CCL.Sessions.Submission;
                  Found : Boolean;
                  Upstream_Actually_Changed : Boolean := False;
               begin
                  CCL.Sessions.Recall (State.Session, J, E, Found);
                  if Found and then not E.Deleted then
                     for D in 1 .. E.Dep_Count loop
                        declare
                           U : constant CCL.Sessions.History_Count :=
                             CCL.Sessions.Index_Of_Cell (State.Session, E.Deps (D));
                        begin
                           if U in 1 .. Count and then Changed (U) then
                              Upstream_Actually_Changed := True;
                           end if;
                        end;
                     end loop;
                  end if;
                  if Upstream_Actually_Changed then
                     Propagated (J) := True;
                     if E.Effectful then
                        State.Meta (J).Stale := True;
                        if State.Graph_Mode then
                           Mark_Damage (State, Node_Damage_Rect (State, J));
                        else
                           Mark_Damage (State, State.Last_Transcript);
                        end if;
                        Redraw := True;
                     elsif not State.Meta (J).Frozen then
                        declare
                           Old_Out : constant CCL.Language.Interpretation_Result := E.Outcome;
                           Started : constant Interfaces.Unsigned_64 := Now_Ms;
                           Finished : Interfaces.Unsigned_64;
                        begin
                           Reevaluate (State.Session, J, CCL.Sessions.Default_Fuel, Outcome, Reevaluated);
                           Finished := Now_Ms;
                           if Reevaluated then
                              State.Meta (J).Stale := False;
                              State.Meta (J).Tab_Cache_Valid := False;
                              State.Meta (J).Runs := State.Meta (J).Runs + 1;
                              State.Meta (J).Elapsed_Ms :=
                                (if Finished >= Started then Finished - Started else 0);
                              State.Meta (J).Fuel_Used := CCL.Sessions.Default_Fuel -
                                Natural'Min (Outcome.Fuel_Remaining, CCL.Sessions.Default_Fuel);
                              if State.Graph_Mode then
                                 Mark_Damage (State, Node_Damage_Rect (State, J));
                              else
                                 Mark_Damage (State, State.Last_Transcript);
                              end if;
                              Redraw := True;
                              if not CCL.Sessions.Same_Outcome_Value (Old_Out, Outcome) then
                                 Changed (J) := True;
                              end if;
                           end if;
                        end;
                     end if;
                  end if;
               end;
            end loop;
         end;
      end if;
      pragma Unreferenced (Propagated);
   end Refresh;

   procedure Follow (State : in out View_State; Source : String) is
      Outcome : CCL.Language.Interpretation_Result;
      Before : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
      Started : constant Interfaces.Unsigned_64 := Now_Ms;
      Finished : Interfaces.Unsigned_64;
      After : CCL.Sessions.History_Count;
      Live_Count : Natural := 0;
   begin
      Execute (State.Session, Source, CCL.Sessions.Default_Fuel, Outcome);
      Finished := Now_Ms;
      After := CCL.Sessions.Length (State.Session);
      if After = 0 then return; end if;
      if After = Before then
         State.Meta (1 .. CCL.Sessions.Maximum_History - 1) :=
           State.Meta (2 .. CCL.Sessions.Maximum_History);
      end if;
      for M of State.Meta loop
         if M.Live then Live_Count := Live_Count + 1; end if;
      end loop;
      State.Meta (After) :=
        (Elapsed_Ms => (if Finished >= Started then Finished - Started else 0),
         Fuel_Used => CCL.Sessions.Default_Fuel -
           Natural'Min (Outcome.Fuel_Remaining, CCL.Sessions.Default_Fuel),
         Live => Live_Count < MAXIMUM_LIVE_CELLS, Interval_Ms => 0,
         Due_Ms => Interfaces.Unsigned_64'Last, others => <>);
      State.Scroll := 0;
      Invalidate_All (State);
   end Follow;

   procedure Update_Session (State : in out View_State; Redraw : out Boolean) is
   begin
      Act (State.Session, Redraw);
   end Update_Session;

   function Latest_Source (State : View_State) return String is
     (if CCL.Sessions.Length (State.Session) = 0 then ""
      else Cell_Source (State, CCL.Sessions.Length (State.Session)));

   function Next_Deadline (State : View_State) return Interfaces.Unsigned_64 is
      Earliest : Interfaces.Unsigned_64 := 0;
   begin
      for I in 1 .. CCL.Sessions.Length (State.Session) loop
         if State.Meta (I).Run_Requested then
            return 1;
         elsif State.Meta (I).Live and then not State.Meta (I).Frozen
           and then (Earliest = 0 or else State.Meta (I).Due_Ms < Earliest)
         then
            Earliest := State.Meta (I).Due_Ms;
         end if;
      end loop;
      return Earliest;
   end Next_Deadline;

   function Holds_Stream (State : View_State; Handle : CCL.Streams.Handle) return Boolean is
     (CCL.Sessions.Holds_Stream (State.Session, Handle));

   procedure Note_Arrival (State : in out View_State) is
   begin
      for I in 1 .. CCL.Sessions.Length (State.Session) loop
         if State.Meta (I).Live and then not State.Meta (I).Frozen then
            declare
               E : CCL.Sessions.Submission;
               Found : Boolean;
            begin
               CCL.Sessions.Recall (State.Session, I, E, Found);
               if Found and then (E.Watch = CCL.Sessions.Watch_Stream or else E.Watch = CCL.Sessions.No_Watch) then
                  State.Meta (I).Due_Ms := 1;
               end if;
            end;
         end if;
      end loop;
   end Note_Arrival;

   procedure Note_FS_Change (State : in out View_State; Path : String) is
   begin
      for I in 1 .. CCL.Sessions.Length (State.Session) loop
         if State.Meta (I).Live and then not State.Meta (I).Frozen then
            declare
               E : CCL.Sessions.Submission;
               Found : Boolean;
            begin
               CCL.Sessions.Recall (State.Session, I, E, Found);
               if Found and then E.Watch = CCL.Sessions.Watch_FS_Path then
                  if Path'Length = 0 or else E.Watch_Length = 0
                    or else (E.Watch_Length >= Path'Length
                             and then E.Watch_Target (1 .. Path'Length) = Path)
                    or else (Path'Length >= E.Watch_Length
                             and then Path (Path'First .. Path'First + E.Watch_Length - 1) =
                               E.Watch_Target (1 .. E.Watch_Length))
                  then
                     State.Meta (I).Due_Ms := 1;
                  end if;
               end if;
            end;
         end if;
      end loop;
   end Note_FS_Change;

   function Graph_Mode (State : View_State) return Boolean is (State.Graph_Mode);

   procedure Set_Graph_Mode (State : in out View_State; Enabled : Boolean) is
   begin
      State.Graph_Mode := Enabled;
      if Enabled then
         State.Streams_Mode := False;
      end if;
   end Set_Graph_Mode;

   function Streams_Mode (State : View_State) return Boolean is (State.Streams_Mode);

   procedure Set_Streams_Mode (State : in out View_State; Enabled : Boolean) is
   begin
      State.Streams_Mode := Enabled;
      if Enabled then
         State.Graph_Mode := False;
      end if;
   end Set_Streams_Mode;

   function Graph_Zoom (State : View_State) return CuBit.UI.Node_Graphs.Zoom_Percent is
     (State.Graph_View.Zoom);

   procedure Tidy_Graph (State : in out View_State; Fit_View : Boolean := True) is
      Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
      Nodes : NG.Layout_Array;
      Min_X : Integer := Integer'Last;
      Min_Y : Integer := Integer'Last;
      Max_X : Integer := Integer'First;
      Max_Y : Integer := Integer'First;
      Any_Node : Boolean := False;
   begin
      for I in 1 .. Count loop
         declare
            E : CCL.Sessions.Submission;
            Found : Boolean;
         begin
            CCL.Sessions.Recall (State.Session, I, E, Found);
            if Found and then E.Cell_ID /= CCL.Sessions.No_Cell then
               declare
                  TV : Table_View;
                  Tab_OK : Boolean := False;
                  Is_T : Boolean := False;
                  Tab_Rows : Natural := 0;
               begin
                  if E.Outcome.Status = CCL.Language.Succeeded then
                     Tabulate (E.Outcome, 48, TV, Tab_OK);
                  end if;
                  Is_T := Tab_OK and then TV.Shape.Count > 0;
                  if Is_T then
                     Tab_Rows := Natural'Min (TV.Shown, 6);
                  end if;
                  if not State.Meta (I).Size_Pinned then
                     if State.Meta (I).Is_Input then
                        State.Meta (I).Graph_W := (if State.Meta (I).Expanded then 360 else 304);
                        State.Meta (I).Graph_H := (if State.Meta (I).Expanded then 128 else 104);
                     elsif Is_T and then State.Meta (I).Table_Expanded then
                        State.Meta (I).Graph_W := (if State.Meta (I).Expanded then 560 else 460);
                        State.Meta (I).Graph_H :=
                          (if State.Meta (I).Expanded then 260
                           else Natural'Max (154, 86 + Tab_Rows * 18 + (if State.Meta (I).Filter_Open then 26 else 0)));
                     elsif State.Editing_Node = I and then not State.Editing_Filter then
                        State.Meta (I).Graph_W := 348;
                        State.Meta (I).Graph_H := 124;
                     else
                        State.Meta (I).Graph_W := (if State.Meta (I).Expanded then 432 else 320);
                        State.Meta (I).Graph_H := (if State.Meta (I).Expanded then 172 else 128);
                     end if;
                  end if;
               end;
               Nodes (I).Active := True;
               Nodes (I).Width := State.Meta (I).Graph_W;
               Nodes (I).Height := State.Meta (I).Graph_H;
               Nodes (I).Dep_Count := Natural'Min (E.Dep_Count, NG.Maximum_Node_Deps);
               for D in 1 .. Nodes (I).Dep_Count loop
                  Nodes (I).Deps (D) := CCL.Sessions.Index_Of_Cell (State.Session, E.Deps (D));
               end loop;
            end if;
         end;
      end loop;
      NG.Auto_Layout (Nodes, Count, Col_Gap => 58, Row_Gap => 22, Margin => 24);
      for I in 1 .. Count loop
         if Nodes (I).Active then
            State.Meta (I).Graph_X := Nodes (I).X;
            State.Meta (I).Graph_Y := Nodes (I).Y;
            State.Meta (I).Graph_Pinned := True;
            Any_Node := True;
            Min_X := Integer'Min (Min_X, Nodes (I).X);
            Min_Y := Integer'Min (Min_Y, Nodes (I).Y);
            Max_X := Integer'Max (Max_X, Nodes (I).X + Integer (Nodes (I).Width));
            Max_Y := Integer'Max (Max_Y, Nodes (I).Y + Integer (Nodes (I).Height));
         end if;
      end loop;
      if Fit_View and then Any_Node and then State.Graph_Bounds.w > 0 and then State.Graph_Bounds.h > 0 then
         NG.Fit_Bounds (State.Graph_View, State.Graph_Bounds, Min_X, Min_Y, Max_X, Max_Y);
      else
         State.Graph_View := (Pan_X => 0, Pan_Y => 0, Zoom => NG.Default_Zoom);
      end if;
      State.Layout_Dirty := False;
      State.Last_Layout_Count := Count;
      Invalidate_All (State);
   end Tidy_Graph;

   procedure Fit_Graph (State : in out View_State) is
      Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
      Min_X : Integer := Integer'Last;
      Min_Y : Integer := Integer'Last;
      Max_X : Integer := Integer'First;
      Max_Y : Integer := Integer'First;
      Any_Node : Boolean := False;
      E : CCL.Sessions.Submission;
      Found : Boolean;
   begin
      for K in 1 .. Count loop
         CCL.Sessions.Recall (State.Session, K, E, Found);
         if Found and then not E.Deleted and then E.Cell_ID /= CCL.Sessions.No_Cell then
            Any_Node := True;
            Min_X := Integer'Min (Min_X, State.Meta (K).Graph_X);
            Min_Y := Integer'Min (Min_Y, State.Meta (K).Graph_Y);
            Max_X := Integer'Max (Max_X, State.Meta (K).Graph_X + Integer (State.Meta (K).Graph_W));
            Max_Y := Integer'Max (Max_Y, State.Meta (K).Graph_Y + Integer (State.Meta (K).Graph_H));
         end if;
      end loop;
      if Any_Node and then State.Graph_Bounds.w > 0 and then State.Graph_Bounds.h > 0 then
         NG.Fit_Bounds (State.Graph_View, State.Graph_Bounds, Min_X, Min_Y, Max_X, Max_Y);
         Set_Notice (State, "Fitted graph (" & Image (State.Graph_View.Zoom) & "%)");
         Invalidate_All (State);
      else
         Tidy_Graph (State, Fit_View => True);
      end if;
   end Fit_Graph;

   procedure Zoom_Step (State : in out View_State; Delta_Percent : Integer) is
   begin
      if State.Graph_Bounds.w > 0 and then State.Graph_Bounds.h > 0 then
         NG.Zoom_At
           (State.Graph_View, State.Graph_Bounds,
            State.Graph_Bounds.x + State.Graph_Bounds.w / 2,
            State.Graph_Bounds.y + State.Graph_Bounds.h / 2,
            Delta_Percent);
      end if;
      Set_Notice (State, "Zoom " & Image (State.Graph_View.Zoom) & "%");
      Invalidate_All (State);
   end Zoom_Step;

   procedure Zoom_Reset (State : in out View_State) is
   begin
      State.Graph_View.Zoom := NG.Default_Zoom;
      Set_Notice (State, "Zoom 100%");
      Invalidate_All (State);
   end Zoom_Reset;

   function Can_Undo (State : View_State) return Boolean is
     (CCL.Sessions.Can_Undo (State.Session));

   procedure Undo_Last (State : in out View_State; Changed : out Boolean) is
      Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
      Msg   : String (1 .. 120);
      Len   : Natural := 0;
   begin
      CCL.Sessions.Undo (State.Session, Changed, Msg, Len);
      if Changed then
         for K in 1 .. Count loop
            declare
               CE : CCL.Sessions.Submission;
               CF : Boolean;
            begin
               CCL.Sessions.Recall (State.Session, K, CE, CF);
               if CF and then not CE.Deleted and then not CE.Frozen_Snapshot
                 and then not CE.Effectful
               then
                  State.Shown (K).Valid := False;
                  State.Meta (K).Tab_Cache_Valid := False;
                  State.Meta (K).Run_Requested := True;
                  State.Meta (K).Due_Ms := 1;
               end if;
            end;
         end loop;
         Set_Notice (State, Msg (1 .. Len) & " — restored");
         Invalidate_All (State);
      else
         Set_Notice (State, "Nothing to undo");
      end if;
   end Undo_Last;

   procedure Delete_Selected (State : in out View_State; Changed : out Boolean) is
      Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
      Total_Del, Total_Orph : Natural := 0;
   begin
      Changed := False;
      for K in 1 .. Count loop
         if State.Selected_Set (K) or else State.Selected_Node = K then
            declare
               SE : CCL.Sessions.Submission;
               SF : Boolean;
               D_C, O_C : Natural := 0;
            begin
               CCL.Sessions.Recall (State.Session, K, SE, SF);
               if SF and then not SE.Deleted and then SE.Cell_ID /= CCL.Sessions.No_Cell then
                  CCL.Sessions.Delete_Cell (State.Session, SE.Cell_ID, False, D_C, O_C);
                  Total_Del := Total_Del + D_C;
                  Total_Orph := Total_Orph + O_C;
                  Changed := Changed or else D_C > 0;
               end if;
            end;
         end if;
      end loop;
      if Changed then
         State.Selected_Node := 0;
         State.Selected_Set := [others => False];
         for K in 1 .. Count loop
            declare
               CE : CCL.Sessions.Submission;
               CF : Boolean;
            begin
               CCL.Sessions.Recall (State.Session, K, CE, CF);
               if CF and then not CE.Deleted
                 and then CCL.Sessions.Deleted_Dependency (State.Session, CE) /= CCL.Sessions.No_Cell
               then
                  State.Meta (K).Run_Requested := True;
                  State.Meta (K).Due_Ms := 1;
               end if;
            end;
         end loop;
         Set_Notice (State, "Deleted" & Natural'Image (Total_Del) & " node(s)" &
                     (if Total_Orph > 0 then " (" & Image (Total_Orph) & " dependent orphaned)" else "") &
                     " — Ctrl+Z to undo");
         Invalidate_All (State);
      end if;
   end Delete_Selected;

   procedure Run_Selected (State : in out View_State; Changed : out Boolean) is
      Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
   begin
      Changed := False;
      for K in 1 .. Count loop
         if State.Selected_Set (K) or else State.Selected_Node = K then
            State.Meta (K).Run_Requested := True;
            State.Meta (K).Due_Ms := 1;
            Changed := True;
         end if;
      end loop;
      if Changed then
         Set_Notice (State, "Scheduled selected node(s) to re-run");
         Invalidate_All (State);
      end if;
   end Run_Selected;

   procedure Select_Node (State : in out View_State; Index : Positive; Extend : Boolean := False) is
      Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
   begin
      if Index > Count then
         return;
      end if;
      if not Extend then
         State.Selected_Set := [others => False];
      end if;
      State.Selected_Set (Index) := True;
      State.Selected_Node := Index;
      Invalidate_All (State);
   end Select_Node;

   procedure Select_Upstream (State : in out View_State) is
      Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
      Changed : Boolean := True;
   begin
      if State.Selected_Node in 1 .. Count then
         State.Selected_Set (State.Selected_Node) := True;
      end if;
      while Changed loop
         Changed := False;
         for I in 1 .. Count loop
            if State.Selected_Set (I) then
               declare
                  E : CCL.Sessions.Submission;
                  Found : Boolean;
               begin
                  CCL.Sessions.Recall (State.Session, I, E, Found);
                  if Found and then not E.Deleted then
                     for D in 1 .. E.Dep_Count loop
                        declare
                           U : constant CCL.Sessions.History_Count :=
                             CCL.Sessions.Index_Of_Cell (State.Session, E.Deps (D));
                        begin
                           if U in 1 .. Count and then not State.Selected_Set (U) then
                              State.Selected_Set (U) := True;
                              Changed := True;
                           end if;
                        end;
                     end loop;
                  end if;
               end;
            end if;
         end loop;
      end loop;
      Set_Notice (State, "Selected upstream subgraph (" & Image (Selected_Count (State)) & " nodes)");
      Invalidate_All (State);
   end Select_Upstream;

   procedure Select_Downstream (State : in out View_State) is
      Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
      Changed : Boolean := True;
   begin
      if State.Selected_Node in 1 .. Count then
         State.Selected_Set (State.Selected_Node) := True;
      end if;
      while Changed loop
         Changed := False;
         for I in 1 .. Count loop
            if not State.Selected_Set (I) then
               declare
                  E : CCL.Sessions.Submission;
                  Found : Boolean;
               begin
                  CCL.Sessions.Recall (State.Session, I, E, Found);
                  if Found and then not E.Deleted then
                     for D in 1 .. E.Dep_Count loop
                        declare
                           U : constant CCL.Sessions.History_Count :=
                             CCL.Sessions.Index_Of_Cell (State.Session, E.Deps (D));
                        begin
                           if U in 1 .. Count and then State.Selected_Set (U) then
                              State.Selected_Set (I) := True;
                              Changed := True;
                              exit;
                           end if;
                        end;
                     end loop;
                  end if;
               end;
            end if;
         end loop;
      end loop;
      Set_Notice (State, "Selected downstream pipeline (" & Image (Selected_Count (State)) & " nodes)");
      Invalidate_All (State);
   end Select_Downstream;

   procedure Select_All_Nodes (State : in out View_State) is
      Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
   begin
      State.Selected_Set := [others => False];
      for I in 1 .. Count loop
         declare
            E : CCL.Sessions.Submission;
            Found : Boolean;
         begin
            CCL.Sessions.Recall (State.Session, I, E, Found);
            if Found and then not E.Deleted and then E.Cell_ID /= CCL.Sessions.No_Cell then
               State.Selected_Set (I) := True;
               State.Selected_Node := I;
            end if;
         end;
      end loop;
      Set_Notice (State, "Selected all " & Image (Selected_Count (State)) & " nodes");
      Invalidate_All (State);
   end Select_All_Nodes;

   function Selected_Count (State : View_State) return Natural is
      Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
      Total : Natural := 0;
   begin
      for I in 1 .. Count loop
         if State.Selected_Set (I) or else State.Selected_Node = I then
            Total := Total + 1;
         end if;
      end loop;
      return Total;
   end Selected_Count;

   function Active_Selected_Node (State : View_State) return CCL.Sessions.History_Count is
     (State.Selected_Node);

   procedure Copy_Nodes
     (State              : in out View_State;
      Clip               : out Node_Clipboard;
      Include_Downstream : Boolean := False)
   is
      Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
      Chosen : Selection_Flags := State.Selected_Set;
      Min_X : Integer := Integer'Last;
      Min_Y : Integer := Integer'Last;
      Has_Any : Boolean := False;

      function In_Chosen_Cell (ID : Positive) return Boolean is
         Idx : constant CCL.Sessions.History_Count := CCL.Sessions.Index_Of_Cell (State.Session, ID);
      begin
         return Idx in 1 .. Count and then Chosen (Idx);
      end In_Chosen_Cell;

      procedure Add_Boundary (Dep_ID : Positive) is
         U : constant CCL.Sessions.History_Count := CCL.Sessions.Index_Of_Cell (State.Session, Dep_ID);
         UE : CCL.Sessions.Submission;
         UF : Boolean;
      begin
         for K in 1 .. Clip.Boundary_Count loop
            if Clip.Boundaries (K).Old_ID = Dep_ID then
               return;
            end if;
         end loop;
         if Clip.Boundary_Count = Clip.Boundaries'Last then
            return;
         end if;
         Clip.Boundary_Count := Clip.Boundary_Count + 1;
         declare
            B : Boundary_Ref renames Clip.Boundaries (Clip.Boundary_Count);
         begin
            B := (Old_ID => Dep_ID, others => <>);
            if U in 1 .. Count then
               CCL.Sessions.Recall (State.Session, U, UE, UF);
               if UF then
                  B.Alias_Len := UE.Alias_Length;
                  B.Old_Alias (1 .. B.Alias_Len) := UE.Alias (1 .. B.Alias_Len);
                  declare
                     T : constant String := CCL.Sessions.Result_Type_Image (UE.Outcome);
                     TL : constant Natural := Natural'Min (T'Length, B.Type_Name'Length);
                  begin
                     B.Type_Len := TL;
                     B.Type_Name (1 .. TL) := T (T'First .. T'First + TL - 1);
                  end;
               end if;
            end if;
         end;
      end Add_Boundary;
   begin
      Clip := (others => <>);
      if State.Selected_Node in 1 .. Count then
         Chosen (State.Selected_Node) := True;
      end if;
      if Include_Downstream then
         declare
            Grew : Boolean := True;
         begin
            while Grew loop
               Grew := False;
               for I in 1 .. Count loop
                  if not Chosen (I) then
                     declare
                        E : CCL.Sessions.Submission;
                        Found : Boolean;
                     begin
                        CCL.Sessions.Recall (State.Session, I, E, Found);
                        if Found and then not E.Deleted then
                           for D in 1 .. E.Dep_Count loop
                              if In_Chosen_Cell (E.Deps (D)) then
                                 Chosen (I) := True;
                                 Grew := True;
                                 exit;
                              end if;
                           end loop;
                        end if;
                     end;
                  end if;
               end loop;
            end loop;
         end;
      end if;

      --  Find origin top-left of chosen nodes.
      for I in 1 .. Count loop
         if Chosen (I) then
            declare
               E : CCL.Sessions.Submission;
               Found : Boolean;
            begin
               CCL.Sessions.Recall (State.Session, I, E, Found);
               if Found and then not E.Deleted and then E.Cell_ID /= CCL.Sessions.No_Cell then
                  Has_Any := True;
                  Min_X := Integer'Min (Min_X, State.Meta (I).Graph_X);
                  Min_Y := Integer'Min (Min_Y, State.Meta (I).Graph_Y);
               else
                  Chosen (I) := False;
               end if;
            end;
         end if;
      end loop;
      if not Has_Any then
         Set_Notice (State, "Select one or more nodes first to copy");
         return;
      end if;

      Clip.Origin_X := Min_X;
      Clip.Origin_Y := Min_Y;

      --  Emit copied nodes in history/topological order (deps always precede dependents).
      for I in 1 .. Count loop
         if Chosen (I) and then Clip.Node_Count < Clip.Nodes'Last then
            declare
               E : CCL.Sessions.Submission;
               Found : Boolean;
            begin
               CCL.Sessions.Recall (State.Session, I, E, Found);
               if Found and then not E.Deleted and then E.Cell_ID /= CCL.Sessions.No_Cell then
                  Clip.Node_Count := Clip.Node_Count + 1;
                  declare
                     N : Copied_Node renames Clip.Nodes (Clip.Node_Count);
                     SL : constant Natural := Natural'Min (E.Source_Length, N.Source'Length);
                  begin
                     N.Old_ID := E.Cell_ID;
                     N.Alias_Len := E.Alias_Length;
                     N.Alias (1 .. N.Alias_Len) := E.Alias (1 .. N.Alias_Len);
                     N.Src_Len := SL;
                     N.Source (1 .. SL) := E.Source (1 .. SL);
                     N.Rel_X := State.Meta (I).Graph_X - Min_X;
                     N.Rel_Y := State.Meta (I).Graph_Y - Min_Y;
                     N.Width := State.Meta (I).Graph_W;
                     N.Height := State.Meta (I).Graph_H;
                     N.Is_Input := State.Meta (I).Is_Input;
                     N.Expanded := State.Meta (I).Expanded;
                  end;
                  for D in 1 .. E.Dep_Count loop
                     if not In_Chosen_Cell (E.Deps (D)) then
                        Add_Boundary (E.Deps (D));
                     end if;
                  end loop;
               end if;
            end;
         end if;
      end loop;
      Set_Notice (State, "Copied " & Image (Clip.Node_Count) & " node(s)" &
                  (if Clip.Boundary_Count > 0
                   then " (" & Image (Clip.Boundary_Count) & " external input(s) — Ctrl+Shift+V to wire to neighbor)"
                   else ""));
      Mark_Damage (State, State.Last_Dock);
   end Copy_Nodes;

   procedure Paste_Nodes
     (State              : in out View_State;
      Clip               : Node_Clipboard;
      Rewire_To_Selected : Boolean := False;
      Pasted_Count       : out Natural)
   is
      Max_Maps : constant := CCL.Sessions.Maximum_History + 16;
      Maps     : CCL.Sessions.Ref_Map_Array (1 .. Max_Maps) := [others => <>];
      Map_Len  : Natural := 0;
      Anchor_X : Integer := Clip.Origin_X + 42;
      Anchor_Y : Integer := Clip.Origin_Y + 42;
      Bound_Matched : Natural := 0;
      Target_ID : CCL.Sessions.Cell_Number := CCL.Sessions.No_Cell;
      New_Sel   : Selection_Flags := [others => False];
      Last_New  : CCL.Sessions.History_Count := 0;

      function Unwrap_Conflicting_Define (Raw : String; Alias : String) return String is
         Prefix : constant String := "(define " & Alias & " ";
      begin
         if Alias'Length > 0 and then CCL.Sessions.Has_Value (State.Session, Alias)
           and then Raw'Length > Prefix'Length + 1
           and then Raw (Raw'First .. Raw'First + Prefix'Length - 1) = Prefix
           and then Raw (Raw'Last) = ')'
         then
            return Raw (Raw'First + Prefix'Length .. Raw'Last - 1);
         end if;
         return Raw;
      end Unwrap_Conflicting_Define;
   begin
      Pasted_Count := 0;
      if Clip.Node_Count = 0 then
         Set_Notice (State, "Node clipboard is empty — Copy a node or subgraph first");
         Mark_Damage (State, State.Last_Dock);
         return;
      end if;

      --  Type-checked neighbor rewiring ("Paste & Wire to Selected"):
      --  bind matching-type external boundary input(s) to the selected neighbor!
      if Rewire_To_Selected then
         declare
            Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
            TE : CCL.Sessions.Submission;
            TF : Boolean;
         begin
            if State.Selected_Node not in 1 .. Count then
               Set_Notice (State, "Select a target neighbor node first for Paste & Wire");
               Mark_Damage (State, State.Last_Dock);
               return;
            end if;
            CCL.Sessions.Recall (State.Session, State.Selected_Node, TE, TF);
            if not TF or else TE.Deleted or else TE.Cell_ID = CCL.Sessions.No_Cell
              or else TE.Outcome.Status /= CCL.Language.Succeeded
            then
               Set_Notice (State, "Selected target node has no valid typed output");
               Mark_Damage (State, State.Last_Dock);
               return;
            end if;
            Target_ID := TE.Cell_ID;
            declare
               Target_Type : constant String := CCL.Sessions.Result_Type_Image (TE.Outcome);
            begin
               for B in 1 .. Clip.Boundary_Count loop
                  declare
                     BR : Boundary_Ref renames Clip.Boundaries (B);
                     BT : constant String := BR.Type_Name (1 .. BR.Type_Len);
                  begin
                     if BT'Length = 0 or else Target_Type'Length = 0 or else BT = Target_Type then
                        if Map_Len < Max_Maps then
                           Map_Len := Map_Len + 1;
                           Maps (Map_Len) :=
                             (Old_ID    => BR.Old_ID,
                              Old_Alias => BR.Old_Alias,
                              Alias_Len => BR.Alias_Len,
                              New_ID    => Target_ID);
                           Bound_Matched := Bound_Matched + 1;
                        end if;
                     end if;
                  end;
               end loop;
               if Clip.Boundary_Count > 0 and then Bound_Matched = 0 then
                  Set_Notice (State, "Refused Paste & Wire to %" & Image (Target_ID) &
                              " (" & Target_Type & "): copied subgraph expects " &
                              Clip.Boundaries (1).Type_Name (1 .. Clip.Boundaries (1).Type_Len));
                  Mark_Damage (State, State.Last_Dock);
                  return;
               end if;
               --  Place the pasted pipeline neatly to the right of the target neighbor!
               Anchor_X := State.Meta (State.Selected_Node).Graph_X +
                 Integer (State.Meta (State.Selected_Node).Graph_W) + 58;
               Anchor_Y := State.Meta (State.Selected_Node).Graph_Y;
            end;
         end;
      end if;

      for K in 1 .. Clip.Node_Count loop
         declare
            CN : Copied_Node renames Clip.Nodes (K);
            Raw : constant String :=
              Unwrap_Conflicting_Define (CN.Source (1 .. CN.Src_Len), CN.Alias (1 .. CN.Alias_Len));
            Rewritten : String (1 .. CCL.Language.DEFAULT_SOURCE_ROOM) := [others => ' '];
            RW_Len : Natural := 0;
            Did_Rewrite : Boolean := False;
            Outcome : CCL.Language.Interpretation_Result;
            Before  : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
            Started : constant Interfaces.Unsigned_64 := Now_Ms;
            Finished : Interfaces.Unsigned_64;
            After   : CCL.Sessions.History_Count;
            NE      : CCL.Sessions.Submission;
            NF      : Boolean;
         begin
            if Map_Len > 0 then
               CCL.Sessions.Substitute_Cell_Refs (Raw, Maps (1 .. Map_Len), Rewritten, RW_Len, Did_Rewrite);
            else
               RW_Len := Natural'Min (Raw'Length, Rewritten'Length);
               Rewritten (1 .. RW_Len) := Raw (Raw'First .. Raw'First + RW_Len - 1);
            end if;
            pragma Unreferenced (Did_Rewrite);

            Execute (State.Session, Rewritten (1 .. RW_Len), CCL.Sessions.Default_Fuel, Outcome);
            Finished := Now_Ms;
            After := CCL.Sessions.Length (State.Session);
            if After > 0 then
               if After = Before then
                  State.Meta (1 .. CCL.Sessions.Maximum_History - 1) :=
                    State.Meta (2 .. CCL.Sessions.Maximum_History);
               end if;
               State.Meta (After) :=
                 (Elapsed_Ms => (if Finished >= Started then Finished - Started else 0),
                  Fuel_Used  => CCL.Sessions.Default_Fuel -
                    Natural'Min (Outcome.Fuel_Remaining, CCL.Sessions.Default_Fuel),
                  Is_Input   => CN.Is_Input,
                  Expanded   => CN.Expanded,
                  Graph_Pinned => True,
                  Size_Pinned  => True,
                  Graph_X    => Anchor_X + CN.Rel_X,
                  Graph_Y    => Anchor_Y + CN.Rel_Y,
                  Graph_W    => CN.Width,
                  Graph_H    => CN.Height,
                  others     => <>);
               New_Sel (After) := True;
               Last_New := After;
               Pasted_Count := Pasted_Count + 1;
               CCL.Sessions.Recall (State.Session, After, NE, NF);
               if NF and then NE.Cell_ID /= CCL.Sessions.No_Cell and then Map_Len < Max_Maps then
                  Map_Len := Map_Len + 1;
                  Maps (Map_Len) :=
                    (Old_ID    => CN.Old_ID,
                     Old_Alias => CN.Alias,
                     Alias_Len => CN.Alias_Len,
                     New_ID    => NE.Cell_ID);
               end if;
            end if;
         end;
      end loop;

      State.Selected_Set := New_Sel;
      State.Selected_Node := Last_New;
      if Rewire_To_Selected and then Target_ID /= CCL.Sessions.No_Cell then
         Set_Notice (State, "Pasted " & Image (Pasted_Count) & " node(s) wired to neighbor %" &
                     Image (Target_ID) & " (" & Image (Bound_Matched) & " input(s) bound)");
      else
         Set_Notice (State, "Pasted " & Image (Pasted_Count) & " node(s) with internal edges remapped");
      end if;
      Invalidate_All (State);
   end Paste_Nodes;

   --  Human-readable, valid CCL sheet file preserving node layout & graph view!
   function Export_Sheet_File (State : View_State) return String is
      Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
      Buf : String (1 .. 4_096) := [others => ' '];
      Len : Natural := 0;
      procedure Put (S : String) is
      begin
         if Len + S'Length <= Buf'Length then
            Buf (Len + 1 .. Len + S'Length) := S;
            Len := Len + S'Length;
         end if;
      end Put;
      function Int_Img (V : Integer) return String is
         S : constant String := Integer'Image (V);
      begin
         return (if S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);
      end Int_Img;
   begin
      Put ("# cubit-sheet v1 mode=" & (if State.Graph_Mode then "graph" else "console") &
           " zoom=" & Image (State.Graph_View.Zoom) &
           " pan=" & Int_Img (State.Graph_View.Pan_X) & "," & Int_Img (State.Graph_View.Pan_Y) & ASCII.LF);
      for I in 1 .. Count loop
         declare
            E : CCL.Sessions.Submission;
            Found : Boolean;
         begin
            CCL.Sessions.Recall (State.Session, I, E, Found);
            if Found and then not E.Deleted and then E.Cell_ID /= CCL.Sessions.No_Cell then
               Put ("# @node x=" & Int_Img (State.Meta (I).Graph_X) &
                    " y=" & Int_Img (State.Meta (I).Graph_Y) &
                    " w=" & Image (State.Meta (I).Graph_W) &
                    " h=" & Image (State.Meta (I).Graph_H) &
                    (if State.Meta (I).Is_Input then " input=1" else "") &
                    (if State.Meta (I).Expanded then " expanded=1" else "") &
                    ASCII.LF);
               --  Collapse embedded newlines inside a cell to spaces for clean 1-line-per-cell reload.
               declare
                  Src : constant String := E.Source (1 .. E.Source_Length);
                  Line : String (1 .. Src'Length);
               begin
                  for K in Src'Range loop
                     Line (K - Src'First + 1) :=
                       (if Src (K) in ASCII.LF | ASCII.CR then ' ' else Src (K));
                  end loop;
                  Put (Line & ASCII.LF);
               end;
            end if;
         end;
      end loop;
      return Buf (1 .. Len);
   end Export_Sheet_File;

   procedure Import_Sheet_File
     (State        : in out View_State;
      Text         : String;
      Loaded_Nodes : out Natural)
   is
      Pos : Natural := Text'First;
      Pending_Meta : Boolean := False;
      MX, MY : Integer := 0;
      MW : Positive := 320;
      MH : Positive := 128;
      M_Input, M_Exp : Boolean := False;
      Want_Graph : Boolean := True;
      Want_Zoom  : NG.Zoom_Percent := NG.Default_Zoom;
      Want_Pan_X, Want_Pan_Y : Integer := 0;

      function Parse_Key_Int (Line, Key : String; Default : Integer) return Integer is
         K_Len : constant Natural := Key'Length;
      begin
         if Line'Length < K_Len then return Default; end if;
         for I in Line'First .. Line'Last - K_Len + 1 loop
            if Line (I .. I + K_Len - 1) = Key then
               declare
                  P : Natural := I + K_Len;
                  Neg : Boolean := False;
                  Acc : Integer := 0;
                  Any : Boolean := False;
               begin
                  if P <= Line'Last and then Line (P) = '-' then
                     Neg := True;
                     P := P + 1;
                  end if;
                  while P <= Line'Last and then Line (P) in '0' .. '9' loop
                     Any := True;
                     if Acc < 100_000 then
                        Acc := Acc * 10 + (Character'Pos (Line (P)) - Character'Pos ('0'));
                     end if;
                     P := P + 1;
                  end loop;
                  if Any then
                     return (if Neg then -Acc else Acc);
                  end if;
               end;
            end if;
         end loop;
         return Default;
      end Parse_Key_Int;

      function Has_Token (Line, Needle : String) return Boolean is
      begin
         if Line'Length < Needle'Length then return False; end if;
         for I in Line'First .. Line'Last - Needle'Length + 1 loop
            if Line (I .. I + Needle'Length - 1) = Needle then return True; end if;
         end loop;
         return False;
      end Has_Token;
   begin
      Loaded_Nodes := 0;
      CCL.Sessions.Clear_History (State.Session);
      CCL.Sessions.Reset_Environment (State.Session);
      State.Meta := [others => <>];
      State.Shown := [others => <>];
      State.Selected_Node := 0;
      State.Selected_Set := [others => False];
      State.Editing_Node := 0;
      State.Scroll := 0;
      Node_Grid.Clear (State.Spatial_Index);

      while Pos <= Text'Last loop
         declare
            Line_Start : constant Natural := Pos;
            Line_End   : Natural := Pos;
         begin
            while Line_End <= Text'Last and then Text (Line_End) not in ASCII.LF | ASCII.CR loop
               Line_End := Line_End + 1;
            end loop;
            Pos := Line_End;
            while Pos <= Text'Last and then Text (Pos) in ASCII.LF | ASCII.CR loop
               Pos := Pos + 1;
            end loop;
            declare
               Raw : constant String := Text (Line_Start .. Line_End - 1);
               F : Natural := Raw'First;
               L : Natural := Raw'Last;
            begin
               while F <= L and then Raw (F) = ' ' loop F := F + 1; end loop;
               while L >= F and then Raw (L) = ' ' loop L := L - 1; end loop;
               if F <= L then
                  declare
                     Trim : constant String := Raw (F .. L);
                  begin
                     if Trim'Length >= 13 and then Trim (Trim'First .. Trim'First + 12) = "# cubit-sheet" then
                        Want_Graph := not Has_Token (Trim, "mode=console");
                        declare
                           Z : constant Integer := Parse_Key_Int (Trim, "zoom=", 100);
                        begin
                           if Z in NG.Zoom_Percent then
                              Want_Zoom := NG.Zoom_Percent (Z);
                           end if;
                        end;
                        Want_Pan_X := Parse_Key_Int (Trim, "pan=", 0);
                        for C_Idx in Trim'Range loop
                           if Trim (C_Idx) = ',' and then C_Idx < Trim'Last then
                              Want_Pan_Y := Parse_Key_Int (Trim (C_Idx .. Trim'Last), ",", 0);
                              exit;
                           end if;
                        end loop;
                     elsif Trim'Length >= 7 and then Trim (Trim'First .. Trim'First + 6) = "# @node" then
                        Pending_Meta := True;
                        MX := Parse_Key_Int (Trim, "x=", 24);
                        MY := Parse_Key_Int (Trim, "y=", 24);
                        MW := Positive (Integer'Max (220, Integer'Min (920, Parse_Key_Int (Trim, "w=", 320))));
                        MH := Positive (Integer'Max (96, Integer'Min (640, Parse_Key_Int (Trim, "h=", 128))));
                        M_Input := Has_Token (Trim, "input=1");
                        M_Exp := Has_Token (Trim, "expanded=1");
                     elsif Trim (Trim'First) /= '#' then
                        declare
                           Outcome : CCL.Language.Interpretation_Result;
                           Before  : constant CCL.Sessions.History_Count := CCL.Sessions.Length (State.Session);
                           Started : constant Interfaces.Unsigned_64 := Now_Ms;
                           Finished : Interfaces.Unsigned_64;
                           After   : CCL.Sessions.History_Count;
                        begin
                           Execute (State.Session, Trim, CCL.Sessions.Default_Fuel, Outcome);
                           Finished := Now_Ms;
                           After := CCL.Sessions.Length (State.Session);
                           if After > 0 then
                              if After = Before then
                                 State.Meta (1 .. CCL.Sessions.Maximum_History - 1) :=
                                   State.Meta (2 .. CCL.Sessions.Maximum_History);
                              end if;
                              State.Meta (After) :=
                                (Elapsed_Ms => (if Finished >= Started then Finished - Started else 0),
                                 Fuel_Used  => CCL.Sessions.Default_Fuel -
                                   Natural'Min (Outcome.Fuel_Remaining, CCL.Sessions.Default_Fuel),
                                 Is_Input     => (if Pending_Meta then M_Input else False),
                                 Expanded     => (if Pending_Meta then M_Exp else False),
                                 Graph_Pinned => Pending_Meta,
                                 Size_Pinned  => Pending_Meta,
                                 Graph_X      => (if Pending_Meta then MX else 0),
                                 Graph_Y      => (if Pending_Meta then MY else 0),
                                 Graph_W      => (if Pending_Meta then MW else 320),
                                 Graph_H      => (if Pending_Meta then MH else 128),
                                 others       => <>);
                              Loaded_Nodes := Loaded_Nodes + 1;
                           end if;
                           Pending_Meta := False;
                        end;
                     end if;
                  end;
               end if;
            end;
         end;
      end loop;

      State.Graph_Mode := Want_Graph;
      State.Graph_View := (Pan_X => Want_Pan_X, Pan_Y => Want_Pan_Y, Zoom => Want_Zoom);
      Set_Notice (State, "Loaded sheet (" & Image (Loaded_Nodes) & " cell(s))");
      Invalidate_All (State);
   end Import_Sheet_File;

   function Is_Stale (State : View_State; Index : Positive) return Boolean is
     (Index <= CCL.Sessions.Maximum_History and then State.Meta (Index).Stale);

   function Live_Runs (State : View_State; Index : Positive) return Natural is
     (if Index <= CCL.Sessions.Maximum_History and then State.Meta (Index).Live
      then State.Meta (Index).Runs else 0);

   function Latest_Result (State : View_State) return String is
      Latest : CCL.Sessions.Submission;
      Found : Boolean := False;
   begin
      if CCL.Sessions.Length (State.Session) > 0 then
         CCL.Sessions.Recall (State.Session, CCL.Sessions.Length (State.Session), Latest, Found);
      end if;
      return (if Found then CCL.Sessions.Result_Image (Latest.Outcome) else "");
   end Latest_Result;

   function Input_Text (State : View_State) return String is (Edit.Content (State.Input));

   --  The history entry a typed copy takes: the hovered result card, else
   --  the newest entry. 0 when there is none that succeeded.
   function Copy_Entry (State : View_State) return Natural is
      Item : Natural := 0;
      Entry_Value : CCL.Sessions.Submission;
      Found : Boolean := False;
   begin
      if State.Hovered in 1 .. State.Hit_Total and then
        State.Hits (State.Hovered).Kind = Result_Hit
      then
         Item := State.Hits (State.Hovered).Item;
      elsif CCL.Sessions.Length (State.Session) > 0 then
         Item := CCL.Sessions.Length (State.Session);
      end if;
      if Item > 0 then
         CCL.Sessions.Recall (State.Session, Item, Entry_Value, Found);
      end if;
      return (if Found and then Entry_Value.Outcome.Status = CCL.Language.Succeeded
              then Item else 0);
   end Copy_Entry;

   function Copy_Source (State : View_State) return Copy_Kind is
     (if Edit.Selection_First (State.Input) /= Edit.Selection_Last (State.Input)
      then Input_Selection
      elsif Copy_Entry (State) /= 0 then Typed_Result
      else Nothing_To_Copy);

   function Copied_Outcome (State : View_State) return CCL.Sessions.Submission is
      Entry_Value : CCL.Sessions.Submission;
      Found : Boolean;
   begin
      CCL.Sessions.Recall (State.Session, Copy_Entry (State), Entry_Value, Found);
      return Entry_Value;
   end Copied_Outcome;

   function Copy_Text (State : View_State) return String is
     (case Copy_Source (State) is
        when Input_Selection => Edit.Selected_Text (State.Input),
        when Typed_Result =>
          CCL.Sessions.Result_Value_Image (Copied_Outcome (State).Outcome),
        when Nothing_To_Copy => "");

   function Copy_Type (State : View_State) return String is
     (if Copy_Source (State) = Typed_Result
      then CCL.Sessions.Result_Type_Image (Copied_Outcome (State).Outcome)
      else "");

   function Copy_Literal (State : View_State) return String is
     (if Copy_Source (State) = Typed_Result
      then Result_Source (Copied_Outcome (State).Outcome)
      else "");

   procedure Delete_Selection (State : in out View_State; Changed : out Boolean) is
   begin
      Changed := False;
      if Edit.Selection_First (State.Input) /= Edit.Selection_Last (State.Input) then
         Edit.Backspace (State.Input, Changed);
         if Changed then Invalidate_All (State); end if;
      end if;
   end Delete_Selection;

   procedure Insert_Pasted
     (State : in out View_State; Text : String; Changed : out Boolean) is
   begin
      Edit.Insert (State.Input, Text, Changed);
      State.Recalled := 0;
      if Changed then Invalidate_All (State); end if;
   end Insert_Pasted;

   function Pointer_Style (State : View_State) return CuBit.UI.Pointer_Cursor_Style is
     (if State.Resize_Node > 0
        or else (State.Hovered in 1 .. State.Hit_Total
                 and then State.Hits (State.Hovered).Kind = Node_Resize_Hit)
      then Pointer_Resize_Diagonal
      elsif State.Resize_Item > 0
        or else (State.Hovered in 1 .. State.Hit_Total
                 and then State.Hits (State.Hovered).Kind = Col_Resize_Hit)
      then Pointer_Resize_Horizontal
      elsif State.Hovered in 1 .. State.Hit_Total
        and then State.Hits (State.Hovered).Kind in Input_Hit | Node_Input_Field_Hit
      then Pointer_Text
      else Pointer_Default);
   function Region
     (State : View_State; Kind : Region_Kind; Index : Positive) return CuBit.UI.Rect
   is
      Wanted : constant Hit_Kind :=
        (case Kind is
            when Entry_Source => Source_Hit, when Entry_Result => Result_Hit,
            when Entry_Name => Name_Hit, when Result_Type => Badge_Hit,
            when Example => Example_Hit, when Input => Input_Hit,
            when Suggestion => Completion_Hit, when Table_Cell => Cell_Hit,
            when Table_Header => Header_Hit, when Live_Mark => Live_Hit,
            when Article_Link => Link_Hit, when Article_Page => Page_Hit,
            when Cell_Ref => Cell_Ref_Hit, when Dep_Chip => Dep_Chip_Hit,
            when Mode_Toggle => Mode_Toggle_Hit, when Run_Cell => Run_Cell_Hit,
            when Freeze_Cell => Freeze_Cell_Hit,
            when Graph_Zoom_In => Graph_Zoom_In_Hit,
            when Graph_Zoom_Out => Graph_Zoom_Out_Hit,
            when Graph_Fit => Graph_Fit_Hit,
            when Graph_Tidy => Graph_Tidy_Hit,
            when Graph_Add_Input => Graph_Add_Input_Hit,
            when Node_Edit_Button => Node_Edit_Hit,
            when Node_Filter_Button => Node_Filter_Hit,
            when Col_Resize => Col_Resize_Hit,
            when Node_Resize => Node_Resize_Hit,
            when Node_Expand => Node_Expand_Hit,
            when Node_Delete => Node_Delete_Hit,
            when Graph_Undo => Graph_Undo_Hit);
      Seen : Natural := 0;
   begin
      for I in 1 .. State.Hit_Total loop
         if State.Hits (I).Kind = Wanted then
            Seen := Seen + 1;
            if Seen = Index then return State.Hits (I).Area; end if;
         end if;
      end loop;
      return (others => 0);
   end Region;

   function Suggestions (State : View_State) return Natural is
     (if State.Popup_Open then State.Candidate_Total else 0);

   function Suggestion_Name (State : View_State; Index : Positive) return String is
     (if State.Popup_Open and then Index <= State.Candidate_Total
      then State.Candidates (Index).Suggestion.Name (1 .. State.Candidates (Index).Suggestion.Length)
      else "");
end CCL_Console_View;
