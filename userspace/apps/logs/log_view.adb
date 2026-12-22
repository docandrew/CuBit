with CuBit.CVIF.Codec;
with CuBit.Keys;
with CuBit.UI_Metrics;
with CuBit.Log_Records.Texts;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Status_Lines;
with CuBit.UI.Symbols;
with CuBit.UI.Widgets;

package body Log_View is
   package A11y  renames CuBit.UI.Accessibility;
   package BR    renames CuBit.UI.Boxes.Render;
   package Codec renames CuBit.CVIF.Codec;
   package I     renames CuBit.UI.Icons;
   package K     renames CuBit.Keys;
   package LR    renames CuBit.Log_Records;
   package Ed    renames CuBit.UI.Editor;
   package MD    renames CuBit.UI.Message_Dialogs;
   package SL    renames CuBit.UI.Status_Lines;
   package Tables renames CuBit.UI.Tables;
   package TT    renames CuBit.UI.Tooltips;
   package VP    renames Log_Viewport;
   use type Codec.Decode_Status;
   use type LR.Severity;
   use type LR.Field_Kind;
   use type Controls.Pointer_Action;
   use type Tables.Sort_Order;
   use type CuBit.Log_Protocol.Node_Id;

   --  Layout, in pixels, from the UI em (CuBit.UI_Metrics).
   package M renames CuBit.UI_Metrics;
   MARGIN : constant := M.Space_M;
   CONTROL_HEIGHT : constant := CB.Default_Height;
   SINGLE_TOOLBAR_HEIGHT : constant := CONTROL_HEIGHT + 2 * (M.Space_S + 1);
   ROW_HEIGHT : constant := M.Dense_Row_Height;
   SCROLLBAR_WIDTH : constant := 14;
   LEVEL_ICON_EDGE : constant := 14;
   LEVEL_TEXT_INDENT : constant := LEVEL_ICON_EDGE + M.Space_S + 2;

   --  Boxes Widget_Ids for non-control layout slots (disjoint from Control_IDs).
   TOOLBAR_BOX_ID    : constant B.Widget_Id := 500;
   TABLE_AREA_ID     : constant B.Widget_Id := 501;
   DETAIL_SECTION_ID : constant B.Widget_Id := 502;
   DETAIL_BODY_ID    : constant B.Widget_Id := 503;
   STATUS_BAR_ID     : constant B.Widget_Id := 504;

   --  Icon slot mapping for CuBit.UI.Boxes.Render.
   Slot_Small_Base : constant Natural := 1;
   Slot_Hero_Base  : constant Natural := 20;

   function Small_Slot (Kind : Small_Icon_Kind) return Natural is
     (Slot_Small_Base + Small_Icon_Kind'Pos (Kind));

   function Hero_Slot (Kind : Hero_Icon_Kind) return Natural is
     (Slot_Hero_Base + Hero_Icon_Kind'Pos (Kind));

   type View_Access is access all View_State;
   Current_View : View_Access := null;

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      if Slot >= Slot_Small_Base
        and then Slot <= Slot_Small_Base + Small_Icon_Kind'Pos (Small_Icon_Kind'Last)
      then
         declare
            Idx : constant Small_Icon_Kind := Small_Icon_Kind'Val (Slot - Slot_Small_Base);
         begin
            return Current_View.Small_Icons (Idx)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Hero_Base
        and then Slot <= Slot_Hero_Base + Hero_Icon_Kind'Pos (Hero_Icon_Kind'Last)
      then
         declare
            Idx : constant Hero_Icon_Kind := Hero_Icon_Kind'Val (Slot - Slot_Hero_Base);
         begin
            return Current_View.Hero_Icons (Idx)'Unchecked_Access;
         end;
      end if;
      return null;
   end Lookup_Icon;

   --  The bar marking a search match at a row's left edge.
   MATCH_MARK_WIDTH : constant := 3;
   --  Rows moved by one wheel step, and the most steps one event counts.
   WHEEL_ROWS : constant := 3;

   --  Captions with program lifetime, borrowed by the combo box models.
   ALL_SERVICES : aliased constant String := "All services";
   ALL_TIME_CAPTION : aliased constant String := "All time";
   LAST_MINUTE_CAPTION : aliased constant String := "Last minute";
   LAST_5_MINUTES_CAPTION : aliased constant String := "Last 5 minutes";
   LAST_15_MINUTES_CAPTION : aliased constant String := "Last 15 minutes";
   LAST_HOUR_CAPTION : aliased constant String := "Last hour";
   ALL_LEVELS : aliased constant String := "All levels";
   DEBUG_UP : aliased constant String := "Debug and above";
   INFO_UP : aliased constant String := "Info and above";
   WARNING_UP : aliased constant String := "Warnings and above";
   ERROR_UP : aliased constant String := "Errors and above";
   CRITICAL_ONLY : aliased constant String := "Critical only";
   type Window_Captions is array (Time_Window) of CB.Text;
   WINDOW_CAPTION : constant Window_Captions :=
     [ALL_TIME_CAPTION'Access, LAST_MINUTE_CAPTION'Access, LAST_5_MINUTES_CAPTION'Access, LAST_15_MINUTES_CAPTION'Access, LAST_HOUR_CAPTION'Access];
   type Level_Captions is array (LR.Severity) of CB.Text;
   LEVEL_CAPTION : constant Level_Captions :=
     [ALL_LEVELS'Access, DEBUG_UP'Access, INFO_UP'Access, WARNING_UP'Access, ERROR_UP'Access,
      CRITICAL_ONLY'Access];
   type Window_Lengths is array (Time_Window) of Unsigned_64;
   WINDOW_MS : constant Window_Lengths := [0, 60_000, 300_000, 900_000, 3_600_000];
   function Column_Of (Name : Column_Name) return Tables.Column_Index is (Column_Name'Pos (Name) + 1);
   function Name_Of_Column (Column : Tables.Column_Index) return Column_Name is
     (Column_Name'Val (Column - 1));

   --  Whether a background is dark: colors beyond the theme have a light
   --  and a dark variant, so they read on either.
   function Dark (Background : Color) return Boolean is
     ((Shift_Right (Unsigned_32 (Background), 16) and 16#FF#) * 3 +
      (Shift_Right (Unsigned_32 (Background), 8) and 16#FF#) * 6 +
      (Unsigned_32 (Background) and 16#FF#) < 128 * 10);
   --  One color per severity.
   function Level_Color (Level : LR.Severity; On : Color) return Color is
     (if Dark (On) then
        (case Level is
            when LR.Trace => 16#7C8696#, when LR.Debug => 16#9AA5B5#,
            when LR.Information => 16#73D0FF#, when LR.Warning => 16#FFCC66#,
            when LR.Error => 16#F28779#, when LR.Critical => 16#FF4D4D#)
      else
        (case Level is
            when LR.Trace => 16#6A7280#, when LR.Debug => 16#4E5866#,
            when LR.Information => 16#0B6BB8#, when LR.Warning => 16#9A6200#,
            when LR.Error => 16#C0392B#, when LR.Critical => 16#B00000#));
   --  Behind the matched text of a search match.
   function Match_Color (On : Color) return Color is
     (if Dark (On) then 16#6B5A1E# else 16#FFE58A#);
   function Source_Color (On : Color) return Color is
     (if Dark (On) then 16#FFCC66# else 16#7A3E9D#);
   function Time_Color (On : Color) return Color is
     (if Dark (On) then 16#9AA5B5# else 16#5A6372#);
   function Level_Label (Level : LR.Severity) return String is
     (case Level is
         when LR.Trace => "TRACE", when LR.Debug => "DEBUG", when LR.Information => "INFO",
         when LR.Warning => "WARN", when LR.Error => "ERROR", when LR.Critical => "CRIT");

   function Image (Value : Natural) return String is
      Text : constant String := Natural'Image (Value);
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;
   function Image64 (Value : Unsigned_64) return String is
      Text : constant String := Unsigned_64'Image (Value);
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image64;
   function Two (Value : Unsigned_64) return String is
     (if Value < 10 then "0" & Image64 (Value) else Image64 (Value));
   function Three (Value : Unsigned_64) return String is
     (if Value < 10 then "00" & Image64 (Value) elsif Value < 100 then "0" & Image64 (Value)
      else Image64 (Value));
   --  Time since boot, as hh:mm:ss.mmm.
   function Uptime (Ms : Unsigned_64) return String is
     (Two (Ms / 3_600_000) & ":" & Two ((Ms / 60_000) mod 60) & ":" & Two ((Ms / 1_000) mod 60) & "." &
      Three (Ms mod 1_000));

   function Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);
   --  Where Needle first occurs in Hay, ignoring case: its first index in
   --  Hay, or 0. An empty Needle occurs nowhere.
   function Find (Hay, Needle : String) return Natural is
   begin
      if Needle'Length = 0 or else Needle'Length > Hay'Length then return 0; end if;
      for Start in Hay'First .. Hay'Last - Needle'Length + 1 loop
         if (for all I in Needle'Range =>
               Lower (Hay (Start + I - Needle'First)) = Lower (Needle (I)))
         then
            return Start;
         end if;
      end loop;
      return 0;
   end Find;
   --  -1, 0 or 1 as Left sorts before, with or after Right, ignoring case.
   function Compare_Text (Left, Right : String) return Integer is
   begin
      for I in 0 .. Natural'Min (Left'Length, Right'Length) - 1 loop
         if Lower (Left (Left'First + I)) /= Lower (Right (Right'First + I)) then
            return (if Lower (Left (Left'First + I)) < Lower (Right (Right'First + I)) then -1 else 1);
         end if;
      end loop;
      return (if Left'Length < Right'Length then -1 elsif Left'Length > Right'Length then 1 else 0);
   end Compare_Text;
   function Compare (Left, Right : Unsigned_64) return Integer is
     (if Left < Right then -1 elsif Left > Right then 1 else 0);

   --  Ring storage, by sequence number.
   function Slot (Sequence : Unsigned_64) return Entry_Slot is
     (Entry_Slot ((Sequence - 1) mod MAXIMUM_RECORDS));
   function Oldest (State : View_State) return Unsigned_64 is
     (State.Next_Sequence - Unsigned_64 (State.Count));
   function At_Sequence (State : View_State; Sequence : Unsigned_64) return Log_Entry is
     (State.Entries (Slot (Sequence)));
   function Shown_Entry (State : View_State; Row : Positive) return Log_Entry is
     (At_Sequence (State, State.Visible (Row)));

   --  The name of Source as it was at Time_Ms (default: now).
   function Name_Of
     (State : View_State; Source : Unsigned_64; Time_Ms : Unsigned_64 := Unsigned_64'Last) return String is
   begin
      for I in 1 .. State.Name_Count loop
         if State.Names (I).Source = Source and then Time_Ms >= State.Names (I).Started then
            return State.Names (I).Name (1 .. State.Names (I).Length);
         end if;
      end loop;
      return "pid " & Image64 (Source);
   end Name_Of;
   --  A node: "local" for this one, else its identity in hex (Short: the
   --  first 8 digits, for the table).
   HEX_DIGITS : constant String := "0123456789abcdef";
   function Hex (Value : Unsigned_64; Digits_Shown : Positive) return String is
      Text : String (1 .. Digits_Shown);
   begin
      for I in Text'Range loop
         Text (I) := HEX_DIGITS (Natural (Shift_Right (Value, 64 - 4 * I) and 16#F#) + 1);
      end loop;
      return Text;
   end Hex;
   function Node_Text (Node : CuBit.Log_Protocol.Node_Id; Short : Boolean := True) return String is
     (if Node = CuBit.Log_Protocol.This_Node then "local"
      elsif Short then Hex (Node.High, 8)
      else Hex (Node.High, 16) & Hex (Node.Low, 16));
   --  A gap as a row: "... N records not retained ..." (LOG-005), and/or
   --  what this viewer lost. UI text is ASCII, so the ellipsis is three dots.
   ELLIPSIS : constant String := "...";
   function Gap_Text (Item : Log_Entry) return String is
     (ELLIPSIS & " " &
      (if Item.Not_Retained > 0 then Image64 (Item.Not_Retained) & " records not retained" else "") &
      (if Item.Not_Retained > 0 and then Item.Lost > 0 then ", " else "") &
      (if Item.Lost > 0 then Image64 (Item.Lost) & " records lost before delivery" else "") &
      " " & ELLIPSIS);
   function Message_Of (Item : Log_Entry) return String is
     (if Item.Kind = Gap_Entry then Gap_Text (Item) else LR.Texts.Text (Item.Item));

   --  The filters, as the controls hold them.
   function Floor (State : View_State) return LR.Severity is
     (LR.Severity'Val (Natural'Max (1, CB.Selection (State.Level)) - 1));
   function Window (State : View_State) return Time_Window is
     (Time_Window'Val (Natural'Max (1, CB.Selection (State.Time)) - 1));
   function Query (State : View_State) return String is (Ed.Content (State.Search));
   function Filtered (State : View_State) return Boolean is
     (Query (State)'Length > 0 or else State.Service_Name_Length > 0 or else
      Window (State) /= All_Time or else Floor (State) /= LR.Trace);
   --  Whether only the search's matches are shown: Only, with a search.
   function Only_Matching (State : View_State) return Boolean is (State.Only and then Query (State)'Length > 0);

   --  Whether the search matches a record: in its message, its source's
   --  name or its node. Gaps never match.
   function Search_Hit (State : View_State; Item : Log_Entry) return Boolean is
     (Item.Kind = Record_Entry and then Query (State)'Length > 0
      and then (Find (LR.Texts.Text (Item.Item), Query (State)) > 0
                or else Find (Name_Of (State, Item.Source, Item.Time_Ms), Query (State)) > 0
                or else Find (Node_Text (Item.Node, Short => False), Query (State)) > 0));

   --  Whether an entry is shown: it passes the level, time and service
   --  filters, and matches the search when only matches are shown. Gaps
   --  show under every filter.
   function Matches (State : View_State; Item : Log_Entry) return Boolean is
   begin
      if Item.Kind = Gap_Entry then
         return True;
      end if;
      declare
         Span : constant Unsigned_64 := WINDOW_MS (Window (State));
      begin
         return LR.Level (Item.Item) >= Floor (State)
           and then (Span = 0 or else Item.Time_Ms >= State.Now_Ms or else State.Now_Ms - Item.Time_Ms <= Span)
           and then (State.Service_Name_Length = 0 or else
                     Name_Of (State, Item.Source, Item.Time_Ms) = State.Service_Name (1 .. State.Service_Name_Length))
           and then (not Only_Matching (State) or else Item.Hit);
      end;
   end Matches;

   --  Table order: the sort column's value, then arrival.
   function Before (State : View_State; Left, Right : Unsigned_64) return Boolean is
      --  In place: entries are large, and sorting compares many.
      A : Log_Entry renames State.Entries (Slot (Left));
      B : Log_Entry renames State.Entries (Slot (Right));
      function Rank (Item : Log_Entry) return Natural is
        (if Item.Kind = Gap_Entry then LR.Severity'Pos (LR.Severity'Last) + 1
         else LR.Severity'Pos (LR.Level (Item.Item)));
      Order : Integer := 0;
   begin
      if State.Columns.Sort_Column > 0 then
         case Name_Of_Column (State.Columns.Sort_Column) is
            when Time_Column => Order := Compare (A.Time_Ms, B.Time_Ms);
            when Node_Column =>
               Order := Compare (A.Node.High, B.Node.High);
               if Order = 0 then
                  Order := Compare (A.Node.Low, B.Node.Low);
               end if;
            when Level_Column => Order := Compare (Unsigned_64 (Rank (A)), Unsigned_64 (Rank (B)));
            when Source_Column =>
               Order := Compare_Text (Name_Of (State, A.Source, A.Time_Ms), Name_Of (State, B.Source, B.Time_Ms));
            when Message_Column => Order := Compare_Text (Message_Of (A), Message_Of (B));
         end case;
      end if;
      if Order = 0 then
         Order := Compare (Left, Right);
      end if;
      return (if State.Columns.Order = Tables.Descending then Order > 0 else Order < 0);
   end Before;

   --  Heap sort of the shown rows into table order.
   procedure Sort (State : in out View_State) is
      Count : constant Natural := State.Position.Count;
      procedure Sift (Start, Last : Positive) is
         Root : Positive := Start;
         Child : Positive;
         Held : Unsigned_64;
      begin
         while Root * 2 <= Last loop
            Child := Root * 2;
            if Child < Last and then Before (State, State.Visible (Child), State.Visible (Child + 1)) then
               Child := Child + 1;
            end if;
            exit when not Before (State, State.Visible (Root), State.Visible (Child));
            Held := State.Visible (Root);
            State.Visible (Root) := State.Visible (Child);
            State.Visible (Child) := Held;
            Root := Child;
         end loop;
      end Sift;
      Held : Unsigned_64;
   begin
      if Count < 2 then return; end if;
      for Start in reverse 1 .. Count / 2 loop
         Sift (Start, Count);
      end loop;
      for Last in reverse 2 .. Count loop
         Held := State.Visible (1);
         State.Visible (1) := State.Visible (Last);
         State.Visible (Last) := Held;
         Sift (1, Last - 1);
      end loop;
   end Sort;

   --  The row showing the newest record.
   function Newest_Row (State : View_State) return Entry_Count is
      Row : Entry_Count := 0;
      Newest : Unsigned_64 := 0;
      By_Time : constant Boolean := State.Columns.Sort_Column = Column_Of (Time_Column);
   begin
      --  Arrival order is time order, ties broken by arrival: no search.
      if State.Position.Count = 0 or else (By_Time and then State.Columns.Order = Tables.Ascending) then
         return State.Position.Count;
      elsif By_Time then
         return 1;
      end if;
      for I in 1 .. State.Position.Count loop
         if State.Visible (I) > Newest then
            Newest := State.Visible (I);
            Row := I;
         end if;
      end loop;
      return Row;
   end Newest_Row;

   --  Following keeps the newest record selected and in view; otherwise
   --  the view stays where it is.
   procedure Settle (State : in out View_State) is
   begin
      if State.Position.Follow then
         VP.Follow_Newest (State.Position, Newest_Row (State));
         State.New_Since_Pause := 0;
      end if;
   end Settle;

   --  The search changed, or what names a source: which records it matches.
   procedure Mark_Hits (State : in out View_State) is
   begin
      State.Revision := State.Revision + 1;
      for Sequence in Oldest (State) .. State.Next_Sequence - 1 loop
         State.Entries (Slot (Sequence)).Hit := Search_Hit (State, State.Entries (Slot (Sequence)));
      end loop;
   end Mark_Hits;

   --  The shown rows again, after a filter or the order changed. The
   --  selection stays on its record, and Reveal (the person's own change)
   --  brings it into view; otherwise the first drawn record stays first.
   procedure Rebuild (State : in out View_State; Reveal : Boolean) is
      Selected_Sequence : constant Unsigned_64 :=
        (if State.Position.Selected in 1 .. State.Position.Count then State.Visible (State.Position.Selected) else 0);
      First_Sequence : constant Unsigned_64 :=
        (if State.Position.Top < State.Position.Count then State.Visible (State.Position.Top + 1) else 0);
      Count, Selected : Entry_Count := 0;
      Top : Entry_Count := State.Position.Top;
   begin
      Mark_Hits (State);
      for Sequence in Oldest (State) .. State.Next_Sequence - 1 loop
         if Matches (State, State.Entries (Slot (Sequence))) then
            Count := Count + 1;
            State.Visible (Count) := Sequence;
         end if;
      end loop;
      State.Position.Count := Count;
      Sort (State);
      for I in 1 .. Count loop
         if State.Visible (I) = Selected_Sequence then
            Selected := I;
         end if;
         if State.Visible (I) = First_Sequence then
            Top := I - 1;
         end if;
      end loop;
      VP.Place (State.Position, Count, Selected, Top);
      if Reveal then
         VP.Reveal (State.Position);
      end if;
      Settle (State);
   end Rebuild;

   --  The service combo box: every distinct name, after "All services".
   procedure Rebuild_Services (State : in out View_State) is
      Chosen : Natural := 1;
   begin
      State.Service_Model := (others => <>);
      State.Service_Model.Count := 1;
      State.Service_Model.Choices (1) := (ALL_SERVICES'Access, True);
      for I in 1 .. State.Service_Count loop
         State.Service_Model.Count := State.Service_Model.Count + 1;
         --  Fixed buffers in the view, borrowed only during synchronous UI calls.
         State.Service_Model.Choices (State.Service_Model.Count) := (State.Captions (I)'Unrestricted_Access, True);
         if State.Service_Name_Length > 0 and then
           State.Captions (I) (1 .. State.Caption_Length (I)) = State.Service_Name (1 .. State.Service_Name_Length)
         then
            Chosen := State.Service_Model.Count;
         end if;
      end loop;
      CB.Sync_Selection (State.Service, State.Service_Model, Chosen);
   end Rebuild_Services;

   procedure Choose_Service (State : in out View_State; Name : String) is
      Length : constant Name_Length := Natural'Min (Name'Length, MAXIMUM_NAME);
   begin
      State.Service_Name := [others => ' '];
      State.Service_Name (1 .. Length) := Name (Name'First .. Name'First + Length - 1);
      State.Service_Name_Length := Length;
      Rebuild_Services (State);
   end Choose_Service;

   procedure Initialize (State : out View_State) is
      Accepted : Boolean;
      Closed : CB.Combo_State;
      Pack : Codec.Pack_View;
      Pack_Status : Codec.Decode_Status;

      procedure Load_Small (Slot : Small_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St : Codec.Decode_Status;
      begin
         if Pack_Status = Codec.OK then
            I.Load_From_Pack_Name
              (State.Small_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (State.Small_Icons (Slot));
            end if;
         else
            I.Clear (State.Small_Icons (Slot));
         end if;
      end Load_Small;

      procedure Load_Hero (Slot : Hero_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St : Codec.Decode_Status;
      begin
         if Pack_Status = Codec.OK then
            I.Load_From_Pack_Name
              (State.Hero_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (State.Hero_Icons (Slot));
            end if;
         else
            I.Clear (State.Hero_Icons (Slot));
         end if;
      end Load_Hero;
   begin
      --  Field by field: the records themselves are only read once stored.
      State.Count := 0;
      State.Next_Sequence := 1;
      State.Name_Count := 0;
      State.Publisher_Count := 0;
      State.Service_Count := 0;
      State.Caption_Length := [others => 0];
      State.Levels := [others => 0];
      State.Lost := 0;
      State.Not_Retained := 0;
      State.Now_Ms := 0;
      Ed.Initialize (State.Search, "", Accepted);
      State.Only := False;
      State.Search_Forward := True;
      State.Service_Name := [others => ' '];
      State.Service_Name_Length := 0;
      State.Service := Closed;
      State.Time := Closed;
      State.Level := Closed;
      State.Keep := Closed;
      State.Keep_Known := False;
      State.Keep_Requested := False;
      State.Keep_Note_Length := 0;
      State.Time_Model := (others => <>);
      for Span in Time_Window loop
         State.Time_Model.Count := State.Time_Model.Count + 1;
         State.Time_Model.Choices (State.Time_Model.Count) := (WINDOW_CAPTION (Span), True);
      end loop;
      CB.Set_Selection (State.Time, State.Time_Model, 1);
      State.Level_Model := (others => <>);
      for Level in LR.Severity loop
         State.Level_Model.Count := State.Level_Model.Count + 1;
         State.Level_Model.Choices (State.Level_Model.Count) := (LEVEL_CAPTION (Level), True);
      end loop;
      CB.Set_Selection (State.Level, State.Level_Model, 1);
      CB.Set_Selection (State.Keep, State.Level_Model, 1);
      Rebuild_Services (State);
      State.Columns :=
        (Count => Column_Name'Pos (Column_Name'Last) + 1,
         Width => [1 => 132, 2 => 68, 3 => 84, 4 => 150, others => 96],
         Minimum => [1 => 130, 2 => 54, 3 => 78, 4 => 84, 5 => 96, others => 32],
         Flexible => Column_Of (Message_Column), Sortable => True, Sort_Column => Column_Of (Time_Column),
         Order => Tables.Ascending,
         Cell_Padding => 5);
      State.Focus := List_Focus;
      State.Position := (others => <>);
      State.New_Since_Pause := 0;
      State.Link := Connecting;
      State.Revision := 0;
      B.Clear (State.Layout);
      TT.Clear (State.Tips);
      MD.Close (State.Help_Dialog);
      State.Activate_Help_ID := Controls.NO_CONTROL;
      State.Pressed_Control := Controls.NO_CONTROL;
      State.Copy_Requested := False;
      State.Notice_Len := 0;
      --  Decode CuBit Isometric icons ONCE at initialization.
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Pack_Status);
      Load_Small (Icon_Play,    "media-play");
      Load_Small (Icon_Pause,   "media-pause");
      Load_Small (Icon_Copy,    "clipboard");
      Load_Small (Icon_Logs,    "logs");
      Load_Small (Icon_Info,    "info");
      Load_Small (Icon_Warning, "warning");
      Load_Small (Icon_Fault,   "fault");
      Load_Hero  (Hero_Stream,  "log-stream");
      Load_Hero  (Hero_Logs,    "logs");
      Load_Hero  (Hero_Info,    "info");
      Load_Hero  (Hero_Warning, "warning");
      Load_Hero  (Hero_Fault,   "fault");
   end Initialize;

   procedure Recompute_Services (State : in out View_State);

   --  A new entry: shown in table order if it passes the filters. Paused,
   --  the view stays on the records it showed.
   procedure Store (State : in out View_State; Item : Log_Entry) is
      Kept : Log_Entry := Item;
      Position : Positive;
      Count : Entry_Count renames State.Position.Count;
   begin
      State.Revision := State.Revision + 1;
      --  A full ring lets its oldest entry go, and with it any row showing it.
      if State.Count = MAXIMUM_RECORDS then
         for I in 1 .. Count loop
            if State.Visible (I) = Oldest (State) then
               State.Visible (I .. Count - 1) := State.Visible (I + 1 .. Count);
               VP.Remove (State.Position, I);
               exit;
            end if;
         end loop;
         State.Count := State.Count - 1;
      end if;
      Kept.Sequence := State.Next_Sequence;
      Kept.Hit := Search_Hit (State, Kept);
      State.Entries (Slot (State.Next_Sequence)) := Kept;
      State.Next_Sequence := State.Next_Sequence + 1;
      State.Count := State.Count + 1;
      if Matches (State, Kept) then
         --  Into table order: after every row it does not sort before.
         Position := Count + 1;
         while Position > 1 and then Before (State, Kept.Sequence, State.Visible (Position - 1)) loop
            Position := Position - 1;
         end loop;
         State.Visible (Position + 1 .. Count + 1) := State.Visible (Position .. Count);
         State.Visible (Position) := Kept.Sequence;
         VP.Insert (State.Position, Position);
         if not State.Position.Follow then
            State.New_Since_Pause := State.New_Since_Pause + 1;
         end if;
      end if;
      Settle (State);
   end Store;

   procedure Add
     (State : in out View_State; Time_Ms : Unsigned_64; Source : Unsigned_64;
      Item : CuBit.Log_Records.Log_Record;
      Node : CuBit.Log_Protocol.Node_Id := CuBit.Log_Protocol.This_Node) is
   begin
      State.Levels (LR.Level (Item)) := State.Levels (LR.Level (Item)) + 1;
      State.Now_Ms := Unsigned_64'Max (State.Now_Ms, Time_Ms);
      if not (for some I in 1 .. State.Publisher_Count => State.Publishers (I).Source = Source)
        and then State.Publisher_Count < MAXIMUM_SOURCES
      then
         State.Publisher_Count := State.Publisher_Count + 1;
         State.Publishers (State.Publisher_Count) := (Source => Source, First_Ms => Time_Ms);
         Recompute_Services (State);
      end if;
      Store (State, (Kind => Record_Entry, Time_Ms => Time_Ms, Source => Source, Node => Node, Item => Item,
                     others => <>));
   end Add;

   procedure Add_Gap
     (State : in out View_State; Lost : Unsigned_64; Not_Retained : Unsigned_64 := 0;
      Source : Unsigned_64 := CuBit.Log_Protocol.Every_Source; Time_Ms : Unsigned_64 := 0) is
   begin
      State.Lost := State.Lost + Lost;
      State.Not_Retained := State.Not_Retained + Not_Retained;
      --  Shown where the records were missing: before the record that
      --  follows, or where the loss was noticed (the latest time seen).
      Store (State, (Kind => Gap_Entry, Lost => Lost, Not_Retained => Not_Retained, Source => Source,
                     Time_Ms => (if Time_Ms = 0 then State.Now_Ms else Time_Ms), others => <>));
   end Add_Gap;

   --  The service choices: every distinct name a publisher's records carry,
   --  sorted alphabetically with named services before any unnamed "pid N".
   procedure Recompute_Services (State : in out View_State) is
      function Is_Bare_Pid (S : String) return Boolean is
        (S'Length >= 5 and then S (S'First .. S'First + 3) = "pid "
         and then S (S'First + 4) in '0' .. '9');

      function Pid_Value (S : String) return Unsigned_64 is
         V : Unsigned_64 := 0;
      begin
         for I in S'First + 4 .. S'Last loop
            exit when S (I) not in '0' .. '9';
            V := V * 10 + Unsigned_64 (Character'Pos (S (I)) - Character'Pos ('0'));
         end loop;
         return V;
      end Pid_Value;

      function Choice_Before (Left, Right : String) return Boolean is
         L_Bare : constant Boolean := Is_Bare_Pid (Left);
         R_Bare : constant Boolean := Is_Bare_Pid (Right);
      begin
         if L_Bare /= R_Bare then
            return not L_Bare;
         elsif L_Bare then
            return Pid_Value (Left) < Pid_Value (Right);
         else
            return Compare_Text (Left, Right) < 0;
         end if;
      end Choice_Before;

      procedure Offer (Text : String) is
      begin
         for I in 1 .. State.Service_Count loop
            if State.Captions (I) (1 .. State.Caption_Length (I)) = Text then
               return;
            end if;
         end loop;
         if Text'Length > 0 and then State.Service_Count < MAXIMUM_SOURCES then
            State.Service_Count := State.Service_Count + 1;
            State.Captions (State.Service_Count) := [others => ' '];
            State.Captions (State.Service_Count) (1 .. Text'Length) := Text;
            State.Caption_Length (State.Service_Count) := Text'Length;
         end if;
      end Offer;

      Before_Count : constant Source_Count := State.Service_Count;
      Before_Caps  : constant Caption_Table := State.Captions;
      Before_Lens  : constant Caption_Lengths := State.Caption_Length;
      Changed      : Boolean := False;
   begin
      State.Service_Count := 0;
      --  Offer known service names first so they are never crowded out by
      --  bare "pid N" entries when many processes have logged.
      for I in 1 .. State.Publisher_Count loop
         declare
            Seen : Publisher_Seen renames State.Publishers (I);
            Now_Name : constant String := Name_Of (State, Seen.Source);
         begin
            if not Is_Bare_Pid (Now_Name) then
               Offer (Now_Name);
            end if;
         end;
      end loop;
      for I in 1 .. State.Publisher_Count loop
         declare
            Seen : Publisher_Seen renames State.Publishers (I);
            Bare : constant String := "pid " & Image64 (Seen.Source);
         begin
            if Name_Of (State, Seen.Source, Seen.First_Ms) = Bare then
               Offer (Bare);
            end if;
         end;
      end loop;
      --  Insertion sort into canonical order (named services A-Z, then pid N).
      for I in 2 .. State.Service_Count loop
         declare
            Cap : constant String (1 .. MAXIMUM_NAME) := State.Captions (I);
            Len : constant Name_Length := State.Caption_Length (I);
            J   : Natural := I;
         begin
            while J > 1
              and then Choice_Before (Cap (1 .. Len),
                                      State.Captions (J - 1) (1 .. State.Caption_Length (J - 1)))
            loop
               State.Captions (J) := State.Captions (J - 1);
               State.Caption_Length (J) := State.Caption_Length (J - 1);
               J := J - 1;
            end loop;
            State.Captions (J) := Cap;
            State.Caption_Length (J) := Len;
         end;
      end loop;
      Changed := State.Service_Count /= Before_Count;
      if not Changed then
         for I in 1 .. State.Service_Count loop
            if State.Caption_Length (I) /= Before_Lens (I)
              or else State.Captions (I) (1 .. State.Caption_Length (I)) /= Before_Caps (I) (1 .. Before_Lens (I))
            then
               Changed := True;
               exit;
            end if;
         end loop;
      end if;
      if Changed then
         Rebuild_Services (State);
      end if;
   end Recompute_Services;

   procedure Name_Source
     (State : in out View_State; Source : Unsigned_64; Name : String; Started : Unsigned_64 := 0) is
      Length : constant Name_Length := Natural'Min (Name'Length, MAXIMUM_NAME);
      Text : constant String := Name (Name'First .. Name'First + Length - 1);
      Index : Natural := 0;
      Published : Boolean := False;
   begin
      --  Only publishers are named: the list of services is who logged.
      for I in 1 .. State.Publisher_Count loop
         Published := Published or else State.Publishers (I).Source = Source;
      end loop;
      if not Published then
         return;
      end if;
      for I in 1 .. State.Name_Count loop
         if State.Names (I).Source = Source then Index := I; end if;
      end loop;
      if Index > 0 and then State.Names (Index).Started = Started and then
        State.Names (Index).Name (1 .. State.Names (Index).Length) = Text
      then
         return;
      end if;
      if Index = 0 then
         if State.Name_Count = MAXIMUM_SOURCES then return; end if;
         State.Name_Count := State.Name_Count + 1;
         Index := State.Name_Count;
      end if;
      State.Names (Index) := (Source => Source, Length => Length, Started => Started, others => <>);
      State.Names (Index).Name (1 .. Length) := Text;
      State.Revision := State.Revision + 1;
      Recompute_Services (State);
      --  A name changes which rows show only through a name filter or
      --  only the search's matches, the order only when sorted by source,
      --  and the search's matches.
      if State.Service_Name_Length > 0 or else Only_Matching (State) or else
        State.Columns.Sort_Column = Column_Of (Source_Column)
      then
         Rebuild (State, Reveal => False);
      elsif Query (State)'Length > 0 then
         Mark_Hits (State);
      end if;
   end Name_Source;

   procedure Set_Connection (State : in out View_State; Value : Connection) is
   begin
      if State.Link /= Value then
         State.Revision := State.Revision + 1;
      end if;
      State.Link := Value;
   end Set_Connection;

   procedure Set_Kept (State : in out View_State; Level : LR.Severity) is
   begin
      if not State.Keep_Known or else CB.Selection (State.Keep) /= LR.Severity'Pos (Level) + 1 then
         State.Revision := State.Revision + 1;
      end if;
      State.Keep_Known := True;
      --  Leave an open popup, or a change on its way, alone.
      if not CB.Is_Open (State.Keep) and then not State.Keep_Requested then
         CB.Set_Selection (State.Keep, State.Level_Model, LR.Severity'Pos (Level) + 1);
      end if;
   end Set_Kept;

   procedure Set_Keep_Refused (State : in out View_State; Reason : String) is
      Length : constant Natural := Natural'Min (Reason'Length, MAXIMUM_NOTE);
   begin
      State.Keep_Note (1 .. Length) := Reason (Reason'First .. Reason'First + Length - 1);
      State.Revision := State.Revision + 1;
      State.Keep_Note_Length := Length;
   end Set_Keep_Refused;

   procedure Take_Keep_Request
     (State : in out View_State; Level : out CuBit.Log_Records.Severity; Requested : out Boolean) is
   begin
      Requested := State.Keep_Requested;
      Level := State.Keep_Request;
      State.Keep_Requested := False;
      if Requested then
         State.Keep_Note_Length := 0;
      end if;
   end Take_Keep_Request;

   procedure Take_Copy_Request (State : in out View_State; Requested : out Boolean) is
   begin
      Requested := State.Copy_Requested;
      State.Copy_Requested := False;
   end Take_Copy_Request;

   procedure Set_Notice (State : in out View_State; Text : String) is
      N : constant Natural := Natural'Min (Text'Length, State.Notice'Length);
   begin
      State.Notice_Len := N;
      if N > 0 then
         State.Notice (1 .. N) := Text (Text'First .. Text'First + N - 1);
      end if;
      State.Revision := State.Revision + 1;
   end Set_Notice;

   procedure Clear_Notice (State : in out View_State) is
   begin
      if State.Notice_Len > 0 then
         State.Notice_Len := 0;
         State.Revision := State.Revision + 1;
      end if;
   end Clear_Notice;

   procedure Set_Time (State : in out View_State; Now_Ms : Unsigned_64) is
      Span : constant Unsigned_64 := WINDOW_MS (Window (State));
      Expired : Boolean := False;
   begin
      State.Now_Ms := Unsigned_64'Max (State.Now_Ms, Now_Ms);
      if Span > 0 then
         for I in 1 .. State.Position.Count loop
            declare
               Item : Log_Entry renames State.Entries (Slot (State.Visible (I)));
            begin
               Expired := Expired or else
                 (Item.Kind = Record_Entry and then State.Now_Ms > Item.Time_Ms and then
                  State.Now_Ms - Item.Time_Ms > Span);
            end;
         end loop;
         if Expired then
            Rebuild (State, Reveal => False);
         end if;
      end if;
   end Set_Time;

   --  Moving by hand pauses following; End resumes it.
   procedure Move (State : in out View_State; Rows : VP.Row_Delta) is
   begin
      if State.Position.Count > 0 then
         VP.Move (State.Position, Rows);
      end if;
   end Move;
   --  Following again: the newest record selected and in view.
   procedure Resume (State : in out View_State) is
   begin
      State.Position.Follow := True;
      Settle (State);
   end Resume;
   procedure Toggle_Follow (State : in out View_State) is
   begin
      if State.Position.Follow then
         State.Position.Follow := False;
      else
         Resume (State);
      end if;
   end Toggle_Follow;

   --  The search's matches among the shown rows, by row.
   function Row_Hits (State : View_State) return VP.Hit_Flags is
   begin
      return Hits : VP.Hit_Flags := [others => False] do
         for Row in 1 .. State.Position.Count loop
            Hits (Row) := Shown_Entry (State, Row).Hit;
         end loop;
      end return;
   end Row_Hits;
   --  To the next match after the selection (Forward) or before it,
   --  wrapping; Here also takes the selected row itself.
   procedure Go_To_Match (State : in out View_State; Forward : Boolean; Here : Boolean := False) is
      Selected : constant Entry_Count := State.Position.Selected;
      From : constant Entry_Count :=
        (if not Here or else Selected = 0 then Selected
         elsif Forward then Selected - 1
         elsif Selected < State.Position.Count then Selected + 1 else 0);
      Found : constant Entry_Count := VP.Next_Match (Row_Hits (State), State.Position.Count, From, Forward);
   begin
      if Found > 0 then
         VP.Show_Match (State.Position, Found);
      end if;
   end Go_To_Match;
   --  The search text changed: its matches marked, and the selection on
   --  the nearest one at or after it; while following, the newest match.
   procedure Search_Changed (State : in out View_State) is
   begin
      if State.Only then
         Rebuild (State, Reveal => True);
      else
         Mark_Hits (State);
      end if;
      if Query (State)'Length = 0 then
         State.Search_Forward := True;
      else
         if State.Position.Follow then
            --  The newest record leads the table only when sorted newest first.
            State.Search_Forward := Newest_Row (State) <= 1;
         end if;
         Go_To_Match (State, Forward => State.Search_Forward, Here => True);
      end if;
   end Search_Changed;
   procedure Toggle_Only (State : in out View_State) is
   begin
      State.Only := not State.Only;
      if Query (State)'Length > 0 then
         Rebuild (State, Reveal => True);
      end if;
   end Toggle_Only;

   procedure Clear_Filters (State : in out View_State) is
      Accepted : Boolean;
   begin
      Ed.Initialize (State.Search, "", Accepted);
      State.Only := False;
      State.Search_Forward := True;
      State.Service_Name_Length := 0;
      Rebuild_Services (State);
      CB.Set_Selection (State.Time, State.Time_Model, 1);
      CB.Set_Selection (State.Level, State.Level_Model, 1);
      Rebuild (State, Reveal => True);
   end Clear_Filters;

   --  A combo box's new selection takes effect.
   procedure Apply_Service (State : in out View_State) is
      Choice : constant Natural := CB.Selection (State.Service);
   begin
      if Choice <= 1 then
         State.Service_Name_Length := 0;
      else
         State.Service_Name := State.Captions (Choice - 1);
         State.Service_Name_Length := State.Caption_Length (Choice - 1);
      end if;
      Rebuild (State, Reveal => True);
   end Apply_Service;

   procedure Dismiss_Popups (State : in out View_State) is
   begin
      CB.Dismiss (State.Service);
      CB.Dismiss (State.Time);
      CB.Dismiss (State.Level);
      CB.Dismiss (State.Keep);
   end Dismiss_Popups;

   procedure Handle
     (State : in out View_State; Item : Event; Map : in out Controls.Control_Map; Redraw : out Boolean)
   is
      Changed, Handled : Boolean := False;
      Rows : constant VP.Page_Rows := State.Position.Rows;

      --  The keep box's choice goes to the platform, which asks logstore.
      procedure Request_Keep is
      begin
         State.Keep_Requested := True;
         State.Keep_Request := LR.Severity'Val (Natural'Max (1, CB.Selection (State.Keep)) - 1);
      end Request_Keep;
      --  Keys for the focused combo box.
      procedure Combo_Key (Combo : in out CB.Combo_State; Model : CB.Model; Key : CB.Key; Letter : Character := ' ') is
      begin
         CB.Handle_Key (Combo, Model, Key, Changed, Handled, Letter);
      end Combo_Key;
      procedure Focused_Combo_Key (Key : CB.Key; Letter : Character := ' ') is
      begin
         case State.Focus is
            when Service_Focus =>
               Combo_Key (State.Service, State.Service_Model, Key, Letter);
               if Changed then Apply_Service (State); end if;
            when Time_Focus =>
               Combo_Key (State.Time, State.Time_Model, Key, Letter);
               if Changed then Rebuild (State, Reveal => True); end if;
            when Level_Focus =>
               Combo_Key (State.Level, State.Level_Model, Key, Letter);
               if Changed then Rebuild (State, Reveal => True); end if;
            when Keep_Focus =>
               Combo_Key (State.Keep, State.Level_Model, Key, Letter);
               if Changed then Request_Keep; end if;
            when List_Focus | Search_Focus => null;
         end case;
      end Focused_Combo_Key;
      function Focused_Open return Boolean is
        (case State.Focus is
            when Service_Focus => CB.Is_Open (State.Service),
            when Time_Focus => CB.Is_Open (State.Time),
            when Level_Focus => CB.Is_Open (State.Level),
            when Keep_Focus => CB.Is_Open (State.Keep),
            when List_Focus | Search_Focus => False);

      procedure Edit_Search is
         Edited : Boolean := False;
      begin
         case Item.Key is
            when Left => Ed.Move (State.Search, (if Item.Control then Ed.Move_Word_Left else Ed.Move_Left), Item.Shift);
            when Right =>
               Ed.Move (State.Search, (if Item.Control then Ed.Move_Word_Right else Ed.Move_Right), Item.Shift);
            when Home => Ed.Move (State.Search, Ed.Move_Start, Item.Shift);
            when End_Key => Ed.Move (State.Search, Ed.Move_End, Item.Shift);
            when Backspace => Ed.Backspace (State.Search, Edited);
            when Delete => Ed.Delete_Forward (State.Search, Edited);
            --  Enter: the next match (Shift: the previous); the field keeps focus.
            when Enter => Go_To_Match (State, Forward => not Item.Shift);
            when Down => State.Focus := List_Focus;
            when Escape =>
               if Query (State)'Length > 0 then
                  Ed.Select_All (State.Search);
                  Ed.Backspace (State.Search, Edited);
               else
                  State.Focus := List_Focus;
               end if;
            when others => Redraw := False;
         end case;
         if Edited then Search_Changed (State); end if;
      end Edit_Search;

      --  Which combo box a control belongs to, if any.
      type Combo_Name is (No_Combo, Service_Combo, Time_Combo, Level_Combo, Keep_Combo);
      function Owner (Target : Controls.Control_ID) return Combo_Name is
        (if CB.Is_Combo_Control (SERVICE_BASE, Target) then Service_Combo
         elsif CB.Is_Combo_Control (TIME_BASE, Target) then Time_Combo
         elsif CB.Is_Combo_Control (LEVEL_BASE, Target) then Level_Combo
         elsif CB.Is_Combo_Control (KEEP_BASE, Target) then Keep_Combo
         else No_Combo);
      procedure Pointer_To (Combo : Combo_Name; Target : Controls.Control_ID) is
      begin
         case Combo is
            when Service_Combo =>
               CB.Handle_Pointer (State.Service, State.Service_Model, Map, SERVICE_BASE, Target, Item.Action,
                                  Changed, Handled);
               if Changed then Apply_Service (State); end if;
            when Time_Combo =>
               CB.Handle_Pointer (State.Time, State.Time_Model, Map, TIME_BASE, Target, Item.Action, Changed, Handled);
               if Changed then Rebuild (State, Reveal => True); end if;
            when Level_Combo =>
               CB.Handle_Pointer (State.Level, State.Level_Model, Map, LEVEL_BASE, Target, Item.Action,
                                  Changed, Handled);
               if Changed then Rebuild (State, Reveal => True); end if;
            when Keep_Combo =>
               CB.Handle_Pointer (State.Keep, State.Level_Model, Map, KEEP_BASE, Target, Item.Action,
                                  Changed, Handled, Enabled => State.Keep_Known);
               if Changed then Request_Keep; end if;
            when No_Combo => null;
         end case;
      end Pointer_To;
      function Open_Combo return Combo_Name is
        (if CB.Is_Open (State.Service) then Service_Combo
         elsif CB.Is_Open (State.Time) then Time_Combo
         elsif CB.Is_Open (State.Level) then Level_Combo
         elsif CB.Is_Open (State.Keep) then Keep_Combo else No_Combo);
      Tip_Dmg : Rect;
   begin
      Redraw := True;
      if MD.Is_Open (State.Help_Dialog) then
         declare
            Ans : MD.Answer := MD.No_Answer;
            function Key_Chord (Name : Key_Name; Shift, Control : Boolean) return K.Chord is
               Key_Val : constant K.Key :=
                 (case Name is
                     when Escape => K.Escape,
                     when Enter => K.Enter,
                     when Space => K.Space,
                     when Tab => K.Tab,
                     when Left => K.Left,
                     when Right => K.Right,
                     when Up => K.Up,
                     when Down => K.Down,
                     when others => K.Unknown);
               Mods : K.Modifier_Set := K.No_Modifiers;
            begin
               Mods (K.Shift) := Shift;
               Mods (K.Ctrl) := Control;
               return (Modifiers => Mods, Pressed => Key_Val);
            end Key_Chord;
         begin
            case Item.Kind is
               when Key_Event =>
                  MD.Handle_Key (State.Help_Dialog, Key_Chord (Item.Key, Item.Shift, Item.Control), Ans);
               when Pointer_Event =>
                  MD.Handle_Pointer (State.Help_Dialog, Item.Action, Item.X, Item.Y, Ans);
               when Resize =>
                  Settle (State);
               when others =>
                  null;
            end case;
            pragma Unreferenced (Ans);
            return;
         end;
      end if;

      if Item.Kind /= Pointer_Event or else Item.Action /= Controls.Pointer_Move then
         TT.Dismiss (State.Tip, Tip_Dmg);
         if Item.Kind /= Resize then
            State.Notice_Len := 0;
         end if;
      end if;

      case Item.Kind is
         when Resize => Settle (State);
         when Text_Event =>
            --  / reaches the search field from anywhere outside it.
            if Item.Character_Value = '/' and then State.Focus /= Search_Focus then
               Dismiss_Popups (State);
               State.Focus := Search_Focus;
               return;
            end if;
            case State.Focus is
               when Search_Focus =>
                  if Item.Character_Value in ' ' .. '~' then
                     Ed.Insert (State.Search, [1 => Item.Character_Value], Changed);
                     if Changed then Search_Changed (State); end if;
                  end if;
               when Service_Focus | Time_Focus | Level_Focus | Keep_Focus =>
                  Focused_Combo_Key (CB.Type_Character, Item.Character_Value);
               when List_Focus =>
                  case Item.Character_Value is
                     when '1' .. '6' =>
                        CB.Set_Selection
                          (State.Level, State.Level_Model,
                           Character'Pos (Item.Character_Value) - Character'Pos ('1') + 1);
                        Rebuild (State, Reveal => True);
                     when 's' =>
                        --  Only the selected record's service, or every service again.
                        if State.Service_Name_Length > 0 then
                           Choose_Service (State, "");
                        elsif State.Position.Selected in 1 .. State.Position.Count and then
                          Shown_Entry (State, State.Position.Selected).Kind = Record_Entry
                        then
                           Choose_Service
                             (State, Name_Of (State, Shown_Entry (State, State.Position.Selected).Source,
                                              Shown_Entry (State, State.Position.Selected).Time_Ms));
                        end if;
                        Rebuild (State, Reveal => True);
                     when 'f' => Toggle_Follow (State);
                     --  As in less and vi: the next and previous match.
                     when 'n' => Go_To_Match (State, Forward => True);
                     when 'N' => Go_To_Match (State, Forward => False);
                     when 'o' => Toggle_Only (State);
                     when others => Redraw := False;
                  end case;
            end case;
         when Key_Event =>
            if Item.Key = F3 then
               --  The next match (Shift: the previous), from anywhere.
               Go_To_Match (State, Forward => not Item.Shift);
            elsif Item.Key = Tab then
               Dismiss_Popups (State);
               State.Focus :=
                 (if Item.Shift then
                    (if State.Focus = Focus_Target'First then Focus_Target'Last else Focus_Target'Pred (State.Focus))
                  else
                    (if State.Focus = Focus_Target'Last then Focus_Target'First else Focus_Target'Succ (State.Focus)));
            else
               case State.Focus is
                  when Search_Focus => Edit_Search;
                  when Service_Focus | Time_Focus | Level_Focus | Keep_Focus =>
                     case Item.Key is
                        when Up => Focused_Combo_Key (CB.Up);
                        when Down => Focused_Combo_Key ((if Item.Control then CB.Toggle else CB.Down));
                        when Home => Focused_Combo_Key (CB.Home);
                        when End_Key => Focused_Combo_Key (CB.End_Key);
                        when Enter | Space =>
                           Focused_Combo_Key ((if Focused_Open then CB.Commit else CB.Toggle));
                        when Escape =>
                           if Focused_Open then Focused_Combo_Key (CB.Cancel); else State.Focus := List_Focus; end if;
                        when others => Redraw := False;
                     end case;
                  when List_Focus =>
                     case Item.Key is
                        when Up => Move (State, -1);
                        when Down => Move (State, 1);
                        when Page_Up => Move (State, -Rows);
                        when Page_Down => Move (State, Rows);
                        when Home => Move (State, -State.Position.Count);
                        when End_Key => Resume (State);
                        when Enter =>
                           if Query (State)'Length > 0 then
                              Go_To_Match (State, Forward => not Item.Shift);
                           else
                              Redraw := False;
                           end if;
                        when Escape => Clear_Filters (State);
                        when others => Redraw := False;
                     end case;
               end case;
            end if;
         when Wheel =>
            if Open_Combo /= No_Combo then
               case Open_Combo is
                  when Service_Combo => CB.Handle_Wheel (State.Service, State.Service_Model, Item.Steps, Handled);
                  when Time_Combo => CB.Handle_Wheel (State.Time, State.Time_Model, Item.Steps, Handled);
                  when Level_Combo => CB.Handle_Wheel (State.Level, State.Level_Model, Item.Steps, Handled);
                  when Keep_Combo => CB.Handle_Wheel (State.Keep, State.Level_Model, Item.Steps, Handled);
                  when No_Combo => null;
               end case;
            else
               --  The records' scroll container takes the wheel (UI-035).
               declare
                  Taken : Boolean;
                  Wheel_Damage : Rect;
               begin
                  Controls.Route_Wheel (Map, Item.X, Item.Y, Item.Steps, Taken, Wheel_Damage);
                  Redraw := Taken;
               end;
            end if;
         when Pointer_Event =>
            declare
               Target : constant Controls.Control_ID := Controls.Hit (Map, Item.X, Item.Y);
               Opened : constant Combo_Name := Open_Combo;
            begin
               --  An open popup takes the press outside it, and closes.
               if Item.Action = Controls.Pointer_Press and then Opened /= No_Combo and then Owner (Target) /= Opened then
                  Pointer_To (Opened, Target);
                  return;
               end if;
               if Owner (Target) /= No_Combo then
                  Pointer_To (Owner (Target), Target);
                  if Item.Action = Controls.Pointer_Press then
                     State.Focus :=
                       (case Owner (Target) is
                           when Service_Combo => Service_Focus, when Time_Combo => Time_Focus,
                           when Level_Combo => Level_Focus, when Keep_Combo => Keep_Focus,
                           when No_Combo => List_Focus);
                  end if;
                  return;
               elsif Opened /= No_Combo then
                  Pointer_To (Opened, Target);
               end if;
               if Item.Action = Controls.Pointer_Press then
                  State.Pressed_Control := Target;
                  if Target = SEARCH_ID then
                     State.Focus := Search_Focus;
                     Ed.Move (State.Search, Ed.Move_End);
                  elsif State.Focus = Search_Focus then
                     State.Focus := List_Focus;
                  end if;
               elsif Item.Action = Controls.Pointer_Release then
                  declare
                     Was_Pressed : constant Controls.Control_ID := State.Pressed_Control;
                  begin
                     State.Pressed_Control := Controls.NO_CONTROL;
                     Tables.Handle_Header_Release (State.Columns, Map, COLUMNS_BASE, Target, Changed);
                     if Changed then
                        Rebuild (State, Reveal => True);
                     elsif Target = FOLLOW_ID
                       and then (Controls.Take_Activated (Map, Target) or else Was_Pressed = FOLLOW_ID)
                     then
                        Toggle_Follow (State);
                     elsif Target = COPY_ID
                       and then (Controls.Take_Activated (Map, Target) or else Was_Pressed = COPY_ID)
                     then
                        State.Copy_Requested := True;
                     elsif Target in HELP_DETAIL_ID | HELP_RETENTION_ID
                       and then Was_Pressed = Target
                     then
                        State.Activate_Help_ID := Target;
                     elsif Target = ONLY_ID and then Controls.Take_Activated (Map, Target) then
                        Toggle_Only (State);
                     elsif Target = CLEAR_ID and then Controls.Take_Activated (Map, Target) then
                        Clear_Filters (State);
                     elsif Target >= ROW_FIRST and then Controls.Take_Activated (Map, Target) then
                        if State.Position.Top + (Target - ROW_FIRST) + 1 <= State.Position.Count then
                           State.Focus := List_Focus;
                           VP.Select_Row (State.Position, State.Position.Top + (Target - ROW_FIRST) + 1);
                        end if;
                     else
                        Redraw := Item.Action /= Controls.Pointer_Move;
                     end if;
                  end;
               else
                  Redraw := Opened /= No_Combo;
               end if;
            end;
      end case;
   end Handle;

   function Column_Title (Column : Tables.Column_Index) return String is
     (case Name_Of_Column (Column) is
         when Time_Column => "Time", when Node_Column => "Node", when Level_Column => "Level",
         when Source_Column => "Source", when Message_Column => "Message");
   procedure Header is new Tables.Columns_Header (Column_Title);

   --  The search's matches, for the status bar right summary.
   function Match_Summary (State : View_State) return String is
      Total : constant Natural := Match_Count (State);
      Index : constant Natural := Match_Index (State);
   begin
      if Query (State)'Length = 0 then
         return "";
      elsif Total = 0 then
         return "no matches";
      elsif Index > 0 then
         return "match " & Image (Index) & " of " & Image (Total)
                & (if Only_Matching (State) then " (only)" else "");
      else
         return Image (Total) & (if Total = 1 then " match" else " matches");
      end if;
   end Match_Summary;

   procedure Draw_Wrapped_Code_Well
     (State : View_State; C : Canvas; Body_R : Rect; Colors : Theme; Compact : Boolean)
   is
      Inner : constant Rect :=
        (Body_R.x + M.Space_S + 2, Body_R.y + M.Space_XS + 2,
         (if Body_R.w > 2 * (M.Space_S + 2) then Body_R.w - 2 * (M.Space_S + 2) else 0),
         (if Body_R.h > 2 * (M.Space_XS + 2) then Body_R.h - 2 * (M.Space_XS + 2) else 0));
      CW : constant Positive := Positive'Max (1, Code_Text_Width ("0"));
      Step : constant Positive := Positive'Max (Code_Text_Height + 2, M.Line_Height);
      Max_Lines : constant Natural := (if Inner.h >= Code_Text_Height then Inner.h / Step else 0);
      Columns : constant Positive := Positive'Max (1, Inner.w / CW);
      Text_C : constant Canvas := With_Clip (C, Inner);
      Line : Natural := 0;

      procedure Draw_Wrapped_UI (Text : String; Ink : Color) is
         Pos : Positive := Text'First;
         Max_W : constant Natural := Inner.w;
      begin
         while Pos <= Text'Last and then Line < Max_Lines loop
            while Pos <= Text'Last and then Text (Pos) = ' ' loop
               Pos := Pos + 1;
            end loop;
            exit when Pos > Text'Last;
            declare
               Best_End : Natural := Pos;
               Last_Space : Natural := 0;
               Scan : Positive := Pos;
            begin
               while Scan <= Text'Last loop
                  exit when UI_Text_Width (Text (Pos .. Scan)) > Max_W and then Scan > Pos;
                  Best_End := Scan;
                  if Text (Scan) = ' ' then
                     Last_Space := Scan;
                  end if;
                  Scan := Scan + 1;
               end loop;
               if Scan <= Text'Last and then Last_Space > Pos then
                  Best_End := Last_Space - 1;
               end if;
               Draw_UI_Text (Text_C, Inner.x, Inner.y + Line * Step, Text (Pos .. Best_End), Ink, Colors.field);
               Line := Line + 1;
               Pos := Best_End + 1;
            end;
         end loop;
      end Draw_Wrapped_UI;
   begin
      if Is_Empty (Body_R) then
         return;
      end if;
      Draw_Sunken_Box (C, Body_R, Colors.field, Colors);
      if Is_Empty (Inner) or else Max_Lines = 0 then
         return;
      end if;

      if State.Position.Selected not in 1 .. State.Position.Count then
         Draw_Wrapped_UI
           ("Select a record in the log table to inspect its full message and structured fields.",
            Colors.muted);
         return;
      end if;

      declare
         E : constant Log_Entry := Shown_Entry (State, State.Position.Selected);
      begin
         if E.Kind = Gap_Entry then
            Draw_Wrapped_UI
              ((if E.Not_Retained > 0
                then Image64 (E.Not_Retained) & " records of " & Name_Of (State, E.Source, E.Time_Ms)
                     & " were not retained (logstore retention ceiling reached)."
                     & (if E.Lost > 0 then " " else "")
                else "")
               & (if E.Lost > 0
                  then Image64 (E.Lost) & " records were lost before delivery to this viewer."
                  else ""),
               Level_Color (LR.Error, Colors.field));
            return;
         end if;

         declare
            Text : constant String := LR.Texts.Text (E.Item);
            Has_Fields : constant Boolean := LR.Field_Total (E.Item) > 0;
            Msg_Cap : constant Natural :=
              (if Compact then 1
               elsif Has_Fields and then Max_Lines > 1 then Max_Lines - 1
               else Max_Lines);
            First : Natural := Text'First;
         begin
            while First <= Text'Last and then Line < Msg_Cap loop
               Draw_Code_Text
                 (Text_C, Inner.x, Inner.y + Line * Step,
                  Text (First .. Natural'Min (Text'Last, First + Columns - 1)),
                  Colors.text, Colors.field);
               First := First + Columns;
               Line := Line + 1;
            end loop;
         end;

         if LR.Field_Total (E.Item) > 0 and then Line < Max_Lines then
            declare
               Fields : String (1 .. 256) := [others => ' '];
               Length : Natural := 0;
               procedure Put (S : String) is
               begin
                  if Length + S'Length <= Fields'Length then
                     Fields (Length + 1 .. Length + S'Length) := S;
                     Length := Length + S'Length;
                  end if;
               end Put;
            begin
               for Idx in 1 .. LR.Field_Total (E.Item) loop
                  declare
                     F : constant LR.Field := LR.Field_At (E.Item, Idx);
                  begin
                     Put ((if Length = 0 then "" else "  ") & LR.Texts.Name (F) & "=");
                     case LR.Kind (F) is
                        when LR.Signed_Integer =>
                           declare
                              V : constant String := Integer_64'Image (LR.Signed_Value (F));
                           begin
                              Put ((if V (V'First) = ' ' then V (V'First + 1 .. V'Last) else V));
                           end;
                        when LR.Unsigned_Integer => Put (Image64 (LR.Value (F)));
                        when LR.Duration_Microseconds => Put (Image64 (LR.Value (F)) & "us");
                        when LR.Truth => Put ((if LR.Value (F) /= 0 then "true" else "false"));
                     end case;
                  end;
               end loop;
               if Length > 0 then
                  Draw_Code_Text
                    (Text_C, Inner.x, Inner.y + Line * Step,
                     Fields (1 .. Natural'Min (Length, Columns)),
                     Source_Color (Colors.field), Colors.field);
               end if;
            end;
         end if;
      end;
   end Draw_Wrapped_Code_Well;

   procedure Render
     (State : aliased in out View_State; C : CuBit.UI.Canvas; Bounds : CuBit.UI.Rect;
      UI : in out CuBit.UI.State.UI_State; Map : in out Controls.Control_Map;
      Colors : CuBit.UI.Theme := CuBit.UI.Current_Theme)
   is
      function Trimmed_Service_Width return Natural is
         Best : Natural := UI_Text_Width (ALL_SERVICES);
      begin
         for Idx in 1 .. State.Service_Count loop
            Best := Natural'Max
              (Best, UI_Text_Width (State.Captions (Idx) (1 .. State.Caption_Length (Idx))));
         end loop;
         return Natural'Max (128, Natural'Min (184, Best + 36));
      end Trimmed_Service_Width;

      Inner_TB_W : constant Natural :=
        (if Bounds.w > 4 * M.Space_M then Bounds.w - 4 * M.Space_M else Bounds.w);
      Svc_W : constant Natural := Natural'Min (Inner_TB_W, Trimmed_Service_Width);
      Tim_W : constant Natural :=
        Natural'Min (Inner_TB_W, CB.Preferred_Width (State.Time_Model, 126));
      Lvl_W : constant Natural :=
        Natural'Min (Inner_TB_W, CB.Preferred_Width (State.Level_Model, 148));
      Keep_W : constant Natural :=
        Natural'Min ((if Bounds.w > 60 then Bounds.w - 60 else Bounds.w),
                     CB.Preferred_Width (State.Level_Model, 148));
      --  Search width adapts cleanly so wide windows keep everything on one
      --  toolbar row while narrow windows wrap via Flow_Row without truncation.
      Toolbar_Fixed_W : constant Natural := Svc_W + Tim_W + Lvl_W + 250;
      Search_W : constant Natural :=
        (if Bounds.w >= 940 and then Inner_TB_W > Toolbar_Fixed_W + 150
         then Natural'Min (420, Inner_TB_W - Toolbar_Fixed_W)
         elsif Bounds.w >= 640
         then Natural'Min (210, Inner_TB_W)
         else Natural'Min (168, Inner_TB_W));

      Compact_Height : constant Boolean := Bounds.h < 440;
      Detail_Body_H : constant Natural :=
        (if Compact_Height then M.Line_Height + 8
         elsif Bounds.h < 640 then 2 * M.Line_Height + 10
         else 3 * M.Line_Height + 10);

      Has_Selection : constant Boolean := State.Position.Selected in 1 .. State.Position.Count;
      Selected_Is_Gap : constant Boolean :=
        Has_Selection and then Shown_Entry (State, State.Position.Selected).Kind = Gap_Entry;
      Selected_Level : constant LR.Severity :=
        (if Has_Selection and then not Selected_Is_Gap
         then LR.Level (Shown_Entry (State, State.Position.Selected).Item)
         else LR.Information);
      Detail_Is_Exception : constant Boolean :=
        Selected_Is_Gap or else (Has_Selection and then Selected_Level >= LR.Warning);
      Detail_Hero : constant Hero_Icon_Kind :=
        (if not Has_Selection then Hero_Stream
         elsif Selected_Is_Gap or else Selected_Level >= LR.Error then Hero_Fault
         elsif Selected_Level = LR.Warning then Hero_Warning
         else Hero_Info);
      Detail_Title : constant String :=
        (if not Has_Selection then "No Record Selected"
         elsif Selected_Is_Gap then "Dropped Records"
         else Name_Of (State, Shown_Entry (State, State.Position.Selected).Source,
                       Shown_Entry (State, State.Position.Selected).Time_Ms));
      Detail_Badge_Label : constant String :=
        (if Selected_Is_Gap then "Gap"
         elsif Selected_Level = LR.Critical then "Critical"
         elsif Selected_Level = LR.Error then "Error"
         else "Warning");
      Detail_Plain_Level : constant String :=
        (case Selected_Level is
            when LR.Trace => "Trace",
            when LR.Debug => "Debug",
            when LR.Information => "Info",
            when others => "");
      Detail_Origin_Text : constant String :=
        (if not Has_Selection then ""
         elsif Selected_Is_Gap then
           Uptime (Shown_Entry (State, State.Position.Selected).Time_Ms)
           & "  ·  " & Name_Of (State, Shown_Entry (State, State.Position.Selected).Source,
                                Shown_Entry (State, State.Position.Selected).Time_Ms)
         else
           Uptime (Shown_Entry (State, State.Position.Selected).Time_Ms)
           & "  ·  " & Node_Text (Shown_Entry (State, State.Position.Selected).Node, Short => Bounds.w < 720)
           & "  ·  pid " & Image64 (Shown_Entry (State, State.Position.Selected).Source));

      Table_Box, Search_Box, Service_Box, Time_Box, Level_Box, Keep_Box, Body_Box, Status_Box : Rect;
      Widget : Widget_Result;
      function Pointer_In (Area : Rect) return Boolean is
        (UI.pointer.enabled and then Point_In_Rect (UI.pointer.x, UI.pointer.y, Area));
   begin
      CuBit.UI.State.Begin_Frame (UI);
      Controls.Clear (Map);
      TT.Clear (State.Tips);
      Fill_Rect (C, Bounds, Colors.face);

      --  1. Build canonical CuBit.UI.Boxes tree.
      B.Clear (State.Layout);
      B.Begin_App_Shell (State.Layout, Margin => M.Space_M, Spacing => M.Space_S);
         --  Toolbar: responsive Flow_Row so narrow widths wrap cleanly with zero overlaps.
         B.Begin_Toolbar
           (State.Layout, Id => TOOLBAR_BOX_ID,
            Spacing => M.Space_S, Pad_X => M.Space_M, Pad_Y => M.Space_S + 1);
            B.Begin_Flow_Row
              (State.Layout, Spacing => M.Space_S, Row_Spacing => M.Space_S,
               Align => B.Align_Center, Width_Growth => B.Fill);
               B.Add_Block
                 (State.Layout, SEARCH_ID,
                  B.Fixed_Hint (Search_W),
                  B.Fixed_Hint (CONTROL_HEIGHT));
               B.Add_Block
                 (State.Layout, SERVICE_BASE,
                  B.Fixed_Hint (Svc_W),
                  B.Fixed_Hint (CONTROL_HEIGHT));
               B.Add_Block
                 (State.Layout, TIME_BASE,
                  B.Fixed_Hint (Tim_W),
                  B.Fixed_Hint (CONTROL_HEIGHT));
               B.Add_Block
                 (State.Layout, LEVEL_BASE,
                  B.Fixed_Hint (Lvl_W),
                  B.Fixed_Hint (CONTROL_HEIGHT));
               B.Add_Button
                 (State.Layout,
                  (if State.Only then "All" else "Only"),
                  ONLY_ID,
                  Enabled => Query (State)'Length > 0);
               B.Add_Button
                 (State.Layout, "Clear", CLEAR_ID,
                  Enabled => Filtered (State));
               BR.Add_Icon_Button
                 (State.Layout,
                  (if State.Position.Follow then "Pause" else "Follow"),
                  FOLLOW_ID,
                  Icon_Slot => Small_Slot (if State.Position.Follow then Icon_Pause else Icon_Play),
                  Icon_Size => 16);
            B.End_Box (State.Layout);
         B.End_Box (State.Layout);

         --  Live Log Table (expands to fill remaining height).
         B.Add_Block
           (State.Layout, TABLE_AREA_ID,
            B.Expand_Hint (Minimum => 160),
            B.Expand_Hint (Minimum => 48),
            Scrolls => True);

         --  Selected Record Detail Section (Hero Icon + Precision Form + Copy + Context Help).
         B.Begin_Section
           (State.Layout, "Selected Record",
            Id      => DETAIL_SECTION_ID,
            Padding => M.Space_S,
            Spacing => M.Space_XS);
            B.Begin_Row (State.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
               B.Add_Icon (State.Layout, Hero_Slot (Detail_Hero), Edge => 24);
               B.Add_Label (State.Layout, Detail_Title, B.Heading_Text);
               if Detail_Is_Exception then
                  B.Add_Badge (State.Layout, Detail_Badge_Label, B.Badge_Danger);
               elsif Has_Selection and then not Selected_Is_Gap then
                  B.Add_Label (State.Layout, Detail_Plain_Level, B.Muted_Text);
               end if;
               B.Add_Glue (State.Layout);
               BR.Add_Icon_Button
                 (State.Layout, "Copy", COPY_ID,
                  Icon_Slot => Small_Slot (Icon_Copy),
                  Icon_Size => 16,
                  Enabled   => Has_Selection);
               B.Add_Context_Help
                 (State.Layout, HELP_DETAIL_ID,
                  Title => "Selected Record",
                  Text  => "Full details for the highlighted log record." & ASCII.LF
                           & "Displays uptime timestamp, node identity, process ID, "
                           & "full wrapped message, and structured key=value fields. "
                           & "Click Copy or press Ctrl+C to copy a typed LogEntry.");
            B.End_Box (State.Layout);

            if not Compact_Height then
               B.Begin_Form (State.Layout, Row_Spacing => M.Space_XS, Label_Gap => M.Space_M);
                  if Has_Selection then
                     B.Begin_Form_Row (State.Layout, "Origin", Label_Style => B.Muted_Text);
                        B.Add_Label (State.Layout, Detail_Origin_Text, B.Body_Text);
                     B.End_Box (State.Layout);
                  end if;
                  B.Begin_Form_Row
                    (State.Layout,
                     (if Selected_Is_Gap then "Gap" else "Message"),
                     Label_Style => B.Muted_Text);
                     B.Add_Block
                       (State.Layout, DETAIL_BODY_ID,
                        B.Expand_Hint (Minimum => 120),
                        B.Fixed_Hint (Detail_Body_H));
                  B.End_Box (State.Layout);
               B.End_Box (State.Layout);
            else
               B.Add_Block
                 (State.Layout, DETAIL_BODY_ID,
                  B.Expand_Hint (Minimum => 120),
                  B.Fixed_Hint (Detail_Body_H));
            end if;
         B.End_Box (State.Layout);

         --  Logstore Retention & Stream Exception Strip (badges ONLY for exceptions).
         B.Begin_Flow_Row
           (State.Layout,
            Spacing      => M.Space_S,
            Row_Spacing  => M.Space_XS,
            Align        => B.Align_Center,
            Width_Growth => B.Fill);
            B.Add_Icon (State.Layout, Small_Slot (Icon_Logs), Edge => 16);
            B.Add_Label (State.Layout, "Logstore keeps", B.Muted_Text);
            B.Add_Block
              (State.Layout, KEEP_BASE,
               B.Fixed_Hint (Keep_W),
               B.Fixed_Hint (CONTROL_HEIGHT));
            B.Add_Context_Help
              (State.Layout, HELP_RETENTION_ID,
               Title => "Logstore Retention",
               Text  => "Minimum severity retained by logstore.svc." & ASCII.LF
                        & "Changing this setting adjusts the system-wide retention floor "
                        & "(requires log-control authority). Pause holds the table still "
                        & "while incoming records continue accumulating.");
            if State.Link = Denied then
               B.Add_Badge (State.Layout, "Denied", B.Badge_Danger);
            elsif State.Link = Unavailable then
               B.Add_Badge (State.Layout, "Offline", B.Badge_Danger);
            elsif not State.Position.Follow then
               B.Add_Badge
                 (State.Layout,
                  (if State.New_Since_Pause > 0
                   then "Paused (+" & Image (State.New_Since_Pause) & ")"
                   else "Paused"),
                  B.Badge_Danger);
            end if;
            if State.Lost > 0 or else State.Not_Retained > 0 then
               B.Add_Badge
                 (State.Layout,
                  (if State.Lost > 0 and then State.Not_Retained > 0
                   then Image64 (State.Lost + State.Not_Retained) & " dropped"
                   elsif State.Lost > 0
                   then Image64 (State.Lost) & " lost"
                   else Image64 (State.Not_Retained) & " not retained"),
                  B.Badge_Danger);
            end if;
         B.End_Box (State.Layout);

         --  Quiet Status Bar with Raised Shortcut Keycaps.
         B.Add_Status_Bar (State.Layout, STATUS_BAR_ID);
      B.End_Box (State.Layout);

      B.Arrange (State.Layout, Bounds);

      --  2. Render all Boxes chrome, buttons, icons, forms, badges, and help bubbles.
      declare
         Extras : constant BR.Render_Extras :=
           (Icons            => Lookup_Icon'Access,
            Badges           => null,
            Tips             => State.Tips'Unchecked_Access,
            Dialog           => State.Help_Dialog'Unchecked_Access,
            Help_Art         => State.Help_Art'Unchecked_Access,
            Full_Bounds      => Bounds,
            Activate_Help_ID => State.Activate_Help_ID,
            others           => <>);
         Idle_UI : CuBit.UI.State.UI_State;
      begin
         Current_View := State'Unchecked_Access;
         if MD.Is_Open (State.Help_Dialog) then
            BR.Draw (C, Idle_UI, Map, State.Layout, Colors, Bounds, Retained_Input => True, Extras => Extras);
         else
            BR.Draw (C, UI, Map, State.Layout, Colors, Bounds, Retained_Input => True, Extras => Extras);
         end if;
         Current_View := null;
         State.Activate_Help_ID := Controls.NO_CONTROL;
      end;

      --  3. Search text edit field inside toolbar.
      Search_Box  := B.Bounds (State.Layout, SEARCH_ID);
      Service_Box := B.Bounds (State.Layout, SERVICE_BASE);
      Time_Box    := B.Bounds (State.Layout, TIME_BASE);
      Level_Box   := B.Bounds (State.Layout, LEVEL_BASE);
      Keep_Box    := B.Bounds (State.Layout, KEEP_BASE);
      Table_Box   := B.Bounds (State.Layout, TABLE_AREA_ID);
      Body_Box    := B.Bounds (State.Layout, DETAIL_BODY_ID);
      Status_Box  := B.Bounds (State.Layout, STATUS_BAR_ID);

      if not Is_Empty (Search_Box) then
         Controls.Add (Map, SEARCH_ID, Search_Box, Bounds, Pointer_Text);
         Controls.Record_Semantic
           (Map, SEARCH_ID, A11y.Role_Text_Field, Search_Box, "Search logs",
            value => Query (State),
            state => (Focused => State.Focus = Search_Focus, others => False));
         Draw_Text_Edit_Field
           (C, Search_Box, Colors, Query (State), Ed.Cursor (State.Search) - 1,
            Ed.Selection_First (State.Search) - 1, Ed.Selection_Last (State.Search) - 1,
            State.Focus = Search_Focus, Pointer_In (Search_Box),
            placeholder => "Search logs...");
      end if;

      --  4. Live Log Table (header, scrollbar, rich severity rows, or calm empty state).
      declare
         Regions : constant Table_Regions := Layout_Table (Table_Box);
         Rows : constant VP.Page_Rows :=
           Natural'Min (VP.MAXIMUM_ROWS, Positive'Max (1, Regions.Rows.h / ROW_HEIGHT));
         Scrolls : constant Boolean := State.Position.Count > Rows;
         Row_Width : constant Natural :=
           (if Scrolls and then Regions.Rows.w > SCROLLBAR_WIDTH + 1
            then Regions.Rows.w - SCROLLBAR_WIDTH - 1
            else Regions.Rows.w);
         Level_Indents : constant Tables.Column_Widths :=
           [Column_Name'Pos (Level_Column) + 1 => LEVEL_TEXT_INDENT, others => 0];
      begin
         if Rows /= State.Position.Rows then
            VP.Fit (State.Position, State.Position.Count, Rows);
            Settle (State);
         end if;

         Draw_Table_Viewport_Frame (C, Table_Box, Colors);
         Header
           (C, UI, Map, COLUMNS_BASE, Regions.Header, Table_Box, Colors, State.Columns,
            Scrollbar_Room => (if Scrolls then SCROLLBAR_WIDTH + 1 else 0));
         if Scrolls then
            declare
               Value : Natural := State.Position.Top;
            begin
               CuBit.UI.Widgets.Vertical_Scrollbar
                 (C, UI, Map, SCROLL_ID,
                  (Regions.Rows.x + Regions.Rows.w - SCROLLBAR_WIDTH, Regions.Rows.y,
                   SCROLLBAR_WIDTH, Regions.Rows.h),
                  Table_Box, Colors, 0, State.Position.Count - 1, Value, Widget,
                  pageSize => Rows, retainedInput => True,
                  wheelArea =>
                    (if CB.Is_Open (State.Service) or else CB.Is_Open (State.Time)
                       or else CB.Is_Open (State.Level) or else CB.Is_Open (State.Keep)
                       or else MD.Is_Open (State.Help_Dialog)
                     then (others => 0) else Regions.Rows),
                  wheelStep => WHEEL_ROWS);
               VP.Scroll_To (State.Position, Natural'Min (Value, VP.MAXIMUM_ROWS));
            end;
         end if;

         for Row in 0 .. Rows - 1 loop
            exit when State.Position.Top + Row + 1 > State.Position.Count;
            declare
               Index : constant Positive := State.Position.Top + Row + 1;
               E : constant Log_Entry := Shown_Entry (State, Index);
               Row_Box : constant Rect := (Regions.Rows.x, Regions.Rows.y + Row * ROW_HEIGHT, Row_Width, ROW_HEIGHT);
               Selected : constant Boolean := Index = State.Position.Selected;
               function Cell (Column : Tables.Column_Index) return String is
                 (if E.Kind = Gap_Entry then
                    (case Name_Of_Column (Column) is
                        when Time_Column => Uptime (E.Time_Ms), when Message_Column => Gap_Text (E),
                        when Node_Column | Level_Column | Source_Column => "")
                  else
                    (case Name_Of_Column (Column) is
                        when Time_Column => Uptime (E.Time_Ms),
                        when Node_Column => Node_Text (E.Node),
                        when Level_Column => Level_Label (LR.Level (E.Item)),
                        when Source_Column => Name_Of (State, E.Source, E.Time_Ms),
                        when Message_Column => LR.Texts.Text (E.Item)));
               function Ink (Column : Tables.Column_Index; Default : Color) return Color is
                 (if Selected then Default
                  elsif E.Kind = Gap_Entry then Level_Color (LR.Error, Colors.field)
                  else
                    (case Name_Of_Column (Column) is
                        when Time_Column | Node_Column => Time_Color (Colors.field),
                        when Level_Column => Level_Color (LR.Level (E.Item), Colors.field),
                        when Source_Column => Source_Color (Colors.field),
                        when Message_Column => Default));
               procedure Draw_Accessory
                 (Column : Tables.Column_Index; Cell_C : Canvas; Cell_Box : Rect; Sel : Boolean)
               is
                  pragma Unreferenced (Sel);
                  Icon_Y : constant Natural :=
                    Cell_Box.y + (if Cell_Box.h > LEVEL_ICON_EDGE then (Cell_Box.h - LEVEL_ICON_EDGE) / 2 else 0);
                  Icon_R : constant Rect :=
                    (Cell_Box.x + State.Columns.Cell_Padding, Icon_Y, LEVEL_ICON_EDGE, LEVEL_ICON_EDGE);
               begin
                  if Name_Of_Column (Column) /= Level_Column
                    or else Cell_Box.w < State.Columns.Cell_Padding + LEVEL_ICON_EDGE
                  then
                     return;
                  end if;
                  if E.Kind = Gap_Entry or else LR.Level (E.Item) >= LR.Error then
                     I.Draw_Icon (Cell_C, Icon_R, State.Small_Icons (Icon_Fault), Use_Tint => False);
                  elsif LR.Level (E.Item) = LR.Warning then
                     I.Draw_Icon (Cell_C, Icon_R, State.Small_Icons (Icon_Warning), Use_Tint => False);
                  elsif LR.Level (E.Item) = LR.Information then
                     I.Draw_Icon (Cell_C, Icon_R, State.Small_Icons (Icon_Info), Use_Tint => False);
                  end if;
               end Draw_Accessory;
               procedure Draw_Row is new Tables.Draw_Columns_Row_Rich (Cell, Ink, Draw_Accessory);
            begin
               Controls.Add_Button (Map, ROW_FIRST + Row, Row_Box, Regions.Rows);
               if E.Kind = Gap_Entry then
                  --  Spanning discontinuity banner: Time column on the left,
                  --  fault icon + full gap explanation spanning the remaining
                  --  columns so gap text never truncates at narrow widths.
                  declare
                     Dark_Bg : constant Boolean := Is_Dark_Theme (Colors);
                     Row_Bg : constant Color :=
                       (if Selected then Colors.selection
                        elsif Pointer_In (Row_Box) then Colors.panel
                        else Blend (Colors.danger, Colors.field, (if Dark_Bg then 26 else 16)));
                     Row_Fg : constant Color :=
                       (if Selected then Colors.selectionText
                        else Level_Color (LR.Error, Row_Bg));
                     Time_W : constant Natural :=
                       Tables.Column_Width (State.Columns, Column_Of (Time_Column), Row_Box.w);
                     Pad : constant Natural := State.Columns.Cell_Padding;
                     Text_Y : constant Natural :=
                       (if Row_Box.h > Code_Text_Height
                        then Row_Box.y + (Row_Box.h - Code_Text_Height) / 2
                        else Row_Box.y);
                     Icon_Y : constant Natural :=
                       Row_Box.y + (if Row_Box.h > LEVEL_ICON_EDGE then (Row_Box.h - LEVEL_ICON_EDGE) / 2 else 0);
                     Span_X : constant Natural := Row_Box.x + Time_W;
                     Span_W : constant Natural :=
                       (if Row_Box.w > Time_W then Row_Box.w - Time_W else 0);
                  begin
                     Fill_Rect (C, Row_Box, Row_Bg);
                     Fill_Rect (C, (Row_Box.x, Row_Box.y + Row_Box.h - 1, Row_Box.w, 1), Colors.edge);
                     if Time_W > 2 * Pad then
                        Draw_Code_Text_Fitted
                          (C, (Row_Box.x + Pad, Row_Box.y + 1, Time_W - 2 * Pad,
                               (if Row_Box.h > 2 then Row_Box.h - 2 else Row_Box.h)),
                           Row_Box.x + Pad, Text_Y, Uptime (E.Time_Ms), Row_Fg, Row_Bg);
                        Fill_Rect (C, (Row_Box.x + Time_W - 1, Row_Box.y, 1, Row_Box.h), Colors.edge);
                     end if;
                     if Span_W > Pad + LEVEL_ICON_EDGE + M.Space_S then
                        I.Draw_Icon
                          (With_Clip (C, (Span_X, Row_Box.y, Span_W, Row_Box.h)),
                           (Span_X + Pad, Icon_Y, LEVEL_ICON_EDGE, LEVEL_ICON_EDGE),
                           State.Small_Icons (Icon_Fault), Use_Tint => False);
                        declare
                           Msg_X : constant Natural := Span_X + Pad + LEVEL_ICON_EDGE + M.Space_S + 2;
                           Msg_W : constant Natural :=
                             (if Span_X + Span_W > Msg_X + Pad then Span_X + Span_W - Msg_X - Pad else 0);
                        begin
                           if Msg_W > 0 then
                              Draw_Code_Text_Fitted
                                (C, (Msg_X, Row_Box.y + 1, Msg_W, Row_Box.h - 2),
                                 Msg_X, Text_Y, Gap_Text (E), Row_Fg, Row_Bg);
                           end if;
                        end;
                     end if;
                  end;
               else
                  Draw_Row
                    (C, Row_Box, Colors, State.Columns, Selected, Pointer_In (Row_Box),
                     Table_Code_Text,
                     Tips => State.Tips'Unchecked_Access,
                     Column_Indents => Level_Indents);
               end if;
               --  A search match: a bar at its left edge, and the matched text marked in each cell.
               if E.Hit then
                  Fill_Rect (C, (Row_Box.x, Row_Box.y, MATCH_MARK_WIDTH, ROW_HEIGHT - 1), Colors.accent);
                  for Column in 1 .. State.Columns.Count loop
                     declare
                        Text : constant String := Cell (Column);
                        Found : constant Natural := Find (Text, Query (State));
                        Left : constant Natural := Tables.Column_Left (State.Columns, Column, Row_Box.w);
                        Cell_Area : constant Rect :=
                          (Row_Box.x + Left, Row_Box.y,
                           Tables.Column_Width (State.Columns, Column, Row_Box.w), ROW_HEIGHT);
                        Indent : constant Natural := Level_Indents (Column);
                        Pad : constant Natural := Natural'Min (State.Columns.Cell_Padding, Cell_Area.w / 2);
                        Avail_W : constant Natural :=
                          (if Cell_Area.w > 2 * Pad + Indent then Cell_Area.w - 2 * Pad - Indent else 0);
                        Clipped : constant Canvas :=
                          With_Clip (C, (Cell_Area.x + Pad + Indent, Cell_Area.y + 1, Avail_W, ROW_HEIGHT - 2));
                        Back : constant Color := Match_Color (Colors.field);
                        Kept : constant Natural := Kept_Code_Text (Text, Avail_W);
                     begin
                        if Found > 0 and then Found - Text'First + Query (State)'Length <= Kept then
                           declare
                              Matched : constant String := Text (Found .. Found + Query (State)'Length - 1);
                              X : constant Natural :=
                                Cell_Area.x + State.Columns.Cell_Padding + Indent
                                + Code_Text_Width (Text (Text'First .. Found - 1));
                           begin
                              Fill_Rect (Clipped, (X, Row_Box.y + 1, Code_Text_Width (Matched), ROW_HEIGHT - 2), Back);
                              Draw_Code_Text
                                (Clipped, X,
                                 (if ROW_HEIGHT > Code_Text_Height then Row_Box.y + (ROW_HEIGHT - Code_Text_Height) / 2
                                  else Row_Box.y),
                                 Matched, Colors.text, Back);
                           end;
                        end if;
                     end;
                  end loop;
               end if;
            end;
         end loop;

         declare
            Drawn_Rows : constant Natural :=
              Natural'Min
                (Rows, (if State.Position.Count > State.Position.Top
                        then State.Position.Count - State.Position.Top else 0));
            Below : constant Natural := Regions.Rows.y + Drawn_Rows * ROW_HEIGHT;
         begin
            if Below < Regions.Rows.y + Regions.Rows.h then
               Fill_Rect (C, (Regions.Rows.x, Below, Row_Width, Regions.Rows.y + Regions.Rows.h - Below), Colors.field);
            end if;
         end;

         --  Calm centered empty / access-denied state with 32px CuBit Isometric icon.
         if State.Link = Denied or else State.Position.Count = 0 then
            declare
               Empty_C : constant Canvas := With_Clip (C, Regions.Rows);
               Hero_K : constant Hero_Icon_Kind :=
                 (if State.Link = Denied then Hero_Fault
                  elsif State.Count = 0 then Hero_Stream
                  else Hero_Logs);
               Title_S : constant String :=
                 (if State.Link = Denied then "Log access is not granted"
                  elsif State.Count = 0 then "Waiting for records from logstore..."
                  else "No records match the active filters");
               Sub_S : constant String :=
                 (if State.Link = Denied
                  then "Request (request-service log-observer read-write log-observer) in the manifest."
                  elsif State.Count = 0
                  then "Incoming records will stream here live."
                  else "Click Clear or press Esc to show all records.");
               Title_Ink : constant Color :=
                 (if State.Link = Denied then Colors.danger else Colors.text);
            begin
               if Regions.Rows.h >= 92 then
                  declare
                     Block_H : constant Natural := 32 + M.Space_S + M.Line_Height + M.Space_XS + M.Line_Height;
                     Top_Y : constant Natural :=
                       Regions.Rows.y + (if Regions.Rows.h > Block_H then (Regions.Rows.h - Block_H) / 2 else M.Space_M);
                     Icon_X : constant Natural :=
                       Regions.Rows.x + (if Regions.Rows.w > 32 then (Regions.Rows.w - 32) / 2 else 0);
                     TW : constant Natural := Emphasis_Text_Width (Title_S);
                     SW : constant Natural := UI_Text_Width (Sub_S);
                     TX : constant Natural :=
                       Regions.Rows.x + (if Regions.Rows.w > TW then (Regions.Rows.w - TW) / 2 else M.Space_M);
                     SX : constant Natural :=
                       Regions.Rows.x + (if Regions.Rows.w > SW then (Regions.Rows.w - SW) / 2 else M.Space_M);
                  begin
                     I.Draw_Icon (Empty_C, (Icon_X, Top_Y, 32, 32), State.Hero_Icons (Hero_K), Use_Tint => False);
                     Draw_Emphasis_Text_Transparent (Empty_C, TX, Top_Y + 32 + M.Space_S, Title_S, Title_Ink);
                     Draw_UI_Text_Transparent
                       (Empty_C, SX, Top_Y + 32 + M.Space_S + M.Line_Height + M.Space_XS, Sub_S, Colors.muted);
                  end;
               else
                  I.Draw_Icon
                    (Empty_C, (Regions.Rows.x + M.Space_M, Regions.Rows.y + M.Space_S, 24, 24),
                     State.Hero_Icons (Hero_K), Use_Tint => False);
                  Draw_UI_Text_Transparent
                    (Empty_C, Regions.Rows.x + M.Space_M + 24 + M.Space_S,
                     Regions.Rows.y + M.Space_S + 2, Title_S, Title_Ink);
               end if;
            end;
         end if;
      end;

      --  5. Selected record code well (message + structured fields).
      Draw_Wrapped_Code_Well (State, C, Body_Box, Colors, Compact => Compact_Height);

      --  6. Quiet Status Bar with raised shortcut keycaps and concise counts.
      declare
         Hints : SL.Line;
         Lead : constant String :=
           (if State.Notice_Len > 0 then State.Notice (1 .. State.Notice_Len)
            elsif State.Keep_Note_Length > 0 then State.Keep_Note (1 .. State.Keep_Note_Length)
            elsif State.Link = Connecting then "Connecting to logstore..."
            elsif State.Link = Denied then "Log access not granted"
            elsif State.Link = Unavailable then "Logstore unavailable"
            else "");
         Matches : constant String := Match_Summary (State);
         Counts : constant String :=
           (if State.Position.Count = State.Count
            then Image (State.Count) & (if State.Count = 1 then " record" else " records")
            else Image (State.Position.Count) & " of " & Image (State.Count) & " records");
         Right : constant String :=
           (if Matches'Length > 0 then Matches & " · " & Counts else Counts);
      begin
         SL.Clear (Hints);
         if Query (State)'Length > 0 then
            SL.Add_Hint (Hints, K."+" (K.F3), "Next match");
            SL.Add_Hint (Hints, K."+" (K.Shift, K.F3), "Prev");
         else
            SL.Add_Hint (Hints, K."+" (K.Slash), "Search");
            SL.Add_Hint (Hints, K."+" (K.Tab), "Next");
         end if;
         if Has_Selection then
            SL.Add_Hint (Hints, K."+" (K.Ctrl, K.C), "Copy");
         end if;
         if not State.Position.Follow then
            SL.Add_Hint (Hints, K."+" (K.End_Key), "Follow");
         end if;
         SL.Draw (C, Status_Box, Colors, Lead, Hints, Right);
      end;

      --  7. Combo boxes last, with the open popup on top.
      declare
         procedure Draw_Service is
         begin
            CB.Draw (C, Map, State.Service, State.Service_Model, SERVICE_BASE, Service_Box, Colors,
                     Focused => State.Focus = Service_Focus,
                     Tips => State.Tips'Unchecked_Access);
            Controls.Record_Semantic
              (Map, SERVICE_BASE, A11y.Role_Button, Service_Box, "Service filter",
               value => (if State.Service_Name_Length > 0
                         then State.Service_Name (1 .. State.Service_Name_Length)
                         else ALL_SERVICES));
         end Draw_Service;
         procedure Draw_Time is
         begin
            CB.Draw (C, Map, State.Time, State.Time_Model, TIME_BASE, Time_Box, Colors,
                     Focused => State.Focus = Time_Focus,
                     Tips => State.Tips'Unchecked_Access);
            Controls.Record_Semantic
              (Map, TIME_BASE, A11y.Role_Button, Time_Box, "Time window",
               value => WINDOW_CAPTION (Window (State)).all);
         end Draw_Time;
         procedure Draw_Level is
         begin
            CB.Draw (C, Map, State.Level, State.Level_Model, LEVEL_BASE, Level_Box, Colors,
                     Focused => State.Focus = Level_Focus,
                     Tips => State.Tips'Unchecked_Access);
            Controls.Record_Semantic
              (Map, LEVEL_BASE, A11y.Role_Button, Level_Box, "Minimum level",
               value => LEVEL_CAPTION (Floor (State)).all);
         end Draw_Level;
         procedure Draw_Keep is
         begin
            CB.Draw (C, Map, State.Keep, State.Level_Model, KEEP_BASE, Keep_Box, Colors,
                     Focused => State.Focus = Keep_Focus, Enabled => State.Keep_Known,
                     Tips => State.Tips'Unchecked_Access);
            Controls.Record_Semantic
              (Map, KEEP_BASE, A11y.Role_Button, Keep_Box, "Logstore retention level",
               value => LEVEL_CAPTION (Kept (State)).all,
               state => (Disabled => not State.Keep_Known, others => False));
         end Draw_Keep;
      begin
         if CB.Is_Open (State.Service) then
            Draw_Time; Draw_Level; Draw_Keep; Draw_Service;
         elsif CB.Is_Open (State.Time) then
            Draw_Service; Draw_Level; Draw_Keep; Draw_Time;
         elsif CB.Is_Open (State.Keep) then
            Draw_Service; Draw_Time; Draw_Level; Draw_Keep;
         else
            Draw_Service; Draw_Time; Draw_Keep; Draw_Level;
         end if;
      end;

      --  8. Contextual help modal or hover tooltip very last.
      if MD.Is_Open (State.Help_Dialog) then
         MD.Draw (C, State.Help_Dialog, Bounds, Colors, UI.pointer.x, UI.pointer.y);
      else
         TT.Draw (C, State.Tip, State.Tips, Bounds, Colors);
      end if;

      CuBit.UI.State.Finish_Frame (UI);
   end Render;

   function Next_Tooltip_Deadline (State : View_State) return Unsigned_64 is
     (TT.Next_Deadline (State.Tip));

   procedure Tick_Tooltip
     (State : in out View_State; Now_Ms : Unsigned_64; Damage : out CuBit.UI.Rect)
   is
   begin
      TT.Tick (State.Tip, State.Tips, Now_Ms, Damage);
   end Tick_Tooltip;

   procedure Handle_Tooltip_Pointer
     (State : in out View_State; Map : Controls.Control_Map;
      X, Y : Natural; Now_Ms : Unsigned_64; Damage : out CuBit.UI.Rect)
   is
   begin
      if MD.Is_Open (State.Help_Dialog) then
         Damage := (others => 0);
         return;
      end if;
      TT.Pointer_At (State.Tip, State.Tips, Map, X, Y, Now_Ms, Damage);
   end Handle_Tooltip_Pointer;

   function Help_Dialog_Open (State : View_State) return Boolean is
     (MD.Is_Open (State.Help_Dialog));

   function Audit_Layout
     (State             : View_State;
      Map               : Controls.Control_Map;
      A11y              : CuBit.UI.Accessibility.Snapshot;
      Check_Truncations : Boolean := True) return CuBit.UI.Test_Audit.Layout_Audit_Result
   is
   begin
      return CuBit.UI.Test_Audit.Audit_Layout
        (State.Layout, Map, A11y, Check_Truncations => Check_Truncations);
   end Audit_Layout;

   function Total (State : View_State) return Natural is (State.Count);
   function Shown (State : View_State) return Natural is (State.Position.Count);
   function Following (State : View_State) return Boolean is (State.Position.Follow);
   function Minimum (State : View_State) return CuBit.Log_Records.Severity is (Floor (State));
   function Search_Text (State : View_State) return String is (Query (State));
   function Service_Filter (State : View_State) return String is
     (State.Service_Name (1 .. State.Service_Name_Length));
   function Sorted_By (State : View_State) return Column_Name is
     (Name_Of_Column (Tables.Column_Index'Max (1, State.Columns.Sort_Column)));
   function Descending (State : View_State) return Boolean is (State.Columns.Order = Tables.Descending);
   function Row_Text (State : View_State; Row : Positive) return String is
     (if Row <= State.Position.Count then Message_Of (Shown_Entry (State, Row)) else "");
   function Selected_Text (State : View_State) return String is
     (if State.Position.Selected in 1 .. State.Position.Count
         and then Shown_Entry (State, State.Position.Selected).Kind = Record_Entry
      then LR.Texts.Text (Shown_Entry (State, State.Position.Selected).Item) else "");
   function Search_Focused (State : View_State) return Boolean is (State.Focus = Search_Focus);

   procedure Edit_Search_Field (State : in out View_State; Focus : Boolean) is
      Changed : Boolean;
   begin
      if Focus and then State.Focus /= Search_Focus then
         Dismiss_Popups (State);
         State.Focus := Search_Focus;
      end if;
      Process (State.Search, Changed);
      if Changed then
         Search_Changed (State);
      end if;
      State.Revision := State.Revision + 1;
   end Edit_Search_Field;

   --  The CCL member names of logs.minimum's Severity enum.
   function Severity_Member (Level : LR.Severity) return String is
     (case Level is
         when LR.Trace => "Trace", when LR.Debug => "Debug", when LR.Information => "Information",
         when LR.Warning => "Warning", when LR.Error => "Error", when LR.Critical => "Critical");

   procedure Selected_Copy
     (State : View_State; Text, Literal : in out Clipboard_Text.Builder;
      Present : out Boolean)
   is
      package CT renames Clipboard_Text;
   begin
      CT.Clear (Text);
      CT.Clear (Literal);
      Present := State.Position.Selected in 1 .. State.Position.Count;
      if not Present then
         return;
      end if;
      declare
         E : constant Log_Entry := Shown_Entry (State, State.Position.Selected);
      begin
         if E.Kind = Gap_Entry then
            CT.Append (Text, Gap_Text (E));
            return;
         end if;
         CT.Append (Text, Uptime (E.Time_Ms) & "   " & Level_Label (LR.Level (E.Item)) & "   " &
                    Name_Of (State, E.Source, E.Time_Ms) & "   " & LR.Texts.Text (E.Item));
         CT.Append (Literal, "(" & LOG_ENTRY_TYPE & " " & Image64 (E.Time_Ms) & " Severity." &
                    Severity_Member (LR.Level (E.Item)) & " " & Image64 (E.Source) & " ");
         CT.Append_Quoted (Literal, LR.Texts.Text (E.Item));
         CT.Append (Literal, ")");
      end;
   end Selected_Copy;

   function Unseen (State : View_State) return Natural is (State.New_Since_Pause);
   function Top_Row (State : View_State) return Positive is (State.Position.Top + 1);
   function Selected_Row (State : View_State) return Natural is (State.Position.Selected);
   function Row_Matches (State : View_State; Row : Positive) return Boolean is
     (Row <= State.Position.Count and then Shown_Entry (State, Row).Hit);
   function Match_Count (State : View_State) return Natural is
     (if Query (State)'Length = 0 then 0 else VP.Match_Total (Row_Hits (State), State.Position.Count));
   function Match_Index (State : View_State) return Natural is
     (if State.Position.Selected = 0 or else not Row_Matches (State, State.Position.Selected) then 0
      else VP.Match_Rank (Row_Hits (State), State.Position.Selected));
   function Only_Matches (State : View_State) return Boolean is (State.Only);
   function Revision (State : View_State) return Unsigned_64 is (State.Revision);
   function Content_Area (Bounds : CuBit.UI.Rect) return CuBit.UI.Rect is
      TB_H : constant Natural := SINGLE_TOOLBAR_HEIGHT;
   begin
      return
        (if Bounds.h > MARGIN + TB_H
         then (Bounds.x, Bounds.y + MARGIN + TB_H, Bounds.w, Bounds.h - MARGIN - TB_H)
         else Bounds);
   end Content_Area;
   function Kept_Known (State : View_State) return Boolean is (State.Keep_Known);
   function Kept (State : View_State) return CuBit.Log_Records.Severity is
     (LR.Severity'Val (Natural'Max (1, CB.Selection (State.Keep)) - 1));
end Log_View;
