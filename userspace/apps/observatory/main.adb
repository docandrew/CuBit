with CuBit.Console_Route;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.Messages; use CuBit.Messages;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with CuBit.UI.Clipboard;
with Clipboard_Chords;
with CuBit.Metric_Protocol;
with Observatory_Metric_Observer;
with Observatory_Metric_Queries;
with Observatory_CCL;
with Observatory_History;
with Observatory_Format_Budget;
with Startup;
with CCL.Catalog;
with CCL.Sessions;
with CCL.Language;
with CuBit.Monotonic;
procedure Main is
   package UI renames CuBit.UI;
   package A renames CuBit.UI.App;
   package P renames CuBit.Metric_Protocol;
   package V renames Observatory_CCL;
   package H renames Observatory_History;
   package F renames Observatory_Format_Budget;
   Formatting : F.State;
   History : H.History;
   Selected : P.Row_Index := 0;
   Graphs : Boolean := True;
   package O is new Observatory_Metric_Observer
     (Startup.Metrics_Observer);
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Catalog.Grant_Result;
   use type CCL.Language.Interpretation_Status;
   Win : A.Window;
   UI_St : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View : V.Context;
   Catalog : CCL.Catalog.Interface_Catalog;
   Grants : CCL.Catalog.Granted_Bindings;
   Session : CCL.Sessions.Session;
   Outcome : CCL.Language.Interpretation_Result;
   procedure Submit is new CCL.Sessions.Submit_With_Values (V.Context, V.Invoke);
   type Text is record
      Data : String (1 .. 96) := [others => ' '];
      Length : Natural range 0 .. 96 := 0;
   end record;
   Unit_Text : Text;
   type Display_Row is record
      Name, Samples, Latency : Text;
   end record;
   type Display_Rows is array (P.Row_Index) of Display_Row;
   Cached, Staged : Display_Rows;
   Incoming_Count : P.Row_Count := 0;
   Incoming_Next : Observatory_Metric_Queries.Cursor := 0;
   Incoming_Lossy, Incoming_Saturated : Boolean := False;
   Count : P.Row_Count := 0;
   Rows : P.Summary_Page;
   Cursor, Next : Observatory_Metric_Queries.Cursor := 0;
   Sequence, Next_Refresh, Retry_At : Unsigned_64 := 0;
   Refreshes : Natural := 0;
   Busy, Paused, Faulted, Lossy, Saturated : Boolean := False;
   View_Dirty : Boolean := False;
   OK, Found : Boolean;
   function Add (Value, Delta_Time : Unsigned_64) return Unsigned_64 is
     (if Value > Unsigned_64'Last - Delta_Time then Unsigned_64'Last
      else Value + Delta_Time);
   function Micros (Value : Unsigned_64) return Unsigned_64 is
     (if Value > Unsigned_64'Last / 1000 then Unsigned_64'Last else Value * 1000);
   function Decimal (Value : Unsigned_64) return String is
      S : constant String := Value'Image;
   begin return S (S'First + 1 .. S'Last); end Decimal;
   function Image (Value : Text) return String is (Value.Data (1 .. Value.Length));
   procedure Disable is
   begin
      if not Faulted then debugPrint ("observatory: collection unavailable" & ASCII.LF); end if;
      Faulted := True; Busy := False; View_Dirty := True; O.Close; V.Clear (View); F.Cancel (Formatting);
      -- Retain the visible values, explicitly labelled stale; never interpret
      -- them as a new sample after an uncertain grant or malformed reply.
   end Disable;
   function Evaluate (Source : String) return Text is
      Result : Text;
   begin
      Submit (Session, Source, 4096, Grants, View, Outcome);
      if Outcome.Status /= CCL.Language.Succeeded then Disable; return Result; end if;
      declare
         S : constant String := CCL.Sessions.Result_Image (Outcome);
      begin
         if S'Length < 8 or else S (S'First .. S'First + 7) /= "String: " or else
           S'Length - 8 > Result.Data'Length
         then Disable; return Result; end if;
         Result.Length := S'Length - 8;
         Result.Data (1 .. Result.Length) := S (S'First + 8 .. S'Last);
      end;
      return Result;
   end Evaluate;
   procedure Commit_View (Now : Unsigned_64) is
      Chosen : constant P.Row_Index := (if Selected < Incoming_Count then Selected else 0);
      New_Unit : Text;
   begin
      if Faulted then return; end if;
      if Incoming_Count > 0 then
         New_Unit := Evaluate ("(metrics.unit " & Decimal (Unsigned_64 (Chosen)) & ")");
         if Faulted then return; end if;
      end if;
      -- The old visible page stays intact until every new field is formatted.
      Cached := Staged; Count := Incoming_Count; Next := Incoming_Next;
      Lossy := Incoming_Lossy; Saturated := Incoming_Saturated;
      Selected := Chosen; Unit_Text := New_Unit;
      if Count > 0 then
         H.Observe (History,
           (Rows (Selected) (P.Row_Source), Rows (Selected) (P.Row_Publisher_Tag),
            Rows (Selected) (P.Row_Key), Rows (Selected) (P.Row_Kind), Rows (Selected) (P.Row_Unit)),
           Rows (Selected) (P.Row_Count_Word), Rows (Selected) (P.Row_P99), Lossy or Saturated);
      else H.Clear (History); end if;
      Busy := False; Next_Refresh := Add (Now, 1000); View_Dirty := True;
      if Refreshes < Natural'Last then Refreshes := Refreshes + 1; end if;
      debugPrint ("observatory: page ready rows=" & Count'Image &
        " refresh=" & Refreshes'Image & ASCII.LF);
   end Commit_View;
   procedure Begin_Update (Now : Unsigned_64) is
   begin
      O.Take (Rows, Incoming_Count, Incoming_Next, OK);
      if not OK then Disable; return; end if;
      V.Replace (View, Rows, Incoming_Count, OK);
      if not OK then Disable; return; end if;
      Incoming_Lossy := False; Incoming_Saturated := False;
      F.Start (Formatting, Incoming_Count);
      if not F.Active (Formatting) then Commit_View (Now); end if;
   end Begin_Update;
   procedure Format_One (Now : Unsigned_64) is
      I : constant P.Row_Index := F.Current (Formatting);
      Index : constant String := Decimal (Unsigned_64 (I));
   begin
      Staged (I).Name := Evaluate ("(metrics.name " & Index & ")");
      if Faulted then return; end if;
      Staged (I).Samples := Evaluate ("(metrics.samples " & Index & ")");
      if Faulted then return; end if;
      Staged (I).Latency := Evaluate
        ("(concat (metrics.p99-upper " & Index & ") (concat "" "" (metrics.unit " & Index & ")))");
      if Faulted then return; end if;
      Incoming_Lossy := Incoming_Lossy or (Rows (I) (P.Row_Series_Rejected) or
        Rows (I) (P.Row_Source_Rejected) or Rows (I) (P.Row_Source_Batch_Gaps) or
        Rows (I) (P.Row_Source_Producer_Dropped)) /= 0;
      Incoming_Saturated := Incoming_Saturated or Rows (I) (P.Row_Flags) /= 0;
      F.Advance (Formatting);
      if not F.Active (Formatting) then Commit_View (Now); end if;
   end Format_One;
   procedure Handle_Event
     (Win_Arg : in out A.Window;
      Event   : A.Input_Event;
      Dirty   : in out UI.Rect;
      Running : in out Boolean)
   is
      use type Clipboard_Chords.Command;
      Copied : CuBit.UI.Clipboard.Outcome;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
      elsif Event.kind = A.INPUT_CONFIGURE then
         Dirty := A.Full_Rect (Win_Arg);
      elsif Event.kind = A.INPUT_KEY_DOWN and then
        CuBit.UI.Clipboard.Command_Of (Event.payload0, Event.payload1) = Clipboard_Chords.Copy_Command
      then
         --  Copy the selected metric's row as text (docs/clipboard.md).
         if Count > 0 and not Faulted then
            CuBit.UI.Clipboard.Copy_Text
              (A.Surface_ID (Win_Arg),
               Image (Cached (Selected).Name) & ASCII.HT & Image (Cached (Selected).Samples) & ASCII.HT &
               Image (Cached (Selected).Latency),
               CuBit.UI.Clipboard.Ordinary, Copied);
            debugPrint ("observatory: copy " & CuBit.UI.Clipboard.Image (Copied) & ASCII.LF);
         end if;
      elsif Event.kind = A.INPUT_KEY_DOWN then
         declare
            package Keys renames CuBit.Keys;
            use type Keys.Key;
            Pressed : constant Keys.Key := CuBit.UI.Input.Key_Of (Event);
         begin
            case Pressed is
               when Keys.Escape | Keys.Q => Running := False;
               when Keys.Space =>
                  Paused := not Paused; H.Break_Continuity (History);
                  Next_Refresh := Unsigned_64'Max (1, CuBit.Monotonic.Milliseconds);
                  Dirty := A.Full_Rect (Win_Arg);
                  debugPrint ("observatory: paused=" & Paused'Image & ASCII.LF);
               when Keys.R =>
                  Next_Refresh := Unsigned_64'Max (1, CuBit.Monotonic.Milliseconds);
               when Keys.T =>
                  Graphs := not Graphs; Dirty := A.Full_Rect (Win_Arg);
               when Keys.Up | Keys.Down =>
                  if Count > 0 and not Faulted then
                     if Pressed = Keys.Down then
                        Selected := (if Selected + 1 < Count then Selected + 1 else 0);
                     else Selected := (if Selected = 0 then Count - 1 else Selected - 1); end if;
                     H.Clear (History);
                     Next_Refresh := Unsigned_64'Max (1, CuBit.Monotonic.Milliseconds);
                     Dirty := A.Full_Rect (Win_Arg);
                  end if;
               when Keys.N =>
                  if not Busy then
                     Cursor := (if Next = 512 then 0 else Next);
                     Count := 0; Selected := 0; H.Clear (History); V.Clear (View);
                     Next_Refresh := Unsigned_64'Max (1, CuBit.Monotonic.Milliseconds);
                     Dirty := A.Full_Rect (Win_Arg);
                  end if;
               when others => null;
            end case;
         end;
      end if;
   end Handle_Event;
   function Next_Deadline return Unsigned_64 is
   begin
      --  While formatting rows, yield to input draining and resume immediately.
      --  Pending queries/cleanup use a 10 ms poll; paused/faulted windows sleep
      --  until input; live idle windows wake at the 1000 ms refresh deadline.
      if F.Active (Formatting) then
         return 1;
      elsif Busy or else O.Cleanup_Pending then
         return (if Retry_At /= 0 then Retry_At else 1);
      elsif Paused or else Faulted then
         return 0;
      else
         return (if Next_Refresh /= 0 then Next_Refresh else 1);
      end if;
   end Next_Deadline;
   procedure On_Deadline
     (Win_Arg : in out A.Window;
      Dirty   : in out UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Running);
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      O.Tick (Micros (Now));
      if O.Disabled and not Faulted then Disable; end if;
      if O.Ready then Begin_Update (Now); end if;
      if F.Active (Formatting) then Format_One (Now); end if;
      if not Busy and not Paused and not Faulted and Now >= Next_Refresh then
         O.Begin_Query (Cursor, Sequence, Micros (Now), OK);
         if OK then Busy := True; else Disable; end if;
      end if;
      if Busy or else O.Cleanup_Pending then
         Retry_At := Add (Now, 10);
      else
         Retry_At := 0;
      end if;
      if View_Dirty then
         Dirty := UI.Union_Rect (Dirty, A.Full_Rect (Win_Arg));
         View_Dirty := False;
      end if;
   end On_Deadline;
   procedure Render (Win_Arg : in out A.Window; Damage : UI.Rect) is
      C : constant UI.Canvas := A.Canvas (Win_Arg, Damage);
      Theme : constant UI.Theme := UI.Current_Theme;
      Layout : constant UI.Table_Column_Layout := (340, 140, 8);
      Table_W : constant Natural := UI.Saturating_Sub (A.Width (Win_Arg), 32);
      Footer : constant Natural := UI.Saturating_Sub (A.Height (Win_Arg), 56);
   begin
      UI.Fill_Rect (C, A.Full_Rect (Win_Arg), Theme.face);
      UI.Draw_UI_Text (C, 16, 14, "Desktop metrics", Theme.text, Theme.face);
      UI.Draw_UI_Text (C, 16, 38,
        "Collector summaries | p99 is a histogram upper bound", Theme.muted, Theme.face);
      UI.Draw_Table_Header (C, (16, 66, Table_W, 26), Theme,
        "Metric", "Samples", "p99 upper", Layout);
      if Graphs and Count > 0 then
         UI.Draw_Table_Row (C, (16, 94, Table_W, 24), Theme, False, False,
           Image (Cached (Selected).Name), Image (Cached (Selected).Samples),
           Image (Cached (Selected).Latency), Layout);
         declare
            procedure Plot (Top : Natural; Latency : Boolean; Title : String) is
               Maximum : Unsigned_64 := 0;
               Value : Unsigned_64;
               Point : H.Sample;
               Valid : Boolean;
               Height : H.Pixel_Height;
               Plot_Height : constant H.Positive_Height := 110;
               Plot_Left : constant Natural := 100;
               Step : constant Natural := 10;
            begin
               for I in 0 .. H.Length (History) - 1 loop
                  Point := H.Sample_At (History, I);
                  Valid := (if Latency then Point.Has_Latency else Point.Has_Delta);
                  Value := (if Latency then Point.Upper else Point.Added);
                  if Valid then Maximum := Unsigned_64'Max (Maximum, Value); end if;
               end loop;
               UI.Draw_UI_Text (C, 16, Top, Title & " | max " & Decimal (Maximum), Theme.text, Theme.face);
               UI.Fill_Rect (C, (Plot_Left, Top + 24, 640, Plot_Height), Theme.field);
               UI.Draw_UI_Text (C, 16, Top + 24 + Plot_Height - UI.UI_Text_Height,
                 "0", Theme.muted, Theme.face);
               for I in 0 .. H.Length (History) - 1 loop
                  Point := H.Sample_At (History, I);
                  Valid := (if Latency then Point.Has_Latency else Point.Has_Delta);
                  Value := (if Latency then Point.Upper else Point.Added);
                  if Valid then
                     Height := H.Scale (Value, Maximum, Plot_Height);
                     if Height > 0 then
                        UI.Fill_Rect (C, (Plot_Left + Natural (I) * Step,
                          Top + 24 + Plot_Height - Height, Step - 2, Height),
                          (if Point.Lossy then Theme.danger
                           elsif Latency then Theme.accent else Theme.good));
                     end if;
                  end if;
               end loop;
            end Plot;
         begin
            Plot (136, True, "Cumulative p99 upper bound (" & Image (Unit_Text) & ")");
            Plot (302, False, "New samples per refresh (gaps after pause)");
            UI.Draw_UI_Text (C, 100, 446, "Oldest to newest | Up to 64 observations", Theme.muted, Theme.face);
         end;
      else
         for I in 0 .. Count - 1 loop
            exit when 94 + Natural (I) * 24 + 24 > Footer;
            UI.Draw_Table_Row (C, (16, 94 + Natural (I) * 24, Table_W, 24),
              Theme, I = Selected, False, Image (Cached (I).Name), Image (Cached (I).Samples),
              Image (Cached (I).Latency), Layout);
         end loop;
      end if;
      if Count = 0 then
         UI.Draw_UI_Text (C, 24, 106, "No published series on this page.", Theme.muted, Theme.face);
      end if;
      UI.Draw_UI_Text (C, 16, Footer,
        (if Faulted then "Unavailable - displayed values are stale"
         elsif Paused then "Paused - displayed values are retained"
         elsif Lossy then "Live - collection loss detected"
         elsif Saturated then "Live - a counter or histogram has saturated"
         else "Live - refreshing once per second") & " | Cursor " & Cursor'Image,
        (if Faulted or Lossy or Saturated then Theme.danger else Theme.muted), Theme.face);
      UI.Draw_UI_Text (C, 16, Footer + 24,
        "Space pause | T table/graphs | Up/Down series | N page | Esc close", Theme.text, Theme.face);
   end Render;
   procedure Run_UI is new A.Run
     (ui            => UI_St,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline);
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   declare Error : CCL.Catalog.Catalog_Error;
      Resolved : CCL.Catalog.Resolved_Operation;
      Grant : CCL.Catalog.Grant_Result;
   begin
      CCL.Catalog.Initialize (Catalog); CCL.Catalog.Initialize (Grants);
      V.Publish (Catalog, Error);
      if Error /= CCL.Catalog.Catalog_Valid then return; end if;
      CCL.Sessions.Initialize (Session, Catalog);
      for Op in V.Operation loop
         CCL.Catalog.Resolve (Catalog, "metrics." & V.Name (Op), Resolved, Found);
         if not Found then return; end if;
         CCL.Catalog.Install (Grants, Resolved, V.Binding (Op), Grant);
         if Grant /= CCL.Catalog.Grant_Added then return; end if;
      end loop;
   end;
   --  Its table follows the window's width; it opens at its designed size.
   declare
      Open_Outcome : A.Open_Result;
   begin
      A.Open (Win, 760, 560, A.WINDOW_FLAG_DECORATED or A.WINDOW_FLAG_CLOSEABLE or
        A.WINDOW_FLAG_MINIMIZABLE or A.WINDOW_FLAG_RESIZABLE or A.WINDOW_FLAG_MAXIMIZABLE, Open_Outcome,
        title => "Observatory", protected_frames => True);
      OK := Open_Outcome in A.Opened;
   end;
   if not OK then return; end if;
   debugPrint ("observatory: native window ready" & ASCII.LF);
   Run_UI (Win);
   O.Close; V.Clear (View); F.Cancel (Formatting); A.Close (Win);
   debugPrint ("observatory: closed" & ASCII.LF);
end Main;
