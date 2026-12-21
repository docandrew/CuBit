with CuBit.Console_Route;
with CuBit.Desktop_Protocol;
with CuBit.Keys;
with CuBit.Process_Calls;
with CuBit.UI.Input;
with CuBit.Logging;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Config_Inspection;
with CuBit.Settings.Inspection;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Boxes;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Clipboard;
with Clipboard_Chords;
with CuBit.UI.Controls;
with CuBit.UI.Labels;
with CuBit.UI.State;
with CuBit.UI.Status_Lines;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Stock_Icons;
with CuBit.UI.Trees;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;
with Config_Tree;
with Startup;

procedure Main is
   package Stock renames CuBit.UI.Stock_Icons;
   Tree_Art : aliased CuBit.UI.Icon_Catalogs.Context (3);
   package T renames Config_Tree;
   package P renames CuBit.Config_Inspection;
   package M renames CuBit.UI_Metrics;
   package B renames CuBit.UI.Boxes;
   package BR renames CuBit.UI.Boxes.Render;
   package SL renames CuBit.UI.Status_Lines;
   use type P.Status;
   Refresh_ID : constant := 1;
   Split_ID : constant := 2;
   Tree_Scroll_ID : constant := 3;
   Value_Scroll_ID : constant := 4;
   Copy_ID : constant := 5;
   Tree_Area_ID : constant := 6;
   Value_Area_ID : constant := 7;
   Status_ID : constant := 8;
   First_Row_ID : constant := 10;
   Layout : B.Tree (Capacity => 48, Text_Capacity => 1_024);
   Win : CuBit.UI.App.Window;
   UI : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   Model : T.Model;
   Rows : T.Rows;
   Selected : Natural := 1;
   Tree_Scroll, Value_Scroll : Natural := 0;
   Split : Natural := 285;
   Tree_Bounds : Rect := (others => 0);
   Tree_Viewport : Rect := (others => 0);
   Value_Bounds : Rect := (others => 0);
   Visible_Rows : Positive := 1;
   Value_Max_Scroll : Natural := 0;
   Focused : Boolean := True;
   Loaded : Boolean := False;
   Load_Status : P.Status := P.Unavailable;
   Value : P.Text;
   Value_Status : P.Status := P.OK;
   Copy_Notice : String (1 .. 48) := [others => ' '];
   Copy_Notice_Len : Natural range 0 .. 48 := 0;

   function Explain (Status : P.Status) return String is
     (case Status is
        when P.OK => "Ready",
        when P.Denied => "Config read authority denied",
        when P.Missing => "Entry no longer exists; refresh the tree",
        when P.Secret => "Secret: present (its value is never shown)",
        when P.Too_Large => "Result exceeds the 4096-byte inspector limit; not truncated",
        when P.Invalid_Request => "Invalid Config response or unsupported namespace",
        when P.Unavailable => "Config service unavailable");

   procedure Read_Selected is
   begin
      Value := (others => <>); Value_Scroll := 0; Value_Status := P.OK;
      if Selected in 1 .. Model.Count and then Model.Nodes (Selected).Has_Value then
         CuBit.Settings.Inspection.Inspect
           (Startup.Settings.Inspector, P.Read_Value, T.Key (Model, Selected), P.Machine_Context,
            Value, Value_Status);
      end if;
   end Read_Selected;

   procedure Refresh is
      Draft : T.Model;
      Names : P.Text;
      Cursor : Natural := 0;
      Prev_Cursor : Natural;
      Accepted : Boolean;
      Old_Key : constant String := T.Key (Model, Selected);
   begin
      T.Begin_Load (Model, Draft);
      for Page in 1 .. T.Maximum_Nodes loop
         Prev_Cursor := Cursor;
         CuBit.Settings.Inspection.Inspect_Page
           (Startup.Settings.Inspector, "", P.Machine_Context, Cursor, Names, Load_Status);
         if Load_Status /= P.OK then return; end if;
         T.Append_Names (Model, Draft, Names.Data (1 .. Names.Length), Accepted);
         if not Accepted then Load_Status := P.Invalid_Request; return; end if;
         exit when Cursor = 0;
         if Cursor <= Prev_Cursor then
            Load_Status := P.Invalid_Request;
            return;
         end if;
      end loop;
      if Cursor /= 0 then
         Load_Status := P.Too_Large;
         return;
      end if;
      T.Commit_Load (Model, Draft);
      Loaded := True;
      Selected := T.Find (Model, Old_Key);
      if Selected = 0 then Selected := 1; end if;
      Rows := T.Visible (Model);
      Tree_Scroll := 0;
      Read_Selected;
      debugPrint ("config-inspector: snapshot ready" & ASCII.LF);
   end Refresh;

   procedure Reveal_Selection is
   begin
      Rows := T.Visible (Model);
      for I in 1 .. Rows.Count loop
         if Rows.IDs (I) = Selected then
            if I <= Tree_Scroll then Tree_Scroll := I - 1;
            elsif I > Tree_Scroll + Visible_Rows then Tree_Scroll := I - Visible_Rows;
            end if;
            exit;
         end if;
      end loop;
   end Reveal_Selection;

   procedure Render (Win : in out CuBit.UI.App.Window; Damage : Rect) is
      C : constant Canvas := CuBit.UI.App.Canvas (Win, Damage);
      Full : constant Rect := CuBit.UI.App.Full_Rect (Win);
      Colors : constant Theme := Current_Theme;
      Frame, Scrollbar : Rect;
      Result : Widget_Result;
      Maximum : Natural;
      Is_Setting : constant Boolean := Selected in 1 .. Model.Count and then Model.Nodes (Selected).Has_Value;
      Kind_Lbl : constant String :=
        (if Selected = 1 then "Context"
         elsif Value_Status = P.Secret then "Secret"
         elsif Value_Status /= P.OK then "Error"
         elsif Is_Setting then "Setting"
         else "Namespace");
      Kind_Tone : constant B.Badge_Tone :=
        (if Value_Status = P.Secret or else Value_Status /= P.OK then B.Badge_Danger
         elsif Is_Setting then B.Badge_Good
         else B.Badge_Neutral);
      Title_Str : constant String := (if Selected = 1 then "Machine context" else T.Key (Model, Selected));
      Ignored_Split : Boolean;
   begin
      CuBit.UI.State.Begin_Frame (UI);
      Ignored_Split := BR.Pull_Value (Controls, Split_ID, Split);
      CuBit.UI.Controls.Clear (Controls);
      Fill_Rect (C, Full, Colors.face);
      if Full.w < 600 or Full.h < 260 then
         CuBit.UI.Labels.Label
           (C, (16, 16, (if Full.w > 32 then Full.w - 32 else Full.w), M.Default_Label_Height),
            Colors, "Enlarge this window to inspect configuration.");
         CuBit.UI.State.Finish_Frame (UI); return;
      end if;

      B.Clear (Layout);
      B.Begin_App_Shell (Layout, Margin => M.Space_M, Spacing => M.Space_S + 2);
         B.Begin_Toolbar (Layout);
            BR.Add_Button (Layout, "Refresh", Refresh_ID, Shortcut => CuBit.Keys."+" (CuBit.Keys.F5));
            B.Add_Label (Layout, "Machine configuration", B.Muted_Text, Fill => True);
            B.Add_Label (Layout, "Read only", B.Muted_Text);
         B.End_Box (Layout);

         B.Begin_Split (Layout, Split_ID, Position => Split,
                        Min_First => 220, Min_Second => 300, Divider_Size => 7);
            B.Begin_Section (Layout, "Configuration", Padding => M.Space_M, Height_Growth => B.Fill);
               B.Add_Block (Layout, Tree_Area_ID, B.Expand_Hint, B.Expand_Hint, Scrolls => True);
            B.End_Box (Layout);

            B.Begin_Section (Layout, "Selected entry", Padding => 10, Height_Growth => B.Fill);
               B.Begin_Row (Layout, Spacing => M.Space_M, Width_Growth => B.Fill);
                  B.Add_Label (Layout, Title_Str, B.Heading_Text, Fill => True);
                  if Selected in 2 .. Model.Count then
                     BR.Add_Button (Layout, "Copy", Copy_ID,
                                    Shortcut => CuBit.Keys."+" (CuBit.Keys.Ctrl, CuBit.Keys.C));
                  end if;
               B.End_Box (Layout);
               B.Begin_Row (Layout, Spacing => M.Space_S + 2, Width_Growth => B.Fill);
                  B.Add_Badge (Layout, Kind_Lbl, Kind_Tone);
                  B.Add_Label (Layout,
                               (if Is_Setting then "Stored value"
                                else "Select a setting to view its value"),
                               B.Muted_Text, Fill => True);
               B.End_Box (Layout);
               B.Add_Block (Layout, Value_Area_ID, B.Expand_Hint, B.Expand_Hint, Scrolls => True);
            B.End_Box (Layout);
         B.End_Box (Layout);

         B.Add_Status_Bar (Layout, Status_ID);
      B.End_Box (Layout);

      B.Arrange (Layout, Full);
      BR.Draw (C, UI, Controls, Layout, Colors, Full, Retained_Input => True);

      Tree_Bounds := B.Bounds (Layout, Tree_Area_ID);
      Value_Bounds := B.Bounds (Layout, Value_Area_ID);
      CuBit.UI.Trees.View_Frame (C, Tree_Bounds, Colors, Focused, Frame);
      Rows := T.Visible (Model);
      Visible_Rows := Positive'Max (1, Natural'Min
        (CuBit.UI.Controls.MAX_CONTROLS - 12, Frame.h / CuBit.UI.Trees.TREE_ROW_HEIGHT));
      Maximum := (if Rows.Count > Visible_Rows then Rows.Count - Visible_Rows else 0);
      if Maximum > 0 and then Frame.w > 16 then
         Tree_Viewport := (Frame.x, Frame.y, Frame.w - 16, Frame.h);
         Scrollbar := (Frame.x + Frame.w - 14, Frame.y, 14, Frame.h);
      else
         Tree_Viewport := Frame;
         Scrollbar := (others => 0);
      end if;
      Tree_Scroll := Natural'Min (Tree_Scroll, Maximum);
      if Maximum > 0 then
         CuBit.UI.Widgets.Vertical_Scrollbar (C, UI, Controls, Tree_Scroll_ID, Scrollbar,
           Tree_Bounds, Colors, 0, Rows.Count - 1, Tree_Scroll, Result, Visible_Rows,
           retainedInput => True, wheelArea => Tree_Bounds);
      end if;
      Tree_Scroll := Natural'Min (Tree_Scroll, Maximum);
      for Position in 1 .. Natural'Min (Visible_Rows, Rows.Count - Tree_Scroll) loop
         declare
            ID : constant T.Node_ID := Rows.IDs (Tree_Scroll + Position);
            N : T.Node renames Model.Nodes (ID);
            R : constant Rect := (Tree_Viewport.x,
                                  Tree_Viewport.y + (Position - 1) * CuBit.UI.Trees.TREE_ROW_HEIGHT,
                                  Tree_Viewport.w, CuBit.UI.Trees.TREE_ROW_HEIGHT);
            Anc : Unsigned_64 := 0;
            P_Walk : Natural := N.Parent;
         begin
            while P_Walk in 1 .. Model.Count loop
               if Model.Nodes (P_Walk).Depth > 0 and then Model.Nodes (P_Walk).Next /= 0 then
                  declare
                     Bit : constant Natural := Model.Nodes (P_Walk).Depth - 1;
                  begin
                     if Bit < 64 then
                        Anc := Anc or Shift_Left (Unsigned_64'(1), Bit);
                     end if;
                  end;
               end if;
               P_Walk := Model.Nodes (P_Walk).Parent;
            end loop;
            CuBit.UI.Trees.Tree_Item
              (C, UI, Controls, First_Row_ID + ID, R, R,
               Colors, T.Label (Model, ID), ID, Selected,
               N.Depth, N.Expanded, N.Child /= 0,
               (if ID = 1 then Stock.System
                elsif N.Child /= 0 or not N.Has_Value then Stock.Files
                else Stock.Settings), Focused, N.Next = 0,
               ancestorBranches => Anc,
               result => Result, retainedInput => True, Art => Tree_Art'Access);
         end;
      end loop;

      CuBit.UI.Draw_Table_Viewport (C, Value_Bounds, Colors);
      declare
         Interior : constant Rect := Table_Interior (Value_Bounds);
         Char_W : constant Positive := Positive'Max (1, Code_Text_Width ("M"));
         Line_Step : constant Positive := Code_Text_Height + 2;
         Text_W_Base : constant Natural := (if Interior.w > 12 then Interior.w - 12 else 1);
         Text_H_Base : constant Natural := (if Interior.h > 12 then Interior.h - 12 else 1);
         Lines : constant Positive := Positive'Max (1, Text_H_Base / Line_Step);
         Line_Start : array (1 .. 1025) of Positive := [others => 1];
         Line_End : array (1 .. 1025) of Natural := [others => 0];
         Count : Positive := 1;
         Display : constant String :=
           (if Value_Status /= P.OK then Explain (Value_Status)
            elsif not Model.Nodes (Selected).Has_Value then ""
            elsif Value.Length = 0 then "(empty value)"
            else Value.Data (1 .. Value.Length));
         Ink : constant Color :=
           (if Value_Status = P.Denied or else Value_Status = P.Invalid_Request or else Value_Status = P.Unavailable
            then Colors.danger
            elsif Value_Status /= P.OK or else Value.Length = 0
            then Colors.muted
            else Colors.text);
         Columns : Positive;
         Need_SB : Boolean;
         Text_Area : Rect;

         procedure Reflow (Cols : Positive) is
         begin
            Count := 1;
            Line_Start (1) := Display'First;
            Line_End (1) := 0;
            for I in Display'Range loop
               if Display (I) = ASCII.LF then
                  Line_End (Count) := I - 1;
                  exit when Count = Line_Start'Last;
                  Count := Count + 1;
                  Line_Start (Count) := I + 1;
               else
                  if I - Line_Start (Count) = Cols then
                     Line_End (Count) := I - 1;
                     exit when Count = Line_Start'Last;
                     Count := Count + 1;
                     Line_Start (Count) := I;
                  end if;
                  Line_End (Count) := I;
               end if;
            end loop;
         end Reflow;
      begin
         Columns := Positive'Max (1, Text_W_Base / Char_W);
         Reflow (Columns);
         Need_SB := Count > Lines;
         if Need_SB and then Interior.w > 28 then
            Columns := Positive'Max (1, (Interior.w - 28) / Char_W);
            Reflow (Columns);
            Text_Area := (Interior.x + 6, Interior.y + 6, Interior.w - 28, Text_H_Base);
         else
            Text_Area := (Interior.x + 6, Interior.y + 6, Text_W_Base, Text_H_Base);
         end if;
         Value_Max_Scroll := (if Count > Lines then Count - Lines else 0);
         Value_Scroll := Natural'Min (Value_Scroll, Value_Max_Scroll);
         if Value_Max_Scroll > 0 then
            CuBit.UI.Widgets.Vertical_Scrollbar (C, UI, Controls, Value_Scroll_ID,
              (Interior.x + Interior.w - 14, Interior.y, 14, Interior.h), Value_Bounds,
              Colors, 0, Count - 1, Value_Scroll, Result, Lines,
              retainedInput => True, wheelArea => Value_Bounds);
         end if;
         Value_Scroll := Natural'Min (Value_Scroll, Value_Max_Scroll);
         for Row in 1 .. Natural'Min (Lines, Count - Value_Scroll) loop
            declare N : constant Positive := Row + Value_Scroll; begin
               if Line_End (N) >= Line_Start (N) then
                  Draw_Code_Text (With_Clip (C, Text_Area), Text_Area.x,
                    Text_Area.y + (Row - 1) * Line_Step,
                    Display (Line_Start (N) .. Line_End (N)), Ink, Colors.field);
               end if;
            end;
         end loop;
      end;
      declare
         Hints : SL.Line;
         Lead : constant String :=
           (if Copy_Notice_Len > 0 then Copy_Notice (1 .. Copy_Notice_Len)
            elsif Load_Status /= P.OK then Explain (Load_Status)
            else "Ready");
      begin
         SL.Clear (Hints);
         SL.Add_Hint (Hints, CuBit.Keys."+" (CuBit.Keys.Ctrl, CuBit.Keys.C), "Copy value");
         SL.Add_Hint (Hints, CuBit.Keys."+" (CuBit.Keys."+" (CuBit.Keys.Ctrl, CuBit.Keys.Shift), CuBit.Keys.C), "Copy key");
         SL.Add_Hint (Hints, CuBit.Keys."+" (CuBit.Keys.F5), "Refresh");
         SL.Draw (C, B.Bounds (Layout, Status_ID),
                  Colors, Lead, Hints,
                  (if Load_Status /= P.OK and Loaded then "Stale" else ""));
      end;
      CuBit.UI.State.Finish_Frame (UI);
   end Render;

   --  Copy (docs/clipboard.md): the selected setting's stored value, or with
   --  Shift (or for a namespace) its key. The value has no declared schema,
   --  so it is copied as text.
   procedure Copy_Selected (Win : CuBit.UI.App.Window; Key_Only : Boolean) is
      Result : CuBit.UI.Clipboard.Outcome;
      Has_Value : constant Boolean :=
        Selected in 1 .. Model.Count and then Model.Nodes (Selected).Has_Value
        and then Value_Status = P.OK and then Value.Length > 0;
   begin
      if Selected not in 2 .. Model.Count then
         return;
      end if;
      CuBit.UI.Clipboard.Copy_Text
        (CuBit.UI.App.Surface_ID (Win),
         (if Has_Value and then not Key_Only then Value.Data (1 .. Value.Length) else T.Key (Model, Selected)),
         CuBit.UI.Clipboard.Ordinary, Result);
      declare
         Msg : constant String :=
           (if Has_Value and then not Key_Only then "Copied value to clipboard" else "Copied key to clipboard");
      begin
         Copy_Notice_Len := Natural'Min (Copy_Notice'Length, Msg'Length);
         Copy_Notice (1 .. Copy_Notice_Len) := Msg (Msg'First .. Msg'First + Copy_Notice_Len - 1);
      end;
      debugPrint ("config-inspector: copy " & CuBit.UI.Clipboard.Image (Result) & ASCII.LF);
   end Copy_Selected;

   procedure Handle_Event
     (Win : in out CuBit.UI.App.Window; Event : CuBit.UI.App.Input_Event;
      Dirty : in out Rect; Running : in out Boolean)
   is
      package Keys renames CuBit.Keys;
      use type Keys.Key;
      use type Clipboard_Chords.Command;
      Mods : constant Keys.Modifier_Set := CuBit.UI.Input.Modifiers_Of (Event);
      Pressed : constant Keys.Key := CuBit.UI.Input.Key_Of (Event);
      X, Y, Position : Natural;
      Hit : CuBit.UI.Controls.Control_ID;
      Changed : Boolean := False;
      Old_Selection : constant Natural := Selected;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_CONFIGURE then
         --  A resize or an appearance change (the runner has refreshed
         --  the theme): repaint everything in the new size and colours.
         Dirty := CuBit.UI.App.Full_Rect (Win);
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN and then
        CuBit.UI.Clipboard.Command_Of (Event.payload0, Event.payload1) = Clipboard_Chords.Copy_Command
      then
         Copy_Selected (Win, Key_Only => Mods (Keys.Shift));
         Dirty := CuBit.UI.App.Full_Rect (Win);
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         Copy_Notice_Len := 0;
         if Pressed = Keys.Escape then Running := False;
         elsif Pressed = Keys.F5 then Refresh; Changed := True;
         elsif Focused then
            Rows := T.Visible (Model); Position := 1;
            for I in 1 .. Rows.Count loop if Rows.IDs (I) = Selected then Position := I; end if; end loop;
            case Pressed is
               when Keys.Up => if Position > 1 then Selected := Rows.IDs (Position - 1); end if;
               when Keys.Down => if Position < Rows.Count then Selected := Rows.IDs (Position + 1); end if;
               when Keys.Home => Selected := 1;
               when Keys.End_Key => Selected := Rows.IDs (Rows.Count);
               when Keys.Enter | Keys.Space =>
                  if Model.Nodes (Selected).Child /= 0 then
                     Model.Nodes (Selected).Expanded := not Model.Nodes (Selected).Expanded;
                  end if;
               when Keys.Right =>
                  if not Model.Nodes (Selected).Expanded then Model.Nodes (Selected).Expanded := True;
                  elsif Model.Nodes (Selected).Child /= 0 then Selected := Model.Nodes (Selected).Child;
                  end if;
               when Keys.Left =>
                  if Model.Nodes (Selected).Expanded and Model.Nodes (Selected).Child /= 0 then
                     Model.Nodes (Selected).Expanded := False;
                  elsif Model.Nodes (Selected).Parent /= 0 then Selected := Model.Nodes (Selected).Parent;
                  end if;
               when others => return;
            end case;
            Reveal_Selection; Changed := True;
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
         X := Natural (Event.payload0 and 16#FFFF_FFFF#); Y := Natural (Shift_Right (Event.payload0, 32));
         Focused := Point_In_Rect (X, Y, Tree_Bounds);
         Dirty := Union_Rect (Dirty, Tree_Bounds);
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         X := Natural (Event.payload0 and 16#FFFF_FFFF#); Y := Natural (Shift_Right (Event.payload0, 32));
         Hit := CuBit.UI.Controls.Hit (Controls, X, Y);
         if CuBit.UI.Controls.Take_Activated (Controls, Hit) then
            Copy_Notice_Len := 0;
            if Hit = Refresh_ID then Refresh; Changed := True;
            elsif Hit = Copy_ID then
               Copy_Selected (Win, Key_Only => False);
               Changed := True;
            elsif Hit >= First_Row_ID then
               Position := Hit - First_Row_ID;
               if Position in 1 .. Model.Count then
                  Selected := Position;
                  declare
                     Disclosure : constant Natural :=
                       Tree_Viewport.x + Model.Nodes (Selected).Depth * CuBit.UI.Trees.TREE_INDENT + 4;
                  begin
                     if X >= Disclosure and X < Disclosure + 9 and Model.Nodes (Selected).Child /= 0 then
                        Model.Nodes (Selected).Expanded := not Model.Nodes (Selected).Expanded;
                     end if;
                  end;
                  Changed := True;
               end if;
            end if;
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         X := Natural (Event.payload0 and 16#FFFF_FFFF#); Y := Natural (Shift_Right (Event.payload0, 32));
         declare
            Wheel : constant Integer := CuBit.UI.App.Pointer_Wheel_Delta (Event);
            Maximum : constant Natural := (if Rows.Count > Visible_Rows then Rows.Count - Visible_Rows else 0);
         begin
            if Point_In_Rect (X, Y, Tree_Bounds) then
               if Wheel > 0 and Tree_Scroll > 0 then Tree_Scroll := Tree_Scroll - 1;
               elsif Wheel < 0 then Tree_Scroll := Natural'Min (Maximum, Tree_Scroll + 1); end if;
               Dirty := Union_Rect (Dirty, Tree_Bounds);
            elsif Point_In_Rect (X, Y, Value_Bounds) then
               if Wheel > 0 and Value_Scroll > 0 then Value_Scroll := Value_Scroll - 1;
               elsif Wheel < 0 then Value_Scroll := Natural'Min (Value_Max_Scroll, Value_Scroll + 1); end if;
               Dirty := Union_Rect (Dirty, Value_Bounds);
            end if;
         end;
      end if;
      if Selected /= Old_Selection then Read_Selected; end if;
      if Changed then Dirty := CuBit.UI.App.Full_Rect (Win); end if;
   end Handle_Event;
   --  Run never blocks in a call to Desktop (Activity_Wait): its input
   --  wait is submitted, and completes when input arrives.
   procedure Run_UI is new CuBit.UI.App.Run
     (ui => UI, controls => Controls, Render => Render, Handle_Event => Handle_Event,
      Activity_Wait => True);
   Opened : Boolean;
   Announced : Boolean;
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Logging.Announce ("config-inspector: started (read-only)", Announced, Startup.Logstore);
   Refresh;
   declare
      Open_Outcome : CuBit.UI.App.Open_Result;
   begin
      CuBit.UI.App.Open (Win, 860, 560,
        CuBit.UI.App.WINDOW_FLAG_DECORATED or CuBit.UI.App.WINDOW_FLAG_RESIZABLE or
        CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE or CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE or
        CuBit.UI.App.WINDOW_FLAG_CLOSEABLE or
        CuBit.Desktop_Protocol.Window_Feature'Enum_Rep (CuBit.Desktop_Protocol.Graceful_Close), Open_Outcome, title => "Config Inspector", protected_frames => True);
      Opened := Open_Outcome in CuBit.UI.App.Opened;
   end;
   if Opened then
      debugPrint ("config-inspector: native window ready" & ASCII.LF);
      Run_UI (Win);
      CuBit.UI.App.Close (Win);
   end if;
   CuBit.Process_Calls.Exit_Process;
end Main;
