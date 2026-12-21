------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native read-only Config Inspector shell (config-inspector.app), wired to
--  Config_Inspector_View for HIG layout, live key filtering, CuBit Isometric
--  icons, and contextual help.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Clipboard_Chords;
with CuBit.Config_Inspection;
with CuBit.Console_Route;
with CuBit.Desktop_Protocol;
with CuBit.Keys;
with CuBit.Logging;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.Settings.Inspection;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Clipboard;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with CuBit.UI.Trees;
with Config_Inspector_View;
with Config_Tree;
with Startup;

procedure Main is
   package T    renames Config_Tree;
   package P    renames CuBit.Config_Inspection;
   package V_Pk renames Config_Inspector_View;
   package MD   renames CuBit.UI.Message_Dialogs;
   package TT   renames CuBit.UI.Tooltips;
   use type P.Status;

   Win      : CuBit.UI.App.Window;
   UI       : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : aliased V_Pk.View_State;

   procedure Read_Selected is
   begin
      View.Value := (others => <>);
      View.Value_Scroll := 0;
      View.Value_Status := P.OK;
      if View.Selected in 1 .. View.Model.Count
        and then View.Model.Nodes (View.Selected).Has_Value
      then
         CuBit.Settings.Inspection.Inspect
           (Startup.Settings.Inspector, P.Read_Value,
            T.Key (View.Model, View.Selected), P.Machine_Context,
            View.Value, View.Value_Status);
      end if;
   end Read_Selected;

   procedure Refresh is
      Draft       : T.Model;
      Names       : P.Text;
      Cursor      : Natural := 0;
      Prev_Cursor : Natural;
      Accepted    : Boolean;
      Old_Key     : constant String := T.Key (View.Model, View.Selected);
   begin
      T.Begin_Load (View.Model, Draft);
      for Page in 1 .. T.Maximum_Nodes loop
         Prev_Cursor := Cursor;
         CuBit.Settings.Inspection.Inspect_Page
           (Startup.Settings.Inspector, "", P.Machine_Context, Cursor, Names, View.Load_Status);
         if View.Load_Status /= P.OK then
            return;
         end if;
         T.Append_Names (View.Model, Draft, Names.Data (1 .. Names.Length), Accepted);
         if not Accepted then
            View.Load_Status := P.Invalid_Request;
            return;
         end if;
         exit when Cursor = 0;
         if Cursor <= Prev_Cursor then
            View.Load_Status := P.Invalid_Request;
            return;
         end if;
      end loop;
      if Cursor /= 0 then
         View.Load_Status := P.Too_Large;
         return;
      end if;
      T.Commit_Load (View.Model, Draft);
      View.Loaded := True;
      View.Selected := T.Find (View.Model, Old_Key);
      if View.Selected = 0 then
         View.Selected := 1;
      end if;
      View.Tree_Scroll := 0;
      V_Pk.Rebuild_Rows (View);
      Read_Selected;
      debugPrint ("config-inspector: snapshot ready" & ASCII.LF);
   end Refresh;

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : Rect) is
   begin
      CuBit.UI.State.Begin_Frame (UI);
      V_Pk.Render
        (View,
         CuBit.UI.App.Canvas (Win_Arg, Damage),
         UI,
         Controls,
         CuBit.UI.App.Full_Rect (Win_Arg),
         Current_Theme);
      CuBit.UI.State.Finish_Frame (UI);
   end Render;

   procedure Copy_Selected (Win_Arg : CuBit.UI.App.Window; Key_Only : Boolean) is
      Result    : CuBit.UI.Clipboard.Outcome;
      Has_Value : constant Boolean := V_Pk.Can_Copy_Value (View);
   begin
      if not V_Pk.Can_Copy_Key (View) then
         return;
      end if;
      CuBit.UI.Clipboard.Copy_Text
        (CuBit.UI.App.Surface_ID (Win_Arg),
         (if Has_Value and then not Key_Only
          then View.Value.Data (1 .. View.Value.Length)
          else T.Key (View.Model, View.Selected)),
         CuBit.UI.Clipboard.Ordinary, Result);
      V_Pk.Set_Notice
        (View,
         (if Has_Value and then not Key_Only
          then "Copied value to clipboard"
          else "Copied key to clipboard"));
      debugPrint ("config-inspector: copy " & CuBit.UI.Clipboard.Image (Result) & ASCII.LF);
   end Copy_Selected;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out Rect;
      Running : in out Boolean)
   is
      package Keys renames CuBit.Keys;
      use type Keys.Key, Clipboard_Chords.Command;
      Mods          : constant Keys.Modifier_Set := CuBit.UI.Input.Modifiers_Of (Event);
      Pressed       : constant Keys.Key := CuBit.UI.Input.Key_Of (Event);
      X, Y, Pos     : Natural;
      Hit           : CuBit.UI.Controls.Control_ID;
      Changed       : Boolean := False;
      Edit_Changed  : Boolean := False;
      Old_Selection : constant Natural := View.Selected;
      Tip_Dmg       : Rect;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_CONFIGURE then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         return;
      end if;

      if MD.Is_Open (View.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
               MD.Handle_Key (View.Help_Dialog, CuBit.UI.Input.Chord_Of (Event), Ans);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
               MD.Handle_Pointer
                 (View.Help_Dialog, CuBit.UI.Controls.Pointer_Press,
                  CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event), Ans);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
               MD.Handle_Pointer
                 (View.Help_Dialog, CuBit.UI.Controls.Pointer_Release,
                  CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event), Ans);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
               MD.Handle_Pointer
                 (View.Help_Dialog, CuBit.UI.Controls.Pointer_Move,
                  CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event), Ans);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
            pragma Unreferenced (Ans);
         end;
         return;
      end if;

      if Event.kind = CuBit.UI.App.INPUT_TEXT and then View.Filter_Focused then
         if Event.payload0 in 32 .. 126 then
            V_Pk.Filter_Edits.Insert (View.Filter_Edit, [1 => Character'Val (Event.payload0)], Edit_Changed);
            if Edit_Changed then
               V_Pk.Rebuild_Rows (View);
               Changed := True;
            end if;
         end if;

      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN
        and then not View.Filter_Focused
        and then CuBit.UI.Clipboard.Command_Of (Event.payload0, Event.payload1) = Clipboard_Chords.Copy_Command
      then
         Copy_Selected (Win_Arg, Key_Only => Mods (Keys.Shift));
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         return;

      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         V_Pk.Dismiss_Tooltip (View, Tip_Dmg);
         V_Pk.Clear_Notice (View);

         if Mods (Keys.Ctrl) and then Pressed = Keys.F then
            View.Filter_Focused := True;
            V_Pk.Filter_Edits.Select_All (View.Filter_Edit);
            Changed := True;
         elsif View.Filter_Focused then
            if Pressed = Keys.Escape then
               if V_Pk.Active_Filter (View)'Length > 0 then
                  V_Pk.Filter_Edits.Initialize (View.Filter_Edit, "", Edit_Changed);
                  V_Pk.Rebuild_Rows (View);
               end if;
               View.Filter_Focused := False;
               View.Focused := True;
               Changed := True;
            elsif Pressed in Keys.Enter | Keys.Down then
               View.Filter_Focused := False;
               View.Focused := True;
               Changed := True;
            elsif Pressed = Keys.Backspace then
               V_Pk.Filter_Edits.Backspace (View.Filter_Edit, Edit_Changed);
               if Edit_Changed then
                  V_Pk.Rebuild_Rows (View);
                  Changed := True;
               end if;
            elsif Pressed = Keys.Delete then
               V_Pk.Filter_Edits.Delete_Forward (View.Filter_Edit, Edit_Changed);
               if Edit_Changed then
                  V_Pk.Rebuild_Rows (View);
                  Changed := True;
               end if;
            elsif Pressed = Keys.Left then
               V_Pk.Filter_Edits.Move (View.Filter_Edit, V_Pk.Filter_Edits.Move_Left, Extend_Selection => Mods (Keys.Shift));
               Changed := True;
            elsif Pressed = Keys.Right then
               V_Pk.Filter_Edits.Move (View.Filter_Edit, V_Pk.Filter_Edits.Move_Right, Extend_Selection => Mods (Keys.Shift));
               Changed := True;
            elsif Mods (Keys.Ctrl) and then Pressed = Keys.A then
               V_Pk.Filter_Edits.Select_All (View.Filter_Edit);
               Changed := True;
            end if;
         else
            if Pressed = Keys.Escape then
               if V_Pk.Active_Filter (View)'Length > 0 then
                  V_Pk.Filter_Edits.Initialize (View.Filter_Edit, "", Edit_Changed);
                  V_Pk.Rebuild_Rows (View);
                  Changed := True;
               else
                  Running := False;
               end if;
            elsif Pressed = Keys.F5 then
               Refresh;
               Changed := True;
            elsif View.Focused then
               V_Pk.Rebuild_Rows (View);
               if View.Rows.Count > 0 then
                  Pos := 1;
                  for I in 1 .. View.Rows.Count loop
                     if View.Rows.IDs (I) = View.Selected then
                        Pos := I;
                     end if;
                  end loop;
                  case Pressed is
                     when Keys.Up =>
                        if Pos > 1 then
                           View.Selected := View.Rows.IDs (Pos - 1);
                        end if;
                     when Keys.Down =>
                        if Pos < View.Rows.Count then
                           View.Selected := View.Rows.IDs (Pos + 1);
                        end if;
                     when Keys.Home =>
                        View.Selected := View.Rows.IDs (1);
                     when Keys.End_Key =>
                        View.Selected := View.Rows.IDs (View.Rows.Count);
                     when Keys.Enter | Keys.Space =>
                        if View.Model.Nodes (View.Selected).Child /= 0 then
                           View.Model.Nodes (View.Selected).Expanded :=
                             not View.Model.Nodes (View.Selected).Expanded;
                        end if;
                     when Keys.Right =>
                        if not View.Model.Nodes (View.Selected).Expanded then
                           View.Model.Nodes (View.Selected).Expanded := True;
                        elsif View.Model.Nodes (View.Selected).Child /= 0 then
                           View.Selected := View.Model.Nodes (View.Selected).Child;
                        end if;
                     when Keys.Left =>
                        if View.Model.Nodes (View.Selected).Expanded
                          and then View.Model.Nodes (View.Selected).Child /= 0
                        then
                           View.Model.Nodes (View.Selected).Expanded := False;
                        elsif View.Model.Nodes (View.Selected).Parent /= 0 then
                           View.Selected := View.Model.Nodes (View.Selected).Parent;
                        end if;
                     when others =>
                        return;
                  end case;
                  V_Pk.Reveal_Selection (View);
                  Changed := True;
               end if;
            end if;
         end if;

      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         TT.Pointer_At (View.Tip, View.Tips, Controls, X, Y, CuBit.Monotonic.Milliseconds, Tip_Dmg);
         if not Is_Empty (Tip_Dmg) then
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;

      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         Hit := CuBit.UI.Controls.Hit (Controls, X, Y);
         View.Filter_Focused := (Hit = V_Pk.Filter_ID);
         View.Focused := Point_In_Rect (X, Y, View.Tree_Bounds);
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);

      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         Hit := CuBit.UI.Controls.Hit (Controls, X, Y);
         if Hit = V_Pk.Refresh_ID and then CuBit.UI.Controls.Take_Activated (Controls, Hit) then
            V_Pk.Clear_Notice (View);
            Refresh;
            Changed := True;
         elsif Hit = V_Pk.Copy_Value_ID and then CuBit.UI.Controls.Take_Activated (Controls, Hit) then
            V_Pk.Clear_Notice (View);
            Copy_Selected (Win_Arg, Key_Only => False);
            Changed := True;
         elsif Hit = V_Pk.Copy_Key_ID and then CuBit.UI.Controls.Take_Activated (Controls, Hit) then
            V_Pk.Clear_Notice (View);
            Copy_Selected (Win_Arg, Key_Only => True);
            Changed := True;
         elsif Hit = V_Pk.Clear_Filter_ID and then CuBit.UI.Controls.Take_Activated (Controls, Hit) then
            V_Pk.Clear_Notice (View);
            V_Pk.Filter_Edits.Initialize (View.Filter_Edit, "", Edit_Changed);
            View.Filter_Focused := False;
            View.Focused := True;
            V_Pk.Rebuild_Rows (View);
            Changed := True;
         elsif Hit = V_Pk.Help_ID and then CuBit.UI.Controls.Take_Activated (Controls, Hit) then
            V_Pk.Clear_Notice (View);
            View.Activate_Help_ID := Hit;
            Changed := True;
         elsif Hit >= V_Pk.First_Row_ID then
            declare
               Found   : Boolean := False;
               Ordinal : Natural := 0;
               Click   : CuBit.UI.Trees.Click_Action := CuBit.UI.Trees.Click_None;
               use type CuBit.UI.Trees.Click_Action;
            begin
               CuBit.UI.Trees.Hit_Ordinal (View.Tree, Controls, V_Pk.First_Row_ID, X, Y, Found, Ordinal);
               if Found and then Ordinal <= View.Rows.Count then
                  V_Pk.Clear_Notice (View);
                  Pos := View.Rows.IDs (Ordinal);
                  if Pos in 1 .. View.Model.Count then
                     View.Selected := Pos;
                     CuBit.UI.Trees.Classify_Click
                       (View.Tree, Pos, View.Model.Nodes (Pos).Depth,
                        View.Model.Nodes (Pos).Child /= 0, X, CuBit.Monotonic.Milliseconds, Click);
                     if Click = CuBit.UI.Trees.Click_Toggled then
                        View.Model.Nodes (Pos).Expanded := not View.Model.Nodes (Pos).Expanded;
                        V_Pk.Rebuild_Rows (View);
                     end if;
                     Changed := True;
                  end if;
               end if;
            end;
         end if;

      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         declare
            Wheel     : constant Integer := CuBit.UI.App.Pointer_Wheel_Delta (Event);
            Tree_Chg  : Boolean := False;
         begin
            if Point_In_Rect (X, Y, View.Tree_Bounds) then
               View.Tree.Scroll := View.Tree_Scroll;
               CuBit.UI.Trees.Handle_Wheel (View.Tree, X, Y, Wheel, Tree_Chg);
               View.Tree_Scroll := View.Tree.Scroll;
               if Tree_Chg then
                  Dirty := Union_Rect (Dirty, View.Tree_Bounds);
               end if;
            elsif Point_In_Rect (X, Y, View.Value_Bounds) then
               if Wheel > 0 and then View.Value_Scroll > 0 then
                  View.Value_Scroll := View.Value_Scroll - 1;
               elsif Wheel < 0 then
                  View.Value_Scroll := Natural'Min (View.Value_Max_Scroll, View.Value_Scroll + 1);
               end if;
               Dirty := Union_Rect (Dirty, View.Value_Bounds);
            end if;
         end;
      end if;

      if View.Selected /= Old_Selection then
         Read_Selected;
      end if;
      if Changed then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
     (V_Pk.Next_Tooltip_Deadline (View));

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Running);
      Tip_Dmg : Rect;
   begin
      V_Pk.Tick_Tooltip (View, CuBit.Monotonic.Milliseconds, Tip_Dmg);
      if not Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end On_Deadline;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui            => UI,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline,
      Activity_Wait => True);

   Opened    : Boolean;
   Announced : Boolean;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Logging.Announce ("config-inspector: started (read-only)", Announced, Startup.Logstore);
   V_Pk.Initialize (View);
   Refresh;
   declare
      Open_Outcome : CuBit.UI.App.Open_Result;
   begin
      CuBit.UI.App.Open
        (Win, 860, 560,
         CuBit.UI.App.WINDOW_FLAG_DECORATED or CuBit.UI.App.WINDOW_FLAG_RESIZABLE or
         CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE or CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE or
         CuBit.UI.App.WINDOW_FLAG_CLOSEABLE or
         CuBit.Desktop_Protocol.Window_Feature'Enum_Rep (CuBit.Desktop_Protocol.Graceful_Close),
         Open_Outcome,
         title            => "Config Inspector",
         protected_frames => True,
         minimum_width    => 640,
         minimum_height   => 420);
      Opened := Open_Outcome in CuBit.UI.App.Opened;
   end;
   if Opened then
      debugPrint ("config-inspector: native window ready" & ASCII.LF);
      Run_UI (Win);
      CuBit.UI.App.Close (Win);
   end if;
   CuBit.Process_Calls.Exit_Process;
end Main;
