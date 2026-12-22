------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Input;
with CuBit.UI.Keycaps;
with Desktop_Icon_Types;

package body Desktop_Icon_UI is
   package K  renames CuBit.Keys;
   package KC renames CuBit.UI.Keycaps;
   package Inp renames CuBit.UI.Input;
   package IT renames Desktop_Icon_Types;

   use type Ctl.Widget_Key, Ctl.Control_ID, Ctl.Pointer_Action, Ctl.Accessibility_Sink;
   use type G.Sort_Mode, G.Icon_Size_Preset, G.Desktop_Item_Kind;
   use type K.Key;

   ---------------------------------------------------------------------------
   --  Context Menu Builders
   ---------------------------------------------------------------------------
   procedure Build_Background_Menu
     (Model            : out PM.Model;
      Preset           : G.Icon_Size_Preset;
      Sort             : G.Sort_Mode;
      Can_Create_Files : Boolean)
   is
      Sort_Sub : PM.Menu_Count := 0;
      Size_Sub : PM.Menu_Count := 0;
   begin
      PM.Clear (Model);
      PM.Add (Model, PM.ROOT, "New Folder...", Cmd_New_Folder, Enabled => Can_Create_Files);
      PM.Add (Model, PM.ROOT, "Refresh Desktop", Cmd_Refresh);
      PM.Add_Separator (Model, PM.ROOT);

      PM.Add_Submenu (Model, PM.ROOT, "Sort By", Sort_Sub);
      if Sort_Sub > 0 then
         PM.Add (Model, Sort_Sub, "Manual", Cmd_Sort_Manual, Checked => Sort = G.Sort_Manual);
         PM.Add (Model, Sort_Sub, "Name", Cmd_Sort_Name, Checked => Sort = G.Sort_By_Name);
         PM.Add (Model, Sort_Sub, "Kind", Cmd_Sort_Kind, Checked => Sort = G.Sort_By_Kind);
         PM.Add (Model, Sort_Sub, "Type", Cmd_Sort_Type, Checked => Sort = G.Sort_By_Type);
      end if;

      PM.Add (Model, PM.ROOT, "Clean Up Grid", Cmd_Clean_Up);

      PM.Add_Submenu (Model, PM.ROOT, "Icon Size", Size_Sub);
      if Size_Sub > 0 then
         PM.Add (Model, Size_Sub, "Small (32 px)", Cmd_Size_32, Checked => Preset = G.Size_32);
         PM.Add (Model, Size_Sub, "Medium (48 px)", Cmd_Size_48, Checked => Preset = G.Size_48);
         PM.Add (Model, Size_Sub, "Large (64 px)", Cmd_Size_64, Checked => Preset = G.Size_64);
      end if;

      PM.Add_Separator (Model, PM.ROOT);
      PM.Add (Model, PM.ROOT, "Wallpaper & Appearance...", Cmd_Open_Appearance);
      PM.Add (Model, PM.ROOT, "Display Settings...", Cmd_Open_Display);
   end Build_Background_Menu;

   procedure Build_Item_Menu
     (Model      : out PM.Model;
      Item       : G.Desktop_Item;
      Zones      : Zone_List;
      Zone_Count : Natural)
   is
      Zone_Sub     : PM.Menu_Count := 0;
      Open_Chord   : constant K.Chord := (Pressed => K.Enter, Modifiers => K.No_Modifiers);
      Rename_Chord : constant K.Chord := (Pressed => K.F2, Modifiers => K.No_Modifiers);
      Delete_Chord : constant K.Chord := (Pressed => K.Delete, Modifiers => K.No_Modifiers);
   begin
      PM.Clear (Model);
      PM.Add (Model, PM.ROOT, "Open", Cmd_Open, Hint => Open_Chord);

      if Zone_Count > 0 and then Item.Kind /= G.Item_Mounted_Volume then
         PM.Add_Submenu (Model, PM.ROOT, "Open in Zone", Zone_Sub);
         if Zone_Sub > 0 then
            for I in 1 .. Natural'Min (Zone_Count, Max_Zone_Entries) loop
               if Zones (I).Len > 0 then
                  PM.Add
                    (Model, Zone_Sub,
                     Zones (I).Label (1 .. Zones (I).Len),
                     Cmd_Open_In_Zone_Base + I);
               end if;
            end loop;
         end if;
      end if;

      PM.Add_Separator (Model, PM.ROOT);

      case Item.Kind is
         when G.Item_Pinned_App =>
            PM.Add (Model, PM.ROOT, "Unpin from Desktop", Cmd_Unpin);

         when G.Item_Desktop_Folder | G.Item_Desktop_File =>
            PM.Add (Model, PM.ROOT, "Rename...", Cmd_Rename, Hint => Rename_Chord);
            PM.Add
              (Model, PM.ROOT, "Delete...", Cmd_Delete,
               Hint  => Delete_Chord,
               Shade => KC.Danger);

         when G.Item_Mounted_Volume =>
            PM.Add (Model, PM.ROOT, "Eject", Cmd_Eject, Enabled => Item.Ejectable);
      end case;

      PM.Add_Separator (Model, PM.ROOT);
      PM.Add (Model, PM.ROOT, "Properties...", Cmd_Properties);
   end Build_Item_Menu;

   ---------------------------------------------------------------------------
   --  Modal Helpers
   ---------------------------------------------------------------------------
   procedure Set_Zone (M : in out Modal_State; Label : String) is
      N : constant Natural := Natural'Min (Label'Length, M.Zone_Name'Length);
   begin
      M.Zone_Name := [others => ' '];
      if N > 0 then
         M.Zone_Name (1 .. N) := Label (Label'First .. Label'First + N - 1);
      end if;
      M.Zone_Len := N;
   end Set_Zone;

   procedure Set_Error (M : in out Modal_State; Msg : String) is
      N : constant Natural := Natural'Min (Msg'Length, M.Error_Text'Length);
   begin
      M.Error_Text := [others => ' '];
      if N > 0 then
         M.Error_Text (1 .. N) := Msg (Msg'First .. Msg'First + N - 1);
      end if;
      M.Error_Len := N;
   end Set_Error;

   function Format_Size (Bytes : Unsigned_64) return String is
      function Trim (S : String) return String is
        (if S'Length > 0 and then S (S'First) = ' '
         then S (S'First + 1 .. S'Last) else S);
   begin
      if Bytes < 1_024 then
         return Trim (Unsigned_64'Image (Bytes)) & " B";
      elsif Bytes < 1_024 * 1_024 then
         return Trim (Unsigned_64'Image (Bytes / 1_024)) & " KiB";
      else
         return Trim (Unsigned_64'Image (Bytes / (1_024 * 1_024))) & " MiB";
      end if;
   end Format_Size;

   function Kind_Name (K_Val : G.Desktop_Item_Kind) return String is
     (case K_Val is
         when G.Item_Pinned_App     => "Pinned Application",
         when G.Item_Desktop_Folder => "Desktop Folder",
         when G.Item_Desktop_File   => "Desktop File",
         when G.Item_Mounted_Volume => "Mounted Volume");

   procedure Reset_Common (M : in out Modal_State; K_Val : Modal_Kind; Zone_Label : String) is
   begin
      M.Kind := K_Val;
      Set_Zone (M, Zone_Label);
      Set_Error (M, "");
      Foc.Clear (M.Focus);
      CuBit.UI.State.Begin_Frame (M.UI_State);
      Ctl.Clear (M.Controls);
      M.Dirty := True;
   end Reset_Common;

   procedure Close (M : in out Modal_State) is
   begin
      M.Kind := Modal_None;
      Set_Error (M, "");
      Foc.Clear (M.Focus);
      Ctl.Clear (M.Controls);
      M.Dirty := True;
   end Close;

   procedure Open_New_Folder (M : in out Modal_State; Zone_Label : String) is
      Acc : Boolean := False;
   begin
      Reset_Common (M, Modal_New_Folder, Zone_Label);
      Ed.Initialize (M.Edit, "New Folder", Acc);
      Ed.Select_All (M.Edit);
      M.Focus.Focused := Ctl.To_Control_ID (Key_Input);
   end Open_New_Folder;

   procedure Open_Rename (M : in out Modal_State; Item : G.Desktop_Item; Zone_Label : String) is
      Acc : Boolean := False;
   begin
      Reset_Common (M, Modal_Rename, Zone_Label);
      M.Item := Item;
      Ed.Initialize (M.Edit, G.Label_Text (Item.Label), Acc);
      Ed.Select_All (M.Edit);
      M.Focus.Focused := Ctl.To_Control_ID (Key_Input);
   end Open_Rename;

   procedure Open_Delete (M : in out Modal_State; Item : G.Desktop_Item; Zone_Label : String) is
   begin
      Reset_Common (M, Modal_Delete, Zone_Label);
      M.Item := Item;
      --  Destructive confirmation: default focus strictly on Cancel!
      M.Focus.Focused := Ctl.To_Control_ID (Key_Cancel);
   end Open_Delete;

   procedure Open_Properties (M : in out Modal_State; Item : G.Desktop_Item; Zone_Label : String) is
   begin
      Reset_Common (M, Modal_Properties, Zone_Label);
      M.Item := Item;
      M.Focus.Focused := Ctl.To_Control_ID (Key_Cancel);
   end Open_Properties;

   function Input_Text (M : Modal_State) return String is (Ed.Content (M.Edit));

   ---------------------------------------------------------------------------
   --  Boxes Tree Construction (HIG-compliant Begin_Modal + Sections + Forms)
   ---------------------------------------------------------------------------
   procedure Build_Tree (M : in out Modal_State) is
      Zone_Tx : constant String :=
        (if M.Zone_Len > 0 then M.Zone_Name (1 .. M.Zone_Len) else "System");
   begin
      B.Clear (M.Tree);

      case M.Kind is
         when Modal_None =>
            null;

         when Modal_New_Folder =>
            B.Begin_Modal (M.Tree, "New Folder", Min_Width => 380);
            B.Add_Wrapping_Label
              (M.Tree, "Create a folder on the " & Zone_Tx & " Desktop.",
               Style => B.Muted_Text);
            B.Begin_Section (M.Tree, "Folder Name");
            B.Begin_Form (M.Tree, Min_Label_Width => 72);
            B.Begin_Form_Row (M.Tree, "Name");
            B.Add_Text_Input
              (M.Tree,
               Placeholder => "Folder name",
               Id          => BR.Key_Id (Key_Input),
               Min_Width   => 180,
               Pref_Width  => 240,
               Fill        => True,
               Accessible_Name => "Folder name");
            B.End_Box (M.Tree); -- Form_Row
            B.End_Box (M.Tree); -- Form
            B.End_Box (M.Tree); -- Section
            if M.Error_Len > 0 then
               B.Add_Wrapping_Label (M.Tree, M.Error_Text (1 .. M.Error_Len), Style => B.Body_Text);
            end if;
            B.Begin_Action_Bar (M.Tree);
            BR.Add_Button (M.Tree, "Cancel", BR.Key_Id (Key_Cancel));
            BR.Add_Button (M.Tree, "Create", BR.Key_Id (Key_Submit), Tone => B.Button_Accent);
            B.End_Box (M.Tree);
            B.End_Box (M.Tree); -- Modal

         when Modal_Rename =>
            B.Begin_Modal (M.Tree, "Rename Item", Min_Width => 380);
            B.Add_Wrapping_Label
              (M.Tree, "Renaming '" & G.Label_Text (M.Item.Label) & "' in " & Zone_Tx & ".",
               Style => B.Muted_Text);
            B.Begin_Section (M.Tree, "Item Name");
            B.Begin_Form (M.Tree, Min_Label_Width => 80);
            B.Begin_Form_Row (M.Tree, "New name");
            B.Add_Text_Input
              (M.Tree,
               Placeholder => "Item name",
               Id          => BR.Key_Id (Key_Input),
               Min_Width   => 180,
               Pref_Width  => 240,
               Fill        => True,
               Accessible_Name => "New item name");
            B.End_Box (M.Tree);
            B.End_Box (M.Tree);
            B.End_Box (M.Tree);
            if M.Error_Len > 0 then
               B.Add_Wrapping_Label (M.Tree, M.Error_Text (1 .. M.Error_Len), Style => B.Body_Text);
            end if;
            B.Begin_Action_Bar (M.Tree);
            BR.Add_Button (M.Tree, "Cancel", BR.Key_Id (Key_Cancel));
            BR.Add_Button (M.Tree, "Rename", BR.Key_Id (Key_Submit), Tone => B.Button_Accent);
            B.End_Box (M.Tree);
            B.End_Box (M.Tree);

         when Modal_Delete =>
            B.Begin_Modal (M.Tree, "Delete Permanently?", Danger => True, Min_Width => 400);
            B.Begin_Section (M.Tree, "Confirmation");
            B.Add_Wrapping_Label
              (M.Tree,
               "Remove '" & G.Label_Text (M.Item.Label) & "' from the " & Zone_Tx & " Desktop?");
            B.Add_Wrapping_Label
              (M.Tree,
               (if M.Item.Kind = G.Item_Desktop_Folder
                then "Empty folders are removed immediately and cannot be undone."
                else "This file will be permanently deleted and cannot be undone."),
               Style => B.Muted_Text);
            B.End_Box (M.Tree);
            B.Begin_Action_Bar (M.Tree);
            BR.Add_Button (M.Tree, "Cancel", BR.Key_Id (Key_Cancel));
            BR.Add_Button (M.Tree, "Delete", BR.Key_Id (Key_Submit), Tone => B.Button_Danger);
            B.End_Box (M.Tree);
            B.End_Box (M.Tree);

         when Modal_Properties =>
            B.Begin_Modal (M.Tree, G.Label_Text (M.Item.Label), Min_Width => 420);
            B.Begin_Section (M.Tree, "Properties");
            B.Add_Key_Value (M.Tree, "Kind", Kind_Name (M.Item.Kind), Key_Width => 96);
            B.Add_Key_Value (M.Tree, "Target", G.Target_Text (M.Item.Target), Key_Width => 96);
            if M.Item.Kind = G.Item_Desktop_File then
               B.Add_Key_Value (M.Tree, "Size", Format_Size (M.Item.File_Size), Key_Width => 96);
            elsif M.Item.Kind = G.Item_Mounted_Volume then
               B.Add_Key_Value
                 (M.Tree, "Removable",
                  (if M.Item.Ejectable then "Yes (Safe Eject available)" else "Fixed / Read-only"),
                  Key_Width => 96);
            end if;
            B.Add_Key_Value (M.Tree, "Trust Zone", Zone_Tx, Key_Width => 96);
            B.End_Box (M.Tree);
            B.Begin_Action_Bar (M.Tree);
            BR.Add_Button (M.Tree, "Close", BR.Key_Id (Key_Cancel), Tone => B.Button_Accent);
            B.End_Box (M.Tree);
            B.End_Box (M.Tree);
      end case;
   end Build_Tree;

   procedure Measure
     (M      : in out Modal_State;
      Max_W  : Natural;
      Max_H  : Natural;
      Out_W  : out Positive;
      Out_H  : out Positive)
   is
      Box : UI.Rect;
   begin
      if M.Kind = Modal_None then
         Out_W := 320;
         Out_H := 160;
         return;
      end if;
      Build_Tree (M);
      B.Arrange_Modal
        (M.Tree,
         Parent    => (0, 0, Natural'Max (360, Max_W), Natural'Max (200, Max_H)),
         Modal_Box => Box,
         Margin    => 0);
      Out_W := Positive'Max (320, Natural'Min (Natural'Max (320, Max_W), Box.w));
      Out_H := Positive'Max (140, Natural'Min (Natural'Max (140, Max_H), Box.h));
      M.Layout_W := Out_W;
      M.Layout_H := Out_H;
   end Measure;

   procedure Render
     (M      : in out Modal_State;
      Canvas : UI.Canvas;
      Th     : UI.Theme;
      A11y   : Ctl.Accessibility_Sink := null)
   is
      W : constant Natural := Canvas.width;
      H : constant Natural := Canvas.height;

      function Lookup_Edit (ID : Ctl.Control_ID) return BR.Text_Input_Access is
      begin
         if ID = Ctl.To_Control_ID (Key_Input) then
            return M.Edit'Unrestricted_Access;
         end if;
         return null;
      end Lookup_Edit;

      Extras : constant BR.Render_Extras :=
        (Focus       => M.Focus'Unrestricted_Access,
         Text_Inputs => Lookup_Edit'Unrestricted_Access,
         Full_Bounds => (0, 0, W, H),
         others      => <>);
   begin
      if M.Kind = Modal_None or else W = 0 or else H = 0 then
         return;
      end if;

      Build_Tree (M);
      B.Arrange (M.Tree, (0, 0, W, H));

      Ctl.Clear (M.Controls);
      if A11y /= null then
         A11y.all := (others => <>);
         Ctl.Attach_Accessibility (M.Controls, A11y);
      else
         Ctl.Attach_Accessibility (M.Controls, null);
      end if;

      BR.Draw
        (C              => Canvas,
         UI             => M.UI_State,
         Map            => M.Controls,
         T              => M.Tree,
         Colors         => Th,
         Damage         => (0, 0, W, H),
         Retained_Input => True,
         Extras         => Extras);

      M.Layout_W := W;
      M.Layout_H := H;
      M.Dirty := False;
   end Render;

   procedure Try_Submit (M : in out Modal_State; Outcome : out Modal_Outcome) is
   begin
      Outcome := Outcome_None;
      case M.Kind is
         when Modal_None =>
            null;
         when Modal_New_Folder =>
            declare
               Name : constant String := Ed.Content (M.Edit);
            begin
               if IT.Valid_Entry_Name (Name) then
                  Set_Error (M, "");
                  Outcome := Outcome_Create_Folder;
               else
                  Set_Error (M, "Enter a valid folder name without '/' or '..'.");
                  M.Dirty := True;
               end if;
            end;
         when Modal_Rename =>
            declare
               Name : constant String := Ed.Content (M.Edit);
            begin
               if IT.Valid_Entry_Name (Name) then
                  Set_Error (M, "");
                  Outcome := Outcome_Rename_Entry;
               else
                  Set_Error (M, "Enter a valid name without '/' or '..'.");
                  M.Dirty := True;
               end if;
            end;
         when Modal_Delete =>
            Outcome := Outcome_Delete_Entry;
         when Modal_Properties =>
            Outcome := Outcome_Cancelled;
      end case;
   end Try_Submit;

   procedure Handle_Pointer
     (M       : in out Modal_State;
      Action  : Ctl.Pointer_Action;
      Local_X : Natural;
      Local_Y : Natural;
      Changed : out Boolean;
      Outcome : out Modal_Outcome)
   is
      function Lookup_Edit (ID : Ctl.Control_ID) return BR.Text_Input_Access is
      begin
         if ID = Ctl.To_Control_ID (Key_Input) then
            return M.Edit'Unrestricted_Access;
         end if;
         return null;
      end Lookup_Edit;

      Hooks : constant BE.Event_Hooks :=
        (Extras => (Focus       => M.Focus'Unrestricted_Access,
                    Text_Inputs => Lookup_Edit'Unrestricted_Access,
                    others      => <>),
         others => <>);
      Kind_W : constant Unsigned_64 :=
        (case Action is
            when Ctl.Pointer_Move    => Inp.INPUT_POINTER_MOVE,
            when Ctl.Pointer_Press   => Inp.INPUT_POINTER_DOWN,
            when Ctl.Pointer_Release => Inp.INPUT_POINTER_UP,
            when Ctl.Pointer_Cancel  => Inp.INPUT_POINTER_UP);
      Evt : constant Inp.Input_Event :=
        (kind     => Kind_W,
         payload0 => Shift_Left (Unsigned_64 (Local_X), 32) or Unsigned_64 (Local_Y),
         payload1 => (if Action = Ctl.Pointer_Press then 1 else 0),
         others   => <>);
      Hit_ID  : constant Ctl.Control_ID := Ctl.Hit (M.Controls, Local_X, Local_Y);
      P_Chg   : Boolean := False;
      P_Hdl   : Boolean := False;
      Res     : BE.Event_Result;
      Act_ID  : Ctl.Control_ID := Ctl.NO_CONTROL;
      Has_Act : Boolean := False;
   begin
      Changed := False;
      Outcome := Outcome_None;
      if M.Kind = Modal_None then
         return;
      end if;

      if Hit_ID /= Ctl.NO_CONTROL then
         Ctl.Dispatch_Pointer (M.Controls, Hit_ID, Action, Local_X, Local_Y, P_Chg, P_Hdl);
      end if;
      BE.Process_Event (M.Tree, M.Controls, M.Focus, Evt, Hooks, Res);
      Changed := P_Chg or else P_Hdl or else Res.Needs_Repaint;

      Ctl.Take_Any_Activated (M.Controls, Act_ID, Has_Act);
      if Has_Act then
         if Act_ID = Ctl.To_Control_ID (Key_Cancel) then
            Outcome := Outcome_Cancelled;
            Changed := True;
         elsif Act_ID = Ctl.To_Control_ID (Key_Submit) then
            Try_Submit (M, Outcome);
            Changed := True;
         end if;
      end if;
      if Changed then
         M.Dirty := True;
      end if;
   end Handle_Pointer;

   procedure Handle_Key
     (M       : in out Modal_State;
      Key     : K.Key;
      Mods    : K.Modifier_Set;
      Ch      : Character;
      Changed : out Boolean;
      Outcome : out Modal_Outcome)
   is
      function Lookup_Edit (ID : Ctl.Control_ID) return BR.Text_Input_Access is
      begin
         if ID = Ctl.To_Control_ID (Key_Input) then
            return M.Edit'Unrestricted_Access;
         end if;
         return null;
      end Lookup_Edit;

      Hooks : constant BE.Event_Hooks :=
        (Extras => (Focus       => M.Focus'Unrestricted_Access,
                    Text_Inputs => Lookup_Edit'Unrestricted_Access,
                    others      => <>),
         others => <>);
      Key_Evt : constant Inp.Input_Event :=
        (kind      => Inp.INPUT_KEY_DOWN,
         key       => Key,
         modifiers => Mods,
         others    => <>);
      Res     : BE.Event_Result;
      Act_ID  : Ctl.Control_ID := Ctl.NO_CONTROL;
      Has_Act : Boolean := False;
   begin
      Changed := False;
      Outcome := Outcome_None;
      if M.Kind = Modal_None then
         return;
      end if;

      if Key = K.Escape then
         Outcome := Outcome_Cancelled;
         Changed := True;
         return;
      end if;

      if Key in K.Enter | K.Keypad_Enter
        and then M.Kind in Modal_New_Folder | Modal_Rename
        and then M.Focus.Focused = Ctl.To_Control_ID (Key_Input)
      then
         Try_Submit (M, Outcome);
         Changed := True;
         return;
      end if;

      if not Foc.Has_Text_Focus (M.Focus) and then Key in K.Left | K.Right then
         Foc.Move (M.Focus, Forward => (Key = K.Right));
         Changed := True;
         M.Dirty := True;
         return;
      end if;

      BE.Process_Event (M.Tree, M.Controls, M.Focus, Key_Evt, Hooks, Res);
      Changed := Res.Needs_Repaint;

      if not Res.Consumed
        and then Foc.Has_Text_Focus (M.Focus)
        and then not Mods (K.Ctrl) and then not Mods (K.Alt) and then not Mods (K.Super)
        and then Character'Pos (Ch) in 32 .. 126
      then
         declare
            T_Evt : constant Inp.Input_Event :=
              (kind     => Inp.INPUT_TEXT,
               payload0 => Unsigned_64 (Character'Pos (Ch)),
               others   => <>);
            T_Res : BE.Event_Result;
         begin
            BE.Process_Event (M.Tree, M.Controls, M.Focus, T_Evt, Hooks, T_Res);
            Changed := Changed or else T_Res.Needs_Repaint;
         end;
      end if;

      Ctl.Take_Any_Activated (M.Controls, Act_ID, Has_Act);
      if Has_Act then
         if Act_ID = Ctl.To_Control_ID (Key_Cancel) then
            Outcome := Outcome_Cancelled;
            Changed := True;
         elsif Act_ID = Ctl.To_Control_ID (Key_Submit) then
            Try_Submit (M, Outcome);
            Changed := True;
         end if;
      end if;
      if Changed then
         M.Dirty := True;
      end if;
   end Handle_Key;
end Desktop_Icon_UI;
