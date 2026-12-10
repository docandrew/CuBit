------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  CCL_Console_Shell - toolkit menubar, tabbed sheets, modal file dialogs,
--  and cross-sheet node copy/paste + neighbor rewiring.
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.Interfaces.Console;
with CuBit.Keys;
with CuBit.UI.Keycaps;

package body CCL_Console_Shell is
   use CuBit.UI;
   use type CCL.Interfaces.Console.Notation;
   use type CCL.Interfaces.Console.Theme;
   use type CuBit.UI.File_Dialogs.Dialog_Action;
   use type CuBit.UI.File_Dialogs.Dialog_Mode;
   use type CuBit.UI.File_Dialogs.Event_Kind;
   use type CCL_Console_View.Event_Kind;

   package Keys renames CuBit.Keys;
   package Menus renames CuBit.UI.Menus;
   package Tabs renames CuBit.UI.Tab_Strips;
   package Dialogs renames CuBit.UI.File_Dialogs;

   function Trimmed_Nat (V : Natural) return String is
      S : constant String := Natural'Image (V);
   begin
      return S (S'First + 1 .. S'Last);
   end Trimmed_Nat;

   function Shell_Theme return Theme is
   begin
      if CCL_Console_View.Theme = CCL.Interfaces.Console.Daylight then
         return CuBit_Alloy;
      else
         return
           (desktop             => 16#0C0F14#,
            panel               => 16#181F2B#,
            face                => 16#232D3F#,
            edge                => 16#3B485E#,
            shadow              => 16#11161F#,
            darkShadow          => 16#080B10#,
            highlight           => 16#4A5D7A#,
            text                => 16#E6EDF5#,
            muted               => 16#8B97AA#,
            accent              => 16#5CC8FF#,
            good                => 16#7EE0B5#,
            danger              => 16#FF6B7A#,
            field               => 16#131A26#,
            selection           => 16#23466E#,
            selectionText       => 16#FFFFFF#,
            activeTitleTop      => 16#233852#,
            activeTitleBottom   => 16#152236#,
            inactiveTitleTop    => 16#1D2636#,
            inactiveTitleBottom => 16#141B26#,
            titleBar            => 16#1A2332#,
            menuRule            => 16#2C384D#);
      end if;
   end Shell_Theme;

   function Menu_Bar_Rect (Bounds : Rect) return Rect is
     ((Bounds.x, Bounds.y, Bounds.w, Natural'Min (Menu_Bar_Height, Bounds.h)));

   function Tab_Bar_Rect (Bounds : Rect) return Rect is
      Y : constant Natural := Bounds.y + Natural'Min (Menu_Bar_Height, Bounds.h);
      Rem_H : constant Natural := (if Bounds.h > Menu_Bar_Height then Bounds.h - Menu_Bar_Height else 0);
   begin
      return (Bounds.x, Y, Bounds.w, Natural'Min (Tab_Bar_Height, Rem_H));
   end Tab_Bar_Rect;

   function Body_Rect (Bounds : Rect) return Rect is
      Y : constant Natural := Bounds.y + Natural'Min (Chrome_Height, Bounds.h);
      Rem_H : constant Natural := (if Bounds.h > Chrome_Height then Bounds.h - Chrome_Height else 0);
   begin
      return (Bounds.x, Y, Bounds.w, Rem_H);
   end Body_Rect;

   ---------------------------------------------------------------------------
   --  Static menu captions (CuBit.UI.Menus takes access constant String)
   ---------------------------------------------------------------------------
   M_File  : aliased constant String := "File";
   M_Edit  : aliased constant String := "Edit";
   M_View  : aliased constant String := "View";
   M_Graph : aliased constant String := "Graph";

   C_New_Sheet     : aliased constant String := "New Sheet";
   C_Open_Sheet    : aliased constant String := "Open Sheet...";
   C_Save_Sheet    : aliased constant String := "Save Sheet";
   C_Save_As       : aliased constant String := "Save Sheet As...";
   C_Close_Sheet   : aliased constant String := "Close Sheet";

   C_Undo          : aliased constant String := "Undo";
   C_Copy_Nodes    : aliased constant String := "Copy Node(s)";
   C_Copy_Pipeline : aliased constant String := "Copy Downstream Pipeline";
   C_Paste_Nodes   : aliased constant String := "Paste Node(s)";
   C_Paste_Wire    : aliased constant String := "Paste & Wire to Selected";
   C_Sel_Up        : aliased constant String := "Select Upstream Subgraph";
   C_Sel_Down      : aliased constant String := "Select Downstream Pipeline";
   C_Sel_All       : aliased constant String := "Select All Nodes";
   C_Delete_Sel    : aliased constant String := "Delete Selected";

   C_Graph_Mode    : aliased constant String := "Node Graph Mode";
   C_Zoom_In       : aliased constant String := "Zoom In (+10%)";
   C_Zoom_Out      : aliased constant String := "Zoom Out (-10%)";
   C_Zoom_Reset    : aliased constant String := "Reset Zoom (100%)";
   C_Fit_Graph     : aliased constant String := "Fit Graph to View";
   C_Daylight      : aliased constant String := "Daylight Theme";
   C_Basic         : aliased constant String := "BASIC Notation";

   C_Add_Input     : aliased constant String := "Add Input Node";
   C_Tidy_Graph    : aliased constant String := "Tidy DAG Layout";
   C_Run_Sel       : aliased constant String := "Re-run Selected";

   function Build_Menu_Model (Shell : Shell_State) return Menus.Model is
      use type Keys.Chord;
      use type Keys.Modifier_Set;
      M : Menus.Model;
      V : constant access CCL_Console_View.View_State := Shell.Sheets (Shell.Active).View;
      Has_Sel  : constant Boolean := V /= null and then CCL_Console_View.Selected_Count (V.all) > 0;
      Has_Clip : constant Boolean := Shell.Node_Clip.Node_Count > 0;
      In_Graph : constant Boolean := V /= null and then CCL_Console_View.Graph_Mode (V.all);

      procedure Add_Menu (Cap : Menus.Text; Mnem : Character) is
      begin
         M.Menu_Count := M.Menu_Count + 1;
         M.Menus (M.Menu_Count) := (Caption => Cap, Mnemonic => Mnem);
      end Add_Menu;

      procedure Add_Sep (Parent : Positive) is
      begin
         M.Item_Count := M.Item_Count + 1;
         M.Items (M.Item_Count) := (Parent => Parent, Separator => True, others => <>);
      end Add_Sep;

      procedure Add_Item
        (Parent  : Positive;
         Cap     : Menus.Text;
         Cmd     : Menu_Command;
         Mnem    : Character := ' ';
         Hint    : Keys.Chord := Keys.No_Chord;
         Enabled : Boolean := True;
         Checked : Boolean := False)
      is
      begin
         M.Item_Count := M.Item_Count + 1;
         M.Items (M.Item_Count) :=
           (Parent    => Parent,
            Caption   => Cap,
            Hint      => Hint,
            Shade     => CuBit.UI.Keycaps.Neutral,
            Mnemonic  => Mnem,
            Command   => Menu_Command'Pos (Cmd),
            Enabled   => Enabled,
            Checked   => Checked,
            Separator => False);
      end Add_Item;
   begin
      Add_Menu (M_File'Access, 'F');
      Add_Menu (M_Edit'Access, 'E');
      Add_Menu (M_View'Access, 'V');
      Add_Menu (M_Graph'Access, 'G');

      --  1. File
      Add_Item (1, C_New_Sheet'Access, Cmd_New_Sheet, 'N', Keys.Ctrl + Keys.T,
                Enabled => Shell.Count < Maximum_Sheets);
      Add_Item (1, C_Open_Sheet'Access, Cmd_Open_Sheet, 'O', Keys.Ctrl + Keys.O);
      Add_Item (1, C_Save_Sheet'Access, Cmd_Save_Sheet, 'S', Keys.Ctrl + Keys.S);
      Add_Item (1, C_Save_As'Access, Cmd_Save_Sheet_As, 'A', (Keys.Ctrl + Keys.Shift) + Keys.S);
      Add_Sep (1);
      Add_Item (1, C_Close_Sheet'Access, Cmd_Close_Sheet, 'C', Keys.Ctrl + Keys.W,
                Enabled => Shell.Count > 1);

      --  2. Edit
      Add_Item (2, C_Undo'Access, Cmd_Undo, 'U', Keys.Ctrl + Keys.Z,
                Enabled => V /= null and then CCL_Console_View.Can_Undo (V.all));
      Add_Sep (2);
      Add_Item (2, C_Copy_Nodes'Access, Cmd_Copy_Nodes, 'C', Keys.Ctrl + Keys.C, Enabled => Has_Sel);
      Add_Item (2, C_Copy_Pipeline'Access, Cmd_Copy_Pipeline, 'D', (Keys.Ctrl + Keys.Shift) + Keys.C,
                Enabled => Has_Sel);
      Add_Item (2, C_Paste_Nodes'Access, Cmd_Paste_Nodes, 'P', Keys.Ctrl + Keys.V, Enabled => Has_Clip);
      Add_Item (2, C_Paste_Wire'Access, Cmd_Paste_And_Wire, 'W', (Keys.Ctrl + Keys.Shift) + Keys.V,
                Enabled => Has_Clip and then Has_Sel);
      Add_Sep (2);
      Add_Item (2, C_Sel_Up'Access, Cmd_Select_Upstream, 'R', Enabled => Has_Sel);
      Add_Item (2, C_Sel_Down'Access, Cmd_Select_Downstream, 'L', Enabled => Has_Sel);
      Add_Item (2, C_Sel_All'Access, Cmd_Select_All, 'A');
      Add_Item (2, C_Delete_Sel'Access, Cmd_Delete_Selected, 'X', +Keys.Delete, Enabled => Has_Sel);

      --  3. View
      Add_Item (3, C_Graph_Mode'Access, Cmd_Toggle_Graph, 'G', Checked => In_Graph);
      Add_Sep (3);
      Add_Item (3, C_Zoom_In'Access, Cmd_Zoom_In, 'I', Enabled => In_Graph);
      Add_Item (3, C_Zoom_Out'Access, Cmd_Zoom_Out, 'O', Enabled => In_Graph);
      Add_Item (3, C_Zoom_Reset'Access, Cmd_Zoom_Reset, '0', Enabled => In_Graph);
      Add_Item (3, C_Fit_Graph'Access, Cmd_Fit_Graph, 'F', Enabled => In_Graph);
      Add_Sep (3);
      Add_Item (3, C_Daylight'Access, Cmd_Toggle_Theme, 'T',
                Checked => CCL_Console_View.Theme = CCL.Interfaces.Console.Daylight);
      Add_Item (3, C_Basic'Access, Cmd_Toggle_Notation, 'B',
                Checked => V /= null and then CCL_Console_View.Notation (V.all) = CCL.Interfaces.Console.Basic);

      --  4. Graph
      Add_Item (4, C_Add_Input'Access, Cmd_Add_Input, 'I');
      Add_Item (4, C_Tidy_Graph'Access, Cmd_Tidy_Graph, 'T', Enabled => In_Graph);
      Add_Item (4, C_Run_Sel'Access, Cmd_Run_Selected, 'R', Enabled => Has_Sel);
      return M;
   end Build_Menu_Model;

   procedure Note_Damage (Shell : in out Shell_State; Area : Rect) is
   begin
      if not Is_Empty (Area) then
         Shell.Pending_Damage :=
           (if Is_Empty (Shell.Pending_Damage) then Area
            else Union_Rect (Shell.Pending_Damage, Area));
      end if;
   end Note_Damage;

   procedure Invalidate_All (Shell : in out Shell_State) is
   begin
      Shell.Full_Dirty := True;
      if Shell.Count > 0 and then Shell.Sheets (Shell.Active).View /= null then
         CCL_Console_View.Invalidate_All (Shell.Sheets (Shell.Active).View.all);
      end if;
   end Invalidate_All;

   procedure Set_Sheet_Title (Slot : in out Sheet_Slot; Text : String) is
      L : constant Natural := Natural'Min (Text'Length, Slot.Title'Length);
   begin
      Slot.Title := [others => ' '];
      Slot.Title (1 .. L) := Text (Text'First .. Text'First + L - 1);
      Slot.Title_Len := L;
   end Set_Sheet_Title;

   procedure Set_Sheet_File (Slot : in out Sheet_Slot; Name : String) is
      L : constant Natural := Natural'Min (Name'Length, Slot.File_Name'Length);
   begin
      Slot.File_Name := [others => ' '];
      Slot.File_Name (1 .. L) := Name (Name'First .. Name'First + L - 1);
      Slot.File_Len := L;
      Set_Sheet_Title (Slot, Name);
   end Set_Sheet_File;

   procedure Initialize
     (Shell   : out Shell_State;
      Catalog : CCL.Catalog.Interface_Catalog)
   is
   begin
      Shell.Catalog := Catalog;
      Shell.Count := 0;
      Shell.Active := 1;
      Shell.Next_Sheet_Num := 1;
      Shell.Node_Clip := (others => <>);
      Shell.Hot_Tab := 0;
      Shell.Hot_Close := False;
      Shell.Hot_New_Tab := False;
      Shell.Last_Bounds := (others => 0);
      Shell.Last_Popup := (others => 0);
      Shell.Pending_Damage := (others => 0);
      Shell.Full_Dirty := True;
      New_Sheet (Shell, Switch_To => True);
   end Initialize;

   procedure Replace_Catalog
     (Shell   : in out Shell_State;
      Catalog : CCL.Catalog.Interface_Catalog) is
   begin
      Shell.Catalog := Catalog;
      for I in 1 .. Shell.Count loop
         if Shell.Sheets (I).View /= null then
            CCL_Console_View.Replace_Catalog (Shell.Sheets (I).View.all, Catalog);
         end if;
      end loop;
      Invalidate_All (Shell);
   end Replace_Catalog;

   function Sheet_Total (Shell : Shell_State) return Sheet_Count is (Shell.Count);
   function Active_Sheet_Index (Shell : Shell_State) return Sheet_Index is (Shell.Active);

   function Sheet_Label (Shell : Shell_State; Index : Sheet_Index) return String is
   begin
      if Index > Shell.Count then
         return "";
      end if;
      declare
         Base : constant String :=
           Shell.Sheets (Index).Title (1 .. Shell.Sheets (Index).Title_Len);
      begin
         return (if Shell.Sheets (Index).Dirty then Base & " *" else Base);
      end;
   end Sheet_Label;

   function Sheet_Dirty (Shell : Shell_State; Index : Sheet_Index) return Boolean is
     (Index <= Shell.Count and then Shell.Sheets (Index).Dirty);

   function Active_View (Shell : Shell_State) return access CCL_Console_View.View_State is
     (if Shell.Count > 0 then Shell.Sheets (Shell.Active).View else null);

   procedure New_Sheet (Shell : in out Shell_State; Switch_To : Boolean := True) is
      Was_Graph : constant Boolean :=
        Shell.Count > 0 and then Shell.Sheets (Shell.Active).View /= null
        and then CCL_Console_View.Graph_Mode (Shell.Sheets (Shell.Active).View.all);
      Idx : Sheet_Index;
   begin
      if Shell.Count = Maximum_Sheets then
         return;
      end if;
      Shell.Count := Shell.Count + 1;
      Idx := Shell.Count;
      Shell.Sheets (Idx).View := new CCL_Console_View.View_State;
      CCL_Console_View.Initialize (Shell.Sheets (Idx).View.all, Shell.Catalog);
      if Was_Graph then
         CCL_Console_View.Set_Graph_Mode (Shell.Sheets (Idx).View.all, True);
      end if;
      Set_Sheet_Title (Shell.Sheets (Idx), "Sheet " & Trimmed_Nat (Shell.Next_Sheet_Num));
      Shell.Next_Sheet_Num := Shell.Next_Sheet_Num + 1;
      Shell.Sheets (Idx).File_Len := 0;
      Shell.Sheets (Idx).Dirty := False;
      if Switch_To then
         Shell.Active := Idx;
      end if;
      Invalidate_All (Shell);
   end New_Sheet;

   procedure Switch_Sheet (Shell : in out Shell_State; Index : Sheet_Index) is
   begin
      if Index <= Shell.Count and then Index /= Shell.Active then
         Shell.Active := Index;
         Invalidate_All (Shell);
      end if;
   end Switch_Sheet;

   procedure Close_Sheet (Shell : in out Shell_State; Index : Sheet_Index) is
   begin
      if Shell.Count <= 1 or else Index > Shell.Count then
         return;
      end if;
      for K in Index .. Shell.Count - 1 loop
         Shell.Sheets (K) := Shell.Sheets (K + 1);
      end loop;
      Shell.Sheets (Shell.Count) := (others => <>);
      Shell.Count := Shell.Count - 1;
      if Shell.Active > Shell.Count then
         Shell.Active := Shell.Count;
      end if;
      Invalidate_All (Shell);
   end Close_Sheet;

   procedure Mark_Active_Dirty (Shell : in out Shell_State) is
   begin
      if Shell.Count > 0 and then not Shell.Sheets (Shell.Active).Dirty then
         Shell.Sheets (Shell.Active).Dirty := True;
         Note_Damage (Shell, Tab_Bar_Rect (Shell.Last_Bounds));
      end if;
   end Mark_Active_Dirty;

   function Menu_Open (Shell : Shell_State) return Boolean is
     (Menus.Is_Open (Shell.Menu_State));

   function Dialog_Open (Shell : Shell_State) return Boolean is
     (Dialogs.Is_Open (Shell.File_Dialog));

   function Pointer_Style (Shell : Shell_State) return Pointer_Cursor_Style is
   begin
      if Dialogs.Is_Open (Shell.File_Dialog) or else Menus.Is_Open (Shell.Menu_State) then
         return Pointer_Default;
      elsif Shell.Count > 0 and then Shell.Sheets (Shell.Active).View /= null then
         return CCL_Console_View.Pointer_Style (Shell.Sheets (Shell.Active).View.all);
      else
         return Pointer_Default;
      end if;
   end Pointer_Style;

   procedure Open_Menu_By_Index (Shell : in out Shell_State; Menu_Idx : Positive) is
      Model : constant Menus.Model := Build_Menu_Model (Shell);
      Cmd   : Natural := 0;
      Used  : Boolean := False;
   begin
      if Menu_Idx <= Model.Menu_Count then
         Menus.Handle_Key (Shell.Menu_State, Model, Menus.Activate, Cmd, Used);
         for Step in 2 .. Menu_Idx loop
            pragma Unreferenced (Step);
            Menus.Handle_Key (Shell.Menu_State, Model, Menus.Right, Cmd, Used);
         end loop;
         Invalidate_All (Shell);
      end if;
   end Open_Menu_By_Index;

   procedure Show_Save_Dialog
     (Shell    : in out Shell_State;
      Files    : CuBit.File_Selection.File_List;
      Location : String)
   is
      Suggested : constant String :=
        (if Shell.Sheets (Shell.Active).File_Len > 0
         then Shell.Sheets (Shell.Active).File_Name (1 .. Shell.Sheets (Shell.Active).File_Len)
         else "sheet-" & Trimmed_Nat (Shell.Active) & ".ccl");
   begin
      Menus.Dismiss (Shell.Menu_State);
      Dialogs.Show
        (Shell.File_Dialog, Dialogs.Save_New_File, Files, Location,
         Suggested_Name => Suggested,
         Title => "Save CCL Sheet",
         Kind  => "CCL sheet",
         Empty => "No .ccl sheets saved yet");
      Invalidate_All (Shell);
   end Show_Save_Dialog;

   procedure Show_Open_Dialog
     (Shell    : in out Shell_State;
      Files    : CuBit.File_Selection.File_List;
      Location : String) is
   begin
      Menus.Dismiss (Shell.Menu_State);
      Dialogs.Show
        (Shell.File_Dialog, Dialogs.Open_File, Files, Location,
         Title => "Open CCL Sheet",
         Kind  => "CCL sheet",
         Empty => "No .ccl sheets in workspace");
      Invalidate_All (Shell);
   end Show_Open_Dialog;

   procedure Close_Dialog (Shell : in out Shell_State) is
   begin
      Dialogs.Close (Shell.File_Dialog);
      Invalidate_All (Shell);
   end Close_Dialog;

   function Clipboard_Node_Count (Shell : Shell_State) return Natural is
     (Shell.Node_Clip.Node_Count);

   function Take_Damage
     (Shell : in out Shell_State; Bounds : Rect) return Rect
   is
      Body_B : constant Rect := Body_Rect (Bounds);
      View_Dmg : Rect := (others => 0);
      Result : Rect := (others => 0);
   begin
      if Is_Empty (Bounds) then
         return (others => 0);
      end if;
      if Shell.Count > 0 and then Shell.Sheets (Shell.Active).View /= null then
         View_Dmg := CCL_Console_View.Take_Damage (Shell.Sheets (Shell.Active).View.all, Body_B);
      end if;
      if Shell.Full_Dirty or else Bounds /= Shell.Last_Bounds then
         Shell.Full_Dirty := False;
         Shell.Pending_Damage := (others => 0);
         return Bounds;
      end if;
      Result := Union_Rect (Shell.Pending_Damage, View_Dmg);
      Shell.Pending_Damage := (others => 0);
      return Result;
   end Take_Damage;

   procedure Run_Command
     (Shell     : in out Shell_State;
      Cmd       : Menu_Command;
      Submitted : out Boolean;
      Redraw    : out Boolean)
   is
      V : constant access CCL_Console_View.View_State := Shell.Sheets (Shell.Active).View;
      procedure Do_Paste is new CCL_Console_View.Paste_Nodes (Execute, Now_Ms);
      procedure Do_View_Handle is new CCL_Console_View.Handle (Execute, Now_Ms);
      Changed : Boolean := False;
      Pasted  : Natural := 0;
   begin
      Submitted := False;
      Redraw := False;
      if Cmd = Cmd_None or else V = null then
         return;
      end if;
      Redraw := True;
      case Cmd is
         when Cmd_None =>
            Redraw := False;
         when Cmd_New_Sheet =>
            New_Sheet (Shell, Switch_To => True);
         when Cmd_Open_Sheet =>
            declare
               Files : CuBit.File_Selection.File_List;
               Loc   : String (1 .. 128) := [others => ' '];
               LL    : Natural := 0;
            begin
               List_Workspace_Files (Files, Loc, LL);
               Show_Open_Dialog (Shell, Files, Loc (1 .. LL));
            end;
         when Cmd_Save_Sheet =>
            if Shell.Sheets (Shell.Active).File_Len > 0 then
               declare
                  Name : constant String :=
                    Shell.Sheets (Shell.Active).File_Name (1 .. Shell.Sheets (Shell.Active).File_Len);
                  Text : constant String := CCL_Console_View.Export_Sheet_File (V.all);
                  OK   : Boolean := False;
                  Err  : String (1 .. 128) := [others => ' '];
                  EL   : Natural := 0;
               begin
                  Save_Workspace_File (Name, Text, OK, Err, EL);
                  if OK then
                     Shell.Sheets (Shell.Active).Dirty := False;
                     Note_Damage (Shell, Tab_Bar_Rect (Shell.Last_Bounds));
                  else
                     --  Save_New refuses overwrite: fall back to Save As dialog with helpful prompt!
                     declare
                        Files : CuBit.File_Selection.File_List;
                        Loc   : String (1 .. 128) := [others => ' '];
                        LL    : Natural := 0;
                     begin
                        List_Workspace_Files (Files, Loc, LL);
                        Show_Save_Dialog (Shell, Files, Loc (1 .. LL));
                        if EL > 0 then
                           Dialogs.Set_Error (Shell.File_Dialog, Err (1 .. EL));
                        end if;
                     end;
                  end if;
               end;
            else
               declare
                  Files : CuBit.File_Selection.File_List;
                  Loc   : String (1 .. 128) := [others => ' '];
                  LL    : Natural := 0;
               begin
                  List_Workspace_Files (Files, Loc, LL);
                  Show_Save_Dialog (Shell, Files, Loc (1 .. LL));
               end;
            end if;
         when Cmd_Save_Sheet_As =>
            declare
               Files : CuBit.File_Selection.File_List;
               Loc   : String (1 .. 128) := [others => ' '];
               LL    : Natural := 0;
            begin
               List_Workspace_Files (Files, Loc, LL);
               Show_Save_Dialog (Shell, Files, Loc (1 .. LL));
            end;
         when Cmd_Close_Sheet =>
            Close_Sheet (Shell, Shell.Active);
         when Cmd_Undo =>
            CCL_Console_View.Undo_Last (V.all, Changed);
            if Changed then Mark_Active_Dirty (Shell); end if;
         when Cmd_Copy_Nodes =>
            CCL_Console_View.Copy_Nodes (V.all, Shell.Node_Clip, Include_Downstream => False);
         when Cmd_Copy_Pipeline =>
            CCL_Console_View.Copy_Nodes (V.all, Shell.Node_Clip, Include_Downstream => True);
         when Cmd_Paste_Nodes =>
            Do_Paste (V.all, Shell.Node_Clip, Rewire_To_Selected => False, Pasted_Count => Pasted);
            if Pasted > 0 then
               Submitted := True;
               Mark_Active_Dirty (Shell);
            end if;
         when Cmd_Paste_And_Wire =>
            Do_Paste (V.all, Shell.Node_Clip, Rewire_To_Selected => True, Pasted_Count => Pasted);
            if Pasted > 0 then
               Submitted := True;
               Mark_Active_Dirty (Shell);
            end if;
         when Cmd_Select_Upstream =>
            CCL_Console_View.Select_Upstream (V.all);
         when Cmd_Select_Downstream =>
            CCL_Console_View.Select_Downstream (V.all);
         when Cmd_Select_All =>
            CCL_Console_View.Select_All_Nodes (V.all);
         when Cmd_Delete_Selected =>
            CCL_Console_View.Delete_Selected (V.all, Changed);
            if Changed then Mark_Active_Dirty (Shell); end if;
         when Cmd_Toggle_Graph =>
            CCL_Console_View.Set_Graph_Mode (V.all, not CCL_Console_View.Graph_Mode (V.all));
            Invalidate_All (Shell);
         when Cmd_Zoom_In =>
            CCL_Console_View.Zoom_Step (V.all, 10);
         when Cmd_Zoom_Out =>
            CCL_Console_View.Zoom_Step (V.all, -10);
         when Cmd_Zoom_Reset =>
            CCL_Console_View.Zoom_Reset (V.all);
         when Cmd_Fit_Graph =>
            CCL_Console_View.Fit_Graph (V.all);
         when Cmd_Toggle_Theme =>
            if CCL_Console_View.Theme = CCL.Interfaces.Console.Daylight then
               CCL_Console_View.Set_Theme (CCL.Interfaces.Console.Midnight);
            else
               CCL_Console_View.Set_Theme (CCL.Interfaces.Console.Daylight);
            end if;
            Invalidate_All (Shell);
         when Cmd_Toggle_Notation =>
            if CCL_Console_View.Notation (V.all) = CCL.Interfaces.Console.Basic then
               CCL_Console_View.Set_Notation (V.all, CCL.Interfaces.Console.Lisp);
            else
               CCL_Console_View.Set_Notation (V.all, CCL.Interfaces.Console.Basic);
            end if;
            Invalidate_All (Shell);
         when Cmd_Add_Input =>
            declare
               R2 : Boolean := False;
            begin
               CCL_Console_View.Set_Graph_Mode (V.all, True);
               for Ch of String'(":input 10") loop
                  Do_View_Handle (V.all, (Kind => CCL_Console_View.Text_Input, Character_Value => Ch, others => <>),
                                  Submitted, R2);
               end loop;
               Do_View_Handle (V.all, (Kind => CCL_Console_View.Run, others => <>), Submitted, R2);
               Mark_Active_Dirty (Shell);
               Invalidate_All (Shell);
            end;
         when Cmd_Tidy_Graph =>
            CCL_Console_View.Tidy_Graph (V.all, Fit_View => False);
            Invalidate_All (Shell);
         when Cmd_Run_Selected =>
            CCL_Console_View.Run_Selected (V.all, Changed);
      end case;
   end Run_Command;

   procedure Handle_Event
     (Shell     : in out Shell_State;
      Event     : CCL_Console_View.View_Event;
      Bounds    : Rect;
      Submitted : out Boolean;
      Redraw    : out Boolean)
   is
      V : constant access CCL_Console_View.View_State := Shell.Sheets (Shell.Active).View;
      procedure Exec_Cmd is new Run_Command
        (Execute, Now_Ms, List_Workspace_Files, Save_Workspace_File);
      procedure Do_Import is new CCL_Console_View.Import_Sheet_File (Execute, Now_Ms);
      procedure Do_View_Handle is new CCL_Console_View.Handle (Execute, Now_Ms);
      M_Rect : constant Rect := Menu_Bar_Rect (Bounds);
      T_Rect : constant Rect := Tab_Bar_Rect (Bounds);
      Model  : constant Menus.Model := Build_Menu_Model (Shell);

      function To_Dialog_Event (E : CCL_Console_View.View_Event) return Dialogs.Dialog_Event is
         K : constant Dialogs.Event_Kind :=
           (case E.Kind is
               when CCL_Console_View.Text_Input   => Dialogs.Text_Input,
               when CCL_Console_View.Backspace    => Dialogs.Backspace,
               when CCL_Console_View.Delete       => Dialogs.Delete,
               when CCL_Console_View.Left         => Dialogs.Left,
               when CCL_Console_View.Right        => Dialogs.Right,
               when CCL_Console_View.Home         => Dialogs.Home,
               when CCL_Console_View.End_Key      => Dialogs.End_Key,
               when CCL_Console_View.Select_All   => Dialogs.Select_All,
               when CCL_Console_View.Up           => Dialogs.Up,
               when CCL_Console_View.Down         => Dialogs.Down,
               when CCL_Console_View.Page_Up      => Dialogs.Page_Up,
               when CCL_Console_View.Page_Down    => Dialogs.Page_Down,
               when CCL_Console_View.Enter | CCL_Console_View.Run => Dialogs.Enter,
               when CCL_Console_View.Escape       => Dialogs.Escape,
               when CCL_Console_View.Tab          => Dialogs.Tab,
               when CCL_Console_View.Pointer_Down => Dialogs.Pointer_Down,
               when CCL_Console_View.Pointer_Drag => Dialogs.Pointer_Drag,
               when CCL_Console_View.Pointer_Up   => Dialogs.Pointer_Up,
               when CCL_Console_View.Wheel_Up     => Dialogs.Wheel_Up,
               when CCL_Console_View.Wheel_Down   => Dialogs.Wheel_Down,
               when others                        => Dialogs.No_Event);
      begin
         return (Kind => K, Character_Value => E.Character_Value,
                 X => E.X, Y => E.Y, Shift => E.Shift, Control => E.Control);
      end To_Dialog_Event;
   begin
      Submitted := False;
      Redraw := False;
      if V = null then
         return;
      end if;

      --  1. Modal File Dialog intercepts all input while open.
      if Dialogs.Is_Open (Shell.File_Dialog) then
         declare
            DE : constant Dialogs.Dialog_Event := To_Dialog_Event (Event);
            Action : Dialogs.Dialog_Action := Dialogs.No_Action;
         begin
            if DE.Kind = Dialogs.No_Event then
               return;
            end if;
            Dialogs.Handle (Shell.File_Dialog, DE, Bounds.w, Bounds.h, Action);
            Redraw := True;
            Invalidate_All (Shell);
            if Action = Dialogs.Cancelled then
               Dialogs.Close (Shell.File_Dialog);
            elsif Action = Dialogs.Submit then
               declare
                  Raw_Name : constant String := Dialogs.Filename (Shell.File_Dialog);
                  Name : constant String :=
                    (if Raw_Name'Length > 4 and then Raw_Name (Raw_Name'Last - 3 .. Raw_Name'Last) = ".ccl"
                     then Raw_Name else Raw_Name & ".ccl");
               begin
                  if Dialogs.Mode (Shell.File_Dialog) = Dialogs.Save_New_File then
                     declare
                        Text : constant String := CCL_Console_View.Export_Sheet_File (V.all);
                        OK   : Boolean := False;
                        Err  : String (1 .. 128) := [others => ' '];
                        EL   : Natural := 0;
                     begin
                        Save_Workspace_File (Name, Text, OK, Err, EL);
                        if OK then
                           Set_Sheet_File (Shell.Sheets (Shell.Active), Name);
                           Shell.Sheets (Shell.Active).Dirty := False;
                           Dialogs.Close (Shell.File_Dialog);
                        else
                           Dialogs.Set_Error
                             (Shell.File_Dialog,
                              (if EL > 0 then Err (1 .. EL) else "Unable to save sheet"));
                        end if;
                     end;
                  elsif Dialogs.Mode (Shell.File_Dialog) = Dialogs.Open_File then
                     declare
                        Buf : String (1 .. 4_096) := [others => ' '];
                        BL  : Natural := 0;
                        OK  : Boolean := False;
                        Err : String (1 .. 128) := [others => ' '];
                        EL  : Natural := 0;
                        Loaded : Natural := 0;
                     begin
                        Load_Workspace_File (Name, Buf, BL, OK, Err, EL);
                        if OK then
                           Do_Import (V.all, Buf (1 .. BL), Loaded);
                           pragma Unreferenced (Loaded);
                           Set_Sheet_File (Shell.Sheets (Shell.Active), Name);
                           Shell.Sheets (Shell.Active).Dirty := False;
                           Submitted := True;
                           Dialogs.Close (Shell.File_Dialog);
                        else
                           Dialogs.Set_Error
                             (Shell.File_Dialog,
                              (if EL > 0 then Err (1 .. EL) else "Unable to load sheet"));
                        end if;
                     end;
                  end if;
               end;
            end if;
         end;
         return;
      end if;

      --  2. Menubar pointer & keyboard routing (CuBit.UI.Menus).
      if Event.Kind in CCL_Console_View.Pointer_Move | CCL_Console_View.Pointer_Down |
                       CCL_Console_View.Pointer_Drag | CCL_Console_View.Pointer_Up
      then
         declare
            Hit_ID : constant Controls.Control_ID :=
              Controls.Hit (Shell.Menu_Controls, Event.X, Event.Y);
            In_Menu : constant Boolean :=
              Menus.Is_Menu_Control (Menu_Control_Base, Hit_ID)
              or else Point_In_Rect (Event.X, Event.Y, M_Rect);
            Action : constant Controls.Pointer_Action :=
              (case Event.Kind is
                  when CCL_Console_View.Pointer_Down => Controls.Pointer_Press,
                  when CCL_Console_View.Pointer_Up   => Controls.Pointer_Release,
                  when others                        => Controls.Pointer_Move);
            Cmd_Num : Natural := 0;
            Handled : Boolean := False;
            Was_Open : constant Boolean := Menus.Is_Open (Shell.Menu_State);
            Old_Popup : constant Rect := Shell.Last_Popup;
         begin
            if Was_Open or else In_Menu then
               Menus.Handle_Pointer
                 (Shell.Menu_State, Model, Shell.Menu_Controls, Menu_Control_Base,
                  Hit_ID, Action, Cmd_Num, Handled);
               if Handled or else Was_Open /= Menus.Is_Open (Shell.Menu_State) then
                  Note_Damage (Shell, M_Rect);
                  Note_Damage (Shell, Old_Popup);
                  if Menus.Is_Open (Shell.Menu_State) then
                     Note_Damage
                       (Shell, Menus.Popup_Bounds
                          (Shell.Menu_State, Model, M_Rect, Bounds,
                           Popup_Width => Menus.Required_Width (Model)));
                  end if;
                  Redraw := True;
                  if Cmd_Num > 0 and then Cmd_Num <= Menu_Command'Pos (Menu_Command'Last) then
                     Exec_Cmd (Shell, Menu_Command'Val (Cmd_Num), Submitted, Redraw);
                  end if;
                  if Handled or else Was_Open then
                     return;
                  end if;
               end if;
            end if;
         end;
      elsif Menus.Is_Open (Shell.Menu_State) then
         declare
            Cmd_Num : Natural := 0;
            Handled : Boolean := False;
            Old_Popup : constant Rect := Shell.Last_Popup;
         begin
            case Event.Kind is
               when CCL_Console_View.Left   => Menus.Handle_Key (Shell.Menu_State, Model, Menus.Left, Cmd_Num, Handled);
               when CCL_Console_View.Right  => Menus.Handle_Key (Shell.Menu_State, Model, Menus.Right, Cmd_Num, Handled);
               when CCL_Console_View.Up     => Menus.Handle_Key (Shell.Menu_State, Model, Menus.Up, Cmd_Num, Handled);
               when CCL_Console_View.Down   => Menus.Handle_Key (Shell.Menu_State, Model, Menus.Down, Cmd_Num, Handled);
               when CCL_Console_View.Enter | CCL_Console_View.Run =>
                  Menus.Handle_Key (Shell.Menu_State, Model, Menus.Enter, Cmd_Num, Handled);
               when CCL_Console_View.Escape =>
                  Menus.Handle_Key (Shell.Menu_State, Model, Menus.Escape, Cmd_Num, Handled);
               when CCL_Console_View.Text_Input =>
                  Menus.Handle_Key (Shell.Menu_State, Model, Menus.Mnemonic, Cmd_Num, Handled, Event.Character_Value);
               when others => null;
            end case;
            if Handled then
               Note_Damage (Shell, M_Rect);
               Note_Damage (Shell, Old_Popup);
               if Menus.Is_Open (Shell.Menu_State) then
                  Note_Damage
                    (Shell, Menus.Popup_Bounds
                       (Shell.Menu_State, Model, M_Rect, Bounds,
                        Popup_Width => Menus.Required_Width (Model)));
               end if;
               Redraw := True;
               if Cmd_Num > 0 and then Cmd_Num <= Menu_Command'Pos (Menu_Command'Last) then
                  Exec_Cmd (Shell, Menu_Command'Val (Cmd_Num), Submitted, Redraw);
               end if;
               return;
            end if;
         end;
      end if;

      --  3. Tab Strip pointer routing (CuBit.UI.Tab_Strips).
      if Event.Kind in CCL_Console_View.Pointer_Move | CCL_Console_View.Pointer_Down then
         declare
            In_Tabs : constant Boolean := Point_In_Rect (Event.X, Event.Y, T_Rect);
            Hit_Tab : constant Tabs.Tab_Count :=
              (if In_Tabs then Tabs.Tab_At (T_Rect, Shell.Count, Event.X, Event.Y) else 0);
            Hit_Close : constant Boolean :=
              Hit_Tab > 0 and then Shell.Count > 1
              and then Point_In_Rect (Event.X, Event.Y, Tabs.Close_Rect (T_Rect, Shell.Count, Hit_Tab));
            Hit_New : constant Boolean :=
              In_Tabs and then Shell.Count < Maximum_Sheets
              and then Point_In_Rect (Event.X, Event.Y, Tabs.New_Tab_Rect (T_Rect, Shell.Count));
         begin
            if Event.Kind = CCL_Console_View.Pointer_Move then
               if Hit_Tab /= Shell.Hot_Tab or else Hit_Close /= Shell.Hot_Close
                 or else Hit_New /= Shell.Hot_New_Tab
               then
                  Shell.Hot_Tab := Hit_Tab;
                  Shell.Hot_Close := Hit_Close;
                  Shell.Hot_New_Tab := Hit_New;
                  Note_Damage (Shell, T_Rect);
                  Redraw := True;
               end if;
               if In_Tabs then
                  return;
               end if;
            elsif In_Tabs and then Event.Kind = CCL_Console_View.Pointer_Down then
               if Hit_New then
                  New_Sheet (Shell, Switch_To => True);
                  Redraw := True;
                  return;
               elsif Hit_Close then
                  Close_Sheet (Shell, Hit_Tab);
                  Redraw := True;
                  return;
               elsif Hit_Tab > 0 then
                  Switch_Sheet (Shell, Hit_Tab);
                  Redraw := True;
                  return;
               end if;
            end if;
         end;
      end if;

      --  4. Global workspace & node-clipboard shortcuts!
      if Event.Kind = CCL_Console_View.Text_Input and then Event.Control then
         declare
            Ch : constant Character := Event.Character_Value;
            Empty_Prompt : constant Boolean := CCL_Console_View.Input_Text (V.all)'Length = 0;
            In_Graph : constant Boolean := CCL_Console_View.Graph_Mode (V.all);
         begin
            if Ch in 't' | 'T' then
               Exec_Cmd (Shell, Cmd_New_Sheet, Submitted, Redraw); return;
            elsif Ch in 'w' | 'W' then
               Exec_Cmd (Shell, Cmd_Close_Sheet, Submitted, Redraw); return;
            elsif Ch in 'o' | 'O' then
               Exec_Cmd (Shell, Cmd_Open_Sheet, Submitted, Redraw); return;
            elsif Ch in 's' | 'S' then
               Exec_Cmd (Shell, (if Event.Shift then Cmd_Save_Sheet_As else Cmd_Save_Sheet), Submitted, Redraw);
               return;
            elsif In_Graph and then Empty_Prompt and then Ch in 'c' | 'C'
              and then CCL_Console_View.Selected_Count (V.all) > 0
            then
               Exec_Cmd (Shell, (if Event.Shift then Cmd_Copy_Pipeline else Cmd_Copy_Nodes), Submitted, Redraw);
               return;
            elsif In_Graph and then Empty_Prompt and then Ch in 'v' | 'V'
              and then Shell.Node_Clip.Node_Count > 0
            then
               Exec_Cmd (Shell, (if Event.Shift then Cmd_Paste_And_Wire else Cmd_Paste_Nodes), Submitted, Redraw);
               return;
            end if;
         end;
      elsif Event.Kind = CCL_Console_View.Tab and then Event.Control and then Shell.Count > 1 then
         Switch_Sheet (Shell, (if Shell.Active = Shell.Count then 1 else Shell.Active + 1));
         Redraw := True;
         return;
      end if;

      --  5. Forward remaining events straight to the active sheet's CCL_Console_View!
      Do_View_Handle (V.all, Event, Submitted, Redraw);
      if Submitted then
         Mark_Active_Dirty (Shell);
      end if;
   end Handle_Event;

   procedure Draw
     (Shell  : in out Shell_State;
      Canvas : CuBit.UI.Canvas;
      Bounds : Rect)
   is
      M_Rect : constant Rect := Menu_Bar_Rect (Bounds);
      T_Rect : constant Rect := Tab_Bar_Rect (Bounds);
      B_Rect : constant Rect := Body_Rect (Bounds);
      T      : constant Theme := Shell_Theme;
      Model  : constant Menus.Model := Build_Menu_Model (Shell);
      Repair : constant Rect := Clamp_Rect (Canvas, Bounds);
      Full   : constant Boolean :=
        (Repair.x <= Bounds.x and then Repair.y <= Bounds.y
         and then Repair.x + Repair.w >= Bounds.x + Bounds.w
         and then Repair.y + Repair.h >= Bounds.y + Bounds.h)
        or else Bounds /= Shell.Last_Bounds;

      function Intersects (A, B : Rect) return Boolean is
        (not Is_Empty (A) and then not Is_Empty (B)
         and then A.x < B.x + B.w and then B.x < A.x + A.w
         and then A.y < B.y + B.h and then B.y < A.y + A.h);
   begin
      if Is_Empty (Repair) or else Shell.Count = 0 or else Shell.Sheets (Shell.Active).View = null then
         return;
      end if;
      Shell.Last_Bounds := Bounds;

      --  1. Active sheet body (clipped to Repair; skips entirely if Repair is menubar/tabs only!).
      if Full or else Intersects (Repair, B_Rect) then
         CCL_Console_View.Draw (Shell.Sheets (Shell.Active).View.all, Canvas, B_Rect);
      end if;

      --  2. Native 3D beveled Tab Strip (CuBit.UI.Tab_Strips).
      if Full or else Intersects (Repair, T_Rect) then
         declare
            TC : constant CuBit.UI.Canvas := With_Clip (Canvas, T_Rect);
         begin
            Tabs.Draw_Strip (TC, T_Rect, T);
            for K in 1 .. Shell.Count loop
               if Tabs.Shown (T_Rect, Shell.Count, K) then
                  declare
                     Is_Sel : constant Boolean := K = Shell.Active;
                     Is_Hot : constant Boolean := K = Shell.Hot_Tab;
                     Close_State : constant Tabs.Close_Look :=
                       (if Shell.Count <= 1 then Tabs.Close_Hidden
                        elsif Is_Hot and then Shell.Hot_Close then Tabs.Close_Hot
                        elsif Is_Sel or else Is_Hot then Tabs.Close_Shown
                        else Tabs.Close_Hidden);
                  begin
                     Tabs.Draw_Tab
                       (TC, T_Rect, Shell.Count, K, T,
                        Sheet_Label (Shell, K), Is_Sel, Is_Hot, Close_State);
                  end;
               end if;
            end loop;
            Tabs.Draw_New_Tab
              (TC, T_Rect, Shell.Count, T,
               Enabled => Shell.Count < Maximum_Sheets,
               Hot     => Shell.Hot_New_Tab,
               Pressed => False);
         end;
      end if;

      --  3. Modal File Dialog overlay (CuBit.UI.File_Dialogs).
      if Dialogs.Is_Open (Shell.File_Dialog) then
         Dialogs.Draw (Canvas, Shell.File_Dialog, T);
      end if;

      --  4. Native 3D beveled Menubar + dropdown popup drawn LAST so popups float on top!
      if Full or else Intersects (Repair, M_Rect) or else Menus.Is_Open (Shell.Menu_State) then
         Controls.Clear (Shell.Menu_Controls);
         declare
            PW : constant Positive := Menus.Required_Width (Model);
         begin
            Menus.Draw
              (Canvas, Shell.Menu_Controls, Shell.Menu_State, Model,
               Menu_Control_Base, M_Rect, T, Popup_Width => PW);
            Shell.Last_Popup :=
              Menus.Popup_Bounds (Shell.Menu_State, Model, M_Rect, Bounds, Popup_Width => PW);
         end;
      else
         Shell.Last_Popup := (others => 0);
      end if;
   end Draw;

end CCL_Console_Shell;
