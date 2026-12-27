------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements;
with CuBit.UI.Tables;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body Icon_Studio_View is
   package CV    renames CVIF;
   package UI    renames CuBit.UI;
   package W     renames CuBit.UI.Widgets;
   package K     renames CuBit.Keys;
   package Menus renames CuBit.UI.Menus;
   package MD    renames CuBit.UI.Message_Dialogs;
   use type CV.Shape_Kind, CV.Segment_Kind,
            M.Tool_Kind, M.Grid_Mode, M.Left_Tab, M.Handle_Role,
            K.Key, UI.Controls.Pointer_Action, MD.Answer,
            System.Address, System.Storage_Elements.Storage_Offset;

   --  Stable control IDs
   ID_NEW          : constant UI.Controls.Control_ID := 10;
   ID_SAVE         : constant UI.Controls.Control_ID := 11;
   ID_UNDO         : constant UI.Controls.Control_ID := 12;
   ID_GRID_BASE    : constant UI.Controls.Control_ID := 20;  --  3 segments
   ID_TOOL_BASE    : constant UI.Controls.Control_ID := 30;  --  7 tools
   ID_LEFT_TABS    : constant UI.Controls.Control_ID := 50;  --  2 segments
   ID_LAYER_UP     : constant UI.Controls.Control_ID := 60;
   ID_LAYER_DN     : constant UI.Controls.Control_ID := 61;
   ID_LAYER_DUP    : constant UI.Controls.Control_ID := 62;
   ID_LAYER_DEL    : constant UI.Controls.Control_ID := 63;
   ID_SEG_LINE     : constant UI.Controls.Control_ID := 70;
   ID_SEG_QUAD     : constant UI.Controls.Control_ID := 71;
   ID_SEG_CUBIC    : constant UI.Controls.Control_ID := 72;
   ID_SEG_CLOSE    : constant UI.Controls.Control_ID := 73;
   ID_SEG_DEL      : constant UI.Controls.Control_ID := 74;
   ID_COLOR_SLOT   : constant UI.Controls.Control_ID := 80;  --  3 segments
   ID_AXIS_BASE    : constant UI.Controls.Control_ID := 85;  --  4 segments
   ID_SIL_DEC      : constant UI.Controls.Control_ID := 90;
   ID_SIL_INC      : constant UI.Controls.Control_ID := 91;
   ID_SW_DEC       : constant UI.Controls.Control_ID := 92;
   ID_SW_INC       : constant UI.Controls.Control_ID := 93;
   ID_RAD_DEC      : constant UI.Controls.Control_ID := 94;
   ID_RAD_INC      : constant UI.Controls.Control_ID := 95;
   ID_ALPHA_DEC    : constant UI.Controls.Control_ID := 96;
   ID_ALPHA_INC    : constant UI.Controls.Control_ID := 97;
   ID_TINTABLE     : constant UI.Controls.Control_ID := 98;
   ID_SNAP         : constant UI.Controls.Control_ID := 99;
   ID_THEME_TOGGLE : constant UI.Controls.Control_ID := 100;
   ID_PALETTE_BASE : constant UI.Controls.Control_ID := 110; --  20 swatches
   ID_PACK_PREV    : constant UI.Controls.Control_ID := 140;
   ID_PACK_NEXT    : constant UI.Controls.Control_ID := 141;
   ID_NUDGE_L      : constant UI.Controls.Control_ID := 145;
   ID_NUDGE_U      : constant UI.Controls.Control_ID := 146;
   ID_NUDGE_D      : constant UI.Controls.Control_ID := 147;
   ID_NUDGE_R      : constant UI.Controls.Control_ID := 148;
   ID_NUDGE_ALL    : constant UI.Controls.Control_ID := 149;
   ID_ROW_BASE     : constant UI.Controls.Control_ID := 200; --  up to 64 rows
   ID_MENU_BASE    : constant Menus.ID_Base          := 500; --  500..572

   --  Menu command IDs
   CMD_FILE_NEW          : constant Natural := 1;
   CMD_FILE_OPEN         : constant Natural := 2;
   CMD_FILE_SAVE         : constant Natural := 3;
   CMD_FILE_SAVE_SINGLE  : constant Natural := 4;
   CMD_FILE_SAVE_PACK_AS : constant Natural := 5;
   CMD_FILE_QUIT         : constant Natural := 6;

   CMD_EDIT_UNDO         : constant Natural := 20;
   CMD_EDIT_DUP_LAYER    : constant Natural := 21;
   CMD_EDIT_DEL_LAYER    : constant Natural := 22;
   CMD_EDIT_LAYER_UP     : constant Natural := 23;
   CMD_EDIT_LAYER_DOWN   : constant Natural := 24;
   CMD_EDIT_TINTABLE     : constant Natural := 25;

   CMD_VIEW_GRID_SQ      : constant Natural := 40;
   CMD_VIEW_GRID_ISO     : constant Natural := 41;
   CMD_VIEW_GRID_OFF     : constant Natural := 42;
   CMD_VIEW_SNAP         : constant Natural := 43;
   CMD_VIEW_DARK         : constant Natural := 44;
   CMD_VIEW_TAB_LAYERS   : constant Natural := 45;
   CMD_VIEW_TAB_PACK     : constant Natural := 46;

   --  Menu captions
   M_FILE_TXT            : aliased constant String := "File";
   M_EDIT_TXT            : aliased constant String := "Edit";
   M_VIEW_TXT            : aliased constant String := "View";

   MI_NEW_TXT            : aliased constant String := "New Icon";
   MI_OPEN_TXT           : aliased constant String := "Open...";
   MI_SAVE_ICON_TXT      : aliased constant String := "Save Icon";
   MI_SAVE_ICON_AS_TXT   : aliased constant String := "Save Icon As...";
   MI_SAVE_PACK_TXT      : aliased constant String := "Save Pack";
   MI_SAVE_PACK_AS_TXT   : aliased constant String := "Save Pack As...";
   MI_EXPORT_SINGLE_TXT  : aliased constant String := "Export Single Icon As...";
   MI_QUIT_TXT           : aliased constant String := "Quit";

   MI_UNDO_TXT           : aliased constant String := "Undo";
   MI_DUP_LAYER_TXT      : aliased constant String := "Duplicate Layer";
   MI_DEL_LAYER_TXT      : aliased constant String := "Delete Layer";
   MI_LAYER_UP_TXT       : aliased constant String := "Move Layer Up";
   MI_LAYER_DN_TXT       : aliased constant String := "Move Layer Down";
   MI_TINTABLE_TXT       : aliased constant String := "Tintable Monochrome";

   MI_GRID_SQ_TXT        : aliased constant String := "Square Grid";
   MI_GRID_ISO_TXT       : aliased constant String := "Isometric Grid";
   MI_GRID_OFF_TXT       : aliased constant String := "No Grid";
   MI_SNAP_TXT           : aliased constant String := "Snap to Grid";
   MI_DARK_TXT           : aliased constant String := "Dark Preview";
   MI_TAB_LAYERS_TXT     : aliased constant String := "Layers Panel";
   MI_TAB_PACK_TXT       : aliased constant String := "Pack Browser";

   CHORD_NEW             : constant K.Chord := K."+" (K.Ctrl, K.N);
   CHORD_OPEN            : constant K.Chord := K."+" (K.Ctrl, K.O);
   CHORD_SAVE            : constant K.Chord := K."+" (K.Ctrl, K.S);
   CHORD_SAVE_SINGLE     : constant K.Chord := K."+" (K."+" (K.Ctrl, K.Shift), K.S);
   CHORD_QUIT            : constant K.Chord := K."+" (K.Ctrl, K.Q);
   CHORD_UNDO            : constant K.Chord := K."+" (K.Ctrl, K.Z);
   CHORD_DUP             : constant K.Chord := K."+" (K.Ctrl, K.D);
   CHORD_DEL             : constant K.Chord := K."+" (K.Delete);

   Lbl_Layers : aliased constant W.Tab_Title := "Layers";
   Lbl_Pack   : aliased constant W.Tab_Title := "Pack";
   Left_Labels : constant W.Tab_Title_List := [Lbl_Layers'Access, Lbl_Pack'Access];

   Lbl_Sq  : aliased constant W.Tab_Title := "Sq";
   Lbl_Iso : aliased constant W.Tab_Title := "Iso";
   Lbl_Off : aliased constant W.Tab_Title := "Off";
   Grid_Labels : constant W.Tab_Title_List := [Lbl_Sq'Access, Lbl_Iso'Access, Lbl_Off'Access];

   Lbl_C0  : aliased constant W.Tab_Title := "C0";
   Lbl_C1  : aliased constant W.Tab_Title := "C1";
   Lbl_Ink : aliased constant W.Tab_Title := "Ink";
   Slot_Labels : constant W.Tab_Title_List := [Lbl_C0'Access, Lbl_C1'Access, Lbl_Ink'Access];

   Lbl_Solid : aliased constant W.Tab_Title := "Solid";
   Lbl_Vert  : aliased constant W.Tab_Title := "Vert";
   Lbl_Horiz : aliased constant W.Tab_Title := "Horiz";
   Lbl_Diag  : aliased constant W.Tab_Title := "Diag";
   Axis_Labels : constant W.Tab_Title_List :=
     [Lbl_Solid'Access, Lbl_Vert'Access, Lbl_Horiz'Access, Lbl_Diag'Access];

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return (if S'Length > 1 and then S (S'First) = ' '
              then S (S'First + 1 .. S'Last) else S);
   end Trim_Nat;

   function Hex_Color (Col : CV.Color) return String is
      Hex : constant String (1 .. 16) := "0123456789ABCDEF";
      Out_S : String (1 .. 7) := "#000000";
      V : Unsigned_32 := Col and 16#00FF_FFFF#;
   begin
      for I in reverse 2 .. 7 loop
         Out_S (I) := Hex (Natural (V and 16#F#) + 1);
         V := Shift_Right (V, 4);
      end loop;
      return Out_S;
   end Hex_Color;

   function Is_Light_Color (Col : CV.Color) return Boolean is
      R : constant Natural := Natural (Shift_Right (Col, 16) and 16#FF#);
      G : constant Natural := Natural (Shift_Right (Col, 8) and 16#FF#);
      B : constant Natural := Natural (Col and 16#FF#);
   begin
      return (R * 3 + G * 6 + B) >= 1400;
   end Is_Light_Color;

   function Basename (Path : String) return String is
   begin
      for I in reverse Path'Range loop
         if Path (I) = '/' then
            return Path (I + 1 .. Path'Last);
         end if;
      end loop;
      return Path;
   end Basename;

   function Dirname_With_Slash (Path : String) return String is
   begin
      for I in reverse Path'Range loop
         if Path (I) = '/' then
            return Path (Path'First .. I);
         end if;
      end loop;
      return "";
   end Dirname_With_Slash;

   function Ensure_CVIF_Ext (Name : String) return String is
   begin
      if Name'Length = 0 then
         return "untitled.cvif";
      elsif Name'Length >= 5 and then Name (Name'Last - 4 .. Name'Last) = ".cvif" then
         return Name;
      else
         return Name & ".cvif";
      end if;
   end Ensure_CVIF_Ext;

   function Pack_Entry_Active (V : View_State) return Boolean is
     (V.Studio.Pack_Loaded
      and then V.Studio.Pack_Selected in 1 .. V.Studio.Pack.Icon_Count);

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl      : Menus.Model;
      Has_Lyr  : constant Boolean := V.Studio.Selected_Layer in 1 .. V.Studio.Program.Cmd_Count;
      Has_Pack : constant Boolean := V.Studio.Pack_Loaded;
      In_Pack  : constant Boolean := Pack_Entry_Active (V);
   begin
      Mdl.Menu_Count := 3;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'F');
      Mdl.Menus (2) := (Caption => M_EDIT_TXT'Access, Mnemonic => 'E');
      Mdl.Menus (3) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');

      Mdl.Item_Count := 19;
      --  File menu (1..6) — contextual captions so Save target is never ambiguous
      Mdl.Items (1) :=
        (Parent => 1, Caption => MI_NEW_TXT'Access, Hint => CHORD_NEW,
         Mnemonic => 'N', Command => CMD_FILE_NEW, others => <>);
      Mdl.Items (2) :=
        (Parent => 1, Caption => MI_OPEN_TXT'Access, Hint => CHORD_OPEN,
         Mnemonic => 'O', Command => CMD_FILE_OPEN, Separator => True, others => <>);
      if In_Pack then
         Mdl.Items (3) :=
           (Parent => 1, Caption => MI_SAVE_PACK_TXT'Access, Hint => CHORD_SAVE,
            Mnemonic => 'S', Command => CMD_FILE_SAVE, others => <>);
         Mdl.Items (4) :=
           (Parent => 1, Caption => MI_SAVE_PACK_AS_TXT'Access,
            Mnemonic => 'K', Command => CMD_FILE_SAVE_PACK_AS, others => <>);
         Mdl.Items (5) :=
           (Parent => 1, Caption => MI_EXPORT_SINGLE_TXT'Access, Hint => CHORD_SAVE_SINGLE,
            Mnemonic => 'E', Command => CMD_FILE_SAVE_SINGLE, Separator => True, others => <>);
      else
         Mdl.Items (3) :=
           (Parent => 1, Caption => MI_SAVE_ICON_TXT'Access, Hint => CHORD_SAVE,
            Mnemonic => 'S', Command => CMD_FILE_SAVE, others => <>);
         Mdl.Items (4) :=
           (Parent => 1, Caption => MI_SAVE_ICON_AS_TXT'Access, Hint => CHORD_SAVE_SINGLE,
            Mnemonic => 'A', Command => CMD_FILE_SAVE_SINGLE, others => <>);
         Mdl.Items (5) :=
           (Parent => 1, Caption => MI_SAVE_PACK_AS_TXT'Access,
            Mnemonic => 'K', Command => CMD_FILE_SAVE_PACK_AS, Enabled => Has_Pack,
            Separator => True, others => <>);
      end if;
      Mdl.Items (6) :=
        (Parent => 1, Caption => MI_QUIT_TXT'Access, Hint => CHORD_QUIT,
         Mnemonic => 'Q', Command => CMD_FILE_QUIT, others => <>);

      --  Edit menu (7..12)
      Mdl.Items (7) :=
        (Parent => 2, Caption => MI_UNDO_TXT'Access, Hint => CHORD_UNDO,
         Mnemonic => 'U', Command => CMD_EDIT_UNDO, Enabled => V.Studio.Undo_Depth > 0,
         Separator => True, others => <>);
      Mdl.Items (8) :=
        (Parent => 2, Caption => MI_DUP_LAYER_TXT'Access, Hint => CHORD_DUP,
         Mnemonic => 'D', Command => CMD_EDIT_DUP_LAYER, Enabled => Has_Lyr, others => <>);
      Mdl.Items (9) :=
        (Parent => 2, Caption => MI_DEL_LAYER_TXT'Access, Hint => CHORD_DEL,
         Mnemonic => 'L', Command => CMD_EDIT_DEL_LAYER, Enabled => Has_Lyr, others => <>);
      Mdl.Items (10) :=
        (Parent => 2, Caption => MI_LAYER_UP_TXT'Access,
         Mnemonic => 'P', Command => CMD_EDIT_LAYER_UP,
         Enabled => V.Studio.Selected_Layer > 1, others => <>);
      Mdl.Items (11) :=
        (Parent => 2, Caption => MI_LAYER_DN_TXT'Access,
         Mnemonic => 'W', Command => CMD_EDIT_LAYER_DOWN,
         Enabled => Has_Lyr and then V.Studio.Selected_Layer < V.Studio.Program.Cmd_Count,
         Separator => True, others => <>);
      Mdl.Items (12) :=
        (Parent => 2, Caption => MI_TINTABLE_TXT'Access,
         Mnemonic => 'T', Command => CMD_EDIT_TINTABLE,
         Checked => V.Studio.Program.Tintable, others => <>);

      --  View menu (13..19)
      Mdl.Items (13) :=
        (Parent => 3, Caption => MI_GRID_SQ_TXT'Access,
         Mnemonic => 'S', Command => CMD_VIEW_GRID_SQ,
         Checked => V.Studio.Grid = M.Grid_Square, others => <>);
      Mdl.Items (14) :=
        (Parent => 3, Caption => MI_GRID_ISO_TXT'Access,
         Mnemonic => 'I', Command => CMD_VIEW_GRID_ISO,
         Checked => V.Studio.Grid = M.Grid_Isometric, others => <>);
      Mdl.Items (15) :=
        (Parent => 3, Caption => MI_GRID_OFF_TXT'Access,
         Mnemonic => 'N', Command => CMD_VIEW_GRID_OFF,
         Checked => V.Studio.Grid = M.Grid_Off, Separator => True, others => <>);
      Mdl.Items (16) :=
        (Parent => 3, Caption => MI_SNAP_TXT'Access,
         Mnemonic => 'G', Command => CMD_VIEW_SNAP,
         Checked => V.Studio.Snap_Enabled, others => <>);
      Mdl.Items (17) :=
        (Parent => 3, Caption => MI_DARK_TXT'Access,
         Mnemonic => 'D', Command => CMD_VIEW_DARK,
         Checked => V.Studio.Dark_Preview, Separator => True, others => <>);
      Mdl.Items (18) :=
        (Parent => 3, Caption => MI_TAB_LAYERS_TXT'Access,
         Mnemonic => 'L', Command => CMD_VIEW_TAB_LAYERS,
         Checked => V.Studio.Left_Mode = M.Tab_Layers, others => <>);
      Mdl.Items (19) :=
        (Parent => 3, Caption => MI_TAB_PACK_TXT'Access,
         Mnemonic => 'P', Command => CMD_VIEW_TAB_PACK,
         Checked => V.Studio.Left_Mode = M.Tab_Pack, others => <>);

      return Mdl;
   end Build_Menu_Model;

   function Shape_Short (Knd : CV.Shape_Kind) return String is
     (case Knd is
         when CV.Shape_Polygon       => "Poly",
         when CV.Shape_RRect         => "RRect",
         when CV.Shape_Circle        => "Circle",
         when CV.Shape_Polyline      => "Line",
         when CV.Shape_Bezier_Fill   => "BezFill",
         when CV.Shape_Bezier_Stroke => "BezStrk",
         when CV.Shape_Ellipse       => "Ellipse");

   function Tool_Label (T : M.Tool_Kind) return String is
     (case T is
         when M.Tool_Select        => "Select",
         when M.Tool_Polygon       => "Poly",
         when M.Tool_RRect         => "RRect",
         when M.Tool_Circle        => "Circle",
         when M.Tool_Polyline      => "Line",
         when M.Tool_Bezier_Fill   => "BezFill",
         when M.Tool_Bezier_Stroke => "BezStrk");

   procedure Sync_Previews (V : in out View_State) is
   begin
      CuBit.UI.Icons.Load_Program (V.Prev_64, V.Studio.Program);
      CuBit.UI.Icons.Load_Program (V.Prev_48, V.Studio.Program);
      CuBit.UI.Icons.Load_Program (V.Prev_32, V.Studio.Program);
      CuBit.UI.Icons.Load_Program (V.Prev_24, V.Studio.Program);
      CuBit.UI.Icons.Load_Program (V.Prev_16, V.Studio.Program);
      V.Studio.Preview_Dirty := False;
      V.Canvas_Cache_Dirty := True;
   end Sync_Previews;

   procedure Initialize (V : in out View_State) is
   begin
      M.Init_Sample_Icon (V.Studio);
      Sync_Previews (V);
      V.Canvas_Cache_Edge := 0;
   end Initialize;

   procedure Set_Current_Path
     (V          : in out View_State;
      Path       : String;
      Single_Dir : String := "")
   is
      Path_Copy : constant String := Path;
      Dir_Copy  : constant String := Single_Dir;
      N         : constant Natural := Natural'Min (Path_Copy'Length, V.Current_Path'Length);
   begin
      V.Current_Path := [others => ' '];
      if N > 0 then
         V.Current_Path (1 .. N) := Path_Copy (Path_Copy'First .. Path_Copy'First + N - 1);
      end if;
      V.Current_Path_Len := N;

      if Dir_Copy'Length > 0 then
         declare
            DN : constant Natural := Natural'Min (Dir_Copy'Length, V.Single_Dir'Length);
         begin
            V.Single_Dir := [others => ' '];
            V.Single_Dir (1 .. DN) := Dir_Copy (Dir_Copy'First .. Dir_Copy'First + DN - 1);
            V.Single_Dir_Len := DN;
         end;
      elsif N > 0 then
         declare
            Dir : constant String := Dirname_With_Slash (Path_Copy);
            DN  : constant Natural := Natural'Min (Dir'Length, V.Single_Dir'Length);
         begin
            V.Single_Dir := [others => ' '];
            if DN > 0 then
               V.Single_Dir (1 .. DN) := Dir (Dir'First .. Dir'First + DN - 1);
            end if;
            V.Single_Dir_Len := DN;
         end;
      end if;
   end Set_Current_Path;

   function Dialog_Path_Text (V : View_State) return String is
     (V.Dialog_Path (1 .. V.Dialog_Path_Len));

   function Is_Menu_Open (V : View_State) return Boolean is
     (Menus.Is_Open (V.Menu_State));

   function Is_Dialog_Open (V : View_State) return Boolean is
     (MD.Is_Open (V.Dialog));

   function Has_Overlay (V : View_State) return Boolean is
     (Menus.Is_Open (V.Menu_State) or else MD.Is_Open (V.Dialog));

   function Is_Menu_Control (Target : UI.Controls.Control_ID) return Boolean is
     (Menus.Is_Menu_Control (ID_MENU_BASE, Target));

   procedure Set_Alt_Held (V : in out View_State; Held : Boolean) is
   begin
      Menus.Set_Alt_Held (V.Menu_State, Held);
   end Set_Alt_Held;

   function Default_Single_Path (V : View_State) return String is
      Base : constant String :=
        Ensure_CVIF_Ext (V.Studio.Icon_Name (1 .. V.Studio.Icon_Name_Len));
   begin
      if not V.Studio.Pack_Loaded and then V.Current_Path_Len > 0 then
         return V.Current_Path (1 .. V.Current_Path_Len);
      elsif V.Single_Dir_Len > 0 then
         return V.Single_Dir (1 .. V.Single_Dir_Len) & Base;
      else
         return Base;
      end if;
   end Default_Single_Path;

   function Default_Pack_Path (V : View_State) return String is
   begin
      if V.Current_Path_Len > 0 then
         return V.Current_Path (1 .. V.Current_Path_Len);
      elsif V.Single_Dir_Len > 0 then
         return V.Single_Dir (1 .. V.Single_Dir_Len) & "icons.cvif";
      else
         return "icons.cvif";
      end if;
   end Default_Pack_Path;

   procedure Open_Save_Single_Prompt (V : in out View_State) is
   begin
      Menus.Dismiss (V.Menu_State);
      V.Dialog_Mode := Prompt_Save_Single_As;
      MD.Open
        (V.Dialog, MD.Prompt,
         Title        => "Save Single Icon As (.cvif)",
         Message      => "Save the active icon alone as a standalone .cvif file:",
         Default_Text => Default_Single_Path (V));
      if V.Win_Rect.w > 0 and then V.Win_Rect.h > 0 then
         MD.Layout (V.Dialog, V.Win_Rect);
      end if;
   end Open_Save_Single_Prompt;

   procedure Open_Save_Pack_Prompt (V : in out View_State) is
   begin
      Menus.Dismiss (V.Menu_State);
      V.Dialog_Mode := Prompt_Save_Pack_As;
      MD.Open
        (V.Dialog, MD.Prompt,
         Title        => "Save Icon Pack As (.cvif)",
         Message      => "Write the updated multi-icon .cvif pack to:",
         Default_Text => Default_Pack_Path (V));
      if V.Win_Rect.w > 0 and then V.Win_Rect.h > 0 then
         MD.Layout (V.Dialog, V.Win_Rect);
      end if;
   end Open_Save_Pack_Prompt;

   procedure Open_File_Prompt (V : in out View_State) is
      Def : constant String :=
        (if V.Current_Path_Len > 0 then V.Current_Path (1 .. V.Current_Path_Len)
         elsif V.Single_Dir_Len > 0 then V.Single_Dir (1 .. V.Single_Dir_Len)
         else "");
   begin
      Menus.Dismiss (V.Menu_State);
      V.Dialog_Mode := Prompt_Open;
      MD.Open
        (V.Dialog, MD.Prompt,
         Title        => "Open .cvif Icon or Pack",
         Message      => "Enter path to a standalone .cvif icon or .cvif icon pack:",
         Default_Text => Def);
      if V.Win_Rect.w > 0 and then V.Win_Rect.h > 0 then
         MD.Layout (V.Dialog, V.Win_Rect);
      end if;
   end Open_File_Prompt;

   procedure Complete_Dialog
     (V      : in out View_State;
      Ans    : MD.Answer;
      Action : out Host_Action)
   is
   begin
      Action := Action_None;
      if Ans = MD.Accepted then
         declare
            Resp : constant String := MD.Response (V.Dialog);
            N    : constant Natural := Natural'Min (Resp'Length, V.Dialog_Path'Length);
         begin
            V.Dialog_Path := [others => ' '];
            if N > 0 then
               V.Dialog_Path (1 .. N) := Resp (Resp'First .. Resp'First + N - 1);
            end if;
            V.Dialog_Path_Len := N;
            if N > 0 then
               case V.Dialog_Mode is
                  when Prompt_None           => Action := Action_None;
                  when Prompt_Open           => Action := Action_Open_Path;
                  when Prompt_Save_Single_As => Action := Action_Save_Single_As;
                  when Prompt_Save_Pack_As   => Action := Action_Save_Pack_As;
               end case;
            else
               M.Set_Status (V.Studio, "Cancelled: empty file path");
            end if;
         end;
         V.Dialog_Mode := Prompt_None;
      elsif Ans = MD.Cancelled then
         V.Dialog_Mode := Prompt_None;
      end if;
   end Complete_Dialog;

   procedure Execute_Command
     (V      : in out View_State;
      Cmd    : Natural;
      Action : out Host_Action)
   is
   begin
      Action := Action_None;
      case Cmd is
         when CMD_FILE_NEW =>
            V.Studio.Pack_Selected := 0;
            M.Reset_Empty (V.Studio);
            M.Set_Status (V.Studio, "New standalone icon (Save Single Icon As to write)");
         when CMD_FILE_OPEN =>
            Open_File_Prompt (V);
         when CMD_FILE_SAVE =>
            Action := Action_Save;
         when CMD_FILE_SAVE_SINGLE =>
            Open_Save_Single_Prompt (V);
         when CMD_FILE_SAVE_PACK_AS =>
            if V.Studio.Pack_Loaded then
               Open_Save_Pack_Prompt (V);
            end if;
         when CMD_FILE_QUIT =>
            Action := Action_Quit;
         when CMD_EDIT_UNDO =>
            M.Undo (V.Studio);
         when CMD_EDIT_DUP_LAYER =>
            M.Duplicate_Selected_Layer (V.Studio);
         when CMD_EDIT_DEL_LAYER =>
            M.Delete_Selected_Layer (V.Studio);
         when CMD_EDIT_LAYER_UP =>
            M.Move_Selected_Layer (V.Studio, -1);
         when CMD_EDIT_LAYER_DOWN =>
            M.Move_Selected_Layer (V.Studio, +1);
         when CMD_EDIT_TINTABLE =>
            M.Toggle_Tintable (V.Studio);
         when CMD_VIEW_GRID_SQ =>
            V.Studio.Grid := M.Grid_Square;
         when CMD_VIEW_GRID_ISO =>
            V.Studio.Grid := M.Grid_Isometric;
         when CMD_VIEW_GRID_OFF =>
            V.Studio.Grid := M.Grid_Off;
         when CMD_VIEW_SNAP =>
            V.Studio.Snap_Enabled := not V.Studio.Snap_Enabled;
         when CMD_VIEW_DARK =>
            V.Studio.Dark_Preview := not V.Studio.Dark_Preview;
         when CMD_VIEW_TAB_LAYERS =>
            V.Studio.Left_Mode := M.Tab_Layers;
         when CMD_VIEW_TAB_PACK =>
            V.Studio.Left_Mode := M.Tab_Pack;
         when others =>
            null;
      end case;
   end Execute_Command;

   --  Convert fixed-point design coord (0..384) to pixel coordinate inside Box.
   function To_Screen_X (Box : UI.Rect; FX : CV.Coord) return Integer is
     (Integer (Box.x) + (Integer (FX) * Integer (Box.w)) / CV.Design_Fixed);

   function To_Screen_Y (Box : UI.Rect; FY : CV.Coord) return Integer is
     (Integer (Box.y) + (Integer (FY) * Integer (Box.h)) / CV.Design_Fixed);

   function To_Fixed_X (Box : UI.Rect; PX : Natural) return CV.Coord is
      Raw : Integer;
   begin
      if Box.w = 0 then
         return 0;
      end if;
      Raw := ((Integer (PX) - Integer (Box.x)) * CV.Design_Fixed) / Integer (Box.w);
      return (if Raw < CV.Coord'First then CV.Coord'First
              elsif Raw > CV.Coord'Last then CV.Coord'Last
              else CV.Coord (Raw));
   end To_Fixed_X;

   function To_Fixed_Y (Box : UI.Rect; PY : Natural) return CV.Coord is
      Raw : Integer;
   begin
      if Box.h = 0 then
         return 0;
      end if;
      Raw := ((Integer (PY) - Integer (Box.y)) * CV.Design_Fixed) / Integer (Box.h);
      return (if Raw < CV.Coord'First then CV.Coord'First
              elsif Raw > CV.Coord'Last then CV.Coord'Last
              else CV.Coord (Raw));
   end To_Fixed_Y;

   procedure Draw_Bresenham
     (C          : UI.Canvas;
      Box        : UI.Rect;
      X0, Y0     : Integer;
      X1, Y1     : Integer;
      Col        : UI.Color;
      Dashed     : Boolean := False)
   is
      DX   : constant Integer := abs (X1 - X0);
      DY   : constant Integer := -abs (Y1 - Y0);
      SX   : constant Integer := (if X0 < X1 then 1 else -1);
      SY   : constant Integer := (if Y0 < Y1 then 1 else -1);
      Err  : Integer := DX + DY;
      E2   : Integer;
      CX   : Integer := X0;
      CY   : Integer := Y0;
      Step : Natural := 0;
   begin
      loop
         if (not Dashed or else (Step mod 6) < 3)
           and then CX >= Integer (Box.x) and then CX < Integer (Box.x + Box.w)
           and then CY >= Integer (Box.y) and then CY < Integer (Box.y + Box.h)
         then
            UI.Fill_Rect (C, (Natural (CX), Natural (CY), 1, 1), Col);
         end if;
         exit when CX = X1 and then CY = Y1;
         exit when Step > 1_200;
         Step := Step + 1;
         E2 := 2 * Err;
         if E2 >= DY then
            Err := Err + DY;
            CX := CX + SX;
         end if;
         if E2 <= DX then
            Err := Err + DX;
            CY := CY + SY;
         end if;
      end loop;
   end Draw_Bresenham;

   procedure Draw_Handle
     (C       : UI.Canvas;
      Box     : UI.Rect;
      SX, SY  : Integer;
      Diamond : Boolean;
      Hot     : Boolean)
   is
      R    : constant Integer := (if Hot then 5 else 4);
      Fill : constant UI.Color :=
        (if Hot then 16#FFE294#
         elsif Diamond then 16#C6B0FF#
         else 16#7CE2EF#);
      Edge : constant UI.Color := 16#18222C#;
   begin
      if SX - R < Integer (Box.x) or else SY - R < Integer (Box.y)
        or else SX + R >= Integer (Box.x + Box.w)
        or else SY + R >= Integer (Box.y + Box.h)
      then
         return;
      end if;
      if Diamond then
         for DY in -R .. R loop
            declare
               Span : constant Integer := R - abs DY;
            begin
               UI.Fill_Rect
                 (C,
                  (Natural (SX - Span), Natural (SY + DY), Natural (2 * Span + 1), 1),
                  (if abs DY = R then Edge else Fill));
               UI.Fill_Rect (C, (Natural (SX - Span), Natural (SY + DY), 1, 1), Edge);
               UI.Fill_Rect (C, (Natural (SX + Span), Natural (SY + DY), 1, 1), Edge);
            end;
         end loop;
      else
         UI.Fill_Rect
           (C, (Natural (SX - R), Natural (SY - R), Natural (2 * R + 1), Natural (2 * R + 1)), Fill);
         UI.Stroke_Rect
           (C, (Natural (SX - R), Natural (SY - R), Natural (2 * R + 1), Natural (2 * R + 1)), Edge, Edge);
      end if;
   end Draw_Handle;

   procedure Draw_Vector_Canvas
     (V      : in out View_State;
      C      : UI.Canvas;
      Bounds : UI.Rect;
      Colors : UI.Theme)
   is
      Side : constant Natural :=
        Natural'Min (UI.Sub_Clamp (Bounds.w, 16), UI.Sub_Clamp (Bounds.h, 16));
      Box  : constant UI.Rect :=
        (x => Bounds.x + (Bounds.w - Side) / 2,
         y => Bounds.y + (Bounds.h - Side) / 2,
         w => Side,
         h => Side);
      Bg_A : constant UI.Color := (if V.Studio.Dark_Preview then 16#232B35# else 16#ECEFF4#);
      Bg_B : constant UI.Color := (if V.Studio.Dark_Preview then 16#1B222A# else 16#DCE2EA#);
      Grid_Col : constant UI.Color := (if V.Studio.Dark_Preview then 16#344252# else 16#B8C4D2#);
      Cell : constant Positive := Positive'Max (8, Side / 12);
   begin
      V.Canvas_Box := Box;
      UI.Draw_Sunken_Box (C, Bounds, Colors.field, Colors);
      if Side < 48 then
         return;
      end if;

      --  Checkerboard transparency field
      declare
         Y : Natural := 0;
         Row : Natural := 0;
      begin
         while Y < Side loop
            declare
               X   : Natural := 0;
               Col : Natural := 0;
               CH  : constant Natural := Natural'Min (Cell, Side - Y);
            begin
               while X < Side loop
                  declare
                     CW : constant Natural := Natural'Min (Cell, Side - X);
                  begin
                     UI.Fill_Rect
                       (C,
                        (Box.x + X, Box.y + Y, CW, CH),
                        (if (Row + Col) mod 2 = 0 then Bg_A else Bg_B));
                  end;
                  X := X + Cell;
                  Col := Col + 1;
               end loop;
            end;
            Y := Y + Cell;
            Row := Row + 1;
         end loop;
      end;

      --  Optional Square or 2:1 CAD Isometric grid
      case V.Studio.Grid is
         when M.Grid_Off =>
            null;
         when M.Grid_Square =>
            for U in 1 .. 11 loop
               declare
                  GX : constant Natural := Box.x + (U * Side) / 12;
                  GY : constant Natural := Box.y + (U * Side) / 12;
               begin
                  UI.Fill_Rect (C, (GX, Box.y, 1, Side), Grid_Col);
                  UI.Fill_Rect (C, (Box.x, GY, Side, 1), Grid_Col);
               end;
            end loop;
         when M.Grid_Isometric =>
            for K in -5 .. 5 loop
               declare
                  Y_Start_Up : constant Integer := Integer (Box.y) + (K * Integer (Side)) / 6 + Integer (Side) / 2;
                  Y_Start_Dn : constant Integer := Integer (Box.y) + (K * Integer (Side)) / 6;
                  X          : Integer := 0;
                  YU, YD     : Integer;
               begin
                  while X < Integer (Side) loop
                     YU := Y_Start_Up - X / 2;
                     YD := Y_Start_Dn + X / 2;
                     if YU >= Integer (Box.y) and then YU < Integer (Box.y + Side) then
                        UI.Fill_Rect
                          (C,
                           (Box.x + Natural (X), Natural (YU),
                            Natural'Min (4, Side - Natural (X)), 1),
                           Grid_Col);
                     end if;
                     if YD >= Integer (Box.y) and then YD < Integer (Box.y + Side) then
                        UI.Fill_Rect
                          (C,
                           (Box.x + Natural (X), Natural (YD),
                            Natural'Min (4, Side - Natural (X)), 1),
                           Grid_Col);
                     end if;
                     X := X + 10;
                  end loop;
               end;
            end loop;
            UI.Fill_Rect (C, (Box.x + Side / 2, Box.y, 1, Side), Grid_Col);
      end case;

      --  Render cached CVIF raster (64px while dragging, 128px crisp when idle).
      declare
         Render_Edge : constant Positive :=
           (if V.Studio.Dragging then 64 else CV.Max_Render_Edge);
         Eff_Tint    : constant UI.Color :=
           (if V.Studio.Dark_Preview then 16#EAF0F6# else 16#1E2936#);
      begin
         if V.Canvas_Cache_Dirty
           or else V.Canvas_Cache_Edge /= Render_Edge
           or else V.Canvas_Cache_Dark /= V.Studio.Dark_Preview
         then
            declare
               Sub : CV.Pixel_Grid (0 .. Render_Edge - 1, 0 .. Render_Edge - 1);
            begin
               CV.Rasterize_Grid
                 (V.Studio.Program, Render_Edge, Sub,
                  Use_Tint => V.Studio.Program.Tintable,
                  Tint     => Eff_Tint);
               for PY in 0 .. Render_Edge - 1 loop
                  for PX in 0 .. Render_Edge - 1 loop
                     V.Canvas_Grid (PY, PX) := Sub (PY, PX);
                  end loop;
               end loop;
            end;
            V.Canvas_Cache_Dirty := False;
            V.Canvas_Cache_Edge := Render_Edge;
            V.Canvas_Cache_Dark := V.Studio.Dark_Preview;
         end if;

         --  Fast direct scanline blit into C.addr for unit-density framebuffers
         --  (avoids up to 16,384 clipped Fill_Rect calls on gradient icons).
         if C.addr /= System.Null_Address
           and then C.densityNumerator = C.densityDenominator
           and then C.pitch mod 4 = 0
           and then C.originX = 0 and then C.originY = 0
           and then Box.x + Side <= C.width
           and then Box.y + Side <= C.height
           and then Box.x + Side <= C.pitch / 4
         then
            declare
               type Row_Pixels is array (0 .. Side - 1) of UI.Color;
               Clip_X0 : constant Natural := Natural'Max (Box.x, C.clip.x);
               Clip_Y0 : constant Natural := Natural'Max (Box.y, C.clip.y);
               Clip_X1 : constant Natural :=
                 Natural'Min (Box.x + Side,
                              (if C.clip.w > 0 then C.clip.x + C.clip.w else C.width));
               Clip_Y1 : constant Natural :=
                 Natural'Min (Box.y + Side,
                              (if C.clip.h > 0 then C.clip.y + C.clip.h else C.height));
               X_Start : constant Natural :=
                 (if Clip_X0 > Box.x then Clip_X0 - Box.x else 0);
               X_End   : constant Natural :=
                 (if Clip_X1 > Box.x then Clip_X1 - Box.x else 0);
               Src_X   : array (0 .. Side - 1) of Natural;
            begin
               if X_End > X_Start and then Clip_Y1 > Clip_Y0 then
                  for X in X_Start .. X_End - 1 loop
                     Src_X (X) := (X * Render_Edge) / Side;
                  end loop;
                  for DY in Clip_Y0 - Box.y .. Clip_Y1 - Box.y - 1 loop
                     declare
                        PY   : constant Natural := (DY * Render_Edge) / Side;
                        Row  : Row_Pixels
                          with Import,
                               Address => C.addr + System.Storage_Elements.Storage_Offset
                                            ((Box.y + DY) * C.pitch + Box.x * 4);
                        Pix  : Unsigned_32;
                        A    : Unsigned_8;
                        RGB  : UI.Color;
                     begin
                        for X in X_Start .. X_End - 1 loop
                           Pix := V.Canvas_Grid (PY, Src_X (X));
                           A := Unsigned_8 (Shift_Right (Pix, 24) and 16#FF#);
                           if A >= 250 then
                              Row (X) := Pix and 16#00FF_FFFF#;
                           elsif A >= 8 then
                              RGB := Pix and 16#00FF_FFFF#;
                              Row (X) := UI.Blend (RGB, Row (X), A);
                           end if;
                        end loop;
                     end;
                  end loop;
               end if;
            end;
         else
            for PY in 0 .. Render_Edge - 1 loop
               declare
                  Y0 : constant Natural := Box.y + (PY * Side) / Render_Edge;
                  Y1 : constant Natural := Box.y + ((PY + 1) * Side) / Render_Edge;
                  BH : constant Natural := Natural'Max (1, Y1 - Y0);
                  PX : Natural := 0;
               begin
                  while PX < Render_Edge loop
                     declare
                        Pix : constant Unsigned_32 := V.Canvas_Grid (PY, PX);
                        A   : constant Unsigned_8 := Unsigned_8 (Shift_Right (Pix, 24) and 16#FF#);
                     begin
                        if A < 24 then
                           PX := PX + 1;
                        else
                           declare
                              Run_End : Natural := PX + 1;
                              X0      : constant Natural := Box.x + (PX * Side) / Render_Edge;
                              X1      : Natural;
                              RGB     : constant UI.Color := Pix and 16#00FF_FFFF#;
                              Col     : constant UI.Color :=
                                (if A >= 230 then RGB else UI.Blend (RGB, Bg_A, A));
                           begin
                              while Run_End < Render_Edge and then V.Canvas_Grid (PY, Run_End) = Pix loop
                                 Run_End := Run_End + 1;
                              end loop;
                              X1 := Box.x + (Run_End * Side) / Render_Edge;
                              UI.Fill_Rect (C, (X0, Y0, Natural'Max (1, X1 - X0), BH), Col);
                              PX := Run_End;
                           end;
                        end if;
                     end;
                  end loop;
               end;
            end loop;
         end if;
      end;

      --  Interactive vector overlay + Bezier tangent handles for Selected_Layer
      if V.Studio.Selected_Layer in 1 .. V.Studio.Program.Cmd_Count then
         declare
            Cmd     : constant CV.Command := V.Studio.Program.Cmds (V.Studio.Selected_Layer);
            Guide_C : constant UI.Color := 16#805CE6#;
            Wire_C  : constant UI.Color := 16#2693A8#;

            function Is_Hot (Role : M.Handle_Role; Idx : Natural) return Boolean is
              ((V.Studio.Dragging and then V.Studio.Drag_Handle.Role = Role
                and then V.Studio.Drag_Handle.Index = Idx)
               or else (V.Studio.Selected_Handle.Role = Role
                        and then V.Studio.Selected_Handle.Index = Idx)
               or else (not V.Studio.Dragging and then V.Studio.Hover_Handle.Role = Role
                        and then V.Studio.Hover_Handle.Index = Idx));
         begin
            case Cmd.Kind is
               when CV.Shape_Polygon | CV.Shape_Polyline =>
                  for I in 1 .. Cmd.Count loop
                     if I < Cmd.Count then
                        Draw_Bresenham
                          (C, Box,
                           To_Screen_X (Box, Cmd.Verts (I).X), To_Screen_Y (Box, Cmd.Verts (I).Y),
                           To_Screen_X (Box, Cmd.Verts (I + 1).X), To_Screen_Y (Box, Cmd.Verts (I + 1).Y),
                           Wire_C, Dashed => True);
                     elsif Cmd.Kind = CV.Shape_Polygon and then Cmd.Count >= 3 then
                        Draw_Bresenham
                          (C, Box,
                           To_Screen_X (Box, Cmd.Verts (Cmd.Count).X), To_Screen_Y (Box, Cmd.Verts (Cmd.Count).Y),
                           To_Screen_X (Box, Cmd.Verts (1).X), To_Screen_Y (Box, Cmd.Verts (1).Y),
                           Wire_C, Dashed => True);
                     end if;
                  end loop;
                  for I in 1 .. Cmd.Count loop
                     Draw_Handle
                       (C, Box,
                        To_Screen_X (Box, Cmd.Verts (I).X), To_Screen_Y (Box, Cmd.Verts (I).Y),
                        Diamond => False, Hot => Is_Hot (M.Handle_Vertex, I));
                  end loop;

               when CV.Shape_RRect =>
                  declare
                     X0 : constant Integer := To_Screen_X (Box, Cmd.X);
                     Y0 : constant Integer := To_Screen_Y (Box, Cmd.Y);
                     X1 : constant Integer := To_Screen_X (Box, CV.Coord'Min (CV.Coord'Last, Cmd.X + Cmd.W));
                     Y1 : constant Integer := To_Screen_Y (Box, CV.Coord'Min (CV.Coord'Last, Cmd.Y + Cmd.H));
                  begin
                     Draw_Bresenham (C, Box, X0, Y0, X1, Y0, Wire_C, Dashed => True);
                     Draw_Bresenham (C, Box, X1, Y0, X1, Y1, Wire_C, Dashed => True);
                     Draw_Bresenham (C, Box, X1, Y1, X0, Y1, Wire_C, Dashed => True);
                     Draw_Bresenham (C, Box, X0, Y1, X0, Y0, Wire_C, Dashed => True);
                     Draw_Handle (C, Box, X0, Y0, Diamond => False, Hot => Is_Hot (M.Handle_Origin, 1));
                     Draw_Handle (C, Box, X1, Y1, Diamond => True,  Hot => Is_Hot (M.Handle_Extent, 1));
                  end;

               when CV.Shape_Circle =>
                  declare
                     CX : constant Integer := To_Screen_X (Box, Cmd.X);
                     CY : constant Integer := To_Screen_Y (Box, Cmd.Y);
                     RX : constant Integer := To_Screen_X (Box, CV.Coord'Min (CV.Coord'Last, Cmd.X + Integer (Cmd.Radius)));
                  begin
                     Draw_Bresenham (C, Box, CX, CY, RX, CY, Guide_C, Dashed => True);
                     Draw_Handle (C, Box, CX, CY, Diamond => False, Hot => Is_Hot (M.Handle_Origin, 1));
                     Draw_Handle (C, Box, RX, CY, Diamond => True,  Hot => Is_Hot (M.Handle_Extent, 1));
                  end;

               when CV.Shape_Ellipse =>
                  declare
                     CX : constant Integer := To_Screen_X (Box, Cmd.X);
                     CY : constant Integer := To_Screen_Y (Box, Cmd.Y);
                     EX : constant Integer := To_Screen_X (Box, CV.Coord'Min (CV.Coord'Last, Cmd.X + Integer (Cmd.W)));
                     EY : constant Integer := To_Screen_Y (Box, CV.Coord'Min (CV.Coord'Last, Cmd.Y + Integer (Cmd.H)));
                  begin
                     Draw_Bresenham (C, Box, CX, CY, EX, EY, Guide_C, Dashed => True);
                     Draw_Handle (C, Box, CX, CY, Diamond => False, Hot => Is_Hot (M.Handle_Origin, 1));
                     Draw_Handle (C, Box, EX, EY, Diamond => True,  Hot => Is_Hot (M.Handle_Extent, 1));
                  end;

               when CV.Shape_Bezier_Fill | CV.Shape_Bezier_Stroke =>
                  declare
                     Cur_X   : Integer := To_Screen_X (Box, Cmd.X);
                     Cur_Y   : Integer := To_Screen_Y (Box, Cmd.Y);
                     Start_X : Integer := Cur_X;
                     Start_Y : Integer := Cur_Y;
                  begin
                     Draw_Handle (C, Box, Cur_X, Cur_Y, Diamond => False, Hot => Is_Hot (M.Handle_Origin, 1));
                     for Off in 0 .. Cmd.Seg_Count - 1 loop
                        declare
                           Seg : constant CV.Path_Segment := V.Studio.Program.Segs (Cmd.Seg_First + Off);
                           Idx : constant Natural := Off + 1;
                           EX  : constant Integer := To_Screen_X (Box, Seg.X);
                           EY  : constant Integer := To_Screen_Y (Box, Seg.Y);
                           C1X : constant Integer := To_Screen_X (Box, Seg.CX1);
                           C1Y : constant Integer := To_Screen_Y (Box, Seg.CY1);
                           C2X : constant Integer := To_Screen_X (Box, Seg.CX2);
                           C2Y : constant Integer := To_Screen_Y (Box, Seg.CY2);
                        begin
                           case Seg.Kind is
                              when CV.Seg_Move_To =>
                                 Cur_X := EX; Cur_Y := EY;
                                 Start_X := EX; Start_Y := EY;
                                 Draw_Handle (C, Box, EX, EY, Diamond => False, Hot => Is_Hot (M.Handle_Seg_End, Idx));
                              when CV.Seg_Line_To =>
                                 Draw_Bresenham (C, Box, Cur_X, Cur_Y, EX, EY, Wire_C, Dashed => True);
                                 Draw_Handle (C, Box, EX, EY, Diamond => False, Hot => Is_Hot (M.Handle_Seg_End, Idx));
                                 Cur_X := EX; Cur_Y := EY;
                              when CV.Seg_Quad_To =>
                                 Draw_Bresenham (C, Box, Cur_X, Cur_Y, C1X, C1Y, Guide_C, Dashed => True);
                                 Draw_Bresenham (C, Box, C1X, C1Y, EX, EY, Guide_C, Dashed => True);
                                 Draw_Handle (C, Box, C1X, C1Y, Diamond => True,  Hot => Is_Hot (M.Handle_Seg_C1, Idx));
                                 Draw_Handle (C, Box, EX, EY,   Diamond => False, Hot => Is_Hot (M.Handle_Seg_End, Idx));
                                 Cur_X := EX; Cur_Y := EY;
                              when CV.Seg_Cubic_To =>
                                 Draw_Bresenham (C, Box, Cur_X, Cur_Y, C1X, C1Y, Guide_C, Dashed => True);
                                 Draw_Bresenham (C, Box, C2X, C2Y, EX, EY, Guide_C, Dashed => True);
                                 Draw_Handle (C, Box, C1X, C1Y, Diamond => True,  Hot => Is_Hot (M.Handle_Seg_C1, Idx));
                                 Draw_Handle (C, Box, C2X, C2Y, Diamond => True,  Hot => Is_Hot (M.Handle_Seg_C2, Idx));
                                 Draw_Handle (C, Box, EX, EY,   Diamond => False, Hot => Is_Hot (M.Handle_Seg_End, Idx));
                                 Cur_X := EX; Cur_Y := EY;
                              when CV.Seg_Close =>
                                 Draw_Bresenham (C, Box, Cur_X, Cur_Y, Start_X, Start_Y, Wire_C, Dashed => True);
                                 Cur_X := Start_X; Cur_Y := Start_Y;
                           end case;
                        end;
                     end loop;
                  end;
            end case;
         end;
      end if;

      UI.Stroke_Rect (C, Box, Colors.edge, Colors.edge);
   end Draw_Vector_Canvas;

   procedure Render
     (V          : in out View_State;
      C          : UI.Canvas;
      St         : in out UI.State.UI_State;
      Controls   : in out UI.Controls.Control_Map;
      Damage     : UI.Rect;
      Colors     : UI.Theme;
      Pack_Bytes : CC.Byte_Array;
      Action     : out Host_Action)
   is
      Full         : constant UI.Rect := (0, 0, C.width, C.height);
      Menu_H       : constant Natural := CuBit.UI_Metrics.Menu_Bar_Height;
      Menu_Rect    : constant UI.Rect := (0, 0, C.width, Menu_H);
      TB_Y         : constant Natural := Menu_H;
      TB_H         : constant Natural := 38;
      Status_H     : constant Natural := 28;
      Body_Y       : constant Natural := Menu_H + TB_H;
      Body_H       : constant Natural := UI.Sub_Clamp (C.height, Menu_H + TB_H + Status_H);
      Left_W       : constant Natural := Natural'Min (250, C.width / 4);
      Right_W      : constant Natural := Natural'Min (272, C.width / 4);
      Center_W     : constant Natural := UI.Sub_Clamp (C.width, Left_W + Right_W);
      Overlay_Open : constant Boolean := Has_Overlay (V);
      Idle_St      : UI.State.UI_State;
      Eff_St       : access UI.State.UI_State;
      Res          : UI.Widget_Result;
      Changed      : Boolean;
      Cur_X        : Natural := 8;
      Sel_Idx      : Natural;
      Menu_Def     : constant Menus.Model := Build_Menu_Model (V);
   begin
      V.Win_Rect := Full;
      Action := Action_None;
      if V.Studio.Preview_Dirty then
         Sync_Previews (V);
      end if;

      --  While a menu popup or modal dialog is open, suppress background
      --  widget hover/press/activation so clicks never leak through.
      if Overlay_Open then
         Eff_St := Idle_St'Unrestricted_Access;
      else
         Eff_St := St'Unrestricted_Access;
      end if;

      UI.Fill_Rect (C, Full, Colors.face);

      --  1. Top Toolbar (below menubar)
      W.Toolbar (C, (0, TB_Y, C.width, TB_H), Colors);

      declare
         Save_Lbl : constant String :=
           (if Pack_Entry_Active (V) then "Save Pack" else "Save Icon");
         W_New    : constant Natural := W.Button_Width ("New");
         W_Save   : constant Natural := W.Button_Width (Save_Lbl, CHORD_SAVE);
         W_Undo   : constant Natural := W.Button_Width ("Undo", CHORD_UNDO);
      begin
         W.Button (C, Eff_St.all, Controls, ID_NEW, (Cur_X, TB_Y + 6, W_New, 26), Damage, Colors, "New", Res);
         if Res.activated then
            V.Studio.Pack_Selected := 0;
            M.Reset_Empty (V.Studio);
            M.Set_Status (V.Studio, "New standalone icon (Save Single Icon As to write)");
         end if;
         Cur_X := Cur_X + W_New + 4;

         W.Button (C, Eff_St.all, Controls, ID_SAVE, (Cur_X, TB_Y + 6, W_Save, 26), Damage, Colors,
                   Save_Lbl, Res, hint => CHORD_SAVE);
         if Res.activated then Action := Action_Save; end if;
         Cur_X := Cur_X + W_Save + 4;

         W.Button (C, Eff_St.all, Controls, ID_UNDO, (Cur_X, TB_Y + 6, W_Undo, 26), Damage, Colors,
                   "Undo", Res, hint => CHORD_UNDO);
         if Res.activated then M.Undo (V.Studio); end if;
         Cur_X := Cur_X + W_Undo + 8;
      end;

      W.Toolbar_Separator (C, (Cur_X, TB_Y + 6, 4, 26), Colors);
      Cur_X := Cur_X + 8;

      --  Tool buttons
      for T in M.Tool_Kind loop
         declare
            TL : constant String := Tool_Label (T);
            TW : constant Natural := W.Toggle_Button_Width (TL);
            ID : constant UI.Controls.Control_ID := ID_TOOL_BASE + M.Tool_Kind'Pos (T);
         begin
            if Cur_X + TW + 126 < C.width then
               W.Toggle_Button
                 (C, Eff_St.all, Controls, ID, (Cur_X, TB_Y + 6, TW, 26), Damage, Colors, TL,
                  active => V.Studio.Active_Tool = T, result => Res);
               if Res.activated then
                  V.Studio.Active_Tool := T;
                  M.Set_Status (V.Studio, "Tool: " & TL & " (click canvas)");
               end if;
               Cur_X := Cur_X + TW + 4;
            end if;
         end;
      end loop;

      --  Grid segmented control on right of toolbar (0-based index)
      if C.width > Cur_X + 122 then
         Sel_Idx := M.Grid_Mode'Pos (V.Studio.Grid);
         W.Segmented_Control
           (C, Eff_St.all, Controls, ID_GRID_BASE,
            (UI.Sub_Clamp (C.width, 120), TB_Y + 6, 112, 26), Damage, Colors,
            Grid_Labels, Sel_Idx, Changed);
         if Changed and then Sel_Idx <= 2 then
            V.Studio.Grid := M.Grid_Mode'Val (Sel_Idx);
         end if;
      end if;

      --  2. Left Pane: Layers / Pack Browser
      declare
         Left_Box : constant UI.Rect := (6, Body_Y + 6, UI.Sub_Clamp (Left_W, 10), UI.Sub_Clamp (Body_H, 12));
         Inner    : UI.Rect;
         Row_Y    : Natural;
      begin
         W.Panel (C, Left_Box, Colors, Inner, padding => 6);

         Sel_Idx := (if V.Studio.Left_Mode = M.Tab_Layers then 0 else 1);
         W.Segmented_Control
           (C, Eff_St.all, Controls, ID_LEFT_TABS,
            (Inner.x, Inner.y, Inner.w, 26), Damage, Colors,
            Left_Labels, Sel_Idx, Changed);
         if Changed then
            V.Studio.Left_Mode := (if Sel_Idx = 0 then M.Tab_Layers else M.Tab_Pack);
         end if;

         Row_Y := Inner.y + 32;

         if V.Studio.Left_Mode = M.Tab_Layers then
            declare
               BW : constant Natural := UI.Sub_Clamp (Inner.w, 12) / 4;
            begin
               W.Button (C, Eff_St.all, Controls, ID_LAYER_UP,  (Inner.x, Row_Y, BW, 24), Damage, Colors, "Up", Res);
               if Res.activated then M.Move_Selected_Layer (V.Studio, -1); end if;
               W.Button (C, Eff_St.all, Controls, ID_LAYER_DN,  (Inner.x + BW + 4, Row_Y, BW, 24), Damage, Colors, "Dn", Res);
               if Res.activated then M.Move_Selected_Layer (V.Studio, +1); end if;
               W.Button (C, Eff_St.all, Controls, ID_LAYER_DUP, (Inner.x + 2 * (BW + 4), Row_Y, BW, 24), Damage, Colors, "Dup", Res);
               if Res.activated then M.Duplicate_Selected_Layer (V.Studio); end if;
               W.Button (C, Eff_St.all, Controls, ID_LAYER_DEL, (Inner.x + 3 * (BW + 4), Row_Y, BW, 24), Damage, Colors, "Del", Res);
               if Res.activated then M.Delete_Selected_Layer (V.Studio); end if;
            end;
            Row_Y := Row_Y + 30;

            declare
               List_H    : constant Natural := UI.Sub_Clamp (Inner.y + Inner.h, Row_Y + 66);
               Max_Rows  : constant Natural := List_H / 24;
               Sel_Layer : Natural := V.Studio.Selected_Layer;
            begin
               UI.Draw_Sunken_Box (C, (Inner.x, Row_Y, Inner.w, List_H), Colors.field, Colors);
               for I in 1 .. Natural'Min (V.Studio.Program.Cmd_Count, Max_Rows) loop
                  declare
                     Cmd : constant CV.Command := V.Studio.Program.Cmds (I);
                     Det : constant String :=
                       (case Cmd.Kind is
                           when CV.Shape_Polygon | CV.Shape_Polyline => Trim_Nat (Cmd.Count) & "v",
                           when CV.Shape_Bezier_Fill | CV.Shape_Bezier_Stroke => Trim_Nat (Cmd.Seg_Count) & "s",
                           when CV.Shape_RRect => "r" & Trim_Nat (Cmd.Radius),
                           when CV.Shape_Circle => "r" & Trim_Nat (Cmd.Radius),
                           when CV.Shape_Ellipse => Trim_Nat (Cmd.W) & "x" & Trim_Nat (Cmd.H));
                  begin
                     UI.Tables.Row
                       (C, Eff_St.all, Controls, ID_ROW_BASE + UI.Controls.Control_ID (I),
                        (Inner.x + 2, Row_Y + 2 + (I - 1) * 24, UI.Sub_Clamp (Inner.w, 4), 24),
                        Damage, Colors,
                        Trim_Nat (I), Shape_Short (Cmd.Kind), Det,
                        rowIndex => I, selectedIndex => Sel_Layer, result => Res);
                  end;
               end loop;
               if Sel_Layer /= V.Studio.Selected_Layer and then Sel_Layer in 1 .. V.Studio.Program.Cmd_Count then
                  V.Studio.Selected_Layer := Sel_Layer;
                  V.Studio.Selected_Seg := 1;
                  M.Clear_Handle_Selection (V.Studio);
               end if;
               Row_Y := Row_Y + List_H + 6;
            end;

            W.Label (C, (Inner.x, Row_Y, Inner.w, 16), Colors, "Bezier Path Segments:", muted => True);
            Row_Y := Row_Y + 18;
            declare
               BW : constant Natural := UI.Sub_Clamp (Inner.w, 16) / 5;
            begin
               W.Button (C, Eff_St.all, Controls, ID_SEG_LINE,  (Inner.x, Row_Y, BW, 24), Damage, Colors, "+Ln", Res);
               if Res.activated then M.Append_Bezier_Segment (V.Studio, CV.Seg_Line_To, 240, 240); end if;
               W.Button (C, Eff_St.all, Controls, ID_SEG_QUAD,  (Inner.x + BW + 4, Row_Y, BW, 24), Damage, Colors, "+Qd", Res);
               if Res.activated then M.Append_Bezier_Segment (V.Studio, CV.Seg_Quad_To, 256, 192); end if;
               W.Button (C, Eff_St.all, Controls, ID_SEG_CUBIC, (Inner.x + 2 * (BW + 4), Row_Y, BW, 24), Damage, Colors, "+Cb", Res);
               if Res.activated then M.Append_Bezier_Segment (V.Studio, CV.Seg_Cubic_To, 272, 224); end if;
               W.Button (C, Eff_St.all, Controls, ID_SEG_CLOSE, (Inner.x + 3 * (BW + 4), Row_Y, BW, 24), Damage, Colors, "Cls", Res);
               if Res.activated then M.Append_Bezier_Segment (V.Studio, CV.Seg_Close, 0, 0); end if;
               W.Button (C, Eff_St.all, Controls, ID_SEG_DEL,   (Inner.x + 4 * (BW + 4), Row_Y, BW, 24), Damage, Colors, "-Sg", Res);
               if Res.activated then M.Delete_Last_Bezier_Segment (V.Studio); end if;
            end;

         else
            --  Pack browser tab
            if not V.Studio.Pack_Loaded or else not CC.Valid_Pack_View (Pack_Bytes, V.Studio.Pack) then
               W.Label (C, (Inner.x, Row_Y + 8, Inner.w, 48), Colors,
                        "No .cvif pack loaded. Use File -> Open... to open a pack.", muted => True);
            else
               declare
                  BW : constant Natural := UI.Sub_Clamp (Inner.w, 4) / 2;
               begin
                  W.Button (C, Eff_St.all, Controls, ID_PACK_PREV, (Inner.x, Row_Y, BW, 24), Damage, Colors, "Prev Page", Res);
                  if Res.activated and then V.Studio.Pack_Scroll >= 16 then
                     V.Studio.Pack_Scroll := V.Studio.Pack_Scroll - 16;
                  end if;
                  W.Button (C, Eff_St.all, Controls, ID_PACK_NEXT, (Inner.x + BW + 4, Row_Y, BW, 24), Damage, Colors, "Next Page", Res);
                  if Res.activated and then V.Studio.Pack_Scroll + 16 < V.Studio.Pack.Icon_Count then
                     V.Studio.Pack_Scroll := V.Studio.Pack_Scroll + 16;
                  end if;
               end;
               Row_Y := Row_Y + 30;

               declare
                  List_H   : constant Natural := UI.Sub_Clamp (Inner.y + Inner.h, Row_Y + 4);
                  Max_Rows : constant Natural := Natural'Min (32, List_H / 24);
                  Sel_Pack : Natural := V.Studio.Pack_Selected;
                  Info     : CC.Pack_Entry_Info;
                  Dec_St   : CC.Decode_Status;
               begin
                  UI.Draw_Sunken_Box (C, (Inner.x, Row_Y, Inner.w, List_H), Colors.field, Colors);
                  for R in 1 .. Max_Rows loop
                     declare
                        Idx : constant Natural := V.Studio.Pack_Scroll + R;
                     begin
                        exit when Idx > V.Studio.Pack.Icon_Count;
                        CC.Read_Pack_Entry (Pack_Bytes, V.Studio.Pack, Idx, Info);
                        UI.Tables.Row
                          (C, Eff_St.all, Controls, ID_ROW_BASE + UI.Controls.Control_ID (R),
                           (Inner.x + 2, Row_Y + 2 + (R - 1) * 24, UI.Sub_Clamp (Inner.w, 4), 24),
                           Damage, Colors,
                           Info.Name (1 .. Info.Name_Len),
                           Trim_Nat (Info.Length) & "B",
                           (if Info.Tintable then "Tint" else "Clr"),
                           rowIndex => Idx, selectedIndex => Sel_Pack, result => Res);
                     end;
                  end loop;
                  if Sel_Pack /= V.Studio.Pack_Selected and then Sel_Pack in 1 .. V.Studio.Pack.Icon_Count then
                     M.Select_Pack_Icon (V.Studio, Pack_Bytes, Sel_Pack, Dec_St);
                  end if;
               end;
            end if;
         end if;
      end;

      --  3. Center Pane: 48x48 Vector Editor Canvas
      Draw_Vector_Canvas
        (V, C, (Left_W, Body_Y + 6, Center_W, UI.Sub_Clamp (Body_H, 12)), Colors);

      --  4. Right Pane: Multi-Size Live Preview + Style Inspector
      declare
         Right_Box : constant UI.Rect :=
           (Left_W + Center_W + 4, Body_Y + 6, UI.Sub_Clamp (Right_W, 10), UI.Sub_Clamp (Body_H, 12));
         Inner     : UI.Rect;
         Y         : Natural;
      begin
         W.Panel (C, Right_Box, Colors, Inner, padding => 6);
         Y := Inner.y;

         declare
            Prev_Box : constant UI.Rect := (Inner.x, Y, Inner.w, 152);
            PC       : UI.Rect;
            Light_Th : constant UI.Theme := UI.Classic;
            Dark_Th  : constant UI.Theme := UI.Mirage;
            P_Theme  : constant UI.Theme := (if V.Studio.Dark_Preview then Dark_Th else Light_Th);
            Tint_C   : constant UI.Color := (if V.Studio.Dark_Preview then 16#EAF0F6# else 16#1E2936#);
         begin
            W.Group_Box (C, Prev_Box, Colors, "Live Preview (16..64px)", PC, padding => 6);
            CuBit.UI.Icons.Icon_View
              (C, (PC.x, PC.y, 72, 72), P_Theme, V.Prev_64,
               Style => CuBit.UI.Icons.Sunken_Well,
               Use_Tint => V.Studio.Program.Tintable, Tint => Tint_C);
            CuBit.UI.Icons.Icon_View
              (C, (PC.x + 78, PC.y + 8, 56, 56), P_Theme, V.Prev_48,
               Style => CuBit.UI.Icons.Raised_Plaque,
               Use_Tint => V.Studio.Program.Tintable, Tint => Tint_C);
            CuBit.UI.Icons.Icon_View
              (C, (PC.x, PC.y + 78, 40, 40), P_Theme, V.Prev_32,
               Style => CuBit.UI.Icons.Sunken_Well,
               Use_Tint => V.Studio.Program.Tintable, Tint => Tint_C);
            CuBit.UI.Icons.Icon_View
              (C, (PC.x + 46, PC.y + 86, 32, 32), P_Theme, V.Prev_24,
               Style => CuBit.UI.Icons.Sunken_Well,
               Use_Tint => V.Studio.Program.Tintable, Tint => Tint_C);
            CuBit.UI.Icons.Icon_View
              (C, (PC.x + 84, PC.y + 94, 24, 24), P_Theme, V.Prev_16,
               Style => CuBit.UI.Icons.Sunken_Well,
               Use_Tint => V.Studio.Program.Tintable, Tint => Tint_C);
            W.Toggle_Button
              (C, Eff_St.all, Controls, ID_THEME_TOGGLE,
               (PC.x + 140, PC.y + 8, UI.Sub_Clamp (PC.w, 140), 26), Damage, Colors,
               "Dark", active => V.Studio.Dark_Preview, result => Res);
            if Res.activated then V.Studio.Dark_Preview := not V.Studio.Dark_Preview; end if;

            W.Toggle_Button
              (C, Eff_St.all, Controls, ID_TINTABLE,
               (PC.x + 140, PC.y + 40, UI.Sub_Clamp (PC.w, 140), 26), Damage, Colors,
               "Tint", active => V.Studio.Program.Tintable, result => Res);
            if Res.activated then M.Toggle_Tintable (V.Studio); end if;

            W.Toggle_Button
              (C, Eff_St.all, Controls, ID_SNAP,
               (PC.x + 140, PC.y + 72, UI.Sub_Clamp (PC.w, 140), 26), Damage, Colors,
               "Snap", active => V.Studio.Snap_Enabled, result => Res);
            if Res.activated then V.Studio.Snap_Enabled := not V.Studio.Snap_Enabled; end if;
         end;
         Y := Y + 158;

         declare
            Insp_H : constant Natural := UI.Sub_Clamp (Inner.y + Inner.h, Y);
            IC     : UI.Rect;
            IY     : Natural;
         begin
            W.Group_Box (C, (Inner.x, Y, Inner.w, Insp_H), Colors, "Color & Style", IC, padding => 6);
            IY := IC.y;

            Sel_Idx := M.Color_Slot'Pos (V.Studio.Active_Color);
            W.Segmented_Control
              (C, Eff_St.all, Controls, ID_COLOR_SLOT, (IC.x, IY, IC.w, 24), Damage, Colors,
               Slot_Labels, Sel_Idx, Changed);
            if Changed and then Sel_Idx <= 2 then
               V.Studio.Active_Color := M.Color_Slot'Val (Sel_Idx);
            end if;
            IY := IY + 28;

            --  Current active slot color chip + hex value (shows exact color
            --  even if custom / not in the 20 preset swatches).
            declare
               Active_Col : constant CV.Color := M.Active_Slot_Color (V.Studio);
               Slot_Tag   : constant String :=
                 (case V.Studio.Active_Color is
                     when M.Slot_C0  => "C0",
                     when M.Slot_C1  => "C1",
                     when M.Slot_Ink => "Ink");
               Chip_R     : constant UI.Rect := (IC.x, IY, 34, 18);
               Cols       : constant Positive := 5;
               SW         : constant Natural := UI.Sub_Clamp (IC.w, (Cols - 1) * 4) / Cols;
               SH         : constant Natural := 22;
            begin
               UI.Fill_Rect (C, Chip_R, Active_Col);
               UI.Stroke_Rect (C, Chip_R, Colors.shadow, Colors.highlight);
               W.Label
                 (C, (IC.x + 40, IY + 1, UI.Sub_Clamp (IC.w, 40), 18), Colors,
                  Slot_Tag & ": " & Hex_Color (Active_Col), muted => True);
               IY := IY + 22;

               for P in 1 .. M.Palette_Count loop
                  declare
                     RIdx     : constant Natural := (P - 1) / Cols;
                     CIdx     : constant Natural := (P - 1) mod Cols;
                     SB       : constant UI.Rect :=
                       (IC.x + CIdx * (SW + 4), IY + RIdx * (SH + 4), SW, SH);
                     SID      : constant UI.Controls.Control_ID := ID_PALETTE_BASE + P;
                     Sw_Col   : constant CV.Color := M.Workstation_Palette (P);
                     Matched  : constant Boolean := (Sw_Col and 16#00FF_FFFF#) = (Active_Col and 16#00FF_FFFF#);
                  begin
                     UI.Controls.Add (Controls, SID, UI.Input_Rect (C, SB), Damage);
                     Res := UI.State.Button (Eff_St.all, UI.Controls.Bounds (Controls, SID), UI.State.Widget_ID (SID));
                     if Res.activated then
                        M.Apply_Palette_Color (V.Studio, Sw_Col);
                        UI.State.Request_Followup_Render (St);
                     end if;
                     UI.Fill_Rect (C, SB, Sw_Col);
                     if Matched then
                        --  High-contrast double selection ring + center marker
                        UI.Stroke_Rect (C, SB, 16#18222C#, 16#18222C#);
                        if SB.w > 4 and then SB.h > 4 then
                           UI.Stroke_Rect
                             (C, (SB.x + 1, SB.y + 1, SB.w - 2, SB.h - 2),
                              16#FFFFFF#, 16#FFFFFF#);
                        end if;
                        if SB.w >= 10 and then SB.h >= 10 then
                           UI.Fill_Rect
                             (C, (SB.x + SB.w / 2 - 2, SB.y + SB.h / 2 - 2, 5, 5),
                              (if Is_Light_Color (Sw_Col) then 16#18222C# else 16#FFFFFF#));
                        end if;
                     else
                        UI.Stroke_Rect
                          (C, SB,
                           (if Res.active then Colors.shadow else Colors.highlight),
                           (if Res.active then Colors.highlight else Colors.shadow));
                     end if;
                  end;
               end loop;
               IY := IY + 4 * (SH + 4) + 6;
            end;

            if V.Studio.Selected_Layer in 1 .. V.Studio.Program.Cmd_Count then
               declare
                  Cmd : constant CV.Command := V.Studio.Program.Cmds (V.Studio.Selected_Layer);
               begin
                  Sel_Idx := CV.Gradient_Axis'Pos (Cmd.Axis);
                  W.Segmented_Control
                    (C, Eff_St.all, Controls, ID_AXIS_BASE, (IC.x, IY, IC.w, 24), Damage, Colors,
                     Axis_Labels, Sel_Idx, Changed);
                  if Changed and then Sel_Idx <= 3 then
                     M.Set_Gradient_Axis (V.Studio, CV.Gradient_Axis'Val (Sel_Idx));
                  end if;
                  IY := IY + 30;

                  declare
                     procedure Stepper
                       (Title  : String;
                        Val    : String;
                        Dec_ID : UI.Controls.Control_ID;
                        Inc_ID : UI.Controls.Control_ID;
                        D_Hit  : out Boolean;
                        I_Hit  : out Boolean)
                     is
                        Btn_W  : constant Natural := 28;
                        R1, R2 : UI.Widget_Result;
                     begin
                        D_Hit := False;
                        I_Hit := False;
                        if IY + 24 > IC.y + IC.h then
                           return;
                        end if;
                        W.Label (C, (IC.x, IY + 4, UI.Sub_Clamp (IC.w, 108), 18), Colors, Title & ": " & Val);
                        W.Button (C, Eff_St.all, Controls, Dec_ID,
                                  (IC.x + UI.Sub_Clamp (IC.w, 62), IY, Btn_W, 24), Damage, Colors, "-", R1);
                        W.Button (C, Eff_St.all, Controls, Inc_ID,
                                  (IC.x + UI.Sub_Clamp (IC.w, 30), IY, Btn_W, 24), Damage, Colors, "+", R2);
                        D_Hit := R1.activated;
                        I_Hit := R2.activated;
                        IY := IY + 28;
                     end Stepper;

                     D, I_H : Boolean;
                  begin
                     Stepper ("Silh", Trim_Nat (Cmd.Silhouette), ID_SIL_DEC, ID_SIL_INC, D, I_H);
                     if D then M.Adjust_Silhouette (V.Studio, -2); end if;
                     if I_H then M.Adjust_Silhouette (V.Studio, +2); end if;

                     Stepper ("Stroke", Trim_Nat (Cmd.Width), ID_SW_DEC, ID_SW_INC, D, I_H);
                     if D then M.Adjust_Stroke_Width (V.Studio, -2); end if;
                     if I_H then M.Adjust_Stroke_Width (V.Studio, +2); end if;

                     Stepper ("Radius", Trim_Nat (Cmd.Radius), ID_RAD_DEC, ID_RAD_INC, D, I_H);
                     if D then M.Adjust_Radius (V.Studio, -4); end if;
                     if I_H then M.Adjust_Radius (V.Studio, +4); end if;

                     Stepper ("Alpha", Trim_Nat (Natural (Cmd.Alpha)), ID_ALPHA_DEC, ID_ALPHA_INC, D, I_H);
                     if D then M.Adjust_Alpha (V.Studio, -16); end if;
                     if I_H then M.Adjust_Alpha (V.Studio, +16); end if;

                     --  1px Nudge controls (nudge selected vertex/handle or whole layer)
                     if IY + 48 <= IC.y + IC.h then
                        declare
                           Has_H  : constant Boolean := V.Studio.Selected_Handle.Role /= M.Handle_None;
                           Target : constant String :=
                             (if Has_H
                              then "Nudge H#" & Trim_Nat (V.Studio.Selected_Handle.Index) & " (1px)"
                              else "Nudge Layer #" & Trim_Nat (V.Studio.Selected_Layer) & " (1px)");
                           NBW    : constant Natural := UI.Sub_Clamp (IC.w, 12) / 4;
                           RN     : UI.Widget_Result;
                        begin
                           W.Label (C, (IC.x, IY + 2, UI.Sub_Clamp (IC.w, (if Has_H then 48 else 0)), 18),
                                    Colors, Target, muted => True);
                           if Has_H then
                              W.Button (C, Eff_St.all, Controls, ID_NUDGE_ALL,
                                        (IC.x + UI.Sub_Clamp (IC.w, 44), IY, 44, 20),
                                        Damage, Colors, "Layer", RN);
                              if RN.activated then
                                 M.Clear_Handle_Selection (V.Studio);
                                 M.Set_Status (V.Studio, "Nudge target: whole layer");
                              end if;
                           end if;
                           IY := IY + 22;
                           W.Button (C, Eff_St.all, Controls, ID_NUDGE_L,
                                     (IC.x, IY, NBW, 24), Damage, Colors, "<", RN);
                           if RN.activated then M.Nudge_Selected (V.Studio, -CV.Unit_Scale, 0); end if;
                           W.Button (C, Eff_St.all, Controls, ID_NUDGE_U,
                                     (IC.x + NBW + 4, IY, NBW, 24), Damage, Colors, "^", RN);
                           if RN.activated then M.Nudge_Selected (V.Studio, 0, -CV.Unit_Scale); end if;
                           W.Button (C, Eff_St.all, Controls, ID_NUDGE_D,
                                     (IC.x + 2 * (NBW + 4), IY, NBW, 24), Damage, Colors, "v", RN);
                           if RN.activated then M.Nudge_Selected (V.Studio, 0, +CV.Unit_Scale); end if;
                           W.Button (C, Eff_St.all, Controls, ID_NUDGE_R,
                                     (IC.x + 3 * (NBW + 4), IY, NBW, 24), Damage, Colors, ">", RN);
                           if RN.activated then M.Nudge_Selected (V.Studio, +CV.Unit_Scale, 0); end if;
                        end;
                     end if;
                  end;
               end;
            end if;
         end;
      end;

      --  5. Bottom Status Bar (flat non-clickable metadata items)
      declare
         SY     : constant Natural := UI.Sub_Clamp (C.height, Status_H);
         SX     : Natural := 10;
         Name_S : constant String := V.Studio.Icon_Name (1 .. V.Studio.Icon_Name_Len);
         File_S : constant String :=
           (if V.Current_Path_Len > 0
            then Basename (V.Current_Path (1 .. V.Current_Path_Len))
            else "");
         Meta_1 : constant String :=
           (if Pack_Entry_Active (V) and then File_S'Length > 0
            then "Pack: " & File_S & " [" & Name_S & "]"
            else Name_S)
           & (if V.Studio.Modified then " *" else "");
         Meta_2 : constant String :=
           "Cmds: " & Trim_Nat (V.Studio.Program.Cmd_Count) & "/64  Segs: "
           & Trim_Nat (V.Studio.Program.Seg_Total) & "/128  Size: "
           & Trim_Nat (V.Studio.Encoded_Bytes) & " B";
         Meta_3 : constant String :=
           V.Studio.Status_Text (1 .. V.Studio.Status_Len);
         W1 : constant Natural := W.Metadata_Width (Meta_1, with_dot => True);
         W2 : constant Natural := W.Metadata_Width (Meta_2);
      begin
         UI.Fill_Rect (C, (0, SY, C.width, Status_H), Colors.panel);
         UI.Fill_Rect (C, (0, SY, C.width, 1), Colors.edge);
         W.Metadata_Item
           (C, (SX, SY + 4, W1, 20), Colors, Meta_1,
            dot_color => (if V.Studio.Modified then 16#E2A236# else 16#2EA06C#),
            with_dot => True, muted => False);
         SX := SX + W1 + 14;
         W.Metadata_Item (C, (SX, SY + 4, W2, 20), Colors, Meta_2, muted => True);
         SX := SX + W2 + 14;
         if SX < C.width then
            W.Metadata_Item (C, (SX, SY + 4, C.width - SX - 8, 20), Colors, Meta_3, muted => True);
         end if;
      end;

      --  6. Top-Layer Native Menubar + Open Popup (drawn last so popup hits win)
      Menus.Draw
        (C, Controls, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));

      --  7. Window-Modal Prompt Dialog (Save As / Open)
      if MD.Is_Open (V.Dialog) then
         MD.Draw (C, V.Dialog, Full, Colors, V.Pointer_X, V.Pointer_Y);
      end if;
   end Render;

   procedure Handle_Pointer
     (V        : in out View_State;
      Map      : in out UI.Controls.Control_Map;
      X, Y     : Natural;
      Action_P : UI.Controls.Pointer_Action;
      Handled  : out Boolean;
      Action   : out Host_Action)
   is
      Target : UI.Controls.Control_ID;
   begin
      Handled := False;
      Action := Action_None;
      V.Pointer_X := X;
      V.Pointer_Y := Y;

      --  1. Modal dialog captures all pointer events while open.
      if MD.Is_Open (V.Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Pointer (V.Dialog, Action_P, X, Y, Ans);
            Complete_Dialog (V, Ans, Action);
            Handled := True;
            return;
         end;
      end if;

      --  2. Menubar and open menu popup take priority over toolbar/canvas.
      Target := UI.Controls.Hit (Map, X, Y);
      if Menus.Is_Open (V.Menu_State) or else Menus.Is_Menu_Control (ID_MENU_BASE, Target) then
         declare
            M_Def  : constant Menus.Model := Build_Menu_Model (V);
            Cmd    : Natural := 0;
            M_Hand : Boolean := False;
         begin
            Menus.Handle_Pointer (V.Menu_State, M_Def, Map, ID_MENU_BASE, Target, Action_P, Cmd, M_Hand);
            if M_Hand then
               if Cmd /= 0 then
                  Execute_Command (V, Cmd, Action);
               end if;
               Handled := True;
               return;
            end if;
         end;
      end if;

      --  3. Center 48x48 vector canvas interaction.
      case Action_P is
         when UI.Controls.Pointer_Press =>
            Handled := Handle_Canvas_Down (V, X, Y);
         when UI.Controls.Pointer_Move =>
            Handled := Handle_Canvas_Move (V, X, Y);
         when UI.Controls.Pointer_Release | UI.Controls.Pointer_Cancel =>
            if V.Studio.Dragging then
               Handle_Canvas_Up (V);
               Handled := True;
            else
               Handle_Canvas_Up (V);
            end if;
      end case;
   end Handle_Pointer;

   procedure Handle_Key
     (V       : in out View_State;
      Pressed : K.Chord;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
   begin
      Handled := False;
      Action := Action_None;

      --  1. Modal prompt dialog captures all keys while open.
      if MD.Is_Open (V.Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Key (V.Dialog, Pressed, Ans);
            Complete_Dialog (V, Ans, Action);
            Handled := True;
            return;
         end;
      end if;

      --  2. Menubar F10 / Alt+mnemonic / open-menu navigation.
      declare
         M_Def  : constant Menus.Model := Build_Menu_Model (V);
         Cmd    : Natural := 0;
         M_Hand : Boolean := False;
      begin
         Menus.Handle_Chord (V.Menu_State, M_Def, Pressed, Cmd, M_Hand);
         if M_Hand then
            if Cmd /= 0 then
               Execute_Command (V, Cmd, Action);
            end if;
            Handled := True;
            return;
         end if;
      end;

      --  3. Application keyboard shortcuts + 1px arrow nudging.
      if not Pressed.Modifiers (K.Alt)
        and then Pressed.Pressed in K.Left | K.Right | K.Up | K.Down
      then
         declare
            Step : constant Integer :=
              (if Pressed.Modifiers (K.Shift) then CV.Unit_Scale * 4
               elsif Pressed.Modifiers (K.Ctrl) then 2
               else CV.Unit_Scale);
         begin
            case Pressed.Pressed is
               when K.Left  => M.Nudge_Selected (V.Studio, -Step, 0);
               when K.Right => M.Nudge_Selected (V.Studio, +Step, 0);
               when K.Up    => M.Nudge_Selected (V.Studio, 0, -Step);
               when K.Down  => M.Nudge_Selected (V.Studio, 0, +Step);
               when others  => null;
            end case;
            Handled := True;
            return;
         end;
      end if;

      if Pressed.Modifiers (K.Ctrl) and then not Pressed.Modifiers (K.Alt) then
         if Pressed.Pressed = K.N then
            Execute_Command (V, CMD_FILE_NEW, Action);
            Handled := True;
         elsif Pressed.Pressed = K.O then
            Execute_Command (V, CMD_FILE_OPEN, Action);
            Handled := True;
         elsif Pressed.Pressed = K.S then
            if Pressed.Modifiers (K.Shift) then
               Execute_Command (V, CMD_FILE_SAVE_SINGLE, Action);
            else
               Execute_Command (V, CMD_FILE_SAVE, Action);
            end if;
            Handled := True;
         elsif Pressed.Pressed = K.Q then
            Execute_Command (V, CMD_FILE_QUIT, Action);
            Handled := True;
         elsif Pressed.Pressed = K.Z then
            Execute_Command (V, CMD_EDIT_UNDO, Action);
            Handled := True;
         elsif Pressed.Pressed = K.D then
            Execute_Command (V, CMD_EDIT_DUP_LAYER, Action);
            Handled := True;
         end if;
      elsif not Pressed.Modifiers (K.Ctrl) and then not Pressed.Modifiers (K.Alt) then
         if Pressed.Pressed = K.Delete then
            Execute_Command (V, CMD_EDIT_DEL_LAYER, Action);
            Handled := True;
         elsif Pressed.Pressed = K.Escape and then V.Studio.Selected_Handle.Role /= M.Handle_None then
            M.Clear_Handle_Selection (V.Studio);
            M.Set_Status (V.Studio, "Cleared handle selection (arrows nudge whole layer)");
            Handled := True;
         end if;
      end if;
   end Handle_Key;

   procedure Handle_Text
     (V       : in out View_State;
      Text    : String;
      Handled : out Boolean)
   is
   begin
      if MD.Is_Open (V.Dialog) then
         MD.Handle_Text (V.Dialog, Text);
         Handled := True;
      else
         Handled := False;
      end if;
   end Handle_Text;

   function Handle_Canvas_Down (V : in out View_State; PX, PY : Natural) return Boolean is
   begin
      if UI.Point_In_Rect (PX, PY, V.Canvas_Box) then
         M.Canvas_Pointer_Down
           (V.Studio, To_Fixed_X (V.Canvas_Box, PX), To_Fixed_Y (V.Canvas_Box, PY));
         return True;
      end if;
      return False;
   end Handle_Canvas_Down;

   function Handle_Canvas_Move (V : in out View_State; PX, PY : Natural) return Boolean is
      Prev_Hover : constant M.Handle_Ref := V.Studio.Hover_Handle;
   begin
      if V.Studio.Dragging or else UI.Point_In_Rect (PX, PY, V.Canvas_Box) then
         V.Studio.Cursor_In_Box := True;
         M.Canvas_Pointer_Move
           (V.Studio, To_Fixed_X (V.Canvas_Box, PX), To_Fixed_Y (V.Canvas_Box, PY));
         return V.Studio.Dragging
           or else V.Studio.Hover_Handle.Role /= Prev_Hover.Role
           or else V.Studio.Hover_Handle.Index /= Prev_Hover.Index;
      end if;
      if V.Studio.Cursor_In_Box then
         V.Studio.Cursor_In_Box := False;
         V.Studio.Hover_Handle := (M.Handle_None, 0);
         return Prev_Hover.Role /= M.Handle_None;
      end if;
      return False;
   end Handle_Canvas_Move;

   procedure Handle_Canvas_Up (V : in out View_State) is
      Was_Dragging : constant Boolean := V.Studio.Dragging;
   begin
      M.Canvas_Pointer_Up (V.Studio);
      if Was_Dragging then
         V.Canvas_Cache_Dirty := True;
      end if;
   end Handle_Canvas_Up;
end Icon_Studio_View;
