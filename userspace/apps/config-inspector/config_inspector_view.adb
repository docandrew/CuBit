------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant view implementation for config-inspector.app.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.CVIF.Codec;
with CuBit.Keys;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Labels;
with CuBit.UI.Status_Lines;
with CuBit.UI.Symbols;
with CuBit.UI.Trees;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body Config_Inspector_View is
   package BR    renames CuBit.UI.Boxes.Render;
   package Codec renames CuBit.CVIF.Codec;
   package I     renames CuBit.UI.Icons;
   package K     renames CuBit.Keys;
   package M     renames CuBit.UI_Metrics;
   package MD    renames CuBit.UI.Message_Dialogs;
   package SL    renames CuBit.UI.Status_Lines;
   package TT    renames CuBit.UI.Tooltips;
   use type P.Status, Codec.Decode_Status;

   Slot_Toolbar_Base : constant Natural := 1;
   Slot_Hero_Base    : constant Natural := 10;

   function Toolbar_Slot (Kind : Toolbar_Icon_Kind) return Natural is
     (Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Kind));

   function Hero_Slot (Kind : Hero_Icon_Kind) return Natural is
     (Slot_Hero_Base + Hero_Icon_Kind'Pos (Kind));

   type View_Access is access all View_State;
   Current_View : View_Access := null;

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      if Slot >= Slot_Toolbar_Base
        and then Slot < Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Toolbar_Icon_Kind'Last) + 1
      then
         declare
            K_Idx : constant Toolbar_Icon_Kind := Toolbar_Icon_Kind'Val (Slot - Slot_Toolbar_Base);
         begin
            return Current_View.Toolbar_Icons (K_Idx)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Hero_Base
        and then Slot < Slot_Hero_Base + Hero_Icon_Kind'Pos (Hero_Icon_Kind'Last) + 1
      then
         declare
            K_Idx : constant Hero_Icon_Kind := Hero_Icon_Kind'Val (Slot - Slot_Hero_Base);
         begin
            return Current_View.Hero_Icons (K_Idx)'Unchecked_Access;
         end;
      end if;
      return null;
   end Lookup_Icon;

   function Format_Natural (Value : Natural) return String is
      Raw : constant String := Natural'Image (Value);
   begin
      return Raw (Raw'First + 1 .. Raw'Last);
   end Format_Natural;

   procedure Initialize (V : in out View_State) is
      Pack     : Codec.Pack_View;
      Status   : Codec.Decode_Status;
      Accepted : Boolean;
      pragma Warnings (Off, Accepted);

      procedure Load_TB (Slot : Toolbar_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name
              (V.Toolbar_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Toolbar_Icons (Slot));
            end if;
         end if;
      end Load_TB;

      procedure Load_Hero (Slot : Hero_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name
              (V.Hero_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Hero_Icons (Slot));
            end if;
         end if;
      end Load_Hero;
   begin
      if V.Initialized then
         return;
      end if;
      V.Initialized := True;
      TT.Clear (V.Tips);
      Filter_Edits.Initialize (V.Filter_Edit, "", Accepted);
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      Load_TB   (Icon_Refresh,   "sync");
      Load_TB   (Icon_Copy,      "clipboard");
      Load_TB   (Icon_Key,       "key");
      Load_Hero (Icon_Machine,   "system");
      Load_Hero (Icon_Namespace, "file-store");
      Load_Hero (Icon_Setting,   "settings");
      Load_Hero (Icon_Secret,    "lock");
      Load_Hero (Icon_Error,     "warning");
   end Initialize;

   function Explain (Status : P.Status) return String is
     (case Status is
        when P.OK              => "Ready",
        when P.Denied          => "Config read authority denied",
        when P.Missing         => "Entry no longer exists; refresh the tree",
        when P.Secret          => "Sensitive value — withheld by config.svc.",
        when P.Too_Large       => "Value exceeds the 4,096-byte inspector limit (not truncated).",
        when P.Invalid_Request => "Invalid Config response or unsupported namespace",
        when P.Unavailable     => "Config service unavailable");

   function Active_Filter (V : View_State) return String is
     (Filter_Edits.Content (V.Filter_Edit));

   procedure Rebuild_Rows (V : in out View_State) is
      Q : constant String := Active_Filter (V);
   begin
      V.Rows := T.Visible_Filtered (V.Model, Q);
      if V.Rows.Count = 0 then
         V.Tree_Scroll := 0;
         return;
      end if;
      --  Keep selection visible if present; otherwise pick first matching leaf or root.
      for Pos in 1 .. V.Rows.Count loop
         if V.Rows.IDs (Pos) = V.Selected then
            return;
         end if;
      end loop;
      for Pos in 1 .. V.Rows.Count loop
         if V.Model.Nodes (V.Rows.IDs (Pos)).Has_Value then
            V.Selected := V.Rows.IDs (Pos);
            V.Tree_Scroll := 0;
            return;
         end if;
      end loop;
      V.Selected := V.Rows.IDs (1);
      V.Tree_Scroll := 0;
   end Rebuild_Rows;

   procedure Reveal_Selection (V : in out View_State) is
   begin
      V.Rows := T.Visible_Filtered (V.Model, Active_Filter (V));
      for Pos in 1 .. V.Rows.Count loop
         if V.Rows.IDs (Pos) = V.Selected then
            if Pos <= V.Tree_Scroll then
               V.Tree_Scroll := Pos - 1;
            elsif Pos > V.Tree_Scroll + V.Visible_Rows then
               V.Tree_Scroll := Pos - V.Visible_Rows;
            end if;
            exit;
         end if;
      end loop;
   end Reveal_Selection;

   procedure Set_Notice (V : in out View_State; Text : String) is
      N : constant Natural := Natural'Min (Text'Length, V.Notice'Length);
   begin
      V.Notice_Len := N;
      if N > 0 then
         V.Notice (1 .. N) := Text (Text'First .. Text'First + N - 1);
      end if;
   end Set_Notice;

   procedure Clear_Notice (V : in out View_State) is
   begin
      V.Notice_Len := 0;
   end Clear_Notice;

   function Can_Copy_Value (V : View_State) return Boolean is
     (V.Selected in 2 .. V.Model.Count
      and then V.Model.Nodes (V.Selected).Has_Value
      and then V.Value_Status = P.OK
      and then V.Value.Length > 0);

   function Can_Copy_Key (V : View_State) return Boolean is
     (V.Selected in 2 .. V.Model.Count);

   procedure Draw_Tree_Pane
     (V      : in out View_State;
      C      : Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Colors : Theme)
   is
      Frame, Scrollbar : Rect;
      Maximum          : Natural;
      Result           : Widget_Result;
      pragma Warnings (Off, Result);
   begin
      CuBit.UI.Trees.View_Frame (C, V.Tree_Bounds, Colors, V.Focused and then not V.Filter_Focused, Frame);
      V.Rows := T.Visible_Filtered (V.Model, Active_Filter (V));

      if V.Rows.Count = 0 then
         CuBit.UI.Draw_UI_Text_Transparent
           (With_Clip (C, Frame),
            Frame.x + 10, Frame.y + 10,
            (if Active_Filter (V)'Length > 0 then "No keys match filter."
             else "No configuration keys loaded."),
            Colors.muted);
         V.Tree_Viewport := Frame;
         return;
      end if;

      V.Visible_Rows :=
        Positive'Max (1, Natural'Min (CuBit.UI.Controls.MAX_CONTROLS - 24, Frame.h / CuBit.UI.Trees.TREE_ROW_HEIGHT));
      Maximum := (if V.Rows.Count > V.Visible_Rows then V.Rows.Count - V.Visible_Rows else 0);
      if Maximum > 0 and then Frame.w > 16 then
         V.Tree_Viewport := (Frame.x, Frame.y, Frame.w - 16, Frame.h);
         Scrollbar := (Frame.x + Frame.w - 14, Frame.y, 14, Frame.h);
      else
         V.Tree_Viewport := Frame;
         Scrollbar := (others => 0);
      end if;
      V.Tree_Scroll := Natural'Min (V.Tree_Scroll, Maximum);
      if Maximum > 0 then
         CuBit.UI.Widgets.Vertical_Scrollbar
           (C, UI_St, Map, Tree_Scroll_ID, Scrollbar,
            V.Tree_Bounds, Colors, 0, V.Rows.Count - 1, V.Tree_Scroll, Result, V.Visible_Rows,
            retainedInput => True, wheelArea => V.Tree_Bounds);
      end if;
      V.Tree_Scroll := Natural'Min (V.Tree_Scroll, Maximum);

      for Position in 1 .. Natural'Min (V.Visible_Rows, V.Rows.Count - V.Tree_Scroll) loop
         declare
            ID     : constant T.Node_ID := V.Rows.IDs (V.Tree_Scroll + Position);
            N      : T.Node renames V.Model.Nodes (ID);
            R      : constant Rect :=
              (V.Tree_Viewport.x,
               V.Tree_Viewport.y + (Position - 1) * CuBit.UI.Trees.TREE_ROW_HEIGHT,
               V.Tree_Viewport.w, CuBit.UI.Trees.TREE_ROW_HEIGHT);
            Anc    : Unsigned_64 := 0;
            P_Walk : Natural := N.Parent;
            Is_Exp : constant Boolean := (if Active_Filter (V)'Length > 0 then True else N.Expanded);
         begin
            while P_Walk in 1 .. V.Model.Count loop
               if V.Model.Nodes (P_Walk).Depth > 0 and then V.Model.Nodes (P_Walk).Next /= 0 then
                  declare
                     Bit : constant Natural := V.Model.Nodes (P_Walk).Depth - 1;
                  begin
                     if Bit < 64 then
                        Anc := Anc or Shift_Left (Unsigned_64'(1), Bit);
                     end if;
                  end;
               end if;
               P_Walk := V.Model.Nodes (P_Walk).Parent;
            end loop;
            CuBit.UI.Trees.Tree_Item
              (C, UI_St, Map, First_Row_ID + CuBit.UI.Controls.Control_ID (ID), R, R,
               Colors, T.Label (V.Model, ID), ID, V.Selected,
               N.Depth, Is_Exp, N.Child /= 0,
               (if ID = 1 then CuBit.UI.Trees.Computer_Icon
                elsif N.Child /= 0 or else not N.Has_Value then CuBit.UI.Trees.Folder_Icon
                else CuBit.UI.Trees.Setting_Icon),
               V.Focused and then not V.Filter_Focused, N.Next = 0,
               ancestorBranches => Anc,
               result           => Result,
               retainedInput    => True);
         end;
      end loop;
   end Draw_Tree_Pane;

   procedure Draw_Value_Pane
     (V      : in out View_State;
      C      : Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Colors : Theme)
   is
      Interior    : Rect;
      Char_W      : constant Positive := Positive'Max (1, Code_Text_Width ("M"));
      Line_Step   : constant Positive := Code_Text_Height + 3;
      Is_Setting  : constant Boolean :=
        V.Selected in 1 .. V.Model.Count and then V.Model.Nodes (V.Selected).Has_Value;
      Result      : Widget_Result;
      pragma Warnings (Off, Result);
   begin
      if CuBit.UI.Is_Empty (V.Value_Bounds) then
         return;
      end if;
      CuBit.UI.Draw_Table_Viewport (C, V.Value_Bounds, Colors);
      Interior := Table_Interior (V.Value_Bounds);
      if Interior.w < 24 or else Interior.h < 20 then
         return;
      end if;

      --  Non-setting node (Machine context or Namespace): list direct child keys cleanly.
      if not Is_Setting then
         declare
            Y      : Natural := Interior.y + 8;
            Row_H  : constant Positive := UI_Text_Height + 4;
            Walk   : T.Node_ID :=
              (if V.Selected in 1 .. V.Model.Count then V.Model.Nodes (V.Selected).Child else 0);
            Clip   : constant Canvas := With_Clip (C, (Interior.x + 8, Interior.y + 6, Interior.w - 16, Interior.h - 12));
            Shown  : Natural := 0;
         begin
            if Walk = 0 then
               Draw_UI_Text_Transparent (Clip, Interior.x + 8, Y, "No keys in this namespace.", Colors.muted);
               return;
            end if;
            Draw_Emphasis_Text_Transparent (Clip, Interior.x + 8, Y, "Entries in this group:", Colors.muted);
            Y := Y + Row_H + 2;
            while Walk in 1 .. V.Model.Count and then Y + UI_Text_Height <= Interior.y + Interior.h - 6 loop
               declare
                  Lbl  : constant String := T.Label (V.Model, Walk);
                  Kind : constant String :=
                    (if V.Model.Nodes (Walk).Has_Value then ""
                     else "  (" & Format_Natural (T.Leaf_Count (V.Model, Walk)) & " keys)");
               begin
                  Draw_Code_Text_Transparent (Clip, Interior.x + 12, Y, Lbl, Colors.text);
                  if Kind'Length > 0 then
                     Draw_UI_Text_Transparent
                       (Clip, Interior.x + 12 + Code_Text_Width (Lbl), Y, Kind, Colors.muted);
                  end if;
                  Y := Y + Row_H;
                  Shown := Shown + 1;
               end;
               Walk := V.Model.Nodes (Walk).Next;
            end loop;
            if Walk /= 0 and then Shown > 0 then
               Draw_UI_Text_Transparent (Clip, Interior.x + 12, Y, "...", Colors.muted);
            end if;
         end;
         return;
      end if;

      --  Setting value (or Secret / Error explanation) with reflow + vertical scrollbar.
      declare
         Text_W_Base : constant Natural := (if Interior.w > 14 then Interior.w - 14 else 1);
         Text_H_Base : constant Natural := (if Interior.h > 14 then Interior.h - 14 else 1);
         Lines       : constant Positive := Positive'Max (1, Text_H_Base / Line_Step);
         Line_Start  : array (1 .. 1025) of Positive := [others => 1];
         Line_End    : array (1 .. 1025) of Natural := [others => 0];
         Count       : Positive := 1;
         Display     : constant String :=
           (if V.Value_Status /= P.OK then Explain (V.Value_Status)
            elsif V.Value.Length = 0 then "(empty value)"
            else V.Value.Data (1 .. V.Value.Length));
         Ink         : constant Color :=
           (if V.Value_Status in P.Denied | P.Invalid_Request | P.Unavailable
            then Colors.danger
            elsif V.Value_Status /= P.OK or else V.Value.Length = 0
            then Colors.muted
            else Colors.text);
         Columns     : Positive;
         Need_SB     : Boolean;
         Text_Area   : Rect;

         procedure Reflow (Cols : Positive) is
         begin
            Count := 1;
            Line_Start (1) := Display'First;
            Line_End (1) := 0;
            for Pos in Display'Range loop
               if Display (Pos) = ASCII.LF then
                  Line_End (Count) := Pos - 1;
                  exit when Count = Line_Start'Last;
                  Count := Count + 1;
                  Line_Start (Count) := Pos + 1;
               else
                  if Pos - Line_Start (Count) = Cols then
                     Line_End (Count) := Pos - 1;
                     exit when Count = Line_Start'Last;
                     Count := Count + 1;
                     Line_Start (Count) := Pos;
                  end if;
                  Line_End (Count) := Pos;
               end if;
            end loop;
         end Reflow;
      begin
         Columns := Positive'Max (1, Text_W_Base / Char_W);
         Reflow (Columns);
         Need_SB := Count > Lines;
         if Need_SB and then Interior.w > 30 then
            Columns := Positive'Max (1, (Interior.w - 30) / Char_W);
            Reflow (Columns);
            Text_Area := (Interior.x + 8, Interior.y + 8, Interior.w - 30, Text_H_Base);
         else
            Text_Area := (Interior.x + 8, Interior.y + 8, Text_W_Base, Text_H_Base);
         end if;
         V.Value_Max_Scroll := (if Count > Lines then Count - Lines else 0);
         V.Value_Scroll := Natural'Min (V.Value_Scroll, V.Value_Max_Scroll);
         if V.Value_Max_Scroll > 0 then
            CuBit.UI.Widgets.Vertical_Scrollbar
              (C, UI_St, Map, Value_Scroll_ID,
               (Interior.x + Interior.w - 14, Interior.y, 14, Interior.h),
               V.Value_Bounds, Colors, 0, Count - 1, V.Value_Scroll, Result, Lines,
               retainedInput => True, wheelArea => V.Value_Bounds);
         end if;
         V.Value_Scroll := Natural'Min (V.Value_Scroll, V.Value_Max_Scroll);
         for Row in 1 .. Natural'Min (Lines, Count - V.Value_Scroll) loop
            declare
               N : constant Positive := Row + V.Value_Scroll;
            begin
               if Line_End (N) >= Line_Start (N) then
                  Draw_Code_Text
                    (With_Clip (C, Text_Area), Text_Area.x,
                     Text_Area.y + (Row - 1) * Line_Step,
                     Display (Line_Start (N) .. Line_End (N)), Ink, Colors.field);
               end if;
            end;
         end loop;
      end;
   end Draw_Value_Pane;

   procedure Render
     (V      : aliased in out View_State;
      C      : Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full   : Rect;
      Colors : Theme)
   is
      Is_Setting : constant Boolean :=
        V.Selected in 1 .. V.Model.Count and then V.Model.Nodes (V.Selected).Has_Value;
      Hero_Kind  : constant Hero_Icon_Kind :=
        (if V.Selected = 1 then Icon_Machine
         elsif V.Value_Status = P.Secret then Icon_Secret
         elsif V.Value_Status /= P.OK then Icon_Error
         elsif Is_Setting then Icon_Setting
         else Icon_Namespace);
      Alert_Badge : constant Boolean :=
        Is_Setting and then V.Value_Status /= P.OK;
      Alert_Lbl   : constant String :=
        (if V.Value_Status = P.Secret then "Sensitive"
         else "Error");
      Subtitle    : constant String :=
        (if V.Selected = 1 then "Machine context"
         elsif not Is_Setting then "Namespace"
         else "");
      Title_Str  : constant String :=
        (if V.Selected = 1 then "Machine"
         elsif V.Selected in 2 .. V.Model.Count then T.Label (V.Model, V.Selected)
         else "Configuration");
      Filter_Txt : constant String := Active_Filter (V);
      Has_Filter : constant Boolean := Filter_Txt'Length > 0;
      Total_Keys : constant Natural := T.Leaf_Count (V.Model, 1);
      Stale      : constant Boolean := V.Load_Status /= P.OK and then V.Loaded;
      Ignored_Split : Boolean;
   begin
      if not V.Initialized then
         Initialize (V);
      end if;

      Ignored_Split := BR.Pull_Value (Map, Split_ID, V.Split);
      CuBit.UI.Controls.Clear (Map);
      TT.Clear (V.Tips);
      Fill_Rect (C, Full, Colors.face);

      if Full.w < 580 or else Full.h < 280 then
         CuBit.UI.Labels.Label
           (C, (16, 16, (if Full.w > 32 then Full.w - 32 else Full.w), M.Default_Label_Height),
            Colors, "Enlarge this window to inspect configuration.");
         return;
      end if;

      B.Clear (V.Layout);
      B.Begin_App_Shell (V.Layout, Margin => M.Space_M, Spacing => M.Space_S);
         --  1. Top Toolbar: Refresh, Live Key Filter, Stale Alert (if needed), Contextual Help.
         B.Begin_Toolbar (V.Layout);
            BR.Add_Icon_Button
              (V.Layout, "Refresh", Refresh_ID,
               Icon_Slot => Toolbar_Slot (Icon_Refresh),
               Icon_Size => 16,
               Shortcut  => K."+" (K.F5));
            B.Add_Block
              (V.Layout, Filter_ID,
               B.Expand_Hint (Minimum => 150, Preferred => 260),
               B.Fixed_Hint (M.Default_Input_Height));
            if Has_Filter then
               B.Add_Button (V.Layout, "Clear", Clear_Filter_ID);
            end if;
            if Stale then
               B.Add_Badge (V.Layout, "Stale", B.Badge_Danger);
            end if;
            B.Add_Context_Help
              (V.Layout, Help_ID,
               Title => "Config Inspector",
               Text  => "Read-only browser for machine configuration." & ASCII.LF
                        & "Keys are fetched live from config.svc under read-only authority. "
                        & "Sensitive entries (such as Wi-Fi passphrases) are withheld by the "
                        & "service; values over 4,096 bytes are reported rather than truncated.");
         B.End_Box (V.Layout);

         --  2. Resizable Split: Configuration Namespace Tree | Selected Entry Inspector.
         B.Begin_Split
           (V.Layout, Split_ID,
            Position     => Natural'Min (V.Split, Natural'Max (200, Full.w * 40 / 100)),
            Min_First    => 190,
            Min_Second   => 290,
            Divider_Size => 7);
            B.Begin_Section (V.Layout, "Configuration", Padding => M.Space_S, Height_Growth => B.Fill);
               B.Add_Block
                 (V.Layout, Tree_Area_ID,
                  B.Expand_Hint (Minimum => 160),
                  B.Expand_Hint (Minimum => 120),
                  Scrolls => True);
            B.End_Box (V.Layout);

            B.Begin_Section (V.Layout, "Details", Padding => M.Space_M, Spacing => M.Space_S,
                             Height_Growth => B.Fill);
               --  Hero Header with 32px CuBit Isometric icon + title (+ alert badge only on exceptions).
               B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                  B.Add_Icon (V.Layout, Hero_Slot (Hero_Kind), Edge => 32);
                  B.Begin_Column (V.Layout, Spacing => M.Space_XS, Width_Growth => B.Fill);
                     B.Add_Wrapping_Label (V.Layout, Title_Str, B.Heading_Text);
                     if Alert_Badge then
                        B.Add_Badge (V.Layout, Alert_Lbl, B.Badge_Danger);
                     elsif Subtitle'Length > 0 then
                        B.Add_Label (V.Layout, Subtitle, B.Muted_Text);
                     end if;
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);

               if Can_Copy_Key (V) then
                  B.Begin_Flow_Row (V.Layout, Spacing => M.Space_S);
                     BR.Add_Icon_Button
                       (V.Layout, "Copy Value", Copy_Value_ID,
                        Icon_Slot => Toolbar_Slot (Icon_Copy),
                        Icon_Size => 16,
                        Enabled   => Can_Copy_Value (V));
                     BR.Add_Icon_Button
                       (V.Layout, "Copy Key", Copy_Key_ID,
                        Icon_Slot => Toolbar_Slot (Icon_Key),
                        Icon_Size => 16);
                  B.End_Box (V.Layout);
               end if;

               B.Add_Separator (V.Layout);

               --  Aligned Precision Form Metadata.
               B.Begin_Form (V.Layout);
                  if V.Selected = 1 then
                     B.Begin_Form_Row (V.Layout, "Scope", Label_Style => B.Muted_Text);
                        B.Add_Wrapping_Label (V.Layout, "Machine (read-only)", B.Body_Text);
                     B.End_Box (V.Layout);
                     B.Begin_Form_Row (V.Layout, "Entries", Label_Style => B.Muted_Text);
                        B.Add_Wrapping_Label
                          (V.Layout,
                           Format_Natural (Total_Keys) & " settings across "
                           & Format_Natural (T.Child_Count (V.Model, 1)) & " namespaces",
                           B.Body_Text);
                     B.End_Box (V.Layout);
                  elsif Is_Setting then
                     B.Begin_Form_Row (V.Layout, "Key", Label_Style => B.Muted_Text);
                        B.Add_Wrapping_Label (V.Layout, T.Key (V.Model, V.Selected), B.Code_Text);
                     B.End_Box (V.Layout);
                     B.Begin_Form_Row (V.Layout, "Size", Label_Style => B.Muted_Text);
                        B.Add_Wrapping_Label
                          (V.Layout,
                           (if V.Value_Status = P.Secret then "Withheld"
                            elsif V.Value_Status /= P.OK then "Unavailable"
                            elsif V.Value.Length = 0 then "0 bytes (empty)"
                            else Format_Natural (V.Value.Length) & " bytes"),
                           (if V.Value_Status /= P.OK then B.Muted_Text else B.Body_Text));
                     B.End_Box (V.Layout);
                  else
                     B.Begin_Form_Row (V.Layout, "Namespace", Label_Style => B.Muted_Text);
                        B.Add_Wrapping_Label (V.Layout, T.Key (V.Model, V.Selected), B.Code_Text);
                     B.End_Box (V.Layout);
                     B.Begin_Form_Row (V.Layout, "Entries", Label_Style => B.Muted_Text);
                        B.Add_Wrapping_Label
                          (V.Layout,
                           Format_Natural (T.Leaf_Count (V.Model, V.Selected)) & " settings ("
                           & Format_Natural (T.Child_Count (V.Model, V.Selected)) & " direct)",
                           B.Body_Text);
                     B.End_Box (V.Layout);
                  end if;
               B.End_Box (V.Layout);

               B.Add_Block
                 (V.Layout, Value_Area_ID,
                  B.Expand_Hint (Minimum => 160),
                  B.Expand_Hint (Minimum => 80),
                  Scrolls => True);
            B.End_Box (V.Layout);
         B.End_Box (V.Layout);

         --  3. Quiet Status Bar.
         B.Add_Status_Bar (V.Layout, Status_ID);
      B.End_Box (V.Layout);

      B.Arrange (V.Layout, Full);

      declare
         Extras : constant BR.Render_Extras :=
           (Icons            => Lookup_Icon'Access,
            Badges           => null,
            Tips             => V.Tips'Unchecked_Access,
            Dialog           => V.Help_Dialog'Unchecked_Access,
            Help_Art         => V.Help_Art'Unchecked_Access,
            Full_Bounds      => Full,
            Activate_Help_ID => V.Activate_Help_ID);
         Idle_St : CuBit.UI.State.UI_State;
      begin
         Current_View := V'Unchecked_Access;
         if MD.Is_Open (V.Help_Dialog) then
            BR.Draw (C, Idle_St, Map, V.Layout, Colors, Full, Retained_Input => True, Extras => Extras);
         else
            BR.Draw (C, UI_St, Map, V.Layout, Colors, Full, Retained_Input => True, Extras => Extras);
         end if;
         Current_View := null;
         V.Activate_Help_ID := CuBit.UI.Controls.NO_CONTROL;
      end;

      --  Live Filter text edit field in toolbar.
      declare
         FR : constant Rect := B.Bounds (V.Layout, Filter_ID);
      begin
         if not Is_Empty (FR) then
            CuBit.UI.Controls.Add (Map, Filter_ID, FR, Full, Pointer_Text);
            CuBit.UI.Draw_Text_Edit_Field
              (C, FR, Colors, Filter_Txt,
               Filter_Edits.Cursor (V.Filter_Edit) - 1,
               Filter_Edits.Selection_First (V.Filter_Edit) - 1,
               Filter_Edits.Selection_Last (V.Filter_Edit) - 1,
               focused     => V.Filter_Focused,
               hot         => False,
               placeholder => "Filter keys... (Ctrl+F)");
         end if;
      end;

      V.Tree_Bounds := B.Bounds (V.Layout, Tree_Area_ID);
      V.Value_Bounds := B.Bounds (V.Layout, Value_Area_ID);
      Draw_Tree_Pane (V, C, UI_St, Map, Colors);
      Draw_Value_Pane (V, C, UI_St, Map, Colors);

      --  Quiet status bar with raised shortcut keycaps.
      declare
         Hints : SL.Line;
         Lead  : constant String :=
           (if V.Notice_Len > 0 then V.Notice (1 .. V.Notice_Len)
            elsif V.Load_Status /= P.OK then Explain (V.Load_Status)
            else "");
         Right : constant String :=
           (if Stale then "Stale · " else "")
           & Format_Natural (Total_Keys)
           & (if Total_Keys = 1 then " key" else " keys");
      begin
         SL.Clear (Hints);
         SL.Add_Hint (Hints, K."+" (K.Ctrl, K.C), "Copy value");
         SL.Add_Hint (Hints, K."+" (K."+" (K.Ctrl, K.Shift), K.C), "Copy key");
         SL.Add_Hint (Hints, K."+" (K.Ctrl, K.F), "Filter");
         SL.Add_Hint (Hints, K."+" (K.F5), "Refresh");
         SL.Draw (C, B.Bounds (V.Layout, Status_ID), Colors, Lead, Hints, Right);
      end;

      if MD.Is_Open (V.Help_Dialog) then
         MD.Draw (C, V.Help_Dialog, Full, Colors, UI_St.pointer.x, UI_St.pointer.y);
      else
         TT.Draw (C, V.Tip, V.Tips, Full, Colors);
      end if;
   end Render;

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64 is
     (TT.Next_Deadline (V.Tip));

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out Rect)
   is
   begin
      TT.Tick (V.Tip, V.Tips, Now_Ms, Damage);
   end Tick_Tooltip;

   procedure Dismiss_Tooltip (V : in out View_State; Damage : out Rect) is
   begin
      TT.Dismiss (V.Tip, Damage);
   end Dismiss_Tooltip;

end Config_Inspector_View;
