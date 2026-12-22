------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant view for power.app.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.CVIF.Codec;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Status_Lines;
with CuBit.UI.Symbols;
with CuBit.UI_Metrics;
with Power_App_Model;

package body Power_App_View is
   package Model renames Power_App_Model;
   package B     renames CuBit.UI.Boxes;
   package BR    renames CuBit.UI.Boxes.Render;
   package SL    renames CuBit.UI.Status_Lines;
   package M     renames CuBit.UI_Metrics;
   package I     renames CuBit.UI.Icons;
   package TT    renames CuBit.UI.Tooltips;
   package MD    renames CuBit.UI.Message_Dialogs;
   package Codec renames CuBit.CVIF.Codec;
   package K     renames CuBit.Keys;
   use type PS.Source_Kind, PS.Flag, PS.Freshness,
            PS.Runtime_Kind, PS.Transfer_Reason,
            CP.Megahertz, PT.Node_Kind, Codec.Decode_Status, K.Key;

   Slot_Toolbar_Base : constant Natural := 1;
   Slot_Detail_Base  : constant Natural := 10;

   function Toolbar_Slot (Kind : Toolbar_Icon_Kind) return Natural is
     (Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Kind));

   function Detail_Slot (Kind : Detail_Icon_Kind) return Natural is
     (Slot_Detail_Base + Detail_Icon_Kind'Pos (Kind));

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
      elsif Slot >= Slot_Detail_Base
        and then Slot < Slot_Detail_Base + Detail_Icon_Kind'Pos (Detail_Icon_Kind'Last) + 1
      then
         declare
            K_Idx : constant Detail_Icon_Kind := Detail_Icon_Kind'Val (Slot - Slot_Detail_Base);
         begin
            return Current_View.Detail_Icons (K_Idx)'Unchecked_Access;
         end;
      end if;
      return null;
   end Lookup_Icon;

   function Lookup_Topo_Icon (Kind : PT.Node_Kind) return PT.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      return Current_View.Topo_Icons (Kind)'Unchecked_Access;
   end Lookup_Topo_Icon;

   procedure Initialize (V : in out View_State) is
      Pack   : Codec.Pack_View;
      Status : Codec.Decode_Status;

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

      procedure Load_Det (Slot : Detail_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name
              (V.Detail_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Detail_Icons (Slot));
            end if;
         end if;
      end Load_Det;

      procedure Load_Topo (Kind : PT.Node_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name
              (V.Topo_Icons (Kind), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Topo_Icons (Kind));
            end if;
         end if;
      end Load_Topo;
   begin
      if V.Initialized then
         return;
      end if;
      V.Initialized := True;
      TT.Clear (V.Tips);
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      Load_TB   (Icon_Refresh, "sync");
      Load_TB   (Icon_Copy,    "clipboard");
      Load_Det  (Icon_Machine, "system");
      Load_Det  (Icon_Battery, "battery");
      Load_Det  (Icon_Plug,    "plug");
      Load_Det  (Icon_UPS,     "ups");
      Load_Topo (PT.Utility_Mains,    "utility-grid");
      Load_Topo (PT.Generator,        "generator");
      Load_Topo (PT.Transfer_Switch,  "ats");
      Load_Topo (PT.UPS,              "ups");
      Load_Topo (PT.PDU,              "rack-pdu");
      Load_Topo (PT.AC_Adapter,       "plug");
      Load_Topo (PT.PSU,              "plug");
      Load_Topo (PT.Internal_Battery, "battery");
      Load_Topo (PT.External_Battery, "battery");
      Load_Topo (PT.Host,             "system");
   end Initialize;

   procedure Rebuild_Graph (V : in out View_State) is
   begin
      Model.Build_Graph
        (V.Summary, V.Sources, V.Source_Count, V.Perf_Info, V.Perf_Available, V.Graph);
      if V.Graph.Node_Total = 0 then
         V.Selected_Node := 0;
      elsif V.Selected_Node = 0 or else V.Selected_Node > V.Graph.Node_Total then
         V.Selected_Node := V.Graph.Node_Total;
      end if;
   end Rebuild_Graph;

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

   function Details_Clipboard_Text (V : View_State) return String is
     (Clipboard_Text.Image (V.Details_Text));

   function Step_Value
     (Current : Natural;
      Steps   : Natural_List;
      Forward : Boolean) return Natural
   is
   begin
      if Forward then
         for S of Steps loop
            if S > Current then
               return S;
            end if;
         end loop;
         return Steps (Steps'Last);
      else
         for Idx in reverse Steps'Range loop
            if Steps (Idx) < Current then
               return Steps (Idx);
            end if;
         end loop;
         return Steps (Steps'First);
      end if;
   end Step_Value;

   function Parse_Charge_Step
     (Text    : String;
      Default : Natural;
      Steps   : Natural_List) return Natural
   is
      Acc  : Natural := 0;
      Best : Natural := Default;
      Dist : Natural := Natural'Last;
   begin
      if Text'Length = 0 or else Text'Length > 3 then
         return Default;
      end if;
      for Ch of Text loop
         if Ch not in '0' .. '9' then
            return Default;
         end if;
         Acc := Acc * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
      end loop;
      if Acc > 100 then
         return Default;
      end if;
      for S of Steps loop
         declare
            D : constant Natural := (if Acc >= S then Acc - S else S - Acc);
         begin
            if D < Dist then
               Dist := D;
               Best := S;
            end if;
         end;
      end loop;
      return Best;
   end Parse_Charge_Step;

   procedure Build_Details_Section (V : in out View_State) is
      T : B.Tree renames V.Layout;

      procedure Form_Pair (Key, Value : String; Muted : Boolean := False) is
      begin
         if V.Details_Text.Length > 0 then
            Clipboard_Text.Append (V.Details_Text, [1 => ASCII.LF]);
         end if;
         Clipboard_Text.Append (V.Details_Text, Key & ": " & Value);
         B.Begin_Form_Row (T, Key, Label_Style => B.Muted_Text);
            B.Add_Wrapping_Label (T, Value, (if Muted then B.Muted_Text else B.Body_Text));
         B.End_Box (T);
      end Form_Pair;

      procedure Header_Row
        (Icon        : Detail_Icon_Kind;
         Title       : String;
         Status_Text : String;
         Is_Alert    : Boolean := False)
      is
      begin
         B.Begin_Row (T, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
            B.Add_Icon (T, Detail_Slot (Icon), Edge => 32);
            B.Begin_Column (T, Spacing => M.Space_XS, Width_Growth => B.Fill);
               B.Add_Wrapping_Label (T, Title, B.Heading_Text);
               if Is_Alert and then Status_Text'Length > 0 then
                  B.Add_Badge (T, Status_Text, B.Badge_Danger);
               elsif Status_Text'Length > 0 then
                  B.Add_Label (T, Status_Text, B.Muted_Text);
               end if;
            B.End_Box (T);
            BR.Add_Icon_Button
              (T, "Copy", CONTROL_COPY_DETAILS,
               Icon_Slot => Toolbar_Slot (Icon_Copy),
               Icon_Size => 16);
         B.End_Box (T);
      end Header_Row;
   begin
      Clipboard_Text.Clear (V.Details_Text);
      B.Begin_Section (T, "Details", Padding => M.Space_M, Height_Growth => B.Fill);
         if V.Selected_Node = 0 or else V.Selected_Node > V.Graph.Node_Total then
            B.Add_Label (T, "Select a power node to inspect telemetry.", B.Muted_Text);
         else
            declare
               Node : constant PT.Topology_Node := V.Graph.Nodes (V.Selected_Node);
            begin
               if Node.Kind = PT.Host or else Node.Source_Index = 0
                 or else Node.Source_Index > V.Source_Count
               then
                  Header_Row
                    (Icon_Machine, "This Machine",
                     (if V.Summary.Low = PS.Set then "Low Battery"
                      else Model.Supply_Name (V.Summary.Runs_On)),
                     Is_Alert => V.Summary.Low = PS.Set);
                  B.Add_Separator (T);
                  B.Begin_Scroll
                    (T, CONTROL_DETAIL_SCROLL,
                     Scroll_Y   => V.Detail_Scroll,
                     Min_Height => 64,
                     Padding    => M.Space_XS,
                     Spacing    => M.Space_S);
                     B.Begin_Form (T);
                        Form_Pair ("Sources", Model.Format_Natural (Natural (V.Source_Count)));
                        if V.Perf_Available then
                           Form_Pair
                             ("Clock speed",
                              (if V.Perf_Info.Effective_MHz > 0
                               then Model.Format_Natural (Natural (V.Perf_Info.Effective_MHz)) & " MHz"
                               else "--"));
                           if V.Perf_Info.Min_MHz > 0 and then V.Perf_Info.Max_MHz > 0 then
                              Form_Pair
                                ("Clock range",
                                 Model.Format_Natural (Natural (V.Perf_Info.Min_MHz)) & "-" &
                                 Model.Format_Natural (Natural (V.Perf_Info.Max_MHz)) & " MHz (base " &
                                 Model.Format_Natural (Natural (V.Perf_Info.Base_MHz)) & ")");
                           end if;
                           Form_Pair
                             ("Intel HWP",
                              (if V.Perf_Info.HWP_Active then "Active"
                               elsif V.Perf_Info.HWP_Supported then "Supported"
                               else "Unavailable"),
                              Muted => not V.Perf_Info.HWP_Active);
                           Form_Pair
                             ("Turbo boost",
                              (if not V.Perf_Info.Turbo_Supported then "Not supported"
                               elsif V.Perf_Info.Turbo_Enabled then "Enabled"
                               else "Disabled"));
                           Form_Pair ("Online CPUs",
                                      Model.Format_Natural (Natural (V.Perf_Info.Online_CPUs)));
                        else
                           Form_Pair ("CPU telemetry", "Unavailable", Muted => True);
                        end if;
                     B.End_Box (T);
                  B.End_Box (T);
               else
                  declare
                     S : constant PS.Source := V.Sources (Node.Source_Index);
                     Icon : constant Detail_Icon_Kind :=
                       (case S.Kind is
                          when PS.AC_Adapter => Icon_Plug,
                          when PS.UPS        => Icon_UPS,
                          when PS.Internal_Battery | PS.External_Battery => Icon_Battery);
                     Is_Alert : constant Boolean :=
                       S.Condition.Low = PS.Set
                       or else S.Condition.Overload = PS.Set
                       or else S.Condition.Replace = PS.Set;
                     Title : constant String :=
                       (if PS.Image (S.Name)'Length > 0 then PS.Image (S.Name)
                        else Model.Source_Kind_Name (S.Kind));
                  begin
                     Header_Row (Icon, Title, Model.Source_State_Name (S.State), Is_Alert => Is_Alert);
                     B.Add_Separator (T);
                     B.Begin_Scroll
                       (T, CONTROL_DETAIL_SCROLL,
                        Scroll_Y   => V.Detail_Scroll,
                        Min_Height => 64,
                        Padding    => M.Space_XS,
                        Spacing    => M.Space_S);
                        B.Begin_Form (T);
                           Form_Pair ("Type", Model.Source_Kind_Name (S.Kind));
                           if S.Charge.Known then
                              Form_Pair ("Charge", Model.Format_Percent (S.Charge));
                           end if;
                           if S.Left.Kind /= PS.Unknown then
                              Form_Pair ("Time remaining", Model.Format_Runtime (S.Left));
                           end if;
                           if S.Rate.Known then
                              Form_Pair ("Power rate", Model.Format_Watts (S.Rate));
                           end if;
                           if S.Voltage.Known then
                              Form_Pair ("Voltage", Model.Format_Volts (S.Voltage));
                           end if;
                           if S.Energy_Now.Known or else S.Energy_Full.Known then
                              Form_Pair
                                ("Energy",
                                 Model.Format_Watt_Hours (S.Energy_Now) & " / " &
                                 Model.Format_Watt_Hours (S.Energy_Full));
                           end if;
                           if S.Energy_Full.Known and then S.Energy_Design.Known then
                              Form_Pair ("Battery health",
                                         Model.Format_Health (S.Energy_Full, S.Energy_Design));
                           end if;
                           if S.Load.Known then
                              Form_Pair ("Output load", Model.Format_Percent (S.Load));
                           end if;
                           if S.Input_Voltage.Known or else S.Output_Voltage.Known then
                              Form_Pair
                                ("Line voltage",
                                 Model.Format_Volts (S.Input_Voltage) & " -> " &
                                 Model.Format_Volts (S.Output_Voltage));
                           end if;
                           if S.Transfer /= PS.Unknown then
                              Form_Pair ("Last transfer", Model.Transfer_Name (S.Transfer));
                           end if;
                           Form_Pair ("Conditions", Model.Format_Conditions (S.Condition));
                           Form_Pair ("Freshness", Model.Freshness_Name (S.Fresh),
                                      Muted => S.Fresh /= PS.Fresh);
                        B.End_Box (T);
                     B.End_Box (T);
                  end;
               end if;
            end;
         end if;
      B.End_Box (T);
   end Build_Details_Section;

   procedure Render
     (V      : aliased in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      pragma Unreferenced (Damage);
      Topo_In      : CuBit.UI.Rect;
      Ignored_Sync : Boolean;
   begin
      if not V.Initialized then
         Initialize (V);
      end if;
      Ignored_Sync := BR.Pull_Value (Map, CONTROL_SPLIT, V.Split_Pos);
      Ignored_Sync := BR.Pull_Value (Map, CONTROL_DETAIL_SCROLL, V.Detail_Scroll);
      CuBit.UI.Controls.Clear (Map);
      TT.Clear (V.Tips);
      CuBit.UI.Fill_Rect (C, Full, Colors.face);

      B.Clear (V.Layout);
      B.Begin_App_Shell (V.Layout, Margin => M.Space_M, Spacing => M.Space_S);
         --  1. Top Toolbar: Refresh action, alert badge only when needed, and help.
         B.Begin_Toolbar (V.Layout);
            BR.Add_Icon_Button
              (V.Layout, "Refresh", CONTROL_REFRESH,
               Icon_Slot => Toolbar_Slot (Icon_Refresh),
               Icon_Size => 16,
               Shortcut  => K."+" (K.F5));
            if V.Summary.Low = PS.Set then
               B.Add_Badge (V.Layout, "Low Battery", B.Badge_Danger);
            elsif not V.Sources_Available then
               B.Add_Badge (V.Layout, "Sources Unavailable", B.Badge_Neutral);
            end if;
            B.Add_Glue (V.Layout);
            B.Add_Context_Help
              (V.Layout, CONTROL_HELP_POWER,
               Title => "Power Manager",
               Text  => "Live power telemetry and instant-apply policies." & ASCII.LF
                        & "Changes save automatically to config.svc and notify power.svc. "
                        & "Telemetry refreshes every second.");
         B.End_Box (V.Layout);

         --  2. Resizable Power Topology Graph + Scrollable Node Details.
         B.Begin_Split
           (V.Layout, CONTROL_SPLIT,
            Position     =>
              (if Full.w < 820
               then Natural'Min (V.Split_Pos, Natural'Max (230, Full.w * 45 / 100))
               else Natural'Min (V.Split_Pos, Natural'Max (260, Full.w * 58 / 100))),
            Min_First    => 220,
            Min_Second   => 240,
            Divider_Size => 7);
            B.Begin_Section (V.Layout, "Power Topology", Padding => M.Space_S, Height_Growth => B.Fill);
               B.Add_Block
                 (V.Layout, LAYOUT_TOPO_AREA,
                  B.Expand_Hint (Minimum => 160),
                  B.Expand_Hint (Minimum => 80));
            B.End_Box (V.Layout);
            Build_Details_Section (V);
         B.End_Box (V.Layout);

         --  3. Unified Instant-Apply Power Policy Precision Form.
         B.Begin_Section (V.Layout, "Power Policy", Padding => M.Space_M, Spacing => M.Space_S);
            B.Begin_Form (V.Layout);
               B.Begin_Form_Row (V.Layout, "CPU profile");
                  B.Begin_Flow_Row (V.Layout, Spacing => M.Space_M);
                     B.Add_Radio (V.Layout, "Efficiency", V.Profile_Choice = 0, CONTROL_PROF_EFF);
                     B.Add_Radio (V.Layout, "Balanced", V.Profile_Choice = 1, CONTROL_PROF_BAL);
                     B.Add_Radio (V.Layout, "Performance", V.Profile_Choice = 2, CONTROL_PROF_PERF);
                     B.Add_Context_Help
                       (V.Layout, CONTROL_HELP_PROFILE,
                        Title => "CPU Performance Profile",
                        Text  => "Controls Intel HWP / processor energy preference." & ASCII.LF
                                 & "Efficiency favors battery life and quiet thermals; "
                                 & "Balanced adapts automatically; Performance prioritizes speed.");
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);

               B.Begin_Form_Row (V.Layout, "Auto-Efficiency");
                  B.Begin_Flow_Row (V.Layout, Spacing => M.Space_S);
                     B.Add_Checkbox
                       (V.Layout, "Automatically switch to Efficiency",
                        V.Auto_Eff_On_Battery, CONTROL_CHK_AUTO_EFF);
                     B.Add_Context_Help
                       (V.Layout, CONTROL_HELP_AUTO_EFF,
                        Title => "Automatic Efficiency",
                        Text  => "Uses Efficiency when battery is low and while charging back up." & ASCII.LF
                                 & "On battery, your chosen CPU profile runs normally until charge "
                                 & "drops to the On-battery limit, then switches to Efficiency. "
                                 & "When plugged back in, Efficiency stays active until the battery "
                                 & "reaches the Charging limit so it recovers faster.");
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);

               B.Begin_Form_Row (V.Layout, "Thresholds",
                                 Label_Style => (if V.Auto_Eff_On_Battery then B.Body_Text else B.Muted_Text));
                  B.Begin_Flow_Row (V.Layout, Spacing => M.Space_S);
                     B.Add_Label (V.Layout, "On battery below", B.Muted_Text);
                     B.Add_Spinner
                       (V.Layout, Model.Format_Natural (V.Eff_Threshold_Choice) & "%",
                        CONTROL_EFF_SPIN,
                        Can_Down => V.Eff_Threshold_Choice > EFF_THRESHOLDS (EFF_THRESHOLDS'First),
                        Can_Up   => V.Eff_Threshold_Choice < EFF_THRESHOLDS (EFF_THRESHOLDS'Last),
                        Enabled  => V.Auto_Eff_On_Battery,
                        Width    => 94,
                        Accessible_Name => "Switch to Efficiency on battery below percent");
                     B.Add_Label (V.Layout, "Charging until", B.Muted_Text);
                     B.Add_Spinner
                       (V.Layout, Model.Format_Natural (V.Restore_Threshold_Choice) & "%",
                        CONTROL_REST_SPIN,
                        Can_Down => V.Restore_Threshold_Choice > REST_THRESHOLDS (REST_THRESHOLDS'First),
                        Can_Up   => V.Restore_Threshold_Choice < REST_THRESHOLDS (REST_THRESHOLDS'Last),
                        Enabled  => V.Auto_Eff_On_Battery,
                        Width    => 94,
                        Accessible_Name => "Stay in Efficiency while charging until percent");
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);

               B.Begin_Form_Row (V.Layout, "Low-power guard");
                  B.Begin_Flow_Row (V.Layout, Spacing => M.Space_S);
                     B.Add_Checkbox
                       (V.Layout, "Shut down gracefully at",
                        V.Protection_Enabled, CONTROL_CHK_SHUTDOWN);
                     B.Add_Spinner
                       (V.Layout, Model.Format_Natural (V.Low_Threshold_Choice) & "%",
                        CONTROL_LOW_SPIN,
                        Can_Down => V.Low_Threshold_Choice > LOW_THRESHOLDS (LOW_THRESHOLDS'First),
                        Can_Up   => V.Low_Threshold_Choice < LOW_THRESHOLDS (LOW_THRESHOLDS'Last),
                        Enabled  => V.Protection_Enabled,
                        Width    => 98,
                        Accessible_Name => "Critical low-battery shutdown threshold");
                     B.Add_Context_Help
                       (V.Layout, CONTROL_HELP_LOW_PWR,
                        Title => "Low-Power Protection",
                        Text  => "Initiates a clean shutdown before battery or UPS exhaustion." & ASCII.LF
                                 & "Protects open files and filesystem state when running unattended.");
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);
            B.End_Box (V.Layout);
         B.End_Box (V.Layout);

         --  4. Quiet Status Bar.
         B.Add_Status_Bar (V.Layout, LAYOUT_STATUS_BAR);
      B.End_Box (V.Layout);

      B.Arrange (V.Layout, Full);
      BR.Clamp_Scroll (V.Layout, CONTROL_DETAIL_SCROLL, V.Detail_Scroll);

      declare
         Extras : constant BR.Render_Extras :=
           (Icons            => Lookup_Icon'Access,
            Badges           => null,
            Tips             => V.Tips'Unchecked_Access,
            Dialog           => V.Help_Dialog'Unchecked_Access,
            Help_Art         => V.Help_Art'Unchecked_Access,
            Full_Bounds      => Full,
            Activate_Help_ID => V.Activate_Help_ID,
            others => <>);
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

      Topo_In := B.Bounds (V.Layout, LAYOUT_TOPO_AREA);
      V.Last_Topo_Bounds := Topo_In;
      Current_View := V'Unchecked_Access;
      PT.Draw
        (C, Topo_In, Colors, V.Graph,
         Selected => V.Selected_Node,
         Hovered  => V.Hovered_Node,
         Focused  => V.Topology_Focused,
         Rects    => V.Node_Rects,
         Icons    => Lookup_Topo_Icon'Access);
      Current_View := null;
      PT.Register_Controls (Map, CONTROL_NODE_FIRST, Topo_In, V.Graph, V.Node_Rects);

      declare
         Hints : SL.Line;
         Lead  : constant String := (if V.Notice_Len > 0 then V.Notice (1 .. V.Notice_Len) else "");
      begin
         SL.Clear (Hints);
         SL.Add_Hint (Hints, K."+" (K.Ctrl, K.C), "Copy details");
         SL.Add_Hint (Hints, K."+" (K.F5), "Refresh");
         SL.Add_Hint (Hints, K."+" (K.Ctrl, K.Q), "Close");
         SL.Draw (C, B.Bounds (V.Layout, LAYOUT_STATUS_BAR), Colors, Lead, Hints, "power.app");
      end;

      if MD.Is_Open (V.Help_Dialog) then
         MD.Draw (C, V.Help_Dialog, Full, Colors, UI_St.pointer.x, UI_St.pointer.y);
      else
         TT.Draw (C, V.Tip, V.Tips, Full, Colors);
      end if;
   end Render;

   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
   begin
      Handled := False;
      Action  := Action_None;

      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Key (V.Help_Dialog, (Pressed => Key, Modifiers => Mods), Ans);
            pragma Unreferenced (Ans);
            Handled := True;
            return;
         end;
      end if;

      if Mods (K.Ctrl) and then Key = K.Q then
         Handled := True;
         Action  := Action_Close;
         return;
      end if;

      case Key is
         when K.Escape =>
            Handled := True;
            Action  := Action_Close;
         when K.F5 =>
            Handled := True;
            Clear_Notice (V);
            Action  := Action_Refresh;
         when K.Digit_1 =>
            V.Profile_Choice := 0;
            Handled := True;
            Action  := Action_Apply_Profile;
         when K.Digit_2 =>
            V.Profile_Choice := 1;
            Handled := True;
            Action  := Action_Apply_Profile;
         when K.Digit_3 =>
            V.Profile_Choice := 2;
            Handled := True;
            Action  := Action_Apply_Profile;
         when K.Left =>
            V.Topology_Focused := True;
            V.Selected_Node := PT.Next_Node (V.Graph, V.Node_Rects, V.Selected_Node, CuBit.UI.Arrow_Left);
            V.Detail_Scroll := 0;
            Clear_Notice (V);
            Handled := True;
         when K.Right =>
            V.Topology_Focused := True;
            V.Selected_Node := PT.Next_Node (V.Graph, V.Node_Rects, V.Selected_Node, CuBit.UI.Arrow_Right);
            V.Detail_Scroll := 0;
            Clear_Notice (V);
            Handled := True;
         when K.Up =>
            V.Topology_Focused := True;
            V.Selected_Node := PT.Next_Node (V.Graph, V.Node_Rects, V.Selected_Node, CuBit.UI.Arrow_Up);
            V.Detail_Scroll := 0;
            Clear_Notice (V);
            Handled := True;
         when K.Down =>
            V.Topology_Focused := True;
            V.Selected_Node := PT.Next_Node (V.Graph, V.Node_Rects, V.Selected_Node, CuBit.UI.Arrow_Down);
            V.Detail_Scroll := 0;
            Clear_Notice (V);
            Handled := True;
         when others =>
            null;
      end case;
   end Handle_Key;

   procedure Handle_Pointer_Move
     (V        : in out View_State;
      Map      : CuBit.UI.Controls.Control_Map;
      X, Y     : Natural;
      Now_Ms   : Unsigned_64;
      Hover_Ch : out Boolean;
      Tip_Dmg  : out CuBit.UI.Rect)
   is
      New_Hover : constant Natural := PT.Hit_Node (V.Graph, V.Node_Rects, X, Y);
   begin
      Hover_Ch := New_Hover /= V.Hovered_Node;
      if Hover_Ch then
         V.Hovered_Node := New_Hover;
      end if;
      TT.Pointer_At (V.Tip, V.Tips, Map, X, Y, Now_Ms, Tip_Dmg);
   end Handle_Pointer_Move;

   procedure Handle_Pointer_Down
     (V       : in out View_State;
      X, Y    : Natural;
      Changed : out Boolean)
   is
      In_Topo : constant Boolean := CuBit.UI.Point_In_Rect (X, Y, V.Last_Topo_Bounds);
   begin
      Changed := False;
      if MD.Is_Open (V.Help_Dialog) then
         return;
      end if;
      if In_Topo /= V.Topology_Focused then
         V.Topology_Focused := In_Topo;
         Changed := True;
      end if;
   end Handle_Pointer_Down;

   procedure Handle_Pointer_Up
     (V       : in out View_State;
      Map     : in out CuBit.UI.Controls.Control_Map;
      X, Y    : Natural;
      Changed : out Boolean;
      Action  : out Host_Action)
   is
      Hit : constant CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.Hit (Map, X, Y);
   begin
      Changed := False;
      Action  := Action_None;

      if MD.Is_Open (V.Help_Dialog) then
         Changed := True;
         return;
      end if;

      if Hit = CuBit.UI.Controls.NO_CONTROL or else not CuBit.UI.Controls.Take_Activated (Map, Hit) then
         return;
      end if;

      if Hit = CONTROL_REFRESH then
         Clear_Notice (V);
         Action  := Action_Refresh;
         Changed := True;
      elsif Hit = CONTROL_COPY_DETAILS then
         Action  := Action_Copy_Details;
         Changed := True;
      elsif Hit in CONTROL_HELP_POWER .. CONTROL_HELP_LOW_PWR then
         V.Activate_Help_ID := Hit;
         Changed := True;
      elsif Hit in CONTROL_PROF_EFF .. CONTROL_PROF_PERF then
         V.Profile_Choice := Natural (Hit - CONTROL_PROF_EFF);
         Action  := Action_Apply_Profile;
         Changed := True;
      elsif Hit = CONTROL_CHK_AUTO_EFF then
         V.Auto_Eff_On_Battery := not V.Auto_Eff_On_Battery;
         Action  := Action_Save_Policy;
         Changed := True;
      elsif Hit = CONTROL_CHK_SHUTDOWN then
         V.Protection_Enabled := not V.Protection_Enabled;
         Action  := Action_Save_Policy;
         Changed := True;
      elsif Hit = CONTROL_EFF_SPIN and then V.Auto_Eff_On_Battery then
         V.Eff_Threshold_Choice := Step_Value (V.Eff_Threshold_Choice, EFF_THRESHOLDS, False);
         Action  := Action_Save_Policy;
         Changed := True;
      elsif Hit = CONTROL_EFF_SPIN + 1 and then V.Auto_Eff_On_Battery then
         V.Eff_Threshold_Choice := Step_Value (V.Eff_Threshold_Choice, EFF_THRESHOLDS, True);
         Action  := Action_Save_Policy;
         Changed := True;
      elsif Hit = CONTROL_REST_SPIN and then V.Auto_Eff_On_Battery then
         V.Restore_Threshold_Choice := Step_Value (V.Restore_Threshold_Choice, REST_THRESHOLDS, False);
         Action  := Action_Save_Policy;
         Changed := True;
      elsif Hit = CONTROL_REST_SPIN + 1 and then V.Auto_Eff_On_Battery then
         V.Restore_Threshold_Choice := Step_Value (V.Restore_Threshold_Choice, REST_THRESHOLDS, True);
         Action  := Action_Save_Policy;
         Changed := True;
      elsif Hit = CONTROL_LOW_SPIN and then V.Protection_Enabled then
         V.Low_Threshold_Choice := Step_Value (V.Low_Threshold_Choice, LOW_THRESHOLDS, False);
         Action  := Action_Save_Policy;
         Changed := True;
      elsif Hit = CONTROL_LOW_SPIN + 1 and then V.Protection_Enabled then
         V.Low_Threshold_Choice := Step_Value (V.Low_Threshold_Choice, LOW_THRESHOLDS, True);
         Action  := Action_Save_Policy;
         Changed := True;
      elsif Hit >= CONTROL_NODE_FIRST
        and then Hit < CONTROL_NODE_FIRST + CuBit.UI.Controls.Control_ID (PT.Maximum_Nodes)
      then
         declare
            Idx : constant Natural := Natural (Hit - CONTROL_NODE_FIRST) + 1;
         begin
            if Idx <= V.Graph.Node_Total then
               V.Selected_Node := Idx;
               V.Detail_Scroll := 0;
               V.Topology_Focused := True;
               Clear_Notice (V);
               Changed := True;
            end if;
         end;
      end if;
   end Handle_Pointer_Up;

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64 is
     (TT.Next_Deadline (V.Tip));

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect)
   is
   begin
      TT.Tick (V.Tip, V.Tips, Now_Ms, Damage);
   end Tick_Tooltip;

   procedure Dismiss_Tooltip (V : in out View_State; Damage : out CuBit.UI.Rect) is
   begin
      TT.Dismiss (V.Tip, Damage);
   end Dismiss_Tooltip;
end Power_App_View;
