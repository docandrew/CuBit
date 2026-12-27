------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Standalone System Settings application (settings.app).
--  Manages Appearance, Display Scale, Input, Region & Time (with strictly
--  scoped async Geo-IP over tls.svc get.geojs.io:443), Power, and System
--  Snapshots / Builder Key, persisting typed settings to config.svc so
--  desktop.svc, clock.svc, weather.app, and calendar.app sync live without
--  giving the compositor any outbound network or TLS capability.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Bluetooth_Protocol;
with CuBit.Bluetooth.Client;
with CuBit.Bluetooth_Types;
with CuBit.Clocks;
with CuBit.Console_Route;
with CuBit.Guest_Clipboard_Protocol;
with CuBit.Handles;
with CuBit.Handles.Startup;
with CuBit.Interface_Activation;
with CuBit.Kernel_ABI;
with CuBit.Keys;
with CuBit.Locale;
with CuBit.Location;
with CuBit.Logging;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Metrics;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.Settings;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with Desktop_Config_Notify;
with Desktop_Display_Scale_Settings;
with CuBit.Desktop_Protocol;
with CuBit.Display_Layouts;
with CuBit.Display_Scenes;
with CuBit.Output_Discovery;
with CuBit.Output_Modes;
with CuBit.Screen_Power;
with Key_Repeat;
with Settings_Model;
with Settings_View;
with Settings_Worker;
with Startup;
with Time_Zones;

procedure Main is
   use ASCII;
   package M  renames Settings_Model;
   package V  renames Settings_View;
   package SW renames Settings_Worker;
   package H   renames CuBit.Handles;
   package IA  renames CuBit.Interface_Activation;
   package ABI renames CuBit.Kernel_ABI;
   use all type CuBit.Settings.Outcome, CuBit.Settings.Change_Outcome;
   use type V.Host_Action, SW.Job_Kind, CuBit.UI.App.Open_Result, M.Page_Kind, M.Scale_Preset;

   Query_Catalog_Entry      : constant Unsigned_64 := 3;
   Query_Activation_Metrics : constant Unsigned_64 := 4;

   INITIAL_WIDTH  : constant Positive := 920;
   INITIAL_HEIGHT : constant Positive := 640;
   MIN_WIDTH      : constant Positive := 720;
   MIN_HEIGHT     : constant Positive := 500;

   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named
       ("settings-app.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   Win            : CuBit.UI.App.Window;
   UI_St          : CuBit.UI.State.UI_State;
   Controls       : CuBit.UI.Controls.Control_Map;
   View           : aliased V.View_State;
   Pending_Action : V.Host_Action := V.Action_None;
   Procmgr_EP     : H.Endpoint := H.No_Endpoint;
   BT_Session     : CuBit.Bluetooth.Client.Session;
   BT_Next_Poll   : Unsigned_64 := 0;
   If_Loan_Buf    : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   If_Loan_Ready  : Boolean := False;

   function Current_Scene_Timestamp return CuBit.Display_Scenes.Scene_Timestamp is
      Snap : CuBit.Clocks.Snapshot;
      OK   : Boolean := False;
   begin
      if Startup.Clock.Present and then H.Valid (Startup.Clock.Value) then
         CuBit.Clocks.Read (Startup.Clock.Value, 100, Snap, OK);
         if OK and then CuBit.Clocks.Is_Valid_Wall_Time (Snap.Quality) then
            return
              (Valid  => True,
               Year   => Snap.Year,
               Month  => Snap.Month,
               Day    => Snap.Day,
               Hour   => Snap.Hour,
               Minute => Snap.Minute);
         end if;
      end if;
      return CuBit.Display_Scenes.No_Timestamp;
   end Current_Scene_Timestamp;

   function Unwrap (Opt : H.Startup.Optional_Endpoint) return H.Endpoint is
     (if Opt.Present then Opt.Value else H.No_Endpoint);

   function Img (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Img;

   --  Wake desktop.svc's async config sync immediately after persisting a
   --  desktop/display/power setting so changes apply in milliseconds rather
   --  than waiting for desktop.svc's 10-second status poll.
   procedure Notify_Desktop_Config_Changed is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      if not H.Valid (Startup.Desktop) then
         return;
      end if;
      Msg.tag :=
        (label    => Desktop_Config_Notify.Notify_Config_Changed_Label,
         length   => 0,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Tag := capCall (Startup.Desktop, Msg, Deadline_After (200));
      pragma Unreferenced (Tag);
   end Notify_Desktop_Config_Changed;

   procedure Refresh_Live_Display_Layout is
      package DCN renames Desktop_Config_Notify;
      package DL  renames CuBit.Display_Layouts;
      package DS  renames CuBit.Display_Scenes;
      Msg     : Message := NULL_MESSAGE;
      Tag     : MessageTag;
      W       : DCN.Wire_Words;
      Summary : DCN.Display_Summary;
      Valid   : Boolean := False;
      Layout  : DL.Layout;
      Keys    : DS.Monitor_Key_Array := [others => DS.Unknown_Monitor];
      Key_Cnt : DS.Scene_Output_Count := 0;
   begin
      if not H.Valid (Startup.Desktop) then
         return;
      end if;

      Msg.tag :=
        (label    => DCN.Get_Display_Layout_Label,
         length   => 1,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words (0) := DCN.Query_Summary_Selector;
      Tag := capCall (Startup.Desktop, Msg, Deadline_After (200));
      if Ending_Of (Tag) /= Call_Answered
        or else Tag.label /= DCN.Get_Display_Layout_Label
        or else Tag.length /= 4
      then
         return;
      end if;
      for K in 0 .. 3 loop
         W (K) := Msg.words (K);
      end loop;
      DCN.Decode_Summary (W, Summary, Valid);
      if not Valid or else Summary.Active_Count = 0 then
         return;
      end if;

      for I in 1 .. Summary.Active_Count loop
         Msg := NULL_MESSAGE;
         Msg.tag :=
           (label    => DCN.Get_Display_Layout_Label,
            length   => 1,
            protocol => 0,
            ipc      => <>,
            reserved => 0);
         Msg.words (0) := Unsigned_64 (I);
         Tag := capCall (Startup.Desktop, Msg, Deadline_After (200));
         if Ending_Of (Tag) /= Call_Answered
           or else Tag.label /= DCN.Get_Display_Layout_Label
           or else Tag.length /= 4
         then
            return;
         end if;
         for K in 0 .. 3 loop
            W (K) := Msg.words (K);
         end loop;
         declare
            Item : DCN.Output_Geometry_Snapshot;
            OK   : Boolean := False;
         begin
            DCN.Decode_Output_Geometry (W, Item, OK);
            if not OK then
               return;
            end if;
            Layout.Count := Layout.Count + 1;
            Layout.Items (Layout.Count) :=
              (Display => Item.Display, Geometry => Item.Geometry);
         end;
      end loop;

      for I in 1 .. Summary.Connected_Count loop
         Msg := NULL_MESSAGE;
         Msg.tag :=
           (label    => DCN.Get_Display_Layout_Label,
            length   => 1,
            protocol => 0,
            ipc      => <>,
            reserved => 0);
         Msg.words (0) := DCN.Query_Key_Base + Unsigned_64 (I);
         Tag := capCall (Startup.Desktop, Msg, Deadline_After (200));
         if Ending_Of (Tag) = Call_Answered
           and then Tag.label = DCN.Get_Display_Layout_Label
           and then Tag.length = 4
         then
            for K in 0 .. 3 loop
               W (K) := Msg.words (K);
            end loop;
            declare
               MK : DS.Monitor_Key;
               OK : Boolean := False;
            begin
               DCN.Decode_Monitor_Key (W, MK, OK);
               if OK then
                  Key_Cnt := Key_Cnt + 1;
                  Keys (Key_Cnt) := MK;
               end if;
            end;
         end if;
      end loop;

      M.Set_Live_Display_Layout
        (M               => View.Model,
         Layout          => Layout,
         Primary         => Summary.Primary_Display,
         Mirror_Active   => Summary.Mirror_Active,
         Has_Secondary   => Summary.Has_Secondary,
         Monitor_Keys    => Keys,
         Connected_Count => Key_Cnt);
   end Refresh_Live_Display_Layout;

   Mode_Poll_Next_Ms : Unsigned_64 := 0;

   procedure Refresh_Output_Modes (Reset_Selection : Boolean := True) is
      package DCN renames Desktop_Config_Notify;
      package DP  renames CuBit.Desktop_Protocol;
      package OD  renames CuBit.Output_Discovery;
      package OM  renames CuBit.Output_Modes;
      use type OM.Mode_Count;
      Msg     : Message := NULL_MESSAGE;
      Tag     : MessageTag;
      W       : DCN.Wire_Words;
      Summary : DCN.Output_Modes_Summary;
      Valid   : Boolean := False;
   begin
      if not H.Valid (Startup.Desktop) then
         return;
      end if;
      Msg.tag := (label => DCN.Get_Output_Modes_Label, length => 2,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := DCN.Output_Slot'Enum_Rep (View.Model.Mode_Target);
      Msg.words (1) := DCN.Query_Modes_Summary;
      Tag := capCall (Startup.Desktop, Msg, Deadline_After (300));
      if Ending_Of (Tag) /= Call_Answered
        or else Tag.label /= DCN.Get_Output_Modes_Label
        or else Tag.length /= 4
      then
         return;
      end if;
      for K in 0 .. 3 loop
         W (K) := Msg.words (K);
      end loop;
      DCN.Decode_Modes_Summary (W, Summary, Valid);
      if not Valid then
         return;
      end if;

      M.Clear_Output_Modes (View.Model);
      for I in 1 .. Natural'Min (Natural (Summary.Mode_Count), M.Max_Output_Modes) loop
         Msg := NULL_MESSAGE;
         Msg.tag := (label => DCN.Get_Output_Modes_Label, length => 2,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words (0) := DCN.Output_Slot'Enum_Rep (View.Model.Mode_Target);
         Msg.words (1) := Unsigned_64 (I);
         Tag := capCall (Startup.Desktop, Msg, Deadline_After (300));
         exit when Ending_Of (Tag) /= Call_Answered
           or else Tag.label /= DCN.Get_Output_Modes_Label
           or else Tag.length /= 4;
         declare
            Wire : constant DP.Wire_Message :=
              (Label    => OM.Code (OD.Display_Broker, OM.List_Mode),
               Length   => 4,
               Flags    => 0,
               Reserved => 0,
               Words    => [Msg.words (0), Msg.words (1), Msg.words (2), Msg.words (3)]);
            Dec  : constant OM.Listing_Decoding :=
              OM.Decode_Listing (OD.Display_Broker, Wire);
         begin
            exit when not Dec.Valid;
            M.Add_Output_Mode (View.Model, Dec.Value.Item);
         end;
      end loop;
      M.Set_Output_Modes_Header (View.Model, Summary, Reset_Selection => Reset_Selection);
   end Refresh_Output_Modes;

   procedure Poll_Mode_Trial_Status (Changed : out Boolean) is
      package DCN renames Desktop_Config_Notify;
      use type DCN.Mode_Trial_Status;
      Msg     : Message := NULL_MESSAGE;
      Tag     : MessageTag;
      W       : DCN.Wire_Words;
      Summary : DCN.Output_Modes_Summary;
      Valid   : Boolean := False;
      Prev_St : constant DCN.Mode_Trial_Status := View.Model.Mode_Trial_Status;
      Prev_S  : constant DCN.Trial_Countdown := View.Model.Mode_Trial_Seconds;
   begin
      Changed := False;
      if not H.Valid (Startup.Desktop) then
         return;
      end if;
      Msg.tag := (label => DCN.Get_Output_Modes_Label, length => 2,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := DCN.Output_Slot'Enum_Rep (View.Model.Mode_Target);
      Msg.words (1) := DCN.Query_Modes_Summary;
      Tag := capCall (Startup.Desktop, Msg, Deadline_After (300));
      if Ending_Of (Tag) /= Call_Answered
        or else Tag.label /= DCN.Get_Output_Modes_Label
        or else Tag.length /= 4
      then
         return;
      end if;
      for K in 0 .. 3 loop
         W (K) := Msg.words (K);
      end loop;
      DCN.Decode_Modes_Summary (W, Summary, Valid);
      if not Valid then
         return;
      end if;
      if Summary.Trial_Status /= Prev_St or else Summary.Trial_Seconds /= Prev_S then
         Changed := True;
         if Summary.Trial_Status /= Prev_St
           and then Summary.Trial_Status not in DCN.Trial_Switching | DCN.Trial_Asking
         then
            Refresh_Live_Display_Layout;
            Refresh_Output_Modes (Reset_Selection => True);
         else
            M.Set_Output_Modes_Header (View.Model, Summary, Reset_Selection => False);
         end if;
      end if;
   end Poll_Mode_Trial_Status;

   procedure Apply_Selected_Output_Mode is
      package DCN renames Desktop_Config_Notify;
      package DP  renames CuBit.Desktop_Protocol;
      package OM  renames CuBit.Output_Modes;
      use type DCN.Mode_Trial_Status;
      Cmd : DCN.Output_Mode_Command;
      W   : DCN.Wire_Words;
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      if not H.Valid (Startup.Desktop)
        or else View.Model.Mode_Total = 0
        or else not M.Mode_Row_Selectable (View.Model, View.Model.Mode_Selected)
      then
         return;
      end if;
      if View.Model.Mode_Selected = 0 then
         Cmd := (Target => View.Model.Mode_Target, Auto => True, Request => (OM.Best_Rate, (1, 1)));
      else
         Cmd := (Target  => View.Model.Mode_Target,
                 Auto    => False,
                 Request => OM.Request_For (View.Model.Mode_Rows (View.Model.Mode_Selected)));
      end if;
      W := DCN.Encode_Mode_Command (Cmd);
      Msg.tag := (label => DCN.Set_Output_Mode_Label, length => 4,
                  protocol => 0, ipc => <>, reserved => 0);
      for K in 0 .. 3 loop
         Msg.words (K) := W (K);
      end loop;
      Tag := capCall (Startup.Desktop, Msg, Deadline_After (2_000));
      if Ending_Of (Tag) = Call_Answered
        and then Tag.label = DCN.Set_Output_Mode_Label
        and then Msg.words (0) = DP.Status_Code'Enum_Rep (DP.Success)
      then
         Refresh_Output_Modes (Reset_Selection => False);
         if View.Model.Mode_Trial_Status in DCN.Trial_Switching | DCN.Trial_Asking then
            Mode_Poll_Next_Ms := CuBit.Monotonic.Milliseconds + 250;
            M.Set_Status (View.Model, "Switching display mode -- click Keep within 10s to confirm");
         else
            Refresh_Live_Display_Layout;
            M.Set_Status (View.Model, M.Trial_Status_Text (View.Model));
         end if;
      else
         Refresh_Output_Modes (Reset_Selection => False);
         M.Set_Status (View.Model, "Could not switch display mode", Is_Error => True);
      end if;
   end Apply_Selected_Output_Mode;

   procedure Send_Mode_Trial_Decision (Decision : Desktop_Config_Notify.Mode_Trial_Action) is
      package DCN renames Desktop_Config_Notify;
      package DP  renames CuBit.Desktop_Protocol;
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      if not H.Valid (Startup.Desktop) then
         return;
      end if;
      Msg.tag := (label => DCN.Mode_Trial_Decision_Label, length => 1,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := DCN.Mode_Trial_Action'Enum_Rep (Decision);
      Tag := capCall (Startup.Desktop, Msg, Deadline_After (2_000));
      if Ending_Of (Tag) = Call_Answered
        and then Tag.label = DCN.Mode_Trial_Decision_Label
        and then Msg.words (0) = DP.Status_Code'Enum_Rep (DP.Success)
      then
         Refresh_Live_Display_Layout;
         Refresh_Output_Modes (Reset_Selection => True);
         M.Set_Status (View.Model, M.Trial_Status_Text (View.Model));
      else
         Refresh_Output_Modes (Reset_Selection => False);
      end if;
   end Send_Mode_Trial_Decision;

   procedure Refresh_Display_Scenes is
      Outcome : CuBit.Settings.Outcome;
      procedure Visit_Scene (Member : String) is
         R : constant Startup.Settings.Desktop_Display_Scene.Reading :=
           Startup.Settings.Desktop_Display_Scene.Read (Member);
      begin
         if R.Kind = Present then
            M.Add_Display_Scene (View.Model, Member, CuBit.Settings.Image (R.Item));
         end if;
      end Visit_Scene;
      procedure Enumerate_Scenes is new Startup.Settings.Desktop_Display_Scene.Members.For_Each
        (Visit => Visit_Scene);
   begin
      M.Clear_Display_Scenes (View.Model);
      Enumerate_Scenes (Outcome);
      pragma Unreferenced (Outcome);
   end Refresh_Display_Scenes;

   procedure Load_Initial_Settings is
   begin
      --  1. Appearance (desktop.appearance.v2)
      declare
         R : constant Startup.Settings.Desktop_Appearance_V2.Reading :=
           Startup.Settings.Desktop_Appearance_V2.Read;
      begin
         if R.Kind = Present then
            View.Model.Pending_Appearance := R.Item;
            View.Model.Applied_Appearance := R.Item;
         end if;
      end;

      --  2. Display Scale (desktop.display.scale) & Saved Display Scenes
      declare
         R : constant Startup.Settings.Desktop_Display_Scale.Reading :=
           Startup.Settings.Desktop_Display_Scale.Read;
      begin
         if R.Kind = Present then
            View.Model.Pending_Scale := M.From_Scale_Pref (R.Item);
            View.Model.Applied_Scale := View.Model.Pending_Scale;
         end if;
      end;
      Refresh_Display_Scenes;
      Refresh_Live_Display_Layout;
      Refresh_Output_Modes (Reset_Selection => True);

      --  3. Input (desktop.input.*)
      declare
         Mouse_R : constant Startup.Settings.Desktop_Input_Mouse_Sensitivity.Reading :=
           Startup.Settings.Desktop_Input_Mouse_Sensitivity.Read;
         Pad_R   : constant Startup.Settings.Desktop_Input_Touchpad_Sensitivity.Reading :=
           Startup.Settings.Desktop_Input_Touchpad_Sensitivity.Read;
         Inv_R   : constant Startup.Settings.Desktop_Input_Invert_Scroll.Reading :=
           Startup.Settings.Desktop_Input_Invert_Scroll.Read;
         Two_R   : constant Startup.Settings.Desktop_Input_Two_Finger_Scroll.Reading :=
           Startup.Settings.Desktop_Input_Two_Finger_Scroll.Read;
         Rep_R   : constant Startup.Settings.Desktop_Input_Key_Repeat.Reading :=
           Startup.Settings.Desktop_Input_Key_Repeat.Read;
      begin
         if Mouse_R.Kind = Present then
            View.Model.Pending_Input.Mouse_Sensitivity :=
              M.Parse_Sensitivity (CuBit.Settings.Image (Mouse_R.Item), M.Sensitivity_Default);
         end if;
         if Pad_R.Kind = Present then
            View.Model.Pending_Input.Touchpad_Sensitivity :=
              M.Parse_Sensitivity (CuBit.Settings.Image (Pad_R.Item), M.Sensitivity_Default);
         end if;
         if Inv_R.Kind = Present then
            View.Model.Pending_Input.Invert_Scroll :=
              CuBit.Settings.Image (Inv_R.Item) = "true";
         end if;
         if Two_R.Kind = Present then
            View.Model.Pending_Input.Two_Finger_Scroll :=
              CuBit.Settings.Image (Two_R.Item) /= "false";
         end if;
         if Rep_R.Kind = Present then
            View.Model.Pending_Input.Key_Repeat_Enabled := Rep_R.Item.Enabled;
            View.Model.Pending_Input.Key_Repeat_Delay_Ms :=
              M.Repeat_Delay_Ms
                (Natural'Max (M.Repeat_Delay_Min,
                              Natural'Min (M.Repeat_Delay_Max, Natural (Rep_R.Item.Initial_Delay))));
            View.Model.Pending_Input.Key_Repeat_Rate_Hz :=
              M.Repeat_Rate_Hz
                (Natural'Max (M.Repeat_Rate_Min,
                              Natural'Min (M.Repeat_Rate_Max, Natural (Rep_R.Item.Rate))));
         end if;
         View.Model.Applied_Input := View.Model.Pending_Input;
      end;

      --  4. Region & Time (system.location, auto-tz, clock.time-zone, system.locale, keyboard)
      declare
         Loc_R : constant Startup.Settings.System_Location.Reading :=
           Startup.Settings.System_Location.Read;
         ATZ_R : constant Startup.Settings.System_Location_Auto_Tz.Reading :=
           Startup.Settings.System_Location_Auto_Tz.Read;
         TZ_R  : constant Startup.Settings.Clock_Time_Zone.Reading :=
           Startup.Settings.Clock_Time_Zone.Read;
         Lcl_R : constant Startup.Settings.System_Locale.Reading :=
           Startup.Settings.System_Locale.Read;
         KB_R  : constant Startup.Settings.Desktop_Input_Keyboard_Layout.Reading :=
           Startup.Settings.Desktop_Input_Keyboard_Layout.Read;
         Loc     : CuBit.Location.Location_Record := CuBit.Location.Default_Location;
         Auto_TZ : Boolean := True;
         OK      : Boolean := False;
      begin
         if Loc_R.Kind = Present then
            CuBit.Location.Decode (CuBit.Settings.Image (Loc_R.Item), Loc, OK);
            if not OK then
               Loc := CuBit.Location.Default_Location;
            end if;
         end if;
         if ATZ_R.Kind = Present then
            declare
               Val : constant String := CuBit.Settings.Image (ATZ_R.Item);
            begin
               Auto_TZ := Val /= "false" and then Val /= "0" and then Val /= "off";
            end;
         end if;
         M.Set_Location_From_Config (View.Model, Loc, Auto_TZ);

         if TZ_R.Kind = Present then
            declare
               Zone  : Time_Zones.Time_Zone;
               Found : Boolean := False;
            begin
               Time_Zones.Find (CuBit.Settings.Image (TZ_R.Item), Zone, Found);
               if Found then
                  View.Model.Pending_Zone := Zone;
                  View.Model.Applied_Zone := Zone;
               end if;
            end;
         end if;

         if Lcl_R.Kind = Present then
            declare
               L_ID  : CuBit.Locale.Locale_ID;
               Found : Boolean := False;
            begin
               CuBit.Locale.Find_Locale (CuBit.Settings.Image (Lcl_R.Item), Found, L_ID);
               if Found then
                  View.Model.Pending_Locale := L_ID;
                  View.Model.Applied_Locale := L_ID;
               end if;
            end;
         end if;

         if KB_R.Kind = Present then
            declare
               KB_ID : CuBit.Locale.Keyboard_Layout;
               Found : Boolean := False;
            begin
               CuBit.Locale.Find_Keyboard (CuBit.Settings.Image (KB_R.Item), Found, KB_ID);
               if Found then
                  View.Model.Pending_Keyboard := KB_ID;
                  View.Model.Applied_Keyboard := KB_ID;
               end if;
            end;
         end if;
      end;

      --  5. Power profile (power.profile) & Screen Power (desktop.display.power)
      declare
         package GCP renames CuBit.Guest_Clipboard_Protocol;
         G_R : constant Startup.Settings.Guest_Clipboard_Mode.Reading :=
           Startup.Settings.Guest_Clipboard_Mode.Read;
      begin
         if G_R.Kind = Present then
            View.Model.Guest_Clipboard_Mode := GCP.Parse_Mode (CuBit.Settings.Image (G_R.Item));
         else
            View.Model.Guest_Clipboard_Mode := GCP.Host_To_Guest;
         end if;
      end;

      declare
         package SP renames CuBit.Screen_Power;
         P_R    : constant Startup.Settings.Power_Profile.Reading :=
           Startup.Settings.Power_Profile.Read;
         Disp_R : constant Startup.Settings.Power_Display.Reading :=
           Startup.Settings.Power_Display.Read ("policy");
         Act_R  : constant Startup.Settings.Power_Display.Reading :=
           Startup.Settings.Power_Display.Read ("action");
         Pol    : SP.Policy;
         Trig   : SP.Trigger_Request;
         OK     : Boolean := False;
      begin
         if P_R.Kind = Present then
            View.Model.Pending_Profile := M.Parse_Profile (CuBit.Settings.Image (P_R.Item));
            View.Model.Applied_Profile := View.Model.Pending_Profile;
         end if;
         if Disp_R.Kind = Present then
            SP.Decode_Policy (CuBit.Settings.Image (Disp_R.Item), Pol, OK);
            if OK then
               View.Model.Pending_Screen_Power := Pol;
               View.Model.Applied_Screen_Power := Pol;
            end if;
         end if;
         if Act_R.Kind = Present then
            SP.Decode_Trigger (CuBit.Settings.Image (Act_R.Item), Trig, OK);
            if OK then
               View.Model.Power_Trigger_Seq := Trig.Sequence;
            end if;
         end if;
      end;
   end Load_Initial_Settings;

   procedure Persist_Region_Settings is
      O1, O2, O3, O4, O5 : CuBit.Settings.Change_Outcome;
   begin
      Startup.Settings.System_Location.Write
        (CuBit.Settings.To_Text (CuBit.Location.Encode (View.Model.Pending_Location)), O1);
      Startup.Settings.System_Location_Auto_Tz.Write
        (CuBit.Settings.To_Text (if View.Model.Pending_Auto_TZ then "true" else "false"), O2);
      Startup.Settings.Clock_Time_Zone.Write
        (CuBit.Settings.To_Text (Time_Zones.Name (View.Model.Pending_Zone)), O3);
      Startup.Settings.System_Locale.Write
        (CuBit.Settings.To_Text (CuBit.Locale.Tag (View.Model.Pending_Locale)), O4);
      Startup.Settings.Desktop_Input_Keyboard_Layout.Write
        (CuBit.Settings.To_Text (CuBit.Locale.Keyboard_Tag (View.Model.Pending_Keyboard)), O5);
      if O1 = Done and then O2 = Done and then O3 = Done and then O4 = Done and then O5 = Done then
         View.Model.Applied_Location := View.Model.Pending_Location;
         View.Model.Applied_Auto_Location := View.Model.Pending_Auto_Location;
         View.Model.Applied_Auto_TZ := View.Model.Pending_Auto_TZ;
         View.Model.Applied_Zone := View.Model.Pending_Zone;
         View.Model.Applied_Locale := View.Model.Pending_Locale;
         View.Model.Applied_Keyboard := View.Model.Pending_Keyboard;
         M.Set_Status (View.Model, "Saved Region & Time (" & Time_Zones.Name (View.Model.Applied_Zone) & ")");
      else
         M.Set_Status (View.Model, "Some Region & Time settings could not be saved", Is_Error => True);
      end if;
   end Persist_Region_Settings;

   procedure Apply_Active_Page is
      Out1, Out2, Out3, Out4, Out5 : CuBit.Settings.Change_Outcome;
      Accepted : Boolean := False;
   begin
      case View.Model.Active_Page is
         when M.Page_Appearance =>
            Startup.Settings.Desktop_Appearance_V2.Write (View.Model.Pending_Appearance, Out1);
            if Out1 = Done then
               View.Model.Applied_Appearance := View.Model.Pending_Appearance;
               Notify_Desktop_Config_Changed;
               M.Set_Status (View.Model, "Appearance saved -- Desktop syncing live");
            else
               M.Set_Status (View.Model, "Could not save desktop.appearance.v2", Is_Error => True);
            end if;

         when M.Page_Display =>
            declare
               package DS renames CuBit.Display_Scenes;
               Pref        : constant Desktop_Display_Scale_Settings.Preference :=
                 M.To_Scale_Pref (View.Model.Pending_Scale);
               Scale_Dirty : constant Boolean :=
                 View.Model.Pending_Scale /= View.Model.Applied_Scale;
               Save_Scene  : constant Boolean :=
                 View.Model.Display_Live_Available
                 and then View.Model.Active_Scene_Key.Len > 0
                 and then (M.Arrangement_Dirty (View.Model) or else Scale_Dirty);
               Do_Mode     : constant Boolean := M.Mode_Dirty (View.Model);
               Scene_OK    : Boolean := True;
            begin
               Out1 := Done;
               if Scale_Dirty then
                  Startup.Settings.Desktop_Display_Scale.Write (Pref, Out1);
                  if Out1 = Done then
                     View.Model.Applied_Scale := View.Model.Pending_Scale;
                  end if;
               end if;

               if Save_Scene then
                  declare
                     Sc   : DS.Scene := M.Build_Pending_Scene (View.Model);
                     Buf  : DS.Encoded_Buffer;
                     Last : Natural := 0;
                  begin
                     Sc.Saved_At := Current_Scene_Timestamp;
                     DS.Encode (Sc, Buf, Last);
                     if Last > 0 then
                        Startup.Settings.Desktop_Display_Scene.Write
                          (DS.Key_Text (View.Model.Active_Scene_Key),
                           CuBit.Settings.To_Text (Buf (1 .. Last)),
                           Out2);
                        if Out2 = Done then
                           View.Model.Applied_Layout  := View.Model.Pending_Layout;
                           View.Model.Applied_Primary := View.Model.Pending_Primary;
                           View.Model.Applied_Mirror  := View.Model.Pending_Mirror;
                           Refresh_Display_Scenes;
                        else
                           Scene_OK := False;
                        end if;
                     else
                        Scene_OK := False;
                     end if;
                  end;
               end if;

               if (Scale_Dirty or else Save_Scene) and then Out1 = Done and then Scene_OK then
                  Notify_Desktop_Config_Changed;
               end if;

               if Do_Mode then
                  Apply_Selected_Output_Mode;
               elsif Out1 = Done and then Scene_OK then
                  if Save_Scene then
                     M.Set_Status (View.Model, "Display arrangement & scale saved -- Desktop syncing live");
                  elsif Scale_Dirty then
                     M.Set_Status (View.Model, "Display scale saved (" & M.Scale_Label (View.Model.Applied_Scale) & ")");
                  end if;
               elsif Out1 /= Done then
                  M.Set_Status (View.Model, "Could not save desktop.display.scale", Is_Error => True);
               else
                  M.Set_Status (View.Model, "Could not save desktop.display.scene.*", Is_Error => True);
               end if;
            end;

         when M.Page_Input =>
            declare
               KR : constant Key_Repeat.Settings := M.To_Key_Repeat (View.Model.Pending_Input);
            begin
               Startup.Settings.Desktop_Input_Mouse_Sensitivity.Write
                 (CuBit.Settings.To_Text (Img (View.Model.Pending_Input.Mouse_Sensitivity)), Out1);
               Startup.Settings.Desktop_Input_Touchpad_Sensitivity.Write
                 (CuBit.Settings.To_Text (Img (View.Model.Pending_Input.Touchpad_Sensitivity)), Out2);
               Startup.Settings.Desktop_Input_Invert_Scroll.Write
                 (CuBit.Settings.To_Text (if View.Model.Pending_Input.Invert_Scroll then "true" else "false"), Out3);
               Startup.Settings.Desktop_Input_Two_Finger_Scroll.Write
                 (CuBit.Settings.To_Text (if View.Model.Pending_Input.Two_Finger_Scroll then "true" else "false"), Out4);
               Startup.Settings.Desktop_Input_Key_Repeat.Write (KR, Out5);
               if Out1 = Done and then Out2 = Done and then Out3 = Done and then Out4 = Done and then Out5 = Done then
                  View.Model.Applied_Input := View.Model.Pending_Input;
                  Notify_Desktop_Config_Changed;
                  M.Set_Status (View.Model, "Input preferences saved -- Desktop syncing live");
               else
                  M.Set_Status (View.Model, "Could not save all Input preferences", Is_Error => True);
               end if;
            end;

         when M.Page_Region =>
            declare
               Typed : constant String :=
                 View.Model.Location_Query (1 .. View.Model.Location_Q_Len);
               Cur_P : constant String :=
                 (if View.Model.Pending_Location.Postal_Len > 0
                  then CuBit.Location.Postal_Text (View.Model.Pending_Location)
                  else CuBit.Location.Name_Text (View.Model.Pending_Location));
               OK : Boolean;
            begin
               if not View.Model.Pending_Auto_Location
                 and then Typed'Length > 0 and then Typed /= Cur_P
               then
                  M.Resolve_Location_Query (View.Model, OK);
                  pragma Unreferenced (OK);
               end if;
            end;
            Persist_Region_Settings;

         when M.Page_Power =>
            declare
               package SP renames CuBit.Screen_Power;
               use type M.Power_Profile;
               Buf  : SP.Encoded_Buffer;
               Last : Natural := 0;
               Out2 : CuBit.Settings.Change_Outcome;
               Profile_Changed : constant Boolean :=
                 View.Model.Pending_Profile /= View.Model.Applied_Profile;
            begin
               SP.Encode_Policy (View.Model.Pending_Screen_Power, Buf, Last);
               Startup.Settings.Power_Display.Write
                 ("policy", CuBit.Settings.To_Text (Buf (1 .. Last)), Out2);
               if Out2 = Done then
                  View.Model.Applied_Screen_Power := View.Model.Pending_Screen_Power;
                  Notify_Desktop_Config_Changed;
               end if;
               if Profile_Changed then
                  Startup.Settings.Power_Profile.Write
                    (CuBit.Settings.To_Text (M.Profile_Tag (View.Model.Pending_Profile)), Out1);
                  if Out1 = Done then
                     View.Model.Applied_Profile := View.Model.Pending_Profile;
                  end if;
                  View.Model.Power_Busy := True;
                  SW.Submit ((Kind => SW.Job_Set_Power_Profile, Profile => View.Model.Pending_Profile, others => <>), Accepted);
                  if not Accepted then
                     View.Model.Power_Busy := False;
                     M.Set_Status (View.Model, "Saved power & display settings to Config");
                  end if;
               elsif Out2 = Done then
                  M.Set_Status (View.Model, "Saved screensaver & DPMS settings (power.display.policy)");
               else
                  M.Set_Status (View.Model, "Could not save power.display.policy", Is_Error => True);
               end if;
            end;

         when M.Page_Bluetooth | M.Page_System | M.Page_Interfaces =>
            null;
      end case;
   end Apply_Active_Page;

   procedure Refresh_Interfaces (Force_Rescan : Boolean := False) is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      View.Model.If_Available := H.Valid (Procmgr_EP) and then If_Loan_Ready;
      View.Model.If_Total := 0;
      if not View.Model.If_Available then
         return;
      end if;

      if Force_Rescan then
         Msg := NULL_MESSAGE;
         Msg.tag := (label => IA.OP_INTERFACE_SCAN_CATALOG, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         Tag := capCall (Procmgr_EP, Msg, Deadline_After (2_000));
         pragma Unreferenced (Tag);
      end if;

      --  1. Pool summary
      Msg := NULL_MESSAGE;
      Msg.tag := (label => IA.OP_INTERFACE_QUERY, length => 1,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := IA.Query_Pool_Summary;
      Tag := capCall (Procmgr_EP, Msg, Deadline_After (500));
      if Ending_Of (Tag) = Call_Answered and then Tag.label = ABI.Reply_OK then
         View.Model.If_Metrics.Pool_Active := Natural (Unsigned_64'Min (Msg.words (0), 255));
         View.Model.If_Metrics.Pool_Reserved_MB := Natural (Unsigned_64'Min (Msg.words (1), 65_535));
         View.Model.If_Metrics.Pool_Budget_MB := Natural (Unsigned_64'Min (Msg.words (2), 65_535));
         View.Model.If_Metrics.Catalog_Count := Natural (Unsigned_64'Min (Msg.words (3), 64));
      end if;

      --  2. Activation telemetry counters
      Msg := NULL_MESSAGE;
      Msg.tag := (label => IA.OP_INTERFACE_QUERY, length => 1,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := Query_Activation_Metrics;
      Tag := capCall (Procmgr_EP, Msg, Deadline_After (500));
      if Ending_Of (Tag) = Call_Answered and then Tag.label = ABI.Reply_OK then
         View.Model.If_Metrics.Spawns := Natural (Msg.words (0) and 16#FFFF_FFFF#);
         View.Model.If_Metrics.Promotions := Natural (Shift_Right (Msg.words (0), 32) and 16#FFFF_FFFF#);
         View.Model.If_Metrics.Demotions := Natural (Msg.words (1) and 16#FFFF_FFFF#);
         View.Model.If_Metrics.Idle_Reaps := Natural (Shift_Right (Msg.words (1), 32) and 16#FFFF_FFFF#);
         View.Model.If_Metrics.Force_Reaps := Natural (Msg.words (2) and 16#FFFF_FFFF#);
         View.Model.If_Metrics.Evictions := Natural (Shift_Right (Msg.words (2), 32) and 16#FFFF_FFFF#);
         View.Model.If_Metrics.Faults := Natural (Unsigned_64'Min (Msg.words (3), 16#FFFF_FFFF#));
      end if;

      --  3. Enumerate installed CCL interface offers
      for Comp in 1 .. View.Model.If_Metrics.Catalog_Count loop
         for Off in 1 .. 8 loop
            exit when View.Model.If_Total = M.Max_Interface_Offers;
            Msg := NULL_MESSAGE;
            Msg.tag := (label => IA.OP_INTERFACE_QUERY, length => 3,
                        protocol => 0, ipc => <>, reserved => 0);
            Msg.words (0) := Query_Catalog_Entry;
            Msg.words (1) := Unsigned_64 (Comp);
            Msg.words (2) := Unsigned_64 (Off);
            Tag := CuBit.Memory_Loans.Call_Lending
              (Procmgr_EP, Msg, If_Loan_Buf, Writable => True, Deadline => Deadline_After (500));
            CuBit.Memory_Loans.Revoke_Peers (If_Loan_Buf);
            exit when Ending_Of (Tag) /= Call_Answered or else Tag.label /= ABI.Reply_OK;

            declare
               Raw   : array (0 .. 195) of Unsigned_8 with Import, Address => If_Loan_Buf.Base;
               CLen  : constant Natural := Natural'Min (Natural (Raw (192)), 64);
               PLen  : constant Natural := Natural'Min (Natural (Raw (193)), 64);
               ILen  : constant Natural := Natural'Min (Natural (Raw (194)), 64);
               CStr  : String (1 .. 64) := [others => ' '];
               PStr  : String (1 .. 64) := [others => ' '];
               IStr  : String (1 .. 64) := [others => ' '];
               Pack  : constant Unsigned_64 := Msg.words (0);
               Flags : constant Unsigned_64 := Shift_Right (Pack, 48) and 16#FFFF#;
               Row   : M.Interface_Offer_Row;
               Total_Off : constant Natural := Natural (Pack and 16#FF#);
            begin
               for K in 1 .. CLen loop
                  CStr (K) := Character'Val (Raw (K - 1));
               end loop;
               for K in 1 .. PLen loop
                  PStr (K) := Character'Val (Raw (64 + K - 1));
               end loop;
               for K in 1 .. ILen loop
                  IStr (K) := Character'Val (Raw (128 + K - 1));
               end loop;
               Row.Comp_Index := Comp;
               Row.Offer_Index := Off;
               Row.Contract := M.Make_Line (CStr (1 .. CLen));
               Row.Program := M.Make_Line (PStr (1 .. PLen));
               Row.Identity := M.Make_Line (IStr (1 .. ILen));
               Row.Activation := Natural (Shift_Right (Pack, 8) and 16#FF#);
               Row.Purity := Natural (Shift_Right (Pack, 16) and 16#FF#);
               Row.Max_Clients := Natural (Shift_Right (Pack, 24) and 16#FF#);
               Row.RAM_Ceiling_MB := Natural (Shift_Right (Pack, 32) and 16#FFFF#);
               Row.Idle_Seconds := Natural (Unsigned_64'Min (Msg.words (1), 65_535));
               Row.Has_Network := (Flags and 1) /= 0;
               Row.Is_Default := (Flags and 2) /= 0;
               Row.Zone_Offline := (Flags and 4) /= 0;
               Row.Is_Active := (Flags and 8) /= 0;

               View.Model.If_Total := View.Model.If_Total + 1;
               View.Model.If_Rows (View.Model.If_Total) := Row;
               exit when Off >= Total_Off;
            end;
         end loop;
      end loop;

      if View.Model.If_Total = 0 then
         View.Model.If_Selected := 0;
      elsif View.Model.If_Selected = 0 or else View.Model.If_Selected > View.Model.If_Total then
         View.Model.If_Selected := 1;
      end if;

      if Force_Rescan then
         M.Set_Status
           (View.Model,
            "Rescanned CCL interface catalog: " & Img (View.Model.If_Total) & " offers found");
      end if;
   end Refresh_Interfaces;

   procedure Set_Default_Selected_Provider is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      if not View.Model.If_Available
        or else View.Model.If_Selected not in 1 .. View.Model.If_Total
      then
         return;
      end if;
      declare
         R    : M.Interface_Offer_Row renames View.Model.If_Rows (View.Model.If_Selected);
         CTxt : constant String := M.Line_Text (R.Contract);
         Raw  : array (0 .. 63) of Unsigned_8 with Import, Address => If_Loan_Buf.Base;
      begin
         if CTxt'Length = 0 or else CTxt'Length > 64 then
            return;
         end if;
         for K in 1 .. CTxt'Length loop
            Raw (K - 1) := Unsigned_8 (Character'Pos (CTxt (CTxt'First + K - 1)));
         end loop;
         Msg.tag := (label => IA.OP_INTERFACE_SET_DEFAULT, length => 3,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words (0) := Unsigned_64 (CTxt'Length);
         Msg.words (1) := 0;  -- Active caller Trust Domain
         Msg.words (2) := Unsigned_64 (R.Comp_Index);
         Tag := CuBit.Memory_Loans.Call_Lending
           (Procmgr_EP, Msg, If_Loan_Buf, Writable => False, Deadline => Deadline_After (1_000));
         CuBit.Memory_Loans.Revoke_Peers (If_Loan_Buf);
         if Ending_Of (Tag) = Call_Answered and then Tag.label = ABI.Reply_OK then
            M.Set_Status (View.Model, "Default provider for " & CTxt & " set to " & M.Line_Text (R.Program));
            Refresh_Interfaces (Force_Rescan => False);
         else
            M.Set_Status (View.Model, "procmgr refused default provider change", Is_Error => True);
         end if;
      end;
   end Set_Default_Selected_Provider;

   procedure Refresh_Bluetooth is
      package BP  renames CuBit.Bluetooth_Protocol;
      package BT  renames CuBit.Bluetooth_Types;
      package BTC renames CuBit.Bluetooth.Client;
      use type BT.Adapter_State, BT.Radio_State, BT.Peer_Phase,
               BT.BLE_Device_Category, M.BT_Device_Kind, M.BT_Peer_Phase,
               BTC.Outcome_Kind;
      Status_W : MessageWords;
      Dev_W    : MessageWords;
      Audio_W  : MessageWords;
      Out_K    : BTC.Outcome_Kind;
      Ref      : Boolean := False;
      Prev_Sel : Unsigned_64 := 0;

      function Map_Phase (P : BT.Peer_Phase) return M.BT_Peer_Phase is
        (case P is
            when BT.Peer_Discovered        => M.BT_Phase_Discovered,
            when BT.Peer_Pairing           => M.BT_Phase_Pairing,
            when BT.Peer_Paired            => M.BT_Phase_Paired,
            when BT.Peer_Connecting        => M.BT_Phase_Connecting,
            when BT.Peer_Configuring_Audio => M.BT_Phase_Configuring_Audio,
            when BT.Peer_Connected_Audio   => M.BT_Phase_Connected_Audio,
            when BT.Peer_Audio_Suspended   => M.BT_Phase_Audio_Suspended,
            when BT.Peer_Connected_HID     => M.BT_Phase_Connected_HID,
            when BT.Peer_Connected_Generic => M.BT_Phase_Connected_Generic,
            when BT.Peer_Failed            => M.BT_Phase_Failed);
   begin
      if View.Model.BT.Selected in 1 .. View.Model.BT.Total then
         Prev_Sel := View.Model.BT.Devices (View.Model.BT.Selected).Addr_Packed;
      end if;
      if not BTC.Available (BT_Session) then
         BTC.Refresh (BT_Session, Ref, Timeout_Ms => 150);
         pragma Unreferenced (Ref);
      end if;
      View.Model.BT.Available := BTC.Available (BT_Session);
      if not View.Model.BT.Available then
         View.Model.BT.Adapter_Status := M.BT_Unavailable;
         View.Model.BT.Powered := False;
         View.Model.BT.Scanning := False;
         View.Model.BT.Radio_Busy := False;
         View.Model.BT.A2DP_Active := False;
         View.Model.BT.A2DP_Battery_Detail := M.Make_Line ("");
         M.Clear_BT_Devices (View.Model);
         return;
      end if;

      --  1. Adapter status (Op_Status: w0=Adapter+Radio+Epoch, w1=Controller, w2=BD_Addr, w3=Events)
      BTC.Call_Op (BT_Session, BP.Kind_Status, Reply_Words => Status_W, Outcome => Out_K, Deadline_Ms => 400);
      if Out_K in BTC.Service_Unavailable | BTC.Timed_Out then
         BTC.Refresh (BT_Session, Ref, Timeout_Ms => 150);
         if Ref then
            BTC.Call_Op (BT_Session, BP.Kind_Status, Reply_Words => Status_W, Outcome => Out_K, Deadline_Ms => 400);
         end if;
      end if;
      if Out_K /= BTC.Done then
         View.Model.BT.Available := False;
         View.Model.BT.Adapter_Status := M.BT_Unavailable;
         View.Model.BT.Radio_Busy := False;
         return;
      end if;

      declare
         St    : constant BT.Adapter_State := BP.Adapter_State_Of (Status_W (0));
         Radio : constant BT.Radio_State := BP.Radio_State_Of (Status_W (0));
         Flags : constant Unsigned_16 := BP.Adapter_Flags_Of (Status_W (0));
         Count : constant Natural := BP.Discovered_Count_Of (Status_W (0));
         VID   : constant Unsigned_16 := Unsigned_16 (Status_W (1) and 16#FFFF#);
         PID   : constant Unsigned_16 := Unsigned_16 (Shift_Right (Status_W (1), 16) and 16#FFFF#);
         Local : constant Unsigned_64 := Status_W (2);
      begin
         View.Model.BT.Adapter_Status :=
           (case St is
              when BT.No_Adapter => M.BT_Unavailable,
              when BT.Probing | BT.Patching_Firmware | BT.Initializing => M.BT_Initializing,
              when BT.Ready      => M.BT_Ready,
              when BT.Scanning   => M.BT_Scanning,
              when BT.Error_State => M.BT_Error);
         View.Model.BT.Powered := (Flags and BP.Adapter_Flag_Powered) /= 0;
         View.Model.BT.Scanning :=
           (Flags and BP.Adapter_Flag_Scanning) /= 0 or else Radio = BT.Radio_Scanning;
         View.Model.BT.Radio_Busy :=
           Radio in BT.Radio_Scanning | BT.Radio_Connecting | BT.Radio_Pairing;
         View.Model.BT.Realtek := (Flags and BP.Adapter_Flag_Realtek) /= 0;
         View.Model.BT.FW_Patched := (Flags and BP.Adapter_Flag_FW_Patched) /= 0;
         if Local /= 0 then
            View.Model.BT.Local_Addr := M.BT_Format_Addr (Local);
         else
            View.Model.BT.Local_Addr := M.Make_Line ("");
         end if;
         if VID = 16#0BDA# and then PID = 16#4853# then
            View.Model.BT.Controller_Label := M.Make_Line ("Realtek RTL8852BE Bluetooth");
         elsif View.Model.BT.Realtek then
            View.Model.BT.Controller_Label := M.Make_Line ("Realtek USB Bluetooth");
         elsif VID /= 0 then
            View.Model.BT.Controller_Label := M.Make_Line ("USB Bluetooth HCI");
         else
            View.Model.BT.Controller_Label := M.Make_Line ("No Bluetooth controller");
         end if;

         --  2. Discovered & paired devices (1-based index 1 .. Count)
         M.Clear_BT_Devices (View.Model, Preserve_Scroll => True);
         for Idx in 1 .. Natural'Min (Count, M.Max_BT_Devices) loop
            declare
               Name_Len : Natural := 0;
               NStr     : String (1 .. 48) := [others => ' '];
            begin
               BTC.Get_Device_With_Name
                 (BT_Session, BP.Device_Index (Idx), Dev_W, NStr, Name_Len, Out_K, Deadline_Ms => 300);
               exit when Out_K /= BTC.Done;

               declare
                  RSSI_Raw : constant Unsigned_8 := Unsigned_8 (Shift_Right (Dev_W (1), 8) and 16#FF#);
                  RSSI_Int : constant Integer :=
                    (if RSSI_Raw >= 128 then Integer (RSSI_Raw) - 256 else Integer (RSSI_Raw));
                  CoD      : constant Unsigned_32 :=
                    Unsigned_32 (Shift_Right (Dev_W (1), 16) and 16#FF_FFFF#);
                  Dev_F    : constant Unsigned_16 :=
                    Unsigned_16 (Shift_Right (Dev_W (1), 40) and 16#FFFF#);
                  Major    : constant Unsigned_32 := Shift_Right (CoD, 8) and 16#1F#;
                  Minor    : constant Unsigned_32 := Shift_Right (CoD, 2) and 16#3F#;
                  Is_A2DP  : constant Boolean := (Dev_F and BP.Device_Flag_A2DP_Sink) /= 0;
                  Is_HID   : constant Boolean := (Dev_F and BP.Device_Flag_HID) /= 0;
                  Is_Sens  : constant Boolean := (Dev_F and BP.Device_Flag_Sensor) /= 0;
                  Is_Trk   : constant Boolean := (Dev_F and BP.Device_Flag_Tracker) /= 0;
                  Is_Wtch  : constant Boolean := (Dev_F and BP.Device_Flag_Watch) /= 0;
                  Batt     : BT.Optional_Battery := BP.Battery_Of (Dev_W (2));
                  BLE_Cat  : constant BT.BLE_Device_Category := BP.BLE_Category_Of (Dev_W (2));
                  Phase    : constant M.BT_Peer_Phase := Map_Phase (BP.Peer_Phase_Of (Dev_W (2)));
                  Kind     : M.BT_Device_Kind := M.BT_Dev_Other;
                  Tel_Buf  : String (1 .. 64) := [others => ' '];
                  Tel_Len  : Natural := 0;

                  procedure Append_Tel (S : String) is
                  begin
                     for Ch of S loop
                        if Tel_Len < Tel_Buf'Last then
                           Tel_Len := Tel_Len + 1;
                           Tel_Buf (Tel_Len) := Ch;
                        end if;
                     end loop;
                  end Append_Tel;

                  function Nat_Img (N : Natural) return String is
                     S : constant String := Natural'Image (N);
                  begin
                     return S (S'First + 1 .. S'Last);
                  end Nat_Img;
               begin
                  if Is_A2DP or else Major = 16#04# or else BLE_Cat = BT.BLE_Cat_Audio then
                     Kind := M.BT_Dev_Headphones;
                  elsif Major = 16#05# then
                     if (Minor and 16#20#) /= 0 then
                        Kind := M.BT_Dev_Mouse;
                     else
                        Kind := M.BT_Dev_Keyboard;
                     end if;
                  elsif BLE_Cat = BT.BLE_Cat_Mouse then
                     Kind := M.BT_Dev_Mouse;
                  elsif BLE_Cat = BT.BLE_Cat_Keyboard then
                     Kind := M.BT_Dev_Keyboard;
                  elsif BLE_Cat = BT.BLE_Cat_Gamepad then
                     Kind := M.BT_Dev_Gamepad;
                  elsif Is_Trk or else BLE_Cat = BT.BLE_Cat_Tracker then
                     Kind := M.BT_Dev_Tracker;
                  elsif Is_Sens or else BLE_Cat = BT.BLE_Cat_Sensor then
                     Kind := M.BT_Dev_Sensor;
                  elsif Is_Wtch or else BLE_Cat = BT.BLE_Cat_Watch then
                     Kind := M.BT_Dev_Watch;
                  elsif Is_HID then
                     Kind := M.BT_Dev_Keyboard;
                  end if;

                  if Batt.Known or else Is_Sens or else Kind = M.BT_Dev_Headphones
                    or else (Dev_F and BP.Device_Flag_Connected) /= 0
                  then
                     declare
                        TW    : MessageWords;
                        T_Out : BTC.Outcome_Kind;
                     begin
                        BTC.Call_Op
                          (BT_Session, BP.Kind_Get_Telemetry,
                           Words       => [0 => Dev_W (0), others => 0],
                           Word_Count  => 1,
                           Reply_Words => TW,
                           Outcome     => T_Out,
                           Deadline_Ms => 150);
                        if T_Out = BTC.Done then
                           declare
                              PB : constant BT.Optional_Battery :=
                                BP.Battery_From_Wire (Unsigned_8 (TW (0) and 16#FF#));
                              LB : constant BT.Optional_Battery :=
                                BP.Battery_From_Wire (Unsigned_8 (Shift_Right (TW (0), 8) and 16#FF#));
                              RB : constant BT.Optional_Battery :=
                                BP.Battery_From_Wire (Unsigned_8 (Shift_Right (TW (0), 16) and 16#FF#));
                              CB : constant BT.Optional_Battery :=
                                BP.Battery_From_Wire (Unsigned_8 (Shift_Right (TW (0), 24) and 16#FF#));
                              Has_T : constant Boolean := (TW (1) and 1) /= 0;
                              Has_H : constant Boolean := (TW (1) and 2) /= 0;
                           begin
                              if not Batt.Known and then PB.Known then
                                 Batt := PB;
                              end if;
                              if LB.Known then
                                 Append_Tel ("L:" & Nat_Img (Natural (LB.Percent)) & "%");
                                 if not Batt.Known then Batt := LB; end if;
                              end if;
                              if RB.Known then
                                 if Tel_Len > 0 then Append_Tel (" "); end if;
                                 Append_Tel ("R:" & Nat_Img (Natural (RB.Percent)) & "%");
                                 if not Batt.Known then Batt := RB; end if;
                              end if;
                              if CB.Known then
                                 if Tel_Len > 0 then Append_Tel (" "); end if;
                                 Append_Tel ("Case:" & Nat_Img (Natural (CB.Percent)) & "%");
                                 if not Batt.Known then Batt := CB; end if;
                              end if;
                              if Has_T then
                                 declare
                                    TU : constant Unsigned_16 :=
                                      Unsigned_16 (Shift_Right (TW (1), 16) and 16#FFFF#);
                                    TI : constant Integer :=
                                      (if TU >= 32_768 then Integer (TU) - 65_536 else Integer (TU));
                                    Abs_T : constant Natural := abs TI;
                                 begin
                                    if Tel_Len > 0 then Append_Tel ("  "); end if;
                                    if TI < 0 then Append_Tel ("-"); end if;
                                    Append_Tel (Nat_Img (Abs_T / 100) & "." & Nat_Img ((Abs_T mod 100) / 10) & " C");
                                 end;
                              end if;
                              if Has_H then
                                 declare
                                    HU : constant Natural :=
                                      Natural (Shift_Right (TW (1), 32) and 16#FFFF#);
                                 begin
                                    if Tel_Len > 0 then Append_Tel ("  "); end if;
                                    Append_Tel (Nat_Img (HU / 100) & "% RH");
                                 end;
                              end if;
                              if BP.Has_CO2_Of (TW (2)) then
                                 if Tel_Len > 0 then Append_Tel ("  "); end if;
                                 Append_Tel ("CO2 " & Nat_Img (Natural (BP.CO2_Of (TW (2)))) & " ppm");
                              end if;
                              if BP.Has_Pressure_Of (TW (2)) then
                                 declare
                                    P : constant Natural := Natural (BP.Pressure_Of (TW (2)));
                                 begin
                                    if Tel_Len > 0 then Append_Tel ("  "); end if;
                                    Append_Tel (Nat_Img (P / 10) & "." & Nat_Img (P mod 10) & " hPa");
                                 end;
                              end if;
                           end;
                        end if;
                     end;
                  end if;

                  M.Add_BT_Device
                    (M           => View.Model,
                     Addr_Packed => Dev_W (0),
                     Name        => NStr (1 .. Name_Len),
                     Kind        => Kind,
                     RSSI        => RSSI_Int,
                     Paired      => (Dev_F and BP.Device_Flag_Paired) /= 0,
                     Connected   => (Dev_F and BP.Device_Flag_Connected) /= 0,
                     A2DP_Sink   => Is_A2DP,
                     HID         => Is_HID,
                     Is_BLE      => (Dev_F and BP.Device_Flag_BLE) /= 0,
                     Has_Battery => Batt.Known,
                     Battery_Pct => (if Batt.Known then Natural (Batt.Percent) else 0),
                     Telemetry   => Tel_Buf (1 .. Tel_Len),
                     Phase       => Phase);
               end;
            end;
         end loop;
         M.Sort_BT_Devices (View.Model, Keep_Addr => Prev_Sel);
      end;

      --  3. Active A2DP audio output status (w0=state 0..4, w3=active sink BD_Addr)
      BTC.Call_Op (BT_Session, BP.Kind_Audio_Status, Reply_Words => Audio_W, Outcome => Out_K, Deadline_Ms => 300);
      if Out_K = BTC.Done then
         View.Model.BT.A2DP_Active := Audio_W (0) >= 3;
         if View.Model.BT.A2DP_Active then
            declare
               Peer_Addr : constant Unsigned_64 := Audio_W (3);
               Found_N   : Boolean := False;
            begin
               for I in 1 .. View.Model.BT.Total loop
                  if View.Model.BT.Devices (I).Addr_Packed = Peer_Addr then
                     View.Model.BT.A2DP_Sink_Name := View.Model.BT.Devices (I).Name;
                     View.Model.BT.A2DP_Battery_Known := View.Model.BT.Devices (I).Has_Battery;
                     View.Model.BT.A2DP_Battery_Pct := View.Model.BT.Devices (I).Battery_Pct;
                     View.Model.BT.A2DP_Battery_Detail := View.Model.BT.Devices (I).Telemetry;
                     Found_N := True;
                     exit;
                  end if;
               end loop;
               if not Found_N then
                  View.Model.BT.A2DP_Sink_Name := M.BT_Format_Addr (Peer_Addr);
                  View.Model.BT.A2DP_Battery_Known := False;
                  View.Model.BT.A2DP_Battery_Pct := 0;
                  View.Model.BT.A2DP_Battery_Detail := M.Make_Line ("");
               end if;
            end;
         else
            View.Model.BT.A2DP_Sink_Name := M.Make_Line ("");
            View.Model.BT.A2DP_Battery_Known := False;
            View.Model.BT.A2DP_Battery_Pct := 0;
            View.Model.BT.A2DP_Battery_Detail := M.Make_Line ("");
         end if;
      else
         View.Model.BT.A2DP_Active := False;
         View.Model.BT.A2DP_Sink_Name := M.Make_Line ("");
         View.Model.BT.A2DP_Battery_Known := False;
         View.Model.BT.A2DP_Battery_Pct := 0;
         View.Model.BT.A2DP_Battery_Detail := M.Make_Line ("");
      end if;

      --  4. Stateless status bar projection: derive status purely from the
      --     authoritative Peer_Phase / Radio_State reported by bluetooth.svc.
      if View.Model.Active_Page = M.Page_Bluetooth and then not View.Model.Status_Is_Error then
         declare
            Found_Transient : Boolean := False;
         begin
            for I in 1 .. View.Model.BT.Total loop
               declare
                  Row  : M.BT_Device_Row renames View.Model.BT.Devices (I);
                  Name : constant String := M.Line_Text (Row.Name);
               begin
                  case Row.Phase is
                     when M.BT_Phase_Pairing =>
                        M.Set_Status (View.Model, "Pairing with " & Name & "...");
                        View.Model.BT.Radio_Busy := True;
                        Found_Transient := True;
                        exit;
                     when M.BT_Phase_Connecting =>
                        M.Set_Status (View.Model, "Connecting to " & Name & "...");
                        View.Model.BT.Radio_Busy := True;
                        Found_Transient := True;
                        exit;
                     when M.BT_Phase_Configuring_Audio =>
                        M.Set_Status (View.Model, "Setting up audio for " & Name & "...");
                        View.Model.BT.Radio_Busy := True;
                        Found_Transient := True;
                        exit;
                     when others =>
                        null;
                  end case;
               end;
            end loop;

            if not Found_Transient then
               if View.Model.BT.Scanning then
                  M.Set_Status (View.Model, "Scanning for Bluetooth devices...");
               elsif View.Model.BT.A2DP_Active and then View.Model.BT.A2DP_Sink_Name.Len > 0 then
                  M.Set_Status
                    (View.Model,
                     "Connected to " & M.Line_Text (View.Model.BT.A2DP_Sink_Name) & " (Bluetooth Audio active)");
               elsif not View.Model.BT.Powered then
                  M.Set_Status (View.Model, "Bluetooth disabled");
               else
                  M.Set_Status (View.Model, "Bluetooth ready");
               end if;
            end if;
         end;
      end if;
   end Refresh_Bluetooth;

   procedure BT_Send_Simple
     (Op       : CuBit.Bluetooth_Protocol.Op_Kind;
      Arg0     : Unsigned_64;
      Has_Arg  : Boolean;
      OK_Msg   : String;
      Fail_Msg : String)
   is
      package BTC renames CuBit.Bluetooth.Client;
      use type BTC.Outcome_Kind;
      Reply_W  : MessageWords;
      Out_Kind : BTC.Outcome_Kind;
   begin
      View.Model.Status_Is_Error := False;
      BTC.Call_Op
        (BT_Session,
         Op          => Op,
         Words       => [0 => (if Has_Arg then Arg0 else 0), others => 0],
         Word_Count  => (if Has_Arg then 1 else 0),
         Reply_Words => Reply_W,
         Outcome     => Out_Kind,
         Deadline_Ms => 1_500);
      pragma Unreferenced (Reply_W);
      if Out_Kind = BTC.Done then
         M.Set_Status (View.Model, OK_Msg);
      elsif Out_Kind = BTC.Service_Unavailable and then not BTC.Available (BT_Session) then
         M.Set_Status (View.Model, BTC.Describe (BTC.Service_Unavailable), Is_Error => True);
      else
         M.Set_Status (View.Model, Fail_Msg & ": " & BTC.Describe (Out_Kind), Is_Error => True);
      end if;
      Refresh_Bluetooth;
   end BT_Send_Simple;

   procedure Dispatch_Action (Act : V.Host_Action; Running : in out Boolean) is
      Accepted : Boolean := False;
   begin
      case Act is
         when V.Action_None =>
            null;
         when V.Action_Close =>
            Running := False;
         when V.Action_Apply_Page =>
            Apply_Active_Page;
         when V.Action_Detect_GeoIP =>
            SW.Submit ((Kind => SW.Job_Detect_GeoIP, others => <>), Accepted);
            if not Accepted then
               M.Apply_GeoIP_Result (View.Model, CuBit.Location.Default_Location, OK => False);
            end if;
         when V.Action_Refresh_Power =>
            SW.Submit ((Kind => SW.Job_Refresh_Power, others => <>), Accepted);
            if not Accepted then
               View.Model.Power_Busy := False;
            end if;
         when V.Action_Refresh_Snapshots =>
            SW.Submit ((Kind => SW.Job_Refresh_System, others => <>), Accepted);
            if not Accepted then
               View.Model.Snap_Busy := False;
            end if;
         when V.Action_Snapshot_Record =>
            SW.Submit ((Kind => SW.Job_Snapshot_Record, others => <>), Accepted);
            if not Accepted then
               View.Model.Snap_Busy := False;
            end if;
         when V.Action_Snapshot_Star =>
            SW.Submit
              ((Kind        => SW.Job_Snapshot_Star,
                Snap_Number => M.Selected_Snapshot_Number (View.Model),
                others      => <>),
               Accepted);
            if not Accepted then
               View.Model.Snap_Busy := False;
            end if;
         when V.Action_Snapshot_GC =>
            SW.Submit ((Kind => SW.Job_Snapshot_GC, others => <>), Accepted);
            if not Accepted then
               View.Model.Snap_Busy := False;
            end if;
         when V.Action_Save_Guest_Clipboard =>
            declare
               package GCP renames CuBit.Guest_Clipboard_Protocol;
               Out_G : CuBit.Settings.Change_Outcome;
            begin
               Startup.Settings.Guest_Clipboard_Mode.Write
                 (CuBit.Settings.To_Text (GCP.Mode_Text (View.Model.Guest_Clipboard_Mode)), Out_G);
               if Out_G = CuBit.Settings.Done then
                  M.Set_Status (View.Model, "VM guest clipboard: " &
                                GCP.Mode_Text (View.Model.Guest_Clipboard_Mode));
               else
                  M.Set_Status (View.Model, "Could not save guest.clipboard-mode", Is_Error => True);
               end if;
            end;
         when V.Action_Refresh_Interfaces =>
            Refresh_Interfaces (Force_Rescan => False);
         when V.Action_Rescan_Interfaces =>
            Refresh_Interfaces (Force_Rescan => True);
         when V.Action_Set_Default_Provider =>
            Set_Default_Selected_Provider;
         when V.Action_Refresh_Scenes =>
            Refresh_Display_Scenes;
            Refresh_Live_Display_Layout;
            Refresh_Output_Modes (Reset_Selection => False);
            M.Set_Status (View.Model, "Refreshed live displays, modes & saved scenes (" & Img (View.Model.Scene_Total) & ")");
         when V.Action_Refresh_Modes =>
            Refresh_Output_Modes (Reset_Selection => True);
            M.Set_Status (View.Model, "Refreshed display modes (" & Img (View.Model.Mode_Total) & ")");
         when V.Action_Apply_Mode =>
            Apply_Selected_Output_Mode;
         when V.Action_Keep_Mode =>
            Send_Mode_Trial_Decision (Desktop_Config_Notify.Keep_Mode);
         when V.Action_Revert_Mode =>
            Send_Mode_Trial_Decision (Desktop_Config_Notify.Revert_Mode);
         when V.Action_Toggle_Scene_Topology =>
            if View.Model.Scene_Selected in 1 .. View.Model.Scene_Total then
               declare
                  package DS renames CuBit.Display_Scenes;
                  use type DS.Topology_Kind;
                  Row  : M.Display_Scene_Row := View.Model.Scene_Rows (View.Model.Scene_Selected);
                  Buf  : DS.Encoded_Buffer;
                  Last : Natural := 0;
                  Out1 : CuBit.Settings.Change_Outcome;
               begin
                  Row.Scene.Topology :=
                    (if Row.Scene.Topology = DS.Mirror then DS.Extend else DS.Mirror);
                  declare
                     Ts : constant DS.Scene_Timestamp := Current_Scene_Timestamp;
                  begin
                     if Ts.Valid then
                        Row.Scene.Saved_At := Ts;
                     end if;
                  end;
                  DS.Encode (Row.Scene, Buf, Last);
                  if Last > 0 then
                     Startup.Settings.Desktop_Display_Scene.Write
                       (DS.Key_Text (Row.Key), CuBit.Settings.To_Text (Buf (1 .. Last)), Out1);
                     if Out1 = Done then
                        View.Model.Scene_Rows (View.Model.Scene_Selected) := Row;
                        if View.Model.Display_Live_Available
                          and then DS.Same_Key (Row.Key, View.Model.Active_Scene_Key)
                        then
                           View.Model.Pending_Mirror := Row.Scene.Topology = DS.Mirror;
                           View.Model.Applied_Mirror := View.Model.Pending_Mirror;
                        end if;
                        Notify_Desktop_Config_Changed;
                        M.Set_Status
                          (View.Model,
                           "Scene topology set to " &
                           (if Row.Scene.Topology = DS.Mirror then "Mirror" else "Extend"));
                     else
                        M.Set_Status (View.Model, "Could not update saved display scene", Is_Error => True);
                     end if;
                  end if;
               end;
            end if;
         when V.Action_Forget_Scene =>
            if View.Model.Scene_Selected in 1 .. View.Model.Scene_Total then
               declare
                  package DS renames CuBit.Display_Scenes;
                  Key_Str : constant String :=
                    DS.Key_Text (View.Model.Scene_Rows (View.Model.Scene_Selected).Key);
                  Out1    : CuBit.Settings.Change_Outcome;
               begin
                  Startup.Settings.Desktop_Display_Scene.Delete (Key_Str, Out1);
                  if Out1 = Done then
                     Refresh_Display_Scenes;
                     M.Set_Status (View.Model, "Forgot saved display scene " & Key_Str);
                  else
                     M.Set_Status (View.Model, "Could not delete saved display scene", Is_Error => True);
                  end if;
               end;
            end if;
         when V.Action_BT_Refresh =>
            View.Model.Status_Is_Error := False;
            Refresh_Bluetooth;
         when V.Action_BT_Toggle_Power =>
            declare
               Next_On : constant Boolean := not View.Model.BT.Powered;
            begin
               BT_Send_Simple
                 (CuBit.Bluetooth_Protocol.Kind_Set_Powered,
                  (if Next_On then 1 else 0),
                  Has_Arg  => True,
                  OK_Msg   => (if Next_On then "Bluetooth enabled" else "Bluetooth disabled"),
                  Fail_Msg => "Could not toggle Bluetooth radio power");
            end;
         when V.Action_BT_Toggle_Scan =>
            if View.Model.BT.Scanning then
               BT_Send_Simple
                 (CuBit.Bluetooth_Protocol.Kind_Stop_Scan, 0, Has_Arg => False,
                  OK_Msg   => "Bluetooth scan stopped",
                  Fail_Msg => "Could not stop Bluetooth scan");
            else
               BT_Send_Simple
                 (CuBit.Bluetooth_Protocol.Kind_Start_Scan, 0, Has_Arg => False,
                  OK_Msg   => "Scanning for Bluetooth devices...",
                  Fail_Msg => "Could not start Bluetooth scan");
            end if;
         when V.Action_BT_Pair =>
            if View.Model.BT.Selected in 1 .. View.Model.BT.Total then
               declare
                  Row : M.BT_Device_Row renames View.Model.BT.Devices (View.Model.BT.Selected);
               begin
                  BT_Send_Simple
                    (CuBit.Bluetooth_Protocol.Kind_Pair, Row.Addr_Packed, Has_Arg => True,
                     OK_Msg   => "Pairing with " & M.Line_Text (Row.Name) & "...",
                     Fail_Msg => "Pairing request rejected");
               end;
            end if;
         when V.Action_BT_Connect =>
            if View.Model.BT.Selected in 1 .. View.Model.BT.Total then
               declare
                  Row : M.BT_Device_Row renames View.Model.BT.Devices (View.Model.BT.Selected);
               begin
                  BT_Send_Simple
                    (CuBit.Bluetooth_Protocol.Kind_Connect, Row.Addr_Packed, Has_Arg => True,
                     OK_Msg   => "Connecting to " & M.Line_Text (Row.Name) & "...",
                     Fail_Msg => "Connection request rejected");
               end;
            end if;
         when V.Action_BT_Disconnect =>
            if View.Model.BT.Selected in 1 .. View.Model.BT.Total then
               declare
                  Row : M.BT_Device_Row renames View.Model.BT.Devices (View.Model.BT.Selected);
               begin
                  BT_Send_Simple
                    (CuBit.Bluetooth_Protocol.Kind_Disconnect, Row.Addr_Packed, Has_Arg => True,
                     OK_Msg   => "Disconnected " & M.Line_Text (Row.Name),
                     Fail_Msg => "Disconnect request failed");
               end;
            end if;
         when V.Action_BT_Forget =>
            if View.Model.BT.Selected in 1 .. View.Model.BT.Total then
               declare
                  Row : M.BT_Device_Row renames View.Model.BT.Devices (View.Model.BT.Selected);
               begin
                  BT_Send_Simple
                    (CuBit.Bluetooth_Protocol.Kind_Remove_Device, Row.Addr_Packed, Has_Arg => True,
                     OK_Msg   => "Forgot " & M.Line_Text (Row.Name),
                     Fail_Msg => "Could not forget Bluetooth device");
               end;
            end if;
         when V.Action_Preview_Screensaver | V.Action_Blank_Now | V.Action_Retrain_Displays =>
            declare
               package SP renames CuBit.Screen_Power;
               use type SP.Trigger_Sequence;
               Kind : constant SP.Trigger_Kind :=
                 (case Act is
                    when V.Action_Preview_Screensaver => SP.Trigger_Preview,
                    when V.Action_Blank_Now           => SP.Trigger_Blank_Now,
                    when others                       => SP.Trigger_Retrain_Now);
               Buf  : SP.Encoded_Buffer;
               Last : Natural := 0;
               Out1 : CuBit.Settings.Change_Outcome;
            begin
               --  On Preview, persist pending screensaver style first so the
               --  compositor previews the user's selected style immediately.
               if Act = V.Action_Preview_Screensaver then
                  SP.Encode_Policy (View.Model.Pending_Screen_Power, Buf, Last);
                  Startup.Settings.Power_Display.Write
                    ("policy", CuBit.Settings.To_Text (Buf (1 .. Last)), Out1);
                  if Out1 = Done then
                     View.Model.Applied_Screen_Power := View.Model.Pending_Screen_Power;
                  end if;
               end if;
               if View.Model.Power_Trigger_Seq < SP.Trigger_Sequence'Last then
                  View.Model.Power_Trigger_Seq := View.Model.Power_Trigger_Seq + 1;
               else
                  View.Model.Power_Trigger_Seq := 1;
               end if;
               SP.Encode_Trigger
                 ((Sequence => View.Model.Power_Trigger_Seq, Kind => Kind), Buf, Last);
               Startup.Settings.Power_Display.Write
                 ("action", CuBit.Settings.To_Text (Buf (1 .. Last)), Out1);
               if Out1 = Done then
                  Notify_Desktop_Config_Changed;
                  M.Set_Status
                    (View.Model,
                     (case Act is
                        when V.Action_Preview_Screensaver => "Requested screensaver preview",
                        when V.Action_Blank_Now           => "Requested immediate screen blank (DPMS)",
                        when others                       => "Requested display link retrain"));
               else
                  M.Set_Status (View.Model, "Could not send display power action", Is_Error => True);
               end if;
            end;
      end case;
   end Dispatch_Action;

   procedure Drain_Worker_Results (Redraw : out Boolean) is
      Res   : SW.Job_Result;
      Avail : Boolean := False;
   begin
      Redraw := False;
      loop
         SW.Take_Result (Res, Avail);
         exit when not Avail;
         Redraw := True;
         case Res.Kind is
            when SW.Job_None =>
               null;
            when SW.Job_Detect_GeoIP =>
               M.Apply_GeoIP_Result (View.Model, Res.Geo_Loc, Res.OK);
               if Res.OK then
                  Persist_Region_Settings;
               end if;
            when SW.Job_Refresh_Power =>
               View.Model.Power_Busy := False;
               View.Model.Power_Info := Res.Power;
               if Res.OK then
                  View.Model.Applied_Profile := Res.Profile;
               end if;
            when SW.Job_Set_Power_Profile =>
               View.Model.Power_Busy := False;
               View.Model.Power_Info := Res.Power;
               if Res.OK then
                  View.Model.Applied_Profile := Res.Profile;
               end if;
               if Res.Message.Len > 0 then
                  M.Set_Status (View.Model, M.Line_Text (Res.Message), Is_Error => not Res.OK);
               end if;
            when SW.Job_Refresh_System | SW.Job_Snapshot_Record
               | SW.Job_Snapshot_Star | SW.Job_Snapshot_GC =>
               View.Model.Snap_Busy := False;
               View.Model.Snap_Available := Res.Snap_Available;
               View.Model.Snap_Control := Res.Snap_Control;
               M.Set_Snapshots_Listing
                 (View.Model, Res.Snap_Text (1 .. Res.Snap_Text_Len), Res.Snap_Current);
               View.Model.Builder_Available := Res.Builder_Avail;
               View.Model.Builder_Ready := Res.Builder_Ready;
               if Res.Kind = SW.Job_Refresh_System then
                  View.Model.Builder_Status := Res.Message;
               elsif Res.Message.Len > 0 then
                  M.Set_Status (View.Model, M.Line_Text (Res.Message), Is_Error => not Res.OK);
               end if;
            when SW.Job_Init_Builder_Key =>
               View.Model.Builder_Available := Res.Builder_Avail;
               View.Model.Builder_Ready := Res.Builder_Ready;
               View.Model.Builder_Status := Res.Message;
               M.Set_Status (View.Model, M.Line_Text (Res.Message), Is_Error => not Res.OK);
         end case;
      end loop;
   end Drain_Worker_Results;

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      T0     : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
      C      : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (Win_Arg, Damage);
      Bounds : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Act    : V.Host_Action := V.Action_None;
   begin
      CuBit.UI.State.Begin_Frame (UI_St);
      CuBit.UI.Controls.Clear (Controls);
      V.Render (View, C, UI_St, Controls, Bounds, Damage, Colors, Act);
      CuBit.UI.State.Finish_Frame (UI_St);
      if Act /= V.Action_None then
         Pending_Action := Act;
      end if;
      CuBit.Metrics.Observe (Render_Series, CuBit.Monotonic.Microseconds - T0);
   end Render;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Handled  : Boolean := False;
      Act      : V.Host_Action := V.Action_None;
      Tip_Dmg  : CuBit.UI.Rect := (others => 0);
      Was_Open : constant Boolean := V.Dialog_Open (View);
      Now_Ms   : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      use type CuBit.UI.State.Widget_ID;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            Ch : constant CuBit.Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
         begin
            V.Dismiss_Tooltips (View, Tip_Dmg);
            Dirty := CuBit.UI.Union_Rect (Dirty, Tip_Dmg);
            if Was_Open then
               V.Handle_Key (View, Ch.Pressed, Ch.Modifiers, Handled, Act);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            elsif Ch.Pressed in CuBit.Keys.Enter | CuBit.Keys.Space
              and then UI_St.keyboardItem /= 0
              and then V.Is_Help_Control (CuBit.UI.Controls.Control_ID (UI_St.keyboardItem))
            then
               V.Request_Help_Activate (View, CuBit.UI.Controls.Control_ID (UI_St.keyboardItem));
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            else
               V.Handle_Key (View, Ch.Pressed, Ch.Modifiers, Handled, Act);
               if Act /= V.Action_None then
                  Dispatch_Action (Act, Running);
               end if;
               if Handled then
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               elsif UI_St.keyboardItem /= 0 then
                  V.Handle_Focus_Change
                    (View, Controls, CuBit.UI.Controls.Control_ID (UI_St.keyboardItem),
                     Now_Ms, Tip_Dmg);
                  Dirty := CuBit.UI.Union_Rect (Dirty, Tip_Dmg);
               end if;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_TEXT then
         if Event.payload0 in 32 .. 126 then
            V.Handle_Text (View, Character'Val (Natural (Event.payload0)), Handled);
            if Handled then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
         declare
            X : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
         begin
            V.Handle_Pointer_Move (View, Controls, X, Y, Now_Ms, Tip_Dmg);
            Dirty := CuBit.UI.Union_Rect (Dirty, Tip_Dmg);
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
         declare
            X : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
         begin
            V.Handle_Pointer_Button (View, Pressed => True, X => X, Y => Y,
                                     Handled => Handled, Damage => Tip_Dmg);
            Dirty := CuBit.UI.Union_Rect (Dirty, Tip_Dmg);
            if Handled then
               if Was_Open and then not V.Dialog_Open (View) then
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               end if;
            else
               declare
                  Hit : constant CuBit.UI.Controls.Control_ID :=
                    CuBit.UI.Controls.Hit (Controls, X, Y);
               begin
                  if Hit = 0 then
                     View.Text_Focus := V.Focus_None;
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  end if;
               end;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         declare
            X : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
         begin
            if Was_Open then
               V.Handle_Pointer_Button (View, Pressed => False, X => X, Y => Y,
                                        Handled => Handled, Damage => Tip_Dmg);
               Dirty := CuBit.UI.Union_Rect (Dirty, Tip_Dmg);
               if not V.Dialog_Open (View) then
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               end if;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         V.Dismiss_Tooltips (View, Tip_Dmg);
         Dirty := CuBit.UI.Union_Rect (Dirty, Tip_Dmg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      package DCN renames Desktop_Config_Notify;
      use type DCN.Mode_Trial_Status;
      Tip_Due : constant Unsigned_64 := V.Next_Tooltip_Deadline (View);
      Due     : Unsigned_64 := Tip_Due;
   begin
      if Pending_Action /= V.Action_None then
         return 1;
      end if;
      if View.Model.Mode_Trial_Status in DCN.Trial_Switching | DCN.Trial_Asking then
         declare
            Poll_Due : constant Unsigned_64 :=
              (if Mode_Poll_Next_Ms /= 0 then Mode_Poll_Next_Ms
               else CuBit.Monotonic.Milliseconds + 300);
         begin
            if Due = 0 or else Poll_Due < Due then
               Due := Poll_Due;
            end if;
         end;
      end if;
      if View.Model.Active_Page = M.Page_Bluetooth and then View.Model.BT.Available then
         declare
            BT_Due : constant Unsigned_64 :=
              (if BT_Next_Poll /= 0 then BT_Next_Poll else 1);
         begin
            if Due = 0 or else BT_Due < Due then
               Due := BT_Due;
            end if;
         end;
      end if;
      return Due;
   end Next_Deadline;

   procedure On_Work
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      package DCN renames Desktop_Config_Notify;
      use type DCN.Mode_Trial_Status;
      Redraw  : Boolean := False;
      Tip_Dmg : CuBit.UI.Rect := (others => 0);
      Now     : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      if Pending_Action /= V.Action_None then
         declare
            Act : constant V.Host_Action := Pending_Action;
         begin
            Pending_Action := V.Action_None;
            Dispatch_Action (Act, Running);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      end if;

      if View.Model.Mode_Trial_Status in DCN.Trial_Switching | DCN.Trial_Asking
        and then Now >= Mode_Poll_Next_Ms
      then
         declare
            Trial_Changed : Boolean := False;
         begin
            Mode_Poll_Next_Ms := Now + 350;
            Poll_Mode_Trial_Status (Trial_Changed);
            if Trial_Changed then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
         end;
      end if;

      if View.Model.Active_Page = M.Page_Bluetooth
        and then View.Model.BT.Available
        and then Now >= BT_Next_Poll
      then
         Refresh_Bluetooth;
         BT_Next_Poll := Now +
           (if View.Model.BT.Radio_Busy then 400
            else 1_500);
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;

      V.Tick_Tooltips (View, Now, Tip_Dmg);
      Dirty := CuBit.UI.Union_Rect (Dirty, Tip_Dmg);

      Drain_Worker_Results (Redraw);
      if Redraw then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end On_Work;

   procedure Run_App is new CuBit.UI.App.Run
     (ui            => UI_St,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Work,
      Activity_Wait => True,
      On_Activity   => On_Work);

   Announced      : Boolean := False;
   Open_Res       : CuBit.UI.App.Open_Result;
   Worker_Started : Boolean := False;
   Accepted       : Boolean := False;
   Win_Flags      : constant Unsigned_64 :=
     CuBit.UI.App.WINDOW_FLAG_DECORATED
     or CuBit.UI.App.WINDOW_FLAG_RESIZABLE
     or CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE
     or CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE
     or CuBit.UI.App.WINDOW_FLAG_CLOSEABLE;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("settings-app: starting System Settings" & LF);
   CuBit.Logging.Announce ("settings-app: started", Announced, Startup.Logstore);
   pragma Unreferenced (Announced);

   V.Initialize (View);
   Load_Initial_Settings;

   SW.Bind_Endpoints
     (TLS_EP        => Unwrap (Startup.Tls),
      Power_Prof_EP => Unwrap (Startup.Power_Profile),
      Power_Src_EP  => Unwrap (Startup.Power_Sources),
      Snap_Obs_EP   => Unwrap (Startup.Snapshots_Observer),
      Snap_Ctrl_EP  => Unwrap (Startup.Snapshots_Control),
      Secrets_EP    => Unwrap (Startup.Secrets));
   View.Model.GeoIP_Available := Startup.Tls.Present;
   Procmgr_EP := Unwrap (H.Startup.Optional_Endpoint_Named ("procmgr"));
   CuBit.Bluetooth.Client.Bind
     (BT_Session,
      Present   => Startup.Bluetooth.Present,
      Endpoint  => Unwrap (Startup.Bluetooth),
      Late_Name => "");
   CuBit.Memory_Loans.Create_Mapped (1, If_Loan_Buf, If_Loan_Ready);
   Refresh_Interfaces (Force_Rescan => False);
   Refresh_Bluetooth;
   SW.Start (Worker_Started);
   if Worker_Started then
      SW.Submit ((Kind => SW.Job_Refresh_Power, others => <>), Accepted);
      SW.Submit ((Kind => SW.Job_Refresh_System, others => <>), Accepted);
      pragma Unreferenced (Accepted);
   end if;

   CuBit.UI.App.Open
     (Win,
      width            => INITIAL_WIDTH,
      height           => INITIAL_HEIGHT,
      flags            => Win_Flags,
      Result           => Open_Res,
      title            => "Settings",
      protected_frames => True,
      minimum_width    => MIN_WIDTH,
      minimum_height   => MIN_HEIGHT);
   if Open_Res /= CuBit.UI.App.Opened then
      debugPrint ("settings-app: could not open window" & LF);
      SW.Stop;
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   Run_App (Win);
   SW.Stop;
   CuBit.Bluetooth.Client.Close (BT_Session);
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
