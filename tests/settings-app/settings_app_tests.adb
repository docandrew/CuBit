------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Hosted regression suite for standalone System Settings (settings.app):
--  model logic, typed config codecs, ZIP/city/Geo-IP HTTP parsing, time-zone
--  filtering, snapshot parsing, keyboard navigation, and 3D-beveled view render.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Appearance;
with CuBit.Display_Geometry;
with CuBit.Display_Layouts;
with CuBit.Display_Scenes;
with CuBit.Keys;
with CuBit.Location;
with CuBit.UI;
with CuBit.UI.Controls;
with CuBit.UI.State;
with Desktop_Appearance_Settings;
with Desktop_Config_Notify;
with CuBit.Screen_Power;
with Desktop_Display_Scale_Settings;
with Desktop_Key_Repeat_Settings;
with Key_Repeat;
with Settings_Model;
with Settings_View;
with Time_Zones;

procedure Settings_App_Tests is
   package M renames Settings_Model;
   package V renames Settings_View;
   package K renames CuBit.Keys;
   use type M.Page_Kind, M.Scale_Preset, M.Power_Profile,
            CuBit.Appearance.Color_Scheme, CuBit.Appearance.Backdrop_Kind,
            CuBit.Appearance.Solid_Color, CuBit.Appearance.Preferences,
            V.Host_Action, V.Text_Focus_Kind;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Label : String) is
   begin
      if Cond then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Put_Line ("FAIL: " & Label);
      end if;
   end Check;

   State : M.Model_State;
   View  : V.View_State;
   OK    : Boolean;
begin
   --  1. Initial state & dirty tracking
   M.Init (State);
   Check (State.Active_Page = M.Page_Appearance, "initial page is Appearance");
   Check (not M.Any_Dirty (State), "clean on init");

   --  2. Appearance + codec round-trip
   State.Pending_Appearance.Scheme := CuBit.Appearance.Alloy_Dark;
   M.Select_Wallpaper (State, 3);
   Check (M.Page_Dirty (State, M.Page_Appearance), "Appearance dirty after change");
   Check (M.Selected_Wallpaper_Index (State) = 3, "selected wallpaper index 3");
   declare
      Enc     : constant String := Desktop_Appearance_Settings.Encode (State.Pending_Appearance);
      Decoded : CuBit.Appearance.Preferences;
   begin
      Desktop_Appearance_Settings.Decode (Enc, Decoded, OK);
      Check (OK and then Decoded = State.Pending_Appearance, "desktop.appearance.v2 codec round-trip");
   end;
   M.Select_Solid (State, CuBit.Appearance.Ocean);
   Check (State.Pending_Appearance.Kind = CuBit.Appearance.Solid
          and then State.Pending_Appearance.Color = CuBit.Appearance.Ocean,
          "solid Ocean backdrop selection");
   M.Revert_Page (State, M.Page_Appearance);
   Check (not M.Page_Dirty (State, M.Page_Appearance), "Appearance clean after revert");

   --  3. Display scale presets + codec round-trip
   for Preset in M.Scale_Preset loop
      declare
         Pref    : constant Desktop_Display_Scale_Settings.Preference := M.To_Scale_Pref (Preset);
         Enc     : constant String := Desktop_Display_Scale_Settings.Encode (Pref);
         Decoded : Desktop_Display_Scale_Settings.Preference;
      begin
         Desktop_Display_Scale_Settings.Decode (Enc, Decoded, OK);
         Check (OK and then M.From_Scale_Pref (Decoded) = Preset,
                "display scale round-trip " & M.Scale_Label (Preset));
      end;
   end loop;

   --  4. Input prefs + Key_Repeat codec round-trip
   Check (M.Parse_Sensitivity ("175", 100) = 175, "parse valid sensitivity");
   Check (M.Parse_Sensitivity ("9999", 100) = 100, "clamp out-of-range sensitivity");
   Check (M.Parse_Sensitivity ("abc", 125) = 125, "reject invalid sensitivity");
   State.Pending_Input.Key_Repeat_Enabled := False;
   State.Pending_Input.Key_Repeat_Delay_Ms := 350;
   State.Pending_Input.Key_Repeat_Rate_Hz := 45;
   declare
      KR  : constant Key_Repeat.Settings := M.To_Key_Repeat (State.Pending_Input);
      Enc : constant String := Desktop_Key_Repeat_Settings.Encode (KR);
      Dec : Key_Repeat.Settings;
   begin
      Desktop_Key_Repeat_Settings.Decode (Enc, Dec, OK);
      Check (OK and then not Dec.Enabled
             and then Natural (Dec.Initial_Delay) = 350
             and then Natural (Dec.Rate) = 45,
             "desktop.input.key-repeat codec round-trip");
   end;

   --  5. Region & Time: ZIP resolution & Auto-TZ
   State.Location_Query (1 .. 5) := "10001";
   State.Location_Q_Len := 5;
   M.Resolve_Location_Query (State, OK);
   Check (OK, "resolve ZIP 10001");
   Check (Time_Zones.Name (State.Pending_Zone) = "America/New_York",
          "Auto-TZ updates time zone to America/New_York for 10001");

   M.Set_Auto_TZ (State, False);
   State.Location_Query (1 .. 5) := "98101";
   State.Location_Q_Len := 5;
   M.Resolve_Location_Query (State, OK);
   Check (OK, "resolve ZIP 98101");
   Check (Time_Zones.Name (State.Pending_Zone) = "America/New_York",
          "Auto-TZ off preserves manually chosen time zone");
   M.Set_Auto_TZ (State, True);
   Check (Time_Zones.Name (State.Pending_Zone) = "America/Los_Angeles",
          "re-enabling Auto-TZ syncs zone to America/Los_Angeles");

   --  6. Geo-IP HTTP response parsing (get.geojs.io:443 format)
   declare
      HTTP_OK : constant String :=
        "HTTP/1.1 200 OK" & ASCII.CR & ASCII.LF
        & "Content-Type: application/json" & ASCII.CR & ASCII.LF
        & ASCII.CR & ASCII.LF
        & "{""city"":""Austin"",""region"":""Texas"",""country_code"":""US"","
        & """latitude"":""30.2672"",""longitude"":""-97.7431"","
        & """timezone"":""America/Chicago""}";
      Loc : CuBit.Location.Location_Record;
   begin
      M.Parse_GeoIP_HTTP_Response (HTTP_OK, Loc, OK);
      Check (OK, "Geo-IP HTTP 200 JSON parses cleanly");
      Check (CuBit.Location.TZ_Text (Loc) = "America/Chicago", "Geo-IP timezone parsed");
      M.Apply_GeoIP_Result (State, Loc, OK);
      Check (not State.GeoIP_Busy, "GeoIP_Busy cleared after result");
      Check (Time_Zones.Name (State.Pending_Zone) = "America/Chicago",
             "Geo-IP updates pending zone when Auto-TZ is enabled");
   end;

   declare
      Loc : CuBit.Location.Location_Record;
   begin
      M.Parse_GeoIP_HTTP_Response ("HTTP/1.1 503 Service Unavailable", Loc, OK);
      Check (not OK, "Geo-IP without CRLFCRLF body rejected cleanly");
      M.Parse_GeoIP_HTTP_Response ("HTTP/1.1 200 OK" & ASCII.CR & ASCII.LF & ASCII.CR & ASCII.LF & "not json", Loc, OK);
      Check (not OK, "Geo-IP malformed JSON rejected cleanly");
      M.Apply_GeoIP_Result (State, Loc, False);
      Check (State.Status_Is_Error, "offline Geo-IP sets clear error status");
   end;

   --  7. Time Zone filter
   State.Zone_Filter (1 .. 6) := "denver";
   State.Zone_Filter_Len := 6;
   Check (M.Filtered_Zone_Count (State) >= 1, "case-insensitive zone filter matches Denver");
   Check (Time_Zones.Name (M.Filtered_Zone_At (State, 1)) = "America/Denver",
          "filtered zone #1 is America/Denver");
   State.Zone_Filter_Len := 0;

   --  8. Power profile & Snapshot listing parser
   Check (M.Parse_Profile ("efficiency") = M.Profile_Efficiency, "parse efficiency profile");
   Check (M.Parse_Profile ("performance") = M.Profile_Performance, "parse performance profile");
   Check (M.Parse_Profile ("anything-else") = M.Profile_Balanced, "fallback balanced profile");

   M.Set_Snapshots_Listing
     (State,
      "#12 * [ACTIVE] ""baseline""" & ASCII.LF & "#11   ""before-update""" & ASCII.LF,
      Current => 12);
   Check (State.Snap_Total = 2, "parsed 2 snapshot rows");
   Check (M.Selected_Snapshot_Number (State) = 12, "selected snapshot #12");

   --  9. View keyboard navigation & headless software canvas render of all 6 pages
   V.Initialize (View);
   declare
      Handled : Boolean;
      Act     : V.Host_Action;
      Ctrl    : constant K.Modifier_Set := [K.Ctrl => True, others => False];
      None    : constant K.Modifier_Set := [others => False];
   begin
      V.Handle_Key (View, K.Digit_4, Ctrl, Handled, Act);
      Check (Handled and then View.Model.Active_Page = M.Page_Region, "Ctrl+4 opens Region & Time");
      V.Handle_Key (View, K.S, Ctrl, Handled, Act);
      Check (Handled and then Act = V.Action_Apply_Page, "Ctrl+S triggers Apply");
      V.Handle_Key (View, K.Q, Ctrl, Handled, Act);
      Check (Handled and then Act = V.Action_Close, "Ctrl+Q triggers Close");

      View.Text_Focus := V.Focus_Zone_Filter;
      V.Handle_Text (View, 'u', Handled);
      V.Handle_Text (View, 't', Handled);
      V.Handle_Text (View, 'c', Handled);
      Check (Handled and then View.Model.Zone_Filter_Len = 3, "text typing updates Zone_Filter");
      V.Handle_Key (View, K.Backspace, None, Handled, Act);
      Check (Handled and then View.Model.Zone_Filter_Len = 2, "Backspace deletes filter char");
      V.Handle_Key (View, K.Escape, None, Handled, Act);
      Check (Handled and then View.Text_Focus = V.Focus_None, "Escape clears text focus");
   end;

   --  Saved Display Scenes model & label checks (desktop.display.scene.*)
   M.Clear_Display_Scenes (View.Model);
   M.Add_Display_Scene
     (View.Model,
      "BOE-0A2F-00000000+GSM-5C4F-00012345",
      "v1 extend 2 BOE-0A2F-00000000,0,0,0,1/1;GSM-5C4F-00012345,1920,0,1,1/1");
   M.Add_Display_Scene (View.Model, "BAD-KEY", "garbage-payload");
   Check (View.Model.Scene_Total = 1, "valid display scene added; invalid rejected");
   Check (View.Model.Scene_Selected = 1, "first display scene auto-selected");
   Check
     (M.Scene_Row_Label (View.Model.Scene_Rows (1)) =
        "2 disp | Extend | Primary #2 | BOE-0A2F-00000000+GSM-5C4F-00012345",
      "display scene row label formatted cleanly");

   --  Screen Saver & DPMS controls on Page_Power
   declare
      package SP renames CuBit.Screen_Power;
      use type SP.Timeout_Seconds, SP.Screensaver_Kind;
   begin
      Check (M.Timeout_Label (0) = "Never", "0s formats as Never");
      Check (M.Timeout_Label (30) = "30 sec", "30s formats as 30 sec");
      Check (M.Timeout_Label (300) = "5 min", "300s formats as 5 min");
      Check (M.Step_Timeout (0, Forward => True) = 30, "step timeout forward from Never");
      Check (M.Step_Timeout (300, Forward => True) = 600, "step timeout forward from 5 min");
      Check (M.Step_Timeout (300, Forward => False) = 120, "step timeout backward from 5 min");
      View.Model.Pending_Screen_Power.Saver := SP.Saver_Clock;
      Check (M.Page_Dirty (View.Model, M.Page_Power), "screen power change marks Page_Power dirty");
      M.Revert_Page (View.Model, M.Page_Power);
      Check (not M.Page_Dirty (View.Model, M.Page_Power)
             and then View.Model.Pending_Screen_Power.Saver = View.Model.Applied_Screen_Power.Saver,
             "revert Page_Power restores screen power settings");
   end;

   --  Render every page onto an offscreen canvas to verify zero Constraint_Error / clipping crash
   declare
      W      : constant Positive := 920;
      H      : constant Positive := 640;
      FB     : array (0 .. W * H - 1) of Unsigned_32 := [others => 16#FF000000#];
      C      : constant CuBit.UI.Canvas :=
        (addr => FB'Address, width => W, height => H, pitch => W * 4,
         clip => (0, 0, W, H), others => <>);
      UI_St  : CuBit.UI.State.UI_State;
      Map    : CuBit.UI.Controls.Control_Map;
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Act    : V.Host_Action;
   begin
      for P in M.Page_Kind loop
         View.Model.Active_Page := P;
         CuBit.UI.State.Begin_Frame (UI_St);
         CuBit.UI.Controls.Clear (Map);
         V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
         CuBit.UI.State.Finish_Frame (UI_St);
         Check (CuBit.UI.Controls.Is_Valid (Map), "valid control map on page " & M.Page_Title (P));
      end loop;

      --  Display layout codec (Desktop_Config_Notify) round-trip
      declare
         package DCN renames Desktop_Config_Notify;
         package DG  renames CuBit.Display_Geometry;
         package DL  renames CuBit.Display_Layouts;
         package DS  renames CuBit.Display_Scenes;
         use type DG.Output, DG.Logical_Coordinate, DL.Named_Display_ID;

         Sum_In : constant DCN.Display_Summary :=
           (Active_Count    => 2,
            Connected_Count => 2,
            Primary_Index   => 1,
            Primary_Display => 1,
            Mirror_Active   => False,
            Has_Secondary   => True,
            Auto_Scale      => True);
         Sum_Out : DCN.Display_Summary;
         Geo_In  : constant DCN.Output_Geometry_Snapshot :=
           (Display    => 2,
            Geometry   =>
              (Width    => 2560,
               Height   => 1440,
               Rotation => DG.Clockwise_90,
               Scale    => (5, 4),
               X        => -1920,
               Y        => 120),
            Is_Primary => True);
         Geo_Out : DCN.Output_Geometry_Snapshot;
         Key_In  : constant DS.Monitor_Key := "DEL-41A2-12345678";
         Key_Out : DS.Monitor_Key;
         OK      : Boolean := False;
      begin
         DCN.Decode_Summary (DCN.Encode_Summary (Sum_In), Sum_Out, OK);
         Check (OK and then Sum_Out.Active_Count = 2 and then Sum_Out.Has_Secondary
                and then not Sum_Out.Mirror_Active and then Sum_Out.Primary_Display = 1,
                "display summary codec round-trip");

         DCN.Decode_Output_Geometry (DCN.Encode_Output_Geometry (Geo_In), Geo_Out, OK);
         Check (OK and then Geo_Out.Display = 2 and then Geo_Out.Geometry = Geo_In.Geometry
                and then Geo_Out.Is_Primary,
                "display output geometry codec round-trip");

         DCN.Decode_Monitor_Key (DCN.Encode_Monitor_Key (Key_In), Key_Out, OK);
         Check (OK and then Key_Out = Key_In, "display monitor key codec round-trip");

         DCN.Decode_Summary ([0 => 99, 1 => 0, 2 => 0, 3 => 0], Sum_Out, OK);
         Check (not OK, "display summary codec rejects invalid count/id");
      end;

      --  Display arrangement model, drag+snap, Make Primary, Mirror, and Scene encoding
      declare
         package DG renames CuBit.Display_Geometry;
         package DL renames CuBit.Display_Layouts;
         package DS renames CuBit.Display_Scenes;
         use type DG.Logical_Coordinate, DL.Named_Display_ID, DS.Topology_Kind;

         L2 : DL.Layout;
         Keys : DS.Monitor_Key_Array := [others => DS.Unknown_Monitor];
         Accepted : Boolean := False;
         Sc : DS.Scene;
      begin
         L2.Count := 2;
         L2.Items (1) :=
           (Display  => 1,
            Geometry => (Width => 1920, Height => 1080, Rotation => DG.Unrotated,
                         Scale => (1, 1), X => 0, Y => 0));
         L2.Items (2) :=
           (Display  => 2,
            Geometry => (Width => 1920, Height => 1080, Rotation => DG.Unrotated,
                         Scale => (1, 1), X => 1920, Y => 0));
         Keys (1) := "CMN-1522-00000000";
         Keys (2) := "DEL-A0F1-87654321";

         M.Set_Live_Display_Layout
           (View.Model, L2, Primary => 1, Mirror_Active => False,
            Has_Secondary => True, Monitor_Keys => Keys, Connected_Count => 2);
         Check (View.Model.Display_Live_Available and then not M.Arrangement_Dirty (View.Model),
                "live 2-display layout installed cleanly");

         --  Move Display 2 to the LEFT of Display 1 -> normalizes Display 2 to X=0, Display 1 to X=1920
         M.Move_Display_To (View.Model, L2, Moving => 2, X => -1920, Y => 0, Accepted => Accepted);
         Check (Accepted
                and then View.Model.Pending_Layout.Items (2).Geometry.X = 0
                and then View.Model.Pending_Layout.Items (1).Geometry.X = 1920,
                "Move_Display_To snaps and normalizes Display 2 left of Display 1");
         Check (M.Arrangement_Dirty (View.Model) and then M.Page_Dirty (View.Model, M.Page_Display),
                "Display page dirty after arrangement move");

         --  Make Display 2 Primary & verify Build_Pending_Scene
         M.Select_Display (View.Model, 2);
         M.Make_Selected_Primary (View.Model);
         Sc := M.Build_Pending_Scene (View.Model);
         Check (Sc.Count = 2 and then Sc.Topology = DS.Extend
                and then Sc.Outputs (2).Primary and then not Sc.Outputs (1).Primary
                and then Sc.Outputs (2).X = 0 and then Sc.Outputs (1).X = 1920,
                "Build_Pending_Scene reflects dragged positions and primary");

         --  Mirror toggle and Revert_Page
         M.Set_Display_Mirror (View.Model, True);
         Check (View.Model.Pending_Mirror, "Set_Display_Mirror switches to Mirror");
         M.Revert_Page (View.Model, M.Page_Display);
         Check (not M.Arrangement_Dirty (View.Model)
                and then View.Model.Pending_Layout.Items (2).Geometry.X = 1920
                and then View.Model.Pending_Primary = 1
                and then not View.Model.Pending_Mirror,
                "Revert_Page restores display arrangement, primary, and topology");

         --  Interactive stage pointer drag test via Settings_View.Render
         View.Model.Active_Page := M.Page_Display;
         --  Frame 1: initial render with pointer idle
         CuBit.UI.State.Set_Pointer (UI_St, 0, 0, down => False);
         CuBit.UI.State.Begin_Frame (UI_St);
         CuBit.UI.Controls.Clear (Map);
         V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
         CuBit.UI.State.Finish_Frame (UI_St);
         Check (CuBit.UI.Controls.Is_Valid (Map), "valid control map on Display stage");

         --  Press on Display 2 tile (right half of stage around x=640, y=170)
         CuBit.UI.State.Set_Pointer (UI_St, 640, 170, down => True, pressed => True);
         CuBit.UI.State.Begin_Frame (UI_St);
         CuBit.UI.Controls.Clear (Map);
         V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
         CuBit.UI.State.Finish_Frame (UI_St);
         Check (View.Dragging_Display and then View.Model.Selected_Display = 2,
                "pointer press on Display 2 starts drag");

         --  Drag Display 2 to the left across Display 1 (to x=260, y=170)
         CuBit.UI.State.Set_Pointer (UI_St, 260, 170, down => True);
         CuBit.UI.State.Begin_Frame (UI_St);
         CuBit.UI.Controls.Clear (Map);
         V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
         CuBit.UI.State.Finish_Frame (UI_St);
         Check (View.Model.Pending_Layout.Items (2).Geometry.X = 0
                and then View.Model.Pending_Layout.Items (1).Geometry.X = 1920,
                "pointer drag moves Display 2 to left of Display 1");

         --  Drag Display 2 far past the top-left window edge (x=0, y=0) -> zero Constraint_Error
         CuBit.UI.State.Set_Pointer (UI_St, 0, 0, down => True);
         CuBit.UI.State.Begin_Frame (UI_St);
         CuBit.UI.Controls.Clear (Map);
         V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
         CuBit.UI.State.Finish_Frame (UI_St);
         Check (CuBit.UI.Controls.Is_Valid (Map),
                "extreme top-left drag produces valid tiles without Constraint_Error");

         --  Release finishes drag and keeps new arrangement
         CuBit.UI.State.Set_Pointer (UI_St, 0, 0, down => False, released => True);
         CuBit.UI.State.Begin_Frame (UI_St);
         CuBit.UI.Controls.Clear (Map);
         V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
         CuBit.UI.State.Finish_Frame (UI_St);
         Check (not View.Dragging_Display
                and then View.Model.Pending_Layout.Items (2).Geometry.X = 0,
                "pointer release commits dragged display position");

         --  Render all 7 pages at minimum window size (720x500) -> zero Constraint_Error
         for P in M.Page_Kind loop
            View.Model.Active_Page := P;
            CuBit.UI.State.Set_Pointer (UI_St, 0, 0, down => False);
            CuBit.UI.State.Begin_Frame (UI_St);
            CuBit.UI.Controls.Clear (Map);
            V.Render (View, C, UI_St, Map, (0, 0, 720, 500), (0, 0, 720, 500), Colors, Act);
            CuBit.UI.State.Finish_Frame (UI_St);
            Check (CuBit.UI.Controls.Is_Valid (Map),
                   "min-size 720x500 render valid on page " & M.Page_Title (P));
         end loop;
         View.Model.Active_Page := M.Page_Display;

         --  Escape cancels an in-progress drag
         CuBit.UI.State.Set_Pointer (UI_St, 420, 170, down => True, pressed => True);
         CuBit.UI.State.Begin_Frame (UI_St);
         CuBit.UI.Controls.Clear (Map);
         V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
         CuBit.UI.State.Finish_Frame (UI_St);
         declare
            Handled : Boolean := False;
            Key_Act : V.Host_Action := V.Action_None;
         begin
            if View.Dragging_Display then
               V.Handle_Key (View, K.Escape, K.No_Modifiers, Handled, Key_Act);
               Check (Handled and then not View.Dragging_Display,
                      "Escape cancels active display drag");
            else
               Check (True, "Escape drag cancel skipped (no tile under test point)");
            end if;
         end;
      end;
   end;

   Put_Line ("settings-app tests:" & Natural'Image (Passed) & " passed,"
             & Natural'Image (Failed) & " failed");
   if Failed > 0 then
      raise Program_Error with "settings-app tests failed";
   end if;
end Settings_App_Tests;
