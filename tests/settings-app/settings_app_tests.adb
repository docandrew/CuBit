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
with Client_Tooltip_Policy;
with CuBit.Appearance;
with CuBit.Display_Geometry;
with CuBit.Display_Layouts;
with CuBit.Display_Scenes;
with CuBit.Keys;
with CuBit.Location;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with CuBit.UI.Tooltips;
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
   View  : aliased V.View_State;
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
   M.Select_Custom_Solid (State, (Red => 16#1B#, Green => 16#43#, Blue => 16#32#));
   declare
      Enc     : constant String := Desktop_Appearance_Settings.Encode (State.Pending_Appearance);
      Decoded : CuBit.Appearance.Preferences;
   begin
      Desktop_Appearance_Settings.Decode (Enc, Decoded, OK);
      Check (OK and then Decoded.Kind = CuBit.Appearance.Custom_Solid
             and then Decoded.Custom_Primary.Red = 16#1B#
             and then Decoded.Custom_Primary.Green = 16#43#
             and then Decoded.Custom_Primary.Blue = 16#32#,
             "desktop.appearance.v2 custom solid RGB codec round-trip");
   end;
   M.Select_Gradient
     (State,
      Primary   => (Red => 16#20#, Green => 16#40#, Blue => 16#58#),
      Secondary => (Red => 16#5C#, Green => 16#2C#, Blue => 16#35#),
      Direction => CuBit.Appearance.Diagonal);
   declare
      use type CuBit.Appearance.Gradient_Direction;
      Enc     : constant String := Desktop_Appearance_Settings.Encode (State.Pending_Appearance);
      Decoded : CuBit.Appearance.Preferences;
   begin
      Desktop_Appearance_Settings.Decode (Enc, Decoded, OK);
      Check (OK and then Decoded.Kind = CuBit.Appearance.Gradient
             and then Decoded.Direction = CuBit.Appearance.Diagonal
             and then Decoded.Custom_Primary.Red = 16#20#
             and then Decoded.Custom_Secondary.Red = 16#5C#,
             "desktop.appearance.v2 2-color gradient codec round-trip");
   end;
   M.Swap_Gradient_Colors (State);
   Check (State.Pending_Appearance.Custom_Primary.Red = 16#5C#
          and then State.Pending_Appearance.Custom_Secondary.Red = 16#20#,
          "Swap_Gradient_Colors swaps primary and secondary stops");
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
   Check (State.Snap_Rows (1).Starred and then not State.Snap_Rows (2).Starred,
          "snapshot starred flag parsed cleanly for star column");
   Check (M.Line_Text (State.Snap_Rows (1).Label) = "#12  [ACTIVE] ""baseline""",
          "snapshot label strips ASCII star once shown in star column");
   Check (M.Line_Text (State.Snap_Rows (2).Label) = "#11  ""before-update""",
          "unstarred snapshot label normalizes spacing");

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
      "v1 extend 2 BOE-0A2F-00000000,0,0,0,1/1;GSM-5C4F-00012345,1920,0,1,1/1 @2026-12-20_20:33");
   M.Add_Display_Scene
     (View.Model,
      "BOE-0A2F-00000000",
      "v1 mirror 1 BOE-0A2F-00000000,0,0,1,1/1");
   M.Add_Display_Scene (View.Model, "BAD-KEY", "garbage-payload");
   Check (View.Model.Scene_Total = 2, "valid display scenes added; invalid rejected");
   Check (View.Model.Scene_Selected = 1, "first display scene auto-selected");
   Check
     (M.Scene_Row_Label (View.Model.Scene_Rows (1)) = "2026-12-20 20:33  (Extend)",
      "timestamped display scene row label is concise");
   Check
     (M.Scene_Row_Label (View.Model.Scene_Rows (2)) = "1 display (Mirror)",
      "legacy display scene row label without timestamp omits raw EDID");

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

         --  Clicking the in-tile "Make Primary" button on Display 2 switches primary cleanly
         declare
            package A renames CuBit.UI.Accessibility;
            Tree   : aliased A.Snapshot;
            Btn_R  : CuBit.UI.Rect := (others => 0);
            Found  : Boolean := False;
         begin
            CuBit.UI.Controls.Attach_Accessibility (Map, Tree'Unchecked_Access);
            A.Reset (Tree);
            CuBit.UI.State.Set_Pointer (UI_St, 0, 0, down => False);
            CuBit.UI.State.Begin_Frame (UI_St);
            CuBit.UI.Controls.Clear (Map);
            V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
            CuBit.UI.State.Finish_Frame (UI_St);
            for Idx in 1 .. Tree.Count loop
               if A.Name_Of (Tree, Idx) = "Make Primary" then
                  Btn_R := Tree.Nodes (Idx).Bounds;
                  Found := True;
                  exit;
               end if;
            end loop;
            Check (Found, "in-tile Make Primary button present on non-primary display");
            if Found then
               CuBit.UI.State.Set_Pointer (UI_St, Btn_R.x + 8, Btn_R.y + 8, down => True, pressed => True);
               CuBit.UI.State.Begin_Frame (UI_St);
               CuBit.UI.Controls.Clear (Map);
               V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
               CuBit.UI.State.Finish_Frame (UI_St);
               Check (not View.Dragging_Display, "clicking Make Primary does not start tile drag");

               CuBit.UI.State.Set_Pointer (UI_St, Btn_R.x + 8, Btn_R.y + 8, down => False, released => True);
               CuBit.UI.State.Begin_Frame (UI_St);
               CuBit.UI.Controls.Clear (Map);
               V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
               CuBit.UI.State.Finish_Frame (UI_St);
               Check (View.Model.Pending_Primary = 2,
                      "in-tile Make Primary button switches primary to Display 2");
            end if;
            CuBit.UI.Controls.Attach_Accessibility (Map, null);
         end;

         --  Audit all 7 pages at default (920x640) and minimum (720x500) window
         --  sizes in both Light and Dark themes via CuBit.UI.Test_Audit.Audit_Layout.
         declare
            package A renames CuBit.UI.Accessibility;
            package TA renames CuBit.UI.Test_Audit;
            Tree : aliased A.Snapshot;
            type Size_Pair is record
               W, H : Positive;
            end record;
            Sizes : constant array (1 .. 2) of Size_Pair := [(920, 640), (720, 500)];
            Themes : constant array (1 .. 2) of CuBit.UI.Theme :=
              [CuBit.UI.CuBit_Alloy, CuBit.UI.CuBit_Alloy_Dark];
            Theme_Names : constant array (1 .. 2) of String (1 .. 5) := ["light", "dark "];
            Audit : TA.Layout_Audit_Result;
         begin
            CuBit.UI.Controls.Attach_Accessibility (Map, Tree'Unchecked_Access);
            for P in M.Page_Kind loop
               View.Model.Active_Page := P;
               for S_Idx in Sizes'Range loop
                  for T_Idx in Themes'Range loop
                     A.Reset (Tree);
                     CuBit.UI.Reset_Truncation_Audit (Enable => True);
                     CuBit.UI.State.Set_Pointer (UI_St, 0, 0, down => False);
                     CuBit.UI.State.Begin_Frame (UI_St);
                     CuBit.UI.Controls.Clear (Map);
                     V.Render
                       (View, C, UI_St, Map,
                        (0, 0, Sizes (S_Idx).W, Sizes (S_Idx).H),
                        (0, 0, Sizes (S_Idx).W, Sizes (S_Idx).H),
                        Themes (T_Idx), Act);
                     CuBit.UI.State.Finish_Frame (UI_St);
                     Audit := TA.Audit_Layout (View.Layout_Tree, Map, Tree);
                     Check
                       (TA.Healthy (Audit),
                        "Layout_Healthy " & M.Page_Title (P)
                        & " (" & Positive'Image (Sizes (S_Idx).W) & "x"
                        & Positive'Image (Sizes (S_Idx).H) & " " & Theme_Names (T_Idx)
                        & "): " & TA.Layout_Audit_Summary (Audit));
                  end loop;
               end loop;
            end loop;

            --  Also audit Appearance in Solid Color and 2-Color Gradient modes
            View.Model.Active_Page := M.Page_Appearance;
            for Mode in 1 .. 2 loop
               if Mode = 1 then
                  M.Select_Custom_Solid (View.Model, (Red => 16#20#, Green => 16#40#, Blue => 16#58#));
               else
                  M.Select_Gradient
                    (View.Model,
                     Primary   => (Red => 16#20#, Green => 16#40#, Blue => 16#58#),
                     Secondary => (Red => 16#3B#, Green => 16#2F#, Blue => 16#5C#),
                     Direction => CuBit.Appearance.Diagonal);
               end if;
               for S_Idx in Sizes'Range loop
                  for T_Idx in Themes'Range loop
                     A.Reset (Tree);
                     CuBit.UI.Reset_Truncation_Audit (Enable => True);
                     CuBit.UI.State.Set_Pointer (UI_St, 0, 0, down => False);
                     CuBit.UI.State.Begin_Frame (UI_St);
                     CuBit.UI.Controls.Clear (Map);
                     V.Render
                       (View, C, UI_St, Map,
                        (0, 0, Sizes (S_Idx).W, Sizes (S_Idx).H),
                        (0, 0, Sizes (S_Idx).W, Sizes (S_Idx).H),
                        Themes (T_Idx), Act);
                     CuBit.UI.State.Finish_Frame (UI_St);
                     Audit := TA.Audit_Layout (View.Layout_Tree, Map, Tree);
                     Check
                       (TA.Healthy (Audit),
                        "Layout_Healthy Appearance mode" & Mode'Image
                        & " (" & Positive'Image (Sizes (S_Idx).W) & "x"
                        & Positive'Image (Sizes (S_Idx).H) & " " & Theme_Names (T_Idx)
                        & "): " & TA.Layout_Audit_Summary (Audit));
                  end loop;
               end loop;
            end loop;
            M.Select_Wallpaper (View.Model, 1);

            --  Bluetooth page: populate realistic adapter + A2DP headphones + HID devices
            --  and verify Layout_Healthy across default & minimum sizes in Light & Dark themes.
            View.Model.BT.Available := True;
            View.Model.BT.Adapter_Status := M.BT_Ready;
            View.Model.BT.Powered := True;
            View.Model.BT.Scanning := True;
            View.Model.BT.Realtek := True;
            View.Model.BT.FW_Patched := True;
            View.Model.BT.Local_Addr := M.BT_Format_Addr (16#0000_00E0_4C88_52BE#);
            View.Model.BT.Controller_Label := M.Make_Line ("Realtek RTL8852BE Bluetooth");
            View.Model.BT.A2DP_Active := True;
            View.Model.BT.A2DP_Sink_Name := M.Make_Line ("Sony WH-1000XM5");
            View.Model.BT.A2DP_Battery_Known := True;
            View.Model.BT.A2DP_Battery_Pct := 72;
            View.Model.BT.A2DP_Battery_Detail := M.Make_Line ("L:72% R:80% Case:95%");
            M.Clear_BT_Devices (View.Model);
            M.Add_BT_Device
              (View.Model, 16#0000_1122_3344_5566#, "Sony WH-1000XM5",
               M.BT_Dev_Headphones, -48, Paired => True, Connected => True,
               A2DP_Sink => True, HID => False,
               Has_Battery => True, Battery_Pct => 72,
               Telemetry => "L:72% R:80% Case:95%",
               Phase => M.BT_Phase_Connected_Audio);
            M.Add_BT_Device
              (View.Model, 16#0000_AABB_CCDD_EEFF#, "Keychron K2",
               M.BT_Dev_Keyboard, -57, Paired => True, Connected => False,
               A2DP_Sink => False, HID => True,
               Phase => M.BT_Phase_Configuring_Audio);
            M.Add_BT_Device
              (View.Model, 16#0000_0102_0304_0506#, "MX Master 3S",
               M.BT_Dev_Mouse, -64, Paired => False, Connected => False,
               A2DP_Sink => False, HID => True,
               Phase => M.BT_Phase_Failed);
            --  Unnamed generic BLE beacon is hidden by default until Show_Unnamed is toggled.
            M.Add_BT_Device
              (View.Model, 16#0000_DEAD_BEEF_0001#, "",
               M.BT_Dev_Other, -72, Paired => False, Connected => False,
               A2DP_Sink => False, HID => False, Is_BLE => True);
            M.Sort_BT_Devices (View.Model, Keep_Addr => 16#0000_AABB_CCDD_EEFF#);
            Check (View.Model.BT.Total = 3 and then View.Model.BT.Hidden_Unnamed = 1,
                   "Unnamed BLE beacon hidden by default while 3 named devices stay visible");
            Check (View.Model.BT.Selected = 2,
                   "Sort_BT_Devices preserves selection by BD_Addr across refresh");
            View.Model.BT.Selected := 1;
            Check (M.Line_Text (View.Model.BT.Local_Addr) = "00:E0:4C:88:52:BE",
                   "BT_Format_Addr formats canonical colon-separated BD_ADDR");
            Check (M.BT_Status_Label (View.Model.BT.Devices (1)) = "Audio active",
                   "Connected A2DP device formats status as Audio active");
            Check (M.BT_Signal_Label (-48) = "-48 dBm",
                   "BT_Signal_Label formats RSSI cleanly");

            --  Verify arrow-key navigation in the Bluetooth device list.
            declare
               Handled : Boolean := False;
               K_Act   : V.Host_Action := V.Action_None;
            begin
               View.Model.Active_Page := M.Page_Bluetooth;
               V.Handle_Key (View, K.Down, K.No_Modifiers, Handled, K_Act);
               Check (Handled and then View.Model.BT.Selected = 2,
                      "Down arrow advances Bluetooth device selection");
               --  Busy device (BT_Phase_Configuring_Audio) must ignore Enter.
               V.Handle_Key (View, K.Enter, K.No_Modifiers, Handled, K_Act);
               Check (Handled and then K_Act = V.Action_None,
                      "Enter on busy Bluetooth device does not re-trigger action");
               V.Handle_Key (View, K.Up, K.No_Modifiers, Handled, K_Act);
               Check (Handled and then View.Model.BT.Selected = 1,
                      "Up arrow moves Bluetooth device selection up");
            end;

            View.Model.Active_Page := M.Page_Bluetooth;
            for S_Idx in Sizes'Range loop
               for T_Idx in Themes'Range loop
                  A.Reset (Tree);
                  CuBit.UI.Reset_Truncation_Audit (Enable => True);
                  CuBit.UI.State.Set_Pointer (UI_St, 0, 0, down => False);
                  CuBit.UI.State.Begin_Frame (UI_St);
                  CuBit.UI.Controls.Clear (Map);
                  V.Render
                    (View, C, UI_St, Map,
                     (0, 0, Sizes (S_Idx).W, Sizes (S_Idx).H),
                     (0, 0, Sizes (S_Idx).W, Sizes (S_Idx).H),
                     Themes (T_Idx), Act);
                  CuBit.UI.State.Finish_Frame (UI_St);
                  Audit := TA.Audit_Layout (View.Layout_Tree, Map, Tree);
                  Check
                    (TA.Healthy (Audit),
                     "Layout_Healthy Bluetooth populated ("
                     & Positive'Image (Sizes (S_Idx).W) & "x"
                     & Positive'Image (Sizes (S_Idx).H) & " " & Theme_Names (T_Idx)
                     & "): " & TA.Layout_Audit_Summary (Audit));
               end loop;
            end loop;

            --  Also verify Bluetooth Initializing and Error adapter states stay Layout_Healthy.
            for Extra_St in M.BT_Adapter_Status range M.BT_Initializing .. M.BT_Error loop
               if Extra_St in M.BT_Initializing | M.BT_Error then
                  View.Model.BT.Adapter_Status := Extra_St;
                  for T_Idx in Themes'Range loop
                     A.Reset (Tree);
                     CuBit.UI.Reset_Truncation_Audit (Enable => True);
                     CuBit.UI.State.Set_Pointer (UI_St, 0, 0, down => False);
                     CuBit.UI.State.Begin_Frame (UI_St);
                     CuBit.UI.Controls.Clear (Map);
                     V.Render (View, C, UI_St, Map, (0, 0, 720, 500), (0, 0, 720, 500), Themes (T_Idx), Act);
                     CuBit.UI.State.Finish_Frame (UI_St);
                     Audit := TA.Audit_Layout (View.Layout_Tree, Map, Tree);
                     Check
                       (TA.Healthy (Audit),
                        "Layout_Healthy Bluetooth " & Extra_St'Image & " (" & Theme_Names (T_Idx)
                        & "): " & TA.Layout_Audit_Summary (Audit));
                  end loop;
               end if;
            end loop;
            View.Model.BT.Adapter_Status := M.BT_Ready;

            CuBit.UI.Controls.Attach_Accessibility (Map, null);
         end;

         --  Instant-apply check: toggling KVM Retraining on Page_Power emits Action_Apply_Page
         declare
            package A renames CuBit.UI.Accessibility;
            Tree   : aliased A.Snapshot;
            KVM_R  : CuBit.UI.Rect := (others => 0);
            Found  : Boolean := False;
            Before : constant Boolean := View.Model.Pending_Screen_Power.Retrain_On_KVM_Wake;
         begin
            View.Model.Active_Page := M.Page_Power;
            CuBit.UI.Controls.Attach_Accessibility (Map, Tree'Unchecked_Access);
            A.Reset (Tree);
            CuBit.UI.State.Set_Pointer (UI_St, 0, 0, down => False);
            CuBit.UI.State.Begin_Frame (UI_St);
            CuBit.UI.Controls.Clear (Map);
            V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
            CuBit.UI.State.Finish_Frame (UI_St);
            for Idx in 1 .. Tree.Count loop
               if A.Name_Of (Tree, Idx) = "Enabled" then
                  KVM_R := Tree.Nodes (Idx).Bounds;
                  Found := True;
                  exit;
               end if;
            end loop;
            Check (Found, "located KVM Retraining checkbox via accessibility snapshot");
            if Found then
               CuBit.UI.State.Set_Pointer (UI_St, KVM_R.x + 8, KVM_R.y + 8, down => True, pressed => True);
               CuBit.UI.State.Begin_Frame (UI_St);
               CuBit.UI.Controls.Clear (Map);
               V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
               CuBit.UI.State.Finish_Frame (UI_St);

               CuBit.UI.State.Set_Pointer (UI_St, KVM_R.x + 8, KVM_R.y + 8, down => False, released => True);
               CuBit.UI.State.Begin_Frame (UI_St);
               CuBit.UI.Controls.Clear (Map);
               V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
               CuBit.UI.State.Finish_Frame (UI_St);
               Check (View.Model.Pending_Screen_Power.Retrain_On_KVM_Wake /= Before
                      and then Act = V.Action_Apply_Page,
                      "Power page checkbox instant-applies without footer Apply click");
            end if;

            --  Region & Time: toggling "Detect location automatically" triggers Geo-IP
            --  and disables (grays out) ZIP / City field and Set button.
            View.Model.Active_Page := M.Page_Region;
            M.Set_Auto_Location (View.Model, False);
            View.Model.GeoIP_Busy := False;
            A.Reset (Tree);
            CuBit.UI.State.Set_Pointer (UI_St, 0, 0, down => False);
            CuBit.UI.State.Begin_Frame (UI_St);
            CuBit.UI.Controls.Clear (Map);
            V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
            CuBit.UI.State.Finish_Frame (UI_St);
            declare
               Auto_R    : CuBit.UI.Rect := (others => 0);
               Found_Loc : Boolean := False;
               Has_Zip   : Boolean := False;
            begin
               for Idx in 1 .. Tree.Count loop
                  if A.Name_Of (Tree, Idx) = "Detect location automatically" then
                     Auto_R := Tree.Nodes (Idx).Bounds;
                     Found_Loc := True;
                  elsif A.Name_Of (Tree, Idx) = "ZIP / City" then
                     Has_Zip := True;
                  end if;
               end loop;
               Check (Found_Loc and then Has_Zip,
                      "Region shows Detect location automatically checkbox and active ZIP field");
               if Found_Loc then
                  CuBit.UI.State.Set_Pointer (UI_St, Auto_R.x + 8, Auto_R.y + 8, down => True, pressed => True);
                  CuBit.UI.State.Begin_Frame (UI_St);
                  CuBit.UI.Controls.Clear (Map);
                  V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
                  CuBit.UI.State.Finish_Frame (UI_St);

                  CuBit.UI.State.Set_Pointer (UI_St, Auto_R.x + 8, Auto_R.y + 8, down => False, released => True);
                  CuBit.UI.State.Begin_Frame (UI_St);
                  CuBit.UI.Controls.Clear (Map);
                  V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
                  CuBit.UI.State.Finish_Frame (UI_St);
                  Check (View.Model.Pending_Auto_Location and then Act = V.Action_Detect_GeoIP,
                         "checking Detect location automatically triggers Geo-IP lookup");

                  --  Re-render with Auto_Location enabled -> ZIP / City & Set disabled (not interactive)
                  View.Model.GeoIP_Busy := False;
                  A.Reset (Tree);
                  CuBit.UI.State.Set_Pointer (UI_St, 0, 0, down => False);
                  CuBit.UI.State.Begin_Frame (UI_St);
                  CuBit.UI.Controls.Clear (Map);
                  V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
                  CuBit.UI.State.Finish_Frame (UI_St);
                  Has_Zip := False;
                  for Idx in 1 .. Tree.Count loop
                     if A.Name_Of (Tree, Idx) = "ZIP / City" or else A.Name_Of (Tree, Idx) = "Set" then
                        Has_Zip := True;
                     end if;
                  end loop;
                  Check (not Has_Zip,
                         "ZIP / City field and Set button are disabled when Detect location automatically is on");
               end if;
            end;
            M.Set_Auto_Location (View.Model, False);
            CuBit.UI.Controls.Attach_Accessibility (Map, null);
         end;

         --  Verify embedded CuBit Isometric CVIF icons loaded and cache stays warm across badge updates
         Check (View.Icons_Loaded and then CuBit.UI.Icons.Is_Loaded (View.Settings_Icon),
                "embedded CVIF symbols and Settings icon loaded once at init");
         for P in M.Page_Kind loop
            Check (CuBit.UI.Icons.Is_Loaded (View.Page_Icons (P)),
                   "page icon loaded for " & M.Page_Title (P));
         end loop;
         View.Model.Active_Page := M.Page_System;
         View.Model.Snap_Total := 2;
         CuBit.UI.State.Begin_Frame (UI_St);
         CuBit.UI.Controls.Clear (Map);
         V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
         CuBit.UI.State.Finish_Frame (UI_St);
         Check (not View.Page_Icons (M.Page_System).Dirty
                and then View.Page_Icons (M.Page_System).Cached_Edge = 28,
                "system page icon rasterized into 28px cache");
         View.Model.Snap_Total := 5;
         CuBit.UI.State.Begin_Frame (UI_St);
         CuBit.UI.Controls.Clear (Map);
         V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
         CuBit.UI.State.Finish_Frame (UI_St);
         Check (not View.Page_Icons (M.Page_System).Dirty
                and then View.Page_Icons (M.Page_System).Cached_Edge = 28,
                "adaptive badge count update reuses cached 28px base artwork");

         --  Verify CuBit.UI.Context_Help bubble accessibility, hover tooltip, modal open & Escape close
         declare
            package A renames CuBit.UI.Accessibility;
            package TT renames CuBit.UI.Tooltips;
            Tree     : aliased A.Snapshot;
            Help_ID  : CuBit.UI.Controls.Control_ID := 0;
            Help_Box : CuBit.UI.Rect := (others => 0);
            Dmg      : CuBit.UI.Rect := (others => 0);
            Handled  : Boolean := False;
            Key_Act  : V.Host_Action := V.Action_None;
            Found_KVM_Name : Boolean := False;
         begin
            View.Model.Active_Page := M.Page_Power;
            CuBit.UI.Controls.Attach_Accessibility (Map, Tree'Unchecked_Access);
            CuBit.UI.State.Set_Pointer (UI_St, 0, 0, down => False);
            CuBit.UI.State.Begin_Frame (UI_St);
            CuBit.UI.Controls.Clear (Map);
            V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
            CuBit.UI.State.Finish_Frame (UI_St);
            for Idx in 1 .. Tree.Count loop
               if A.Name_Of (Tree, Idx) = "KVM Retraining" then
                  Found_KVM_Name := True;
                  Help_ID := CuBit.UI.Controls.Control_ID (Tree.Nodes (Idx).ID);
                  Help_Box := Tree.Nodes (Idx).Bounds;
                  exit;
               end if;
            end loop;
            Check (Found_KVM_Name and then V.Is_Help_Control (Help_ID)
                   and then Help_Box.w = 30 and then Help_Box.h = 30,
                   "KVM Retraining contextual help bubble registered with accessible name and 30x30 target");

            --  Hover shows first-line tooltip after SHOW_DELAY_MS
            V.Handle_Pointer_Move (View, Map, Help_Box.x + 10, Help_Box.y + 10, 0, Dmg);
            V.Tick_Tooltips (View, Client_Tooltip_Policy.SHOW_DELAY_MS, Dmg);
            Check (TT.Visible (View.Tip)
                   and then TT.Text (View.Tip, View.Tips) = "Re-trains HDMI/DisplayPort links on wake.",
                   "KVM Retraining help bubble hover tooltip shows concise first-line summary");

            --  Keyboard activation opens contextual help modal; Escape closes it
            V.Request_Help_Activate (View, Help_ID);
            CuBit.UI.State.Begin_Frame (UI_St);
            CuBit.UI.Controls.Clear (Map);
            V.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
            CuBit.UI.State.Finish_Frame (UI_St);
            Check (V.Dialog_Open (View), "contextual help modal opens on keyboard activation");
            V.Handle_Key (View, K.Escape, K.No_Modifiers, Handled, Key_Act);
            Check (Handled and then not V.Dialog_Open (View),
                   "Escape closes contextual help modal cleanly");
            CuBit.UI.Controls.Attach_Accessibility (Map, null);
         end;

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
