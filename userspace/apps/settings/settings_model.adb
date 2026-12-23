------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Display_Arrangement;

package body Settings_Model with SPARK_Mode => On is
   use type CuBit.Appearance.Preferences, CuBit.Appearance.Backdrop_Kind,
            CuBit.Display_Layouts.Layout, CuBit.Display_Layouts.Named_Display_ID,
            CuBit.Location.Location_Record,
            CuBit.Locale.Locale_ID, CuBit.Locale.Keyboard_Layout,
            Time_Zones.Time_Zone;

   function Make_Line (S : String) return Short_Line is
      Res : Short_Line;
      N   : constant Natural := Natural'Min (S'Length, Max_Text_Len);
   begin
      Res.Len := N;
      if N > 0 then
         Res.Data (1 .. N) := S (S'First .. S'First + (N - 1));
      end if;
      return Res;
   end Make_Line;

   function Make_Prefixed_Line (Prefix, Suffix : String) return Short_Line
     with Pre => Prefix'Length <= Max_Text_Len
   is
      Res  : Short_Line;
      P_N  : constant Natural := Prefix'Length;
      Rem_N : constant Natural := Max_Text_Len - P_N;
      S_N  : constant Natural := Natural'Min (Suffix'Length, Rem_N);
   begin
      if P_N > 0 then
         Res.Data (1 .. P_N) := Prefix;
      end if;
      if S_N > 0 then
         Res.Data (P_N + 1 .. P_N + S_N) := Suffix (Suffix'First .. Suffix'First + (S_N - 1));
      end if;
      Res.Len := P_N + S_N;
      return Res;
   end Make_Prefixed_Line;

   function Wallpaper_Slug (Idx : Wallpaper_Index) return String is
     (case Idx is
        when 1  => "alloy-blueprint",
        when 2  => "orbital-astrolabe",
        when 3  => "solar-horizon",
        when 4  => "machined-topo",
        when 5  => "harmonic-wavefield",
        when 6  => "anodized-lattice",
        when 7  => "brushed-titanium",
        when 8  => "drafting-mist",
        when 9  => "drafting-topo",
        when 10 => "daylight-meridian");

   function Wallpaper_Label (Idx : Wallpaper_Index) return String is
     (case Idx is
        when 1  => "Alloy Blueprint",
        when 2  => "Orbital Astrolabe",
        when 3  => "Solar Horizon",
        when 4  => "Machined Topo",
        when 5  => "Harmonic Wavefield",
        when 6  => "Anodized Lattice",
        when 7  => "Brushed Titanium",
        when 8  => "Drafting Mist",
        when 9  => "Drafting Topo",
        when 10 => "Daylight Meridian");

   function Find_Wallpaper (Slug : String) return Natural is
   begin
      if Slug'Length = 0 then
         return 1;
      end if;
      for I in Wallpaper_Index loop
         if Wallpaper_Slug (I) = Slug then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Wallpaper;

   function Scale_Label (Preset : Scale_Preset) return String is
     (case Preset is
        when Scale_Auto => "Auto",
        when Scale_100  => "100%",
        when Scale_125  => "125%",
        when Scale_150  => "150%",
        when Scale_175  => "175%",
        when Scale_200  => "200%");

   function To_Scale_Pref (Preset : Scale_Preset) return Desktop_Display_Scale_Settings.Preference is
   begin
      case Preset is
         when Scale_Auto => return (Auto => True);
         when Scale_100  => return (Auto => False, Scale => (1, 1));
         when Scale_125  => return (Auto => False, Scale => (5, 4));
         when Scale_150  => return (Auto => False, Scale => (3, 2));
         when Scale_175  => return (Auto => False, Scale => (7, 4));
         when Scale_200  => return (Auto => False, Scale => (2, 1));
      end case;
   end To_Scale_Pref;

   function From_Scale_Pref (Pref : Desktop_Display_Scale_Settings.Preference) return Scale_Preset is
      Pct : Natural;
   begin
      if Pref.Auto then
         return Scale_Auto;
      end if;
      Pct := (Natural (Pref.Scale.Numerator) * 100) / Natural (Pref.Scale.Denominator);
      if Pct <= 112 then
         return Scale_100;
      elsif Pct <= 137 then
         return Scale_125;
      elsif Pct <= 162 then
         return Scale_150;
      elsif Pct <= 187 then
         return Scale_175;
      else
         return Scale_200;
      end if;
   end From_Scale_Pref;

   function To_Key_Repeat (Prefs : Input_Prefs) return Key_Repeat.Settings is
     ((Enabled       => Prefs.Key_Repeat_Enabled,
       Initial_Delay => Key_Repeat.Delay_Ms (Prefs.Key_Repeat_Delay_Ms),
       Rate          => Key_Repeat.Rate_Hz (Prefs.Key_Repeat_Rate_Hz)));

   function Parse_Sensitivity (Raw : String; Default : Sensitivity_Percent) return Sensitivity_Percent is
      Val : Natural := 0;
   begin
      if Raw'Length = 0 or else Raw'Length > 4 then
         return Default;
      end if;
      for Ch of Raw loop
         pragma Loop_Invariant (Val <= 10_009);
         if Ch not in '0' .. '9' then
            return Default;
         end if;
         if Val <= 1_000 then
            Val := Val * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
         else
            return Default;
         end if;
      end loop;
      if Val in Sensitivity_Percent then
         return Sensitivity_Percent (Val);
      end if;
      return Default;
   end Parse_Sensitivity;

   function Profile_Tag (P : Power_Profile) return String is
     (case P is
        when Profile_Efficiency  => "efficiency",
        when Profile_Balanced    => "balanced",
        when Profile_Performance => "performance");

   function Profile_Label (P : Power_Profile) return String is
     (case P is
        when Profile_Efficiency  => "Efficiency",
        when Profile_Balanced    => "Balanced",
        when Profile_Performance => "Performance");

   function Parse_Profile (Raw : String) return Power_Profile is
   begin
      if Raw = "efficiency" or else Raw = "Efficiency" then
         return Profile_Efficiency;
      elsif Raw = "performance" or else Raw = "Performance" then
         return Profile_Performance;
      else
         return Profile_Balanced;
      end if;
   end Parse_Profile;

   procedure Init (M : out Model_State) is
      Def_Loc : constant CuBit.Location.Location_Record := CuBit.Location.Default_Location;
      Seed    : constant String := CuBit.Location.Postal_Text (Def_Loc);
   begin
      M := (others => <>);
      M.Pending_Location := Def_Loc;
      M.Applied_Location := Def_Loc;
      if Seed'Length > 0 then
         M.Location_Q_Len := Natural'Min (Seed'Length, Max_Query_Len);
         M.Location_Query (1 .. M.Location_Q_Len) := Seed (Seed'First .. Seed'First + M.Location_Q_Len - 1);
      end if;
      M.Builder_Status := Make_Line ("Checking builder key...");
      M.Status_Message := Make_Line ("");
   end Init;

   function Trim_Image (N : Natural) return String
     with Post => Trim_Image'Result'First = 1 and then Trim_Image'Result'Length in 1 .. 10
   is
      Buf : String (1 .. 10) := [others => '0'];
      Pos : Positive range 1 .. 10 := 10;
      V   : Natural := N;
   begin
      if V = 0 then
         return "0";
      end if;
      while V > 0 loop
         pragma Loop_Variant (Decreases => V);
         Buf (Pos) := Character'Val (Character'Pos ('0') + (V mod 10));
         V := V / 10;
         exit when V = 0 or else Pos = 1;
         Pos := Pos - 1;
      end loop;
      declare
         Len : constant Positive range 1 .. 10 := 11 - Pos;
         Out_S : String (1 .. Len);
      begin
         Out_S := Buf (Pos .. 10);
         return Out_S;
      end;
   end Trim_Image;

   function Page_Title (P : Page_Kind) return String is
     (case P is
        when Page_Appearance => "Appearance",
        when Page_Display    => "Display",
        when Page_Input      => "Input",
        when Page_Region     => "Region & Time",
        when Page_Power      => "Power",
        when Page_Bluetooth  => "Bluetooth",
        when Page_System     => "System & Snapshots",
        when Page_Interfaces => "Default Services");

   function Activation_Label (Act, Idle_S : Natural) return String is
      Secs : constant String := Trim_Image (Idle_S);
   begin
      case Act is
         when 0      => return "Eager";
         when 1      => return "On-Demand (" & Secs & "s idle)";
         when 2      => return "Per-Caller";
         when others => return "Unknown";
      end case;
   end Activation_Label;

   function Purity_Label (Purity : Natural; Has_Net, Zone_Off : Boolean) return String is
   begin
      case Purity is
         when 0 => return "Pure Worker (Zero-Cap)";
         when 1 => return "Domain Local";
         when 2 =>
            if Zone_Off then
               return "Read-Only Feed (Offline -- TLS Stripped)";
            elsif Has_Net then
               return "Read-Only Feed (Networked)";
            else
               return "Read-Only Feed (Local)";
            end if;
         when 3 => return "Parameterized Proxy";
         when others => return "Unknown";
      end case;
   end Purity_Label;

   function Authority_Diff_Summary (Purity : Natural; Has_Net, Zone_Off : Boolean) return String is
   begin
      case Purity is
         when 0 =>
            return "Zero external capabilities -- pure computation only";
         when 1 =>
            return "Scoped to active Trust Domain -- zero outbound network";
         when 2 =>
            if Zone_Off then
               return "Offline zone policy -- network/TLS stripped by procmgr";
            elsif Has_Net then
               return "Fixed upstream feed only -- no caller-controlled URLs";
            else
               return "Local read-only feed -- no outbound network";
            end if;
         when 3 =>
            return "Parameterized external proxy -- requires explicit approval";
         when others =>
            return "Unclassified provider authority";
      end case;
   end Authority_Diff_Summary;

   function Arrangement_Dirty (M : Model_State) return Boolean is
     (M.Display_Live_Available
      and then (M.Pending_Layout /= M.Applied_Layout
                or else M.Pending_Primary /= M.Applied_Primary
                or else M.Pending_Mirror /= M.Applied_Mirror));

   function Live_Mode_Row (M : Model_State) return Mode_Row_Count is
     (if M.Mode_Current > 0 then M.Mode_Current
      elsif not M.Mode_Saved_Auto and then M.Mode_Saved > 0 then M.Mode_Saved
      else 0);

   function Mode_Dirty (M : Model_State) return Boolean is
     (M.Mode_Total > 0
      and then Mode_Row_Selectable (M, M.Mode_Selected)
      and then M.Mode_Selected /= Live_Mode_Row (M));

   function Page_Dirty (M : Model_State; P : Page_Kind) return Boolean is
   begin
      case P is
         when Page_Appearance =>
            return M.Pending_Appearance /= M.Applied_Appearance;
         when Page_Display =>
            return M.Pending_Scale /= M.Applied_Scale
              or else Arrangement_Dirty (M)
              or else Mode_Dirty (M);
         when Page_Input =>
            return M.Pending_Input /= M.Applied_Input;
         when Page_Region =>
            return M.Pending_Location /= M.Applied_Location
              or else M.Pending_Auto_Location /= M.Applied_Auto_Location
              or else M.Pending_Auto_TZ /= M.Applied_Auto_TZ
              or else M.Pending_Zone /= M.Applied_Zone
              or else M.Pending_Locale /= M.Applied_Locale
              or else M.Pending_Keyboard /= M.Applied_Keyboard;
         when Page_Power =>
            declare
               use type CuBit.Screen_Power.Policy;
            begin
               return M.Pending_Profile /= M.Applied_Profile
                 or else M.Pending_Screen_Power /= M.Applied_Screen_Power;
            end;
         when Page_Bluetooth | Page_System | Page_Interfaces =>
            return False;
      end case;
   end Page_Dirty;

   function Any_Dirty (M : Model_State) return Boolean is
   begin
      for P in Page_Kind loop
         if Page_Dirty (M, P) then
            return True;
         end if;
      end loop;
      return False;
   end Any_Dirty;

   procedure Revert_Page (M : in out Model_State; P : Page_Kind) is
   begin
      case P is
         when Page_Appearance =>
            M.Pending_Appearance := M.Applied_Appearance;
         when Page_Display =>
            M.Pending_Scale   := M.Applied_Scale;
            M.Pending_Layout  := M.Applied_Layout;
            M.Pending_Primary := M.Applied_Primary;
            M.Pending_Mirror  := M.Applied_Mirror;
            M.Mode_Selected   := Live_Mode_Row (M);
         when Page_Input =>
            M.Pending_Input := M.Applied_Input;
         when Page_Region =>
            declare
               Saved_Loc : constant CuBit.Location.Location_Record := M.Applied_Location;
               Saved_ATZ : constant Boolean := M.Applied_Auto_TZ;
            begin
               M.Pending_Zone := M.Applied_Zone;
               M.Pending_Locale := M.Applied_Locale;
               M.Pending_Keyboard := M.Applied_Keyboard;
               Set_Location_From_Config (M, Saved_Loc, Saved_ATZ);
            end;
         when Page_Power =>
            M.Pending_Profile      := M.Applied_Profile;
            M.Pending_Screen_Power := M.Applied_Screen_Power;
         when Page_Bluetooth | Page_System | Page_Interfaces =>
            null;
      end case;
      Set_Status (M, "Reverted " & Page_Title (P) & " changes");
   end Revert_Page;

   procedure Select_Wallpaper (M : in out Model_State; Idx : Wallpaper_Index) is
   begin
      M.Pending_Appearance.Kind := CuBit.Appearance.Image;
      M.Pending_Appearance.Image := CuBit.Appearance.To_Image_Name (Wallpaper_Slug (Idx));
   end Select_Wallpaper;

   procedure Select_Solid (M : in out Model_State; Color : CuBit.Appearance.Solid_Color) is
   begin
      M.Pending_Appearance.Kind := CuBit.Appearance.Solid;
      M.Pending_Appearance.Color := Color;
   end Select_Solid;

   procedure Select_Custom_Solid (M : in out Model_State; Color : CuBit.Appearance.RGB_Color) is
   begin
      M.Pending_Appearance.Kind := CuBit.Appearance.Custom_Solid;
      M.Pending_Appearance.Custom_Primary := Color;
   end Select_Custom_Solid;

   procedure Select_Gradient
     (M         : in out Model_State;
      Primary   : CuBit.Appearance.RGB_Color;
      Secondary : CuBit.Appearance.RGB_Color;
      Direction : CuBit.Appearance.Gradient_Direction)
   is
   begin
      M.Pending_Appearance.Kind := CuBit.Appearance.Gradient;
      M.Pending_Appearance.Custom_Primary := Primary;
      M.Pending_Appearance.Custom_Secondary := Secondary;
      M.Pending_Appearance.Direction := Direction;
   end Select_Gradient;

   procedure Swap_Gradient_Colors (M : in out Model_State) is
      Tmp : constant CuBit.Appearance.RGB_Color := M.Pending_Appearance.Custom_Primary;
   begin
      M.Pending_Appearance.Custom_Primary := M.Pending_Appearance.Custom_Secondary;
      M.Pending_Appearance.Custom_Secondary := Tmp;
   end Swap_Gradient_Colors;

   function Selected_Wallpaper_Index (M : Model_State) return Natural is
   begin
      if M.Pending_Appearance.Kind /= CuBit.Appearance.Image then
         return 0;
      end if;
      return Find_Wallpaper (CuBit.Appearance.Name (M.Pending_Appearance.Image));
   end Selected_Wallpaper_Index;

   procedure Set_Live_Display_Layout
     (M               : in out Model_State;
      Layout          : CuBit.Display_Layouts.Layout;
      Primary         : CuBit.Display_Layouts.Named_Display_ID;
      Mirror_Active   : Boolean;
      Has_Secondary   : Boolean;
      Monitor_Keys    : CuBit.Display_Scenes.Monitor_Key_Array;
      Connected_Count : CuBit.Display_Scenes.Scene_Output_Count)
   is
      package DS renames CuBit.Display_Scenes;
   begin
      M.Display_Live_Available := Layout.Count > 0;
      M.Pending_Layout         := Layout;
      M.Applied_Layout         := Layout;
      M.Pending_Primary        := Primary;
      M.Applied_Primary        := Primary;
      M.Pending_Mirror         := Mirror_Active;
      M.Applied_Mirror         := Mirror_Active;
      M.Has_Secondary_Display  := Has_Secondary;
      M.Display_Monitor_Keys   := Monitor_Keys;
      M.Display_Connected_Cnt  := Connected_Count;
      M.Active_Scene_Key       := DS.Make_Scene_Key (Monitor_Keys, Connected_Count);
      if Layout.Count = 0 then
         M.Selected_Display := 0;
      elsif M.Selected_Display = 0 or else M.Selected_Display > Layout.Count then
         M.Selected_Display := 1;
      end if;
   end Set_Live_Display_Layout;

   procedure Select_Display
     (M   : in out Model_State;
      Idx : CuBit.Display_Layouts.Viewport_Index)
   is
   begin
      if Idx <= M.Pending_Layout.Count then
         M.Selected_Display := Idx;
      end if;
   end Select_Display;

   procedure Make_Selected_Primary (M : in out Model_State) is
   begin
      if M.Selected_Display in 1 .. M.Pending_Layout.Count then
         M.Pending_Primary := M.Pending_Layout.Items (M.Selected_Display).Display;
      end if;
   end Make_Selected_Primary;

   procedure Set_Display_Mirror
     (M      : in out Model_State;
      Mirror : Boolean)
   is
   begin
      if M.Has_Secondary_Display then
         M.Pending_Mirror := Mirror;
      else
         M.Pending_Mirror := False;
      end if;
   end Set_Display_Mirror;

   procedure Move_Display_To
     (M        : in out Model_State;
      Base     : CuBit.Display_Layouts.Layout;
      Moving   : CuBit.Display_Layouts.Viewport_Index;
      X, Y     : CuBit.Display_Geometry.Output_Origin;
      Accepted : out Boolean)
   is
      Candidate : CuBit.Display_Layouts.Layout;
   begin
      Accepted := False;
      if Moving > Base.Count or else Base.Count < 2 or else M.Pending_Mirror then
         return;
      end if;
      CuBit.Display_Arrangement.Move (Base, Moving, X, Y, Candidate, Accepted);
      if Accepted then
         M.Pending_Layout := Candidate;
      end if;
   end Move_Display_To;

   function Build_Pending_Scene (M : Model_State) return CuBit.Display_Scenes.Scene is
      package DS renames CuBit.Display_Scenes;
      package DG renames CuBit.Display_Geometry;
      Res   : DS.Scene :=
        (Topology => (if M.Pending_Mirror then DS.Mirror else DS.Extend),
         Count    => 0,
         Outputs  => [others => <>],
         Saved_At => DS.No_Timestamp);
      Pref  : constant Desktop_Display_Scale_Settings.Preference :=
        To_Scale_Pref (M.Pending_Scale);
   begin
      --  When switching Mirror -> Extend while desktopLayout currently has 1
      --  output, preserve the previously saved multi-output coordinates if any.
      if not M.Pending_Mirror and then M.Applied_Mirror
        and then M.Pending_Layout.Count < M.Display_Connected_Cnt
      then
         for I in 1 .. M.Scene_Total loop
            if DS.Same_Key (M.Scene_Rows (I).Key, M.Active_Scene_Key)
              and then M.Scene_Rows (I).Scene.Count = M.Display_Connected_Cnt
            then
               Res := M.Scene_Rows (I).Scene;
               Res.Topology := DS.Extend;
               return Res;
            end if;
         end loop;
      end if;

      for I in 1 .. Natural'Min (M.Pending_Layout.Count, DS.Max_Scene_Outputs) loop
         pragma Loop_Invariant (Res.Count = I - 1);
         declare
            G  : DG.Output renames M.Pending_Layout.Items (I).Geometry;
            SN : constant DS.Scale_Num_Value :=
              (if not Pref.Auto then DS.Scale_Num_Value (Positive'Min (8, Positive (Pref.Scale.Numerator)))
               else DS.Scale_Num_Value (Positive'Min (8, Positive (G.Scale.Numerator))));
            SD : constant DS.Scale_Den_Value :=
              (if not Pref.Auto then DS.Scale_Den_Value (Positive'Min (4, Positive (Pref.Scale.Denominator)))
               else DS.Scale_Den_Value (Positive'Min (4, Positive (G.Scale.Denominator))));
            CX : constant DS.Coord_Value :=
              DS.Coord_Value (Integer'Max (-32_768, Integer'Min (32_767, Integer (G.X))));
            CY : constant DS.Coord_Value :=
              DS.Coord_Value (Integer'Max (-32_768, Integer'Min (32_767, Integer (G.Y))));
            MK : constant DS.Monitor_Key :=
              (if I <= M.Display_Connected_Cnt then M.Display_Monitor_Keys (I)
               else DS.Slot_Monitor_Key (I - 1));
         begin
            Res.Count := Res.Count + 1;
            Res.Outputs (Res.Count) :=
              (Key       => MK,
               X         => CX,
               Y         => CY,
               Primary   => M.Pending_Layout.Items (I).Display = M.Pending_Primary,
               Scale_Num => SN,
               Scale_Den => SD);
         end;
      end loop;

      --  If a secondary monitor is connected (e.g. mirrored), ensure the scene
      --  still lists all connected monitors so Mirror -> Extend restores cleanly.
      if Res.Count < M.Display_Connected_Cnt and then Res.Count > 0 then
         declare
            First_B   : constant DG.Logical_Rectangle :=
              DG.Bounds (M.Pending_Layout.Items (1).Geometry);
            Step_W    : constant Long_Long_Integer :=
              Long_Long_Integer'Max
                (0, Long_Long_Integer (First_B.Right) - Long_Long_Integer (First_B.Left));
            Next_X    : Long_Long_Integer :=
              Long_Long_Integer'Max (0, Long_Long_Integer'Min (32_767, Long_Long_Integer (First_B.Right)));
            Start_Cnt : constant DS.Scene_Output_Count := Res.Count;
         begin
            for I in Start_Cnt + 1 .. M.Display_Connected_Cnt loop
               pragma Loop_Invariant (Res.Count = I - 1 and then Next_X in 0 .. 32_767);
               Res.Count := Res.Count + 1;
               Res.Outputs (Res.Count) :=
                 (Key       => M.Display_Monitor_Keys (I),
                  X         => DS.Coord_Value (Next_X),
                  Y         => 0,
                  Primary   => False,
                  Scale_Num => Res.Outputs (1).Scale_Num,
                  Scale_Den => Res.Outputs (1).Scale_Den);
               Next_X := Long_Long_Integer'Min (32_767, Next_X + Long_Long_Integer'Min (32_767, Step_W));
            end loop;
         end;
      end if;
      return Res;
   end Build_Pending_Scene;

   function Selected_Display_Summary (M : Model_State) return String is
   begin
      if not M.Display_Live_Available or else M.Pending_Layout.Count = 0 then
         return "Live display layout unavailable";
      end if;
      if M.Pending_Mirror and then M.Has_Secondary_Display then
         declare
            G : CuBit.Display_Geometry.Output renames M.Pending_Layout.Items (1).Geometry;
         begin
            return "Display 1 + 2 (" & Trim_Image (Natural (G.Width)) & "x"
              & Trim_Image (Natural (G.Height)) & ", Mirrored)";
         end;
      end if;
      declare
         Idx : constant CuBit.Display_Layouts.Viewport_Index :=
           (if M.Selected_Display in 1 .. M.Pending_Layout.Count
            then M.Selected_Display else 1);
         G   : CuBit.Display_Geometry.Output renames M.Pending_Layout.Items (Idx).Geometry;
         Is_P : constant Boolean := M.Pending_Layout.Items (Idx).Display = M.Pending_Primary;
      begin
         return "Display " & Trim_Image (Idx) & " ("
           & Trim_Image (Natural (G.Width)) & "x" & Trim_Image (Natural (G.Height))
           & (if Is_P then ", Primary)" else ")");
      end;
   end Selected_Display_Summary;

   procedure Set_Location_From_Config
     (M       : in out Model_State;
      Loc     : CuBit.Location.Location_Record;
      Auto_TZ : Boolean)
   is
      use type CuBit.Location.Location_Source;
      Seed : constant String :=
        (if Loc.Postal_Len > 0 then CuBit.Location.Postal_Text (Loc)
         else CuBit.Location.Name_Text (Loc));
      N : constant Natural := Natural'Min (Seed'Length, Max_Query_Len);
      Auto_Loc : constant Boolean := Loc.Source = CuBit.Location.Source_GeoIP;
   begin
      M.Pending_Location := Loc;
      M.Applied_Location := Loc;
      M.Pending_Auto_Location := Auto_Loc;
      M.Applied_Auto_Location := Auto_Loc;
      M.Pending_Auto_TZ := Auto_TZ;
      M.Applied_Auto_TZ := Auto_TZ;
      M.Location_Query := [others => ' '];
      if N > 0 then
         M.Location_Query (1 .. N) := Seed (Seed'First .. Seed'First + N - 1);
      end if;
      M.Location_Q_Len := N;
      M.Location_Status := Make_Line ("");
   end Set_Location_From_Config;

   procedure Sync_Zone_To_Location (M : in out Model_State) is
      Matched : Time_Zones.Time_Zone;
      Found   : Boolean;
   begin
      if not M.Pending_Auto_TZ then
         return;
      end if;
      Time_Zones.Find (CuBit.Location.TZ_Text (M.Pending_Location), Matched, Found);
      if Found then
         M.Pending_Zone := Matched;
      end if;
   end Sync_Zone_To_Location;

   procedure Resolve_Location_Query (M : in out Model_State; OK : out Boolean) is
      Query : constant String := M.Location_Query (1 .. M.Location_Q_Len);
      Loc   : CuBit.Location.Location_Record;
   begin
      OK := False;
      if Query'Length = 0 then
         M.Location_Status := Make_Line ("Enter a 5-digit US ZIP, city name, or ICAO (e.g. KDEN)");
         return;
      end if;
      CuBit.Location.Resolve_Query (Query, Loc, OK);
      if OK then
         M.Pending_Location := Loc;
         Sync_Zone_To_Location (M);
         M.Location_Status := Make_Prefixed_Line ("Resolved: ", CuBit.Location.Summary (Loc));
      else
         M.Location_Status := Make_Line ("Could not resolve '" & Query & "' - try a ZIP or major city");
      end if;
   end Resolve_Location_Query;

   procedure Apply_GeoIP_Result
     (M   : in out Model_State;
      Loc : CuBit.Location.Location_Record;
      OK  : Boolean)
   is
   begin
      M.GeoIP_Busy := False;
      if OK then
         M.Pending_Location := Loc;
         M.Pending_Auto_Location := True;
         declare
            Seed : constant String :=
              (if Loc.Postal_Len > 0 then CuBit.Location.Postal_Text (Loc)
               else CuBit.Location.Name_Text (Loc));
            N : constant Natural := Natural'Min (Seed'Length, Max_Query_Len);
         begin
            M.Location_Query := [others => ' '];
            if N > 0 then
               M.Location_Query (1 .. N) := Seed (Seed'First .. Seed'First + N - 1);
            end if;
            M.Location_Q_Len := N;
         end;
         Sync_Zone_To_Location (M);
         M.Location_Status := Make_Prefixed_Line ("Geo-IP detected: ", CuBit.Location.Summary (Loc));
         Set_Status (M, "Detected " & CuBit.Location.Name_Text (Loc) & " via Geo-IP");
      else
         M.Location_Status := Make_Line ("Geo-IP unavailable (offline) - uncheck automatic location to enter a ZIP");
         Set_Status (M, "Geo-IP lookup unavailable (offline)", Is_Error => True);
      end if;
   end Apply_GeoIP_Result;

   procedure Set_Auto_Location (M : in out Model_State; Enabled : Boolean) is
      use type CuBit.Location.Location_Source;
   begin
      M.Pending_Auto_Location := Enabled;
      if not Enabled and then M.Pending_Location.Source = CuBit.Location.Source_GeoIP then
         M.Pending_Location.Source := CuBit.Location.Source_Manual;
      end if;
   end Set_Auto_Location;

   procedure Set_Auto_TZ (M : in out Model_State; Enabled : Boolean) is
   begin
      M.Pending_Auto_TZ := Enabled;
      if Enabled then
         Sync_Zone_To_Location (M);
      end if;
   end Set_Auto_TZ;

   function To_Lower (Ch : Character) return Character is
     (if Ch in 'A' .. 'Z' then Character'Val (Character'Pos (Ch) + 32) else Ch);

   function Zone_Matches_Filter (Zone : Time_Zones.Time_Zone; Filter : String) return Boolean is
      Name : constant String := Time_Zones.Name (Zone);
   begin
      if Filter'Length = 0 then
         return True;
      end if;
      if Filter'Length > Name'Length then
         return False;
      end if;
      for Start in Name'First .. Name'Last - Filter'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for Offset in 0 .. Filter'Length - 1 loop
               if To_Lower (Name (Start + Offset)) /= To_Lower (Filter (Filter'First + Offset)) then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Zone_Matches_Filter;

   Zone_Total : constant Positive :=
     Time_Zones.Time_Zone'Pos (Time_Zones.Time_Zone'Last) + 1;

   function Filtered_Zone_Count (M : Model_State) return Natural is
      Filter : constant String := M.Zone_Filter (1 .. M.Zone_Filter_Len);
      Count  : Natural := 0;
   begin
      if Filter'Length = 0 then
         return Zone_Total;
      end if;
      for Z in Time_Zones.Time_Zone loop
         pragma Loop_Invariant (Count <= Time_Zones.Time_Zone'Pos (Z));
         if Zone_Matches_Filter (Z, Filter) then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Filtered_Zone_Count;

   function Filtered_Zone_At (M : Model_State; Position : Positive) return Time_Zones.Time_Zone is
      Filter : constant String := M.Zone_Filter (1 .. M.Zone_Filter_Len);
      Seen   : Natural := 0;
   begin
      if Filter'Length = 0 then
         if Position <= Zone_Total then
            return Time_Zones.Time_Zone'Val (Position - 1);
         end if;
         return Time_Zones.Zone_UTC;
      end if;
      for Z in Time_Zones.Time_Zone loop
         pragma Loop_Invariant (Seen <= Time_Zones.Time_Zone'Pos (Z));
         if Zone_Matches_Filter (Z, Filter) then
            Seen := Seen + 1;
            if Seen = Position then
               return Z;
            end if;
         end if;
      end loop;
      return Time_Zones.Zone_UTC;
   end Filtered_Zone_At;

   function Filtered_Zone_Position (M : Model_State; Zone : Time_Zones.Time_Zone) return Natural is
      Filter : constant String := M.Zone_Filter (1 .. M.Zone_Filter_Len);
      Seen   : Natural := 0;
   begin
      if Filter'Length = 0 then
         return Time_Zones.Time_Zone'Pos (Zone) + 1;
      end if;
      for Z in Time_Zones.Time_Zone loop
         pragma Loop_Invariant (Seen <= Time_Zones.Time_Zone'Pos (Z));
         if Zone_Matches_Filter (Z, Filter) then
            Seen := Seen + 1;
            if Z = Zone then
               return Seen;
            end if;
         end if;
      end loop;
      return 0;
   end Filtered_Zone_Position;

   procedure Set_Snapshots_Listing
     (M       : in out Model_State;
      Listing : String;
      Current : Natural)
   is
      Pos   : Positive;
      Done  : Boolean := False;
      Count : Snap_Count := 0;
   begin
      M.Snap_Current := Current;
      M.Snap_Total := 0;
      if Listing'Length = 0 then
         M.Snap_Selected := 0;
         M.Snap_Scroll := 0;
         return;
      end if;
      Pos := Listing'First;
      while not Done and then Count < Max_Snapshots loop
         pragma Loop_Invariant (Pos in Listing'Range);
         pragma Loop_Variant (Decreases => (if Done then 0 else 1), Increases => Pos);
         declare
            Line_Start : constant Positive := Pos;
            Line_Last  : Natural := 0;
            Cur        : Positive := Pos;
         begin
            loop
               pragma Loop_Invariant
                 (Cur in Line_Start .. Listing'Last
                  and then (Line_Last = 0 or else Line_Last in Line_Start .. Cur));
               pragma Loop_Variant (Increases => Cur);
               if Listing (Cur) = ASCII.LF or else Listing (Cur) = ASCII.CR then
                  exit;
               end if;
               Line_Last := Cur;
               if Cur = Listing'Last then
                  Done := True;
                  exit;
               end if;
               Cur := Cur + 1;
            end loop;

            if Line_Last >= Line_Start then
               declare
                  Line : constant String := Listing (Line_Start .. Line_Last);
                  Num  : Natural := 0;
                  I    : Positive := Line'First;
                  Have : Boolean := True;
               begin
                  loop
                     pragma Loop_Invariant (I in Line'Range);
                     pragma Loop_Variant (Increases => I);
                     exit when Line (I) not in ' ' | '#';
                     if I = Line'Last then
                        Have := False;
                        exit;
                     end if;
                     I := I + 1;
                  end loop;
                  if Have then
                     loop
                        pragma Loop_Invariant (I in Line'Range and then Num <= 1_000_000);
                        pragma Loop_Variant (Increases => I);
                        exit when Line (I) not in '0' .. '9';
                        if Num < 100_000 then
                           Num := Num * 10 + (Character'Pos (Line (I)) - Character'Pos ('0'));
                        end if;
                        exit when I = Line'Last;
                        I := I + 1;
                     end loop;
                  end if;
                  if Num > 0 then
                     declare
                        Is_Starred : Boolean := False;
                        Rest_Start : Natural := I;
                        Clean      : String (1 .. Max_Text_Len) := [others => ' '];
                        Clean_Len  : Natural := 0;

                        procedure Append_Clean (S : String) is
                           K : constant Natural := Natural'Min (S'Length, Clean'Length - Clean_Len);
                        begin
                           if K > 0 then
                              Clean (Clean_Len + 1 .. Clean_Len + K) := S (S'First .. S'First + K - 1);
                              Clean_Len := Clean_Len + K;
                           end if;
                        end Append_Clean;
                     begin
                        if I <= Line'Last and then Line (I) in '0' .. '9' then
                           Rest_Start := I + 1;
                        end if;
                        while Rest_Start <= Line'Last and then Line (Rest_Start) = ' ' loop
                           Rest_Start := Rest_Start + 1;
                        end loop;
                        if Rest_Start <= Line'Last and then Line (Rest_Start) = '*'
                          and then (Rest_Start = Line'Last or else Line (Rest_Start + 1) = ' ')
                        then
                           Is_Starred := True;
                           Rest_Start := Rest_Start + 1;
                           while Rest_Start <= Line'Last and then Line (Rest_Start) = ' ' loop
                              Rest_Start := Rest_Start + 1;
                           end loop;
                        end if;
                        Append_Clean ("#" & Trim_Image (Num));
                        if Rest_Start <= Line'Last then
                           Append_Clean ("  " & Line (Rest_Start .. Line'Last));
                        end if;
                        Count := Count + 1;
                        M.Snap_Rows (Count) :=
                          (Number  => Num,
                           Starred => Is_Starred,
                           Label   => Make_Line (Clean (1 .. Clean_Len)));
                     end;
                  end if;
               end;
            end if;

            if not Done then
               Pos := Cur;
               while Listing (Pos) = ASCII.LF or else Listing (Pos) = ASCII.CR loop
                  pragma Loop_Invariant (Pos in Cur .. Listing'Last);
                  pragma Loop_Variant (Increases => Pos);
                  if Pos = Listing'Last then
                     Done := True;
                     exit;
                  end if;
                  Pos := Pos + 1;
               end loop;
            end if;
         end;
      end loop;

      M.Snap_Total := Count;
      if Count = 0 then
         M.Snap_Selected := 0;
         M.Snap_Scroll := 0;
      elsif M.Snap_Selected = 0 or else M.Snap_Selected > Count then
         M.Snap_Selected := 1;
      end if;
   end Set_Snapshots_Listing;

   function Selected_Snapshot_Number (M : Model_State) return Natural is
   begin
      if M.Snap_Selected in 1 .. M.Snap_Total then
         return M.Snap_Rows (M.Snap_Selected).Number;
      end if;
      return 0;
   end Selected_Snapshot_Number;

   procedure Parse_GeoIP_HTTP_Response
     (Response : String;
      Loc      : out CuBit.Location.Location_Record;
      OK       : out Boolean)
   is
      Start : Natural := 0;
   begin
      Loc := CuBit.Location.Default_Location;
      OK := False;
      if Response'Length < 5 then
         return;
      end if;
      for I in Response'First .. Response'Last - 4 loop
         if Response (I) = ASCII.CR and then Response (I + 1) = ASCII.LF
           and then Response (I + 2) = ASCII.CR and then Response (I + 3) = ASCII.LF
         then
            Start := I + 4;
            exit;
         end if;
      end loop;
      if Start >= Response'First and then Start <= Response'Last then
         CuBit.Location.Parse_GeoIP_JSON (Response (Start .. Response'Last), Loc, OK);
      end if;
   end Parse_GeoIP_HTTP_Response;

   procedure Set_Status (M : in out Model_State; Text : String; Is_Error : Boolean := False) is
   begin
      M.Status_Message := Make_Line (Text);
      M.Status_Is_Error := Is_Error;
   end Set_Status;

   procedure Clear_Display_Scenes (M : in out Model_State) is
   begin
      M.Scene_Total := 0;
      M.Scene_Selected := 0;
      M.Scene_Scroll := 0;
   end Clear_Display_Scenes;

   procedure Add_Display_Scene
     (M     : in out Model_State;
      Key   : String;
      Value : String)
   is
      package DS renames CuBit.Display_Scenes;
      Parsed : DS.Scene;
      Valid  : Boolean;
      K      : DS.Scene_Key := DS.Empty_Scene_Key;
   begin
      if M.Scene_Total = Max_Display_Scenes
        or else Key'Length = 0
        or else Key'Length > DS.Max_Scene_Key_Length
      then
         return;
      end if;
      DS.Decode (Value, Parsed, Valid);
      if not Valid then
         return;
      end if;
      K.Len := Key'Length;
      K.Data (1 .. K.Len) := Key;
      M.Scene_Total := M.Scene_Total + 1;
      M.Scene_Rows (M.Scene_Total) := (Key => K, Scene => Parsed);
      if M.Scene_Selected = 0 then
         M.Scene_Selected := 1;
      end if;
   end Add_Display_Scene;

   function Scene_Row_Label (Row : Display_Scene_Row) return String is
      package DS renames CuBit.Display_Scenes;
      use type DS.Topology_Kind;
      Topo : constant String := (if Row.Scene.Topology = DS.Mirror then "Mirror" else "Extend");
   begin
      if Row.Scene.Saved_At.Valid then
         return DS.Format_Timestamp (Row.Scene.Saved_At) & "  (" & Topo & ")";
      else
         return Trim_Image (Row.Scene.Count)
           & (if Row.Scene.Count = 1 then " display (" else " displays (")
           & Topo & ")";
      end if;
   end Scene_Row_Label;

   function Format_Thousandths (Value : Natural) return String is
      Whole : constant String := Trim_Image (Value / 1000);
      Frac  : constant String := Trim_Image (1000 + (Value mod 1000));
   begin
      return Whole & "." & Frac (Frac'First + 1 .. Frac'Last);
   end Format_Thousandths;

   procedure Clear_Output_Modes (M : in out Model_State) is
   begin
      M.Mode_Total := 0;
      M.Mode_Current := 0;
      M.Mode_Saved := 0;
      M.Mode_Scroll := 0;
   end Clear_Output_Modes;

   procedure Set_Output_Modes_Header
     (M               : in out Model_State;
      Summary         : Desktop_Config_Notify.Output_Modes_Summary;
      Reset_Selection : Boolean := True)
   is
      Cur_N   : constant Natural := Natural'Min (Natural (Summary.Current_Row), Max_Output_Modes);
      Saved_N : constant Natural := Natural'Min (Natural (Summary.Saved_Row), Max_Output_Modes);
   begin
      M.Mode_Current       := Cur_N;
      M.Mode_Saved         := Saved_N;
      M.Mode_Saved_Auto    := Summary.Saved_Auto;
      M.Mode_Identified    := Summary.Identified;
      M.Mode_Modeset_Auto  := Summary.Modeset_Auto;
      M.Mode_Trial_Status  := Summary.Trial_Status;
      M.Mode_Trial_Seconds := Summary.Trial_Seconds;
      if Reset_Selection then
         if Cur_N > 0 then
            M.Mode_Selected := Cur_N;
         elsif not Summary.Saved_Auto and then Saved_N > 0 then
            M.Mode_Selected := Saved_N;
         else
            M.Mode_Selected := 0;
         end if;
      end if;
   end Set_Output_Modes_Header;

   procedure Add_Output_Mode
     (M    : in out Model_State;
      Item : CuBit.Output_Modes.Listed_Mode)
   is
   begin
      if M.Mode_Total >= Max_Output_Modes then
         return;
      end if;
      M.Mode_Total := M.Mode_Total + 1;
      M.Mode_Rows (M.Mode_Total) := Item;
   end Add_Output_Mode;

   function Mode_Row_Selectable (M : Model_State; Row : Mode_Row_Count) return Boolean is
      use type CuBit.Output_Modes.Admission;
   begin
      if Row = 0 then
         return M.Mode_Total > 0;
      elsif Row <= M.Mode_Total then
         return M.Mode_Rows (Row).Verdict = CuBit.Output_Modes.Admitted;
      else
         return False;
      end if;
   end Mode_Row_Selectable;

   function Auto_Mode_Label (M : Model_State) return String is
   begin
      return "Auto (Best Admitted)"
        & (if M.Mode_Saved_Auto and then M.Mode_Identified then "  [Saved]" else "");
   end Auto_Mode_Label;

   function Mode_Row_Label
     (Row      : CuBit.Output_Modes.Listed_Mode;
      Is_Saved : Boolean) return String
   is
      package OM renames CuBit.Output_Modes;
      use type OM.Admission, OM.Kilohertz;
      use type Interfaces.Unsigned_32;
      Size_S : constant String :=
        Trim_Image (Natural (Row.Size.Width)) & " x " & Trim_Image (Natural (Row.Size.Height));
      Rate_S : constant String :=
        (if Row.Refresh_Millihertz = 0 then "Best Hz"
         else Format_Thousandths (Natural (Row.Refresh_Millihertz)) & " Hz");
      Clk_S  : constant String :=
        (if Row.Pixel_kHz = 0 then ""
         else "  (" & Format_Thousandths (Natural (Row.Pixel_kHz)) & " MHz)");
      Tag_S  : constant String :=
        (if Row.Verdict /= OM.Admitted then "  -- " & OM.Name (Row.Verdict)
         elsif Row.Current and then Row.Preferred then "  [Current, Preferred]"
         elsif Row.Current then "  [Current]"
         elsif Is_Saved then "  [Saved]"
         elsif Row.Preferred then "  [Preferred]"
         else "");
   begin
      return Size_S & "   " & Rate_S & Clk_S & Tag_S;
   end Mode_Row_Label;

   function Trial_Status_Text (M : Model_State) return String is
      package DCN renames Desktop_Config_Notify;
   begin
      case M.Mode_Trial_Status is
         when DCN.Trial_Idle =>
            return "";
         when DCN.Trial_Switching =>
            return "Switching display mode...";
         when DCN.Trial_Asking =>
            return "Keep this display mode? Reverting in "
              & Trim_Image (M.Mode_Trial_Seconds) & "s...";
         when DCN.Trial_Kept =>
            return "Display mode kept and saved for this monitor.";
         when DCN.Trial_Refused =>
            return "The GPU driver refused that display mode.";
         when DCN.Trial_Reverted =>
            return "Reverted to the previous display mode.";
         when DCN.Trial_Timed_Out =>
            return "No confirmation received; reverted to previous mode.";
         when DCN.Trial_Session_Only =>
            return "Display mode kept for this session (could not persist).";
      end case;
   end Trial_Status_Text;

   type Timeout_Preset_Array is array (Positive range <>) of CuBit.Screen_Power.Timeout_Seconds;
   Timeout_Presets : constant Timeout_Preset_Array :=
     [0, 30, 60, 120, 300, 600, 900, 1_800, 3_600];

   function Step_Timeout
     (Current : CuBit.Screen_Power.Timeout_Seconds;
      Forward : Boolean) return CuBit.Screen_Power.Timeout_Seconds
   is
      use type CuBit.Screen_Power.Timeout_Seconds;
   begin
      if Forward then
         for Preset of Timeout_Presets loop
            if Preset > Current then
               return Preset;
            end if;
         end loop;
         return Timeout_Presets (Timeout_Presets'Last);
      else
         for I in reverse Timeout_Presets'Range loop
            if Timeout_Presets (I) < Current then
               return Timeout_Presets (I);
            end if;
         end loop;
         return Timeout_Presets (Timeout_Presets'First);
      end if;
   end Step_Timeout;

   function Timeout_Label (Seconds : CuBit.Screen_Power.Timeout_Seconds) return String is
      use type CuBit.Screen_Power.Timeout_Seconds;
   begin
      if Seconds = 0 then
         return "Never";
      elsif Seconds < 60 then
         return Trim_Image (Natural (Seconds)) & " sec";
      else
         return Trim_Image (Natural (Seconds) / 60) & " min";
      end if;
   end Timeout_Label;

   function BT_Device_Kind_Label (Row : BT_Device_Row) return String is
     (case Row.Kind is
        when BT_Dev_Headphones => "Headphones",
        when BT_Dev_Keyboard   => "Keyboard",
        when BT_Dev_Mouse      => "Mouse",
        when BT_Dev_Gamepad    => "Gamepad",
        when BT_Dev_Sensor     => "Sensor",
        when BT_Dev_Tracker    => "Tracker",
        when BT_Dev_Watch      => "Watch",
        when BT_Dev_Other      => (if Row.Is_BLE then "BLE" else "Classic"));

   function BT_Battery_Label (Row : BT_Device_Row) return String is
     (if Row.Has_Battery then Trim_Image (Row.Battery_Pct) & "%" else "--");

   function BT_Signal_Label (RSSI : Integer) return String is
   begin
      if RSSI <= -120 then
         return "--";
      elsif RSSI < 0 then
         return "-" & Trim_Image (Natural (-RSSI)) & " dBm";
      else
         return Trim_Image (Natural (RSSI)) & " dBm";
      end if;
   end BT_Signal_Label;

   function BT_Status_Label (Row : BT_Device_Row) return String is
   begin
      case Row.Phase is
         when BT_Phase_Connected_Audio =>
            return "Connected (Audio)";
         when BT_Phase_Audio_Suspended =>
            return "Connected (Idle)";
         when BT_Phase_Configuring_Audio =>
            return "Setting up audio...";
         when BT_Phase_Connected_HID =>
            return "Connected (Input)";
         when BT_Phase_Connected_Generic =>
            return "Connected";
         when BT_Phase_Pairing =>
            return "Pairing...";
         when BT_Phase_Connecting =>
            return "Connecting...";
         when BT_Phase_Failed =>
            return "Connection failed";
         when BT_Phase_Paired =>
            return "Paired";
         when BT_Phase_Discovered =>
            if Row.Connected then
               return "Connected";
            elsif Row.Paired then
               return "Paired";
            else
               return "Discovered";
            end if;
      end case;
   end BT_Status_Label;

   function BT_Format_Addr (Packed : Interfaces.Unsigned_64) return Short_Line is
      use Interfaces;
      Hex : constant String (1 .. 16) := "0123456789ABCDEF";
      Buf : String (1 .. 17) := [others => ':'];
      Pos : Positive := 1;
   begin
      for I in reverse 0 .. 5 loop
         declare
            B : constant Natural := Natural (Shift_Right (Packed, I * 8) and 16#FF#);
         begin
            Buf (Pos)     := Hex (1 + (B / 16));
            Buf (Pos + 1) := Hex (1 + (B mod 16));
            if I > 0 then
               Buf (Pos + 2) := ':';
               Pos := Pos + 3;
            end if;
         end;
      end loop;
      return Make_Line (Buf);
   end BT_Format_Addr;

   procedure Clear_BT_Devices
     (M               : in out Model_State;
      Preserve_Scroll : Boolean := False)
   is
   begin
      M.BT.Total := 0;
      M.BT.Hidden_Unnamed := 0;
      M.BT.Selected := 0;
      if not Preserve_Scroll then
         M.BT.Scroll := 0;
      end if;
   end Clear_BT_Devices;

   procedure Add_BT_Device
     (M           : in out Model_State;
      Addr_Packed : Interfaces.Unsigned_64;
      Name        : String;
      Kind        : BT_Device_Kind;
      RSSI        : Integer;
      Paired      : Boolean;
      Connected   : Boolean;
      A2DP_Sink   : Boolean;
      HID         : Boolean;
      Is_BLE      : Boolean := False;
      Has_Battery : Boolean := False;
      Battery_Pct : Natural := 0;
      Telemetry   : String  := "";
      Phase       : BT_Peer_Phase := BT_Phase_Discovered)
   is
      Clamped_RSSI : constant Integer :=
        Integer'Max (-128, Integer'Min (127, RSSI));
      Clamped_Batt : constant Natural := Natural'Min (100, Battery_Pct);
      Has_Human    : constant Boolean := Name'Length > 0;
      Addr_Line    : constant Short_Line := BT_Format_Addr (Addr_Packed);
      Name_Line    : constant Short_Line :=
        (if Has_Human then Make_Line (Name) else Addr_Line);
      Eff_Phase    : constant BT_Peer_Phase :=
        (if Phase /= BT_Phase_Discovered then Phase
         elsif Connected then BT_Phase_Connected_Generic
         elsif Paired then BT_Phase_Paired
         else BT_Phase_Discovered);
   begin
      --  Hide unnamed generic BLE/raw-MAC beacons by default so real named
      --  headphones, keyboards, mice, sensors, and battery-reporting devices
      --  are immediately easy to find.
      if not M.BT.Show_Unnamed
        and then not Has_Human
        and then not Paired
        and then not Connected
        and then not Has_Battery
        and then Eff_Phase not in BT_Phase_Pairing | BT_Phase_Connecting
        and then Kind = BT_Dev_Other
      then
         if M.BT.Hidden_Unnamed < Max_BT_Devices then
            M.BT.Hidden_Unnamed := M.BT.Hidden_Unnamed + 1;
         end if;
         return;
      end if;
      if M.BT.Total = Max_BT_Devices then
         return;
      end if;
      M.BT.Total := M.BT.Total + 1;
      M.BT.Devices (M.BT.Total) :=
        (Addr_Packed => Addr_Packed,
         Addr_Text   => Addr_Line,
         Name        => Name_Line,
         Has_Name    => Has_Human,
         Is_BLE      => Is_BLE,
         Kind        => Kind,
         Phase       => Eff_Phase,
         RSSI        => Clamped_RSSI,
         Has_Battery => Has_Battery,
         Battery_Pct => Clamped_Batt,
         Telemetry   => Make_Line (Telemetry),
         Paired      => Paired,
         Connected   => Connected,
         A2DP_Sink   => A2DP_Sink,
         HID         => HID);
      if M.BT.Selected = 0 then
         M.BT.Selected := 1;
      end if;
   end Add_BT_Device;

   procedure Sort_BT_Devices
     (M         : in out Model_State;
      Keep_Addr : Interfaces.Unsigned_64 := 0)
   is
      use type Interfaces.Unsigned_64;
      function Rank (R : BT_Device_Row) return Natural is
      begin
         if R.Connected then
            return 0;
         elsif R.Paired then
            return 1;
         elsif R.Has_Name and then R.Kind /= BT_Dev_Other and then not R.Is_BLE then
            return 2;
         elsif R.Has_Name and then not R.Is_BLE then
            return 3;
         elsif R.Has_Name then
            return 4;
         elsif R.Kind /= BT_Dev_Other then
            return 5;
         else
            return 6;
         end if;
      end Rank;

      function Precedes (A, B : BT_Device_Row) return Boolean is
         RA : constant Natural := Rank (A);
         RB : constant Natural := Rank (B);
      begin
         if RA /= RB then
            return RA < RB;
         end if;
         --  Deterministic MAC tie-breaker so rows never jump during scanning.
         return A.Addr_Packed < B.Addr_Packed;
      end Precedes;
   begin
      if M.BT.Total >= 2 then
         for I in 2 .. M.BT.Total loop
            declare
               Key : constant BT_Device_Row := M.BT.Devices (I);
               J   : Natural := I - 1;
            begin
               while J >= 1 and then Precedes (Key, M.BT.Devices (J)) loop
                  M.BT.Devices (J + 1) := M.BT.Devices (J);
                  J := J - 1;
               end loop;
               M.BT.Devices (J + 1) := Key;
            end;
         end loop;
      end if;

      if M.BT.Total = 0 then
         M.BT.Selected := 0;
         M.BT.Scroll := 0;
         return;
      end if;

      M.BT.Selected := 1;
      if Keep_Addr /= 0 then
         for I in 1 .. M.BT.Total loop
            if M.BT.Devices (I).Addr_Packed = Keep_Addr then
               M.BT.Selected := I;
               exit;
            end if;
         end loop;
      end if;
      if M.BT.Scroll >= M.BT.Total then
         M.BT.Scroll := M.BT.Total - 1;
      end if;
   end Sort_BT_Devices;
end Settings_Model;
