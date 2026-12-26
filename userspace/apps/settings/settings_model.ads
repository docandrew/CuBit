------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure host-testable model for the standalone System Settings application
--  (settings.app): Appearance, Display Scale, Input, Region & Time (including
--  ZIP/city resolution and async Geo-IP state), Power, and System/Snapshots.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Appearance;
with CuBit.Display_Geometry;
with CuBit.Display_Layouts;
with CuBit.Display_Scenes;
with CuBit.Guest_Clipboard_Protocol;
with CuBit.Output_Modes;
with CuBit.Screen_Power;
with CuBit.Locale;
with CuBit.Location;
with Desktop_Config_Notify;
with Desktop_Display_Scale_Settings;
with Key_Repeat;
with Time_Zones;

package Settings_Model with SPARK_Mode => On is
   type Page_Kind is
     (Page_Appearance,
      Page_Display,
      Page_Input,
      Page_Region,
      Page_Power,
      Page_Bluetooth,
      Page_System,
      Page_Interfaces);

   --  Built-in procedural wallpapers offered by Desktop_Wallpaper_Catalog.
   Wallpaper_Count : constant := 10;
   subtype Wallpaper_Index is Positive range 1 .. Wallpaper_Count;

   function Wallpaper_Slug (Idx : Wallpaper_Index) return String;
   function Wallpaper_Label (Idx : Wallpaper_Index) return String;
   function Find_Wallpaper (Slug : String) return Natural;

   --  Fixed UI display scale presets (Auto + 5 fixed ratios).
   type Scale_Preset is
     (Scale_Auto,
      Scale_100,
      Scale_125,
      Scale_150,
      Scale_175,
      Scale_200);

   function Scale_Label (Preset : Scale_Preset) return String;
   function To_Scale_Pref (Preset : Scale_Preset) return Desktop_Display_Scale_Settings.Preference;
   function From_Scale_Pref (Pref : Desktop_Display_Scale_Settings.Preference) return Scale_Preset;

   --  Saved Display Scenes (desktop.display.scene.<sorted-EDID-keys>).
   Max_Display_Scenes : constant := 16;
   subtype Display_Scene_Count is Natural range 0 .. Max_Display_Scenes;
   subtype Display_Scene_Index is Positive range 1 .. Max_Display_Scenes;

   type Display_Scene_Row is record
      Key   : CuBit.Display_Scenes.Scene_Key := CuBit.Display_Scenes.Empty_Scene_Key;
      Scene : CuBit.Display_Scenes.Scene;
   end record;

   type Display_Scene_Array is array (Display_Scene_Index) of Display_Scene_Row;

   --  Per-output hardware display modes (CuBit.Output_Modes, DISP-005/016).
   --  Row 0 represents Auto (Best Admitted); 1 .. Mode_Total are sorted EDID modes.
   Max_Output_Modes : constant := 64;
   subtype Mode_Row_Count is Natural range 0 .. Max_Output_Modes;
   subtype Mode_Row_Index is Positive range 1 .. Max_Output_Modes;
   type Output_Mode_Array is array (Mode_Row_Index) of CuBit.Output_Modes.Listed_Mode;

   --  Input bounds matching Desktop.
   Sensitivity_Min      : constant := 25;
   Sensitivity_Max      : constant := 300;
   Sensitivity_Step     : constant := 25;
   Sensitivity_Default  : constant := 100;
   subtype Sensitivity_Percent is Natural range Sensitivity_Min .. Sensitivity_Max;

   Repeat_Delay_Min     : constant := 150;
   Repeat_Delay_Max     : constant := 1500;
   Repeat_Delay_Step    : constant := 50;
   Repeat_Delay_Default : constant := 500;
   subtype Repeat_Delay_Ms is Natural range Repeat_Delay_Min .. Repeat_Delay_Max;

   Repeat_Rate_Min      : constant := 5;
   Repeat_Rate_Max      : constant := 60;
   Repeat_Rate_Step     : constant := 5;
   Repeat_Rate_Default  : constant := 30;
   subtype Repeat_Rate_Hz is Natural range Repeat_Rate_Min .. Repeat_Rate_Max;

   type Input_Prefs is record
      Mouse_Sensitivity    : Sensitivity_Percent := Sensitivity_Default;
      Touchpad_Sensitivity : Sensitivity_Percent := Sensitivity_Default;
      Invert_Scroll        : Boolean := False;
      Two_Finger_Scroll    : Boolean := True;
      Key_Repeat_Enabled   : Boolean := True;
      Key_Repeat_Delay_Ms  : Repeat_Delay_Ms := Repeat_Delay_Default;
      Key_Repeat_Rate_Hz   : Repeat_Rate_Hz := Repeat_Rate_Default;
   end record;

   function To_Key_Repeat (Prefs : Input_Prefs) return Key_Repeat.Settings;
   function Parse_Sensitivity (Raw : String; Default : Sensitivity_Percent) return Sensitivity_Percent;

   --  Power profile & telemetry.
   type Power_Profile is (Profile_Efficiency, Profile_Balanced, Profile_Performance);

   function Profile_Tag (P : Power_Profile) return String;
   function Profile_Label (P : Power_Profile) return String;
   function Parse_Profile (Raw : String) return Power_Profile;

   Max_Text_Len : constant := 96;
   type Short_Line is record
      Data : String (1 .. Max_Text_Len) := [others => ' '];
      Len  : Natural range 0 .. Max_Text_Len := 0;
   end record;

   function Make_Line (S : String) return Short_Line;
   function Line_Text (L : Short_Line) return String is (L.Data (1 .. L.Len));

   type Power_Telemetry is record
      Available          : Boolean := False;
      HWP_Supported      : Boolean := False;
      HWP_Active         : Boolean := False;
      Turbo_Supported    : Boolean := False;
      Turbo_Enabled      : Boolean := False;
      Active_Profile     : Power_Profile := Profile_Balanced;
      Min_MHz            : Natural := 0;
      Base_MHz           : Natural := 0;
      Max_MHz            : Natural := 0;
      Effective_MHz      : Natural := 0;
      Online_CPUs        : Natural := 0;
      Source_Summary     : Short_Line;
   end record;

   --  System Snapshots summary rows.
   Max_Snapshots : constant := 24;
   subtype Snap_Count is Natural range 0 .. Max_Snapshots;
   subtype Snap_Index is Positive range 1 .. Max_Snapshots;

   type Snap_Row is record
      Number  : Natural := 0;
      Starred : Boolean := False;
      Label   : Short_Line;
   end record;
   type Snap_Array is array (Snap_Index) of Snap_Row;

   --  COMP-001.4: Installed CCL interface providers & activation pool telemetry.
   Max_Interface_Offers : constant := 32;
   subtype Interface_Offer_Count is Natural range 0 .. Max_Interface_Offers;
   subtype Interface_Offer_Index is Positive range 1 .. Max_Interface_Offers;

   type Interface_Offer_Row is record
      Comp_Index     : Natural := 0;
      Offer_Index    : Natural := 0;
      Contract       : Short_Line;
      Program        : Short_Line;
      Identity       : Short_Line;
      Activation     : Natural := 0; -- 1=Eager, 2=On-Demand, 3=Per-Caller
      Purity         : Natural := 0; -- 0=Pure_Worker, 1=Domain_Local, 2=Read_Only_Feed, 3=Proxy
      Max_Clients    : Natural := 0;
      RAM_Ceiling_MB : Natural := 0;
      Idle_Seconds   : Natural := 0;
      Has_Network    : Boolean := False;
      Is_Default     : Boolean := False;
      Zone_Offline   : Boolean := False;
      Is_Active      : Boolean := False;
   end record;
   type Interface_Offer_Array is array (Interface_Offer_Index) of Interface_Offer_Row;

   type Interface_Metrics is record
      Pool_Active      : Natural := 0;
      Pool_Reserved_MB : Natural := 0;
      Pool_Budget_MB   : Natural := 128;
      Catalog_Count    : Natural := 0;
      Spawns           : Natural := 0;
      Promotions       : Natural := 0;
      Demotions        : Natural := 0;
      Idle_Reaps       : Natural := 0;
      Force_Reaps      : Natural := 0;
      Evictions        : Natural := 0;
      Faults           : Natural := 0;
   end record;

   function Activation_Label (Act, Idle_S : Natural) return String;
   function Purity_Label (Purity : Natural; Has_Net, Zone_Off : Boolean) return String;
   function Authority_Diff_Summary (Purity : Natural; Has_Net, Zone_Off : Boolean) return String;

   --  Bluetooth devices & adapter state (Page_Bluetooth).
   Max_BT_Devices : constant := 32;
   subtype BT_Device_Count is Natural range 0 .. Max_BT_Devices;
   subtype BT_Device_Index is Positive range 1 .. Max_BT_Devices;

   type BT_Adapter_Status is
     (BT_Unavailable,
      BT_Initializing,
      BT_Ready,
      BT_Scanning,
      BT_Error);

   type BT_Device_Kind is
     (BT_Dev_Headphones,
      BT_Dev_Keyboard,
      BT_Dev_Mouse,
      BT_Dev_Gamepad,
      BT_Dev_Sensor,
      BT_Dev_Tracker,
      BT_Dev_Watch,
      BT_Dev_Other);

   --  Authoritative per-peer connection phase from bluetooth.svc (mirrors
   --  CuBit.Bluetooth_Types.Peer_Phase so Settings remains 100% stateless).
   type BT_Peer_Phase is
     (BT_Phase_Discovered,
      BT_Phase_Pairing,
      BT_Phase_Paired,
      BT_Phase_Connecting,
      BT_Phase_Configuring_Audio,
      BT_Phase_Connected_Audio,
      BT_Phase_Audio_Suspended,
      BT_Phase_Connected_HID,
      BT_Phase_Connected_Generic,
      BT_Phase_Failed);

   type BT_Device_Row is record
      Addr_Packed : Interfaces.Unsigned_64 := 0;
      Addr_Text   : Short_Line;
      Name        : Short_Line;
      Has_Name    : Boolean := False;
      Is_BLE      : Boolean := False;
      Kind        : BT_Device_Kind := BT_Dev_Other;
      Phase       : BT_Peer_Phase := BT_Phase_Discovered;
      RSSI        : Integer range -128 .. 127 := -127;
      Has_Battery : Boolean := False;
      Battery_Pct : Natural range 0 .. 100 := 0;
      Telemetry   : Short_Line;
      Paired      : Boolean := False;
      Connected   : Boolean := False;
      A2DP_Sink   : Boolean := False;
      HID         : Boolean := False;
   end record;
   type BT_Device_Array is array (BT_Device_Index) of BT_Device_Row;

   type BT_State is record
      Available           : Boolean := False;
      Adapter_Status      : BT_Adapter_Status := BT_Unavailable;
      Powered             : Boolean := False;
      Scanning            : Boolean := False;
      Radio_Busy          : Boolean := False;
      Realtek             : Boolean := False;
      FW_Patched          : Boolean := False;
      Show_Unnamed        : Boolean := False;
      Hidden_Unnamed      : BT_Device_Count := 0;
      Local_Addr          : Short_Line;
      Controller_Label    : Short_Line;
      A2DP_Active         : Boolean := False;
      A2DP_Sink_Name      : Short_Line;
      A2DP_Battery_Known  : Boolean := False;
      A2DP_Battery_Pct    : Natural range 0 .. 100 := 0;
      A2DP_Battery_Detail : Short_Line;
      Devices             : BT_Device_Array;
      Total               : BT_Device_Count := 0;
      Selected            : BT_Device_Count := 0;
      Scroll              : Natural := 0;
   end record;

   function BT_Device_Kind_Label (Row : BT_Device_Row) return String;
   function BT_Battery_Label (Row : BT_Device_Row) return String;
   function BT_Signal_Label (RSSI : Integer) return String;
   function BT_Status_Label (Row : BT_Device_Row) return String;
   function BT_Format_Addr (Packed : Interfaces.Unsigned_64) return Short_Line;

   --  Region & Time query bounds.
   Max_Query_Len : constant := 40;

   type Model_State is record
      Active_Page : Page_Kind := Page_Appearance;

      --  Page 1: Appearance
      Pending_Appearance : CuBit.Appearance.Preferences := CuBit.Appearance.Default;
      Applied_Appearance : CuBit.Appearance.Preferences := CuBit.Appearance.Default;
      Wallpaper_Scroll   : Natural := 0;

      --  Page 2: Display Arrangement, Scale & Saved Display Scenes
      Display_Live_Available : Boolean := False;
      Pending_Layout         : CuBit.Display_Layouts.Layout;
      Applied_Layout         : CuBit.Display_Layouts.Layout;
      Pending_Primary        : CuBit.Display_Layouts.Named_Display_ID := 1;
      Applied_Primary        : CuBit.Display_Layouts.Named_Display_ID := 1;
      Pending_Mirror         : Boolean := False;
      Applied_Mirror         : Boolean := False;
      Has_Secondary_Display  : Boolean := False;
      Selected_Display       : CuBit.Display_Layouts.Viewport_Count := 0;
      Display_Monitor_Keys   : CuBit.Display_Scenes.Monitor_Key_Array :=
        [others => CuBit.Display_Scenes.Unknown_Monitor];
      Display_Connected_Cnt  : CuBit.Display_Scenes.Scene_Output_Count := 0;
      Active_Scene_Key       : CuBit.Display_Scenes.Scene_Key :=
        CuBit.Display_Scenes.Empty_Scene_Key;
      Pending_Scale          : Scale_Preset := Scale_Auto;
      Applied_Scale          : Scale_Preset := Scale_Auto;
      Scene_Rows             : Display_Scene_Array;
      Scene_Total            : Display_Scene_Count := 0;
      Scene_Selected         : Display_Scene_Count := 0;
      Scene_Scroll           : Natural := 0;

      --  Per-output hardware resolution & refresh modes (CuBit.Output_Modes)
      Mode_Target            : Desktop_Config_Notify.Output_Slot :=
        Desktop_Config_Notify.Primary_Output;
      Mode_Rows              : Output_Mode_Array :=
        [others => (Size => (1, 1), others => <>)];
      Mode_Total             : Mode_Row_Count := 0;
      Mode_Selected          : Mode_Row_Count := 0; -- 0 = Auto (Best Admitted)
      Mode_Current           : Mode_Row_Count := 0;
      Mode_Saved             : Mode_Row_Count := 0;
      Mode_Saved_Auto        : Boolean := True;
      Mode_Identified        : Boolean := False;
      Mode_Modeset_Auto      : Boolean := False;
      Mode_Scroll            : Natural := 0;
      Mode_Trial_Status      : Desktop_Config_Notify.Mode_Trial_Status :=
        Desktop_Config_Notify.Trial_Idle;
      Mode_Trial_Seconds     : Desktop_Config_Notify.Trial_Countdown := 0;

      --  Page 3: Input
      Pending_Input : Input_Prefs := (others => <>);
      Applied_Input : Input_Prefs := (others => <>);

      --  Page 4: Region & Time
      Pending_Location      : CuBit.Location.Location_Record := CuBit.Location.Default_Location;
      Applied_Location      : CuBit.Location.Location_Record := CuBit.Location.Default_Location;
      Pending_Auto_Location : Boolean := False;
      Applied_Auto_Location : Boolean := False;
      Pending_Auto_TZ       : Boolean := True;
      Applied_Auto_TZ       : Boolean := True;
      Location_Query   : String (1 .. Max_Query_Len) := [others => ' '];
      Location_Q_Len   : Natural range 0 .. Max_Query_Len := 0;
      GeoIP_Busy       : Boolean := False;
      GeoIP_Available  : Boolean := True;
      Location_Status  : Short_Line;
      Pending_Zone     : Time_Zones.Time_Zone := Time_Zones.Zone_UTC;
      Applied_Zone     : Time_Zones.Time_Zone := Time_Zones.Zone_UTC;
      Zone_Filter      : String (1 .. Max_Query_Len) := [others => ' '];
      Zone_Filter_Len  : Natural range 0 .. Max_Query_Len := 0;
      Zone_Scroll      : Natural := 0;
      Pending_Locale   : CuBit.Locale.Locale_ID := CuBit.Locale.Default_Locale;
      Applied_Locale   : CuBit.Locale.Locale_ID := CuBit.Locale.Default_Locale;
      Pending_Keyboard : CuBit.Locale.Keyboard_Layout := CuBit.Locale.Default_Keyboard;
      Applied_Keyboard : CuBit.Locale.Keyboard_Layout := CuBit.Locale.Default_Keyboard;

      --  Page 5: Power (CPU Profile + Screen Saver / DPMS)
      Pending_Profile      : Power_Profile := Profile_Balanced;
      Applied_Profile      : Power_Profile := Profile_Balanced;
      Pending_Screen_Power : CuBit.Screen_Power.Policy := CuBit.Screen_Power.Default_Policy;
      Applied_Screen_Power : CuBit.Screen_Power.Policy := CuBit.Screen_Power.Default_Policy;
      Power_Trigger_Seq    : CuBit.Screen_Power.Trigger_Sequence := 0;
      Power_Info           : Power_Telemetry;
      Power_Busy           : Boolean := False;

      --  Page 6: Bluetooth
      BT : BT_State;

      --  Page 7: System & Snapshots
      Guest_Clipboard_Mode : CuBit.Guest_Clipboard_Protocol.Clipboard_Mode :=
        CuBit.Guest_Clipboard_Protocol.Host_To_Guest;
      Snap_Available    : Boolean := False;
      Snap_Control      : Boolean := False;
      Snap_Busy         : Boolean := False;
      Snap_Rows         : Snap_Array;
      Snap_Total        : Snap_Count := 0;
      Snap_Selected     : Snap_Count := 0;
      Snap_Scroll       : Natural := 0;
      Snap_Current      : Natural := 0;
      Builder_Available : Boolean := False;
      Builder_Ready     : Boolean := False;
      Builder_Status    : Short_Line;

      --  Page 7: Interfaces & On-Demand Providers (COMP-001.4)
      If_Available      : Boolean := False;
      If_Rows           : Interface_Offer_Array;
      If_Total          : Interface_Offer_Count := 0;
      If_Selected       : Interface_Offer_Count := 0;
      If_Scroll         : Natural := 0;
      If_Metrics        : Interface_Metrics;

      --  Shared status bar feedback
      Status_Message : Short_Line;
      Status_Is_Error : Boolean := False;
   end record;

   procedure Init (M : out Model_State);

   function Page_Title (P : Page_Kind) return String;
   function Page_Dirty (M : Model_State; P : Page_Kind) return Boolean;
   function Any_Dirty (M : Model_State) return Boolean;

   procedure Revert_Page (M : in out Model_State; P : Page_Kind);

   --  Appearance helpers
   procedure Select_Wallpaper (M : in out Model_State; Idx : Wallpaper_Index);
   procedure Select_Solid (M : in out Model_State; Color : CuBit.Appearance.Solid_Color);
   procedure Select_Custom_Solid (M : in out Model_State; Color : CuBit.Appearance.RGB_Color);
   procedure Select_Gradient
     (M         : in out Model_State;
      Primary   : CuBit.Appearance.RGB_Color;
      Secondary : CuBit.Appearance.RGB_Color;
      Direction : CuBit.Appearance.Gradient_Direction);
   procedure Swap_Gradient_Colors (M : in out Model_State);
   function Selected_Wallpaper_Index (M : Model_State) return Natural;

   --  Display arrangement helpers
   procedure Set_Live_Display_Layout
     (M               : in out Model_State;
      Layout          : CuBit.Display_Layouts.Layout;
      Primary         : CuBit.Display_Layouts.Named_Display_ID;
      Mirror_Active   : Boolean;
      Has_Secondary   : Boolean;
      Monitor_Keys    : CuBit.Display_Scenes.Monitor_Key_Array;
      Connected_Count : CuBit.Display_Scenes.Scene_Output_Count);

   function Arrangement_Dirty (M : Model_State) return Boolean;
   function Mode_Dirty (M : Model_State) return Boolean;

   procedure Select_Display
     (M   : in out Model_State;
      Idx : CuBit.Display_Layouts.Viewport_Index);

   procedure Make_Selected_Primary (M : in out Model_State);

   procedure Set_Display_Mirror
     (M      : in out Model_State;
      Mirror : Boolean);

   procedure Move_Display_To
     (M        : in out Model_State;
      Base     : CuBit.Display_Layouts.Layout;
      Moving   : CuBit.Display_Layouts.Viewport_Index;
      X, Y     : CuBit.Display_Geometry.Output_Origin;
      Accepted : out Boolean);

   function Build_Pending_Scene (M : Model_State) return CuBit.Display_Scenes.Scene;

   function Selected_Display_Summary (M : Model_State) return String;

   --  Region & Time helpers
   procedure Set_Location_From_Config
     (M       : in out Model_State;
      Loc     : CuBit.Location.Location_Record;
      Auto_TZ : Boolean);

   procedure Resolve_Location_Query (M : in out Model_State; OK : out Boolean);

   procedure Apply_GeoIP_Result
     (M   : in out Model_State;
      Loc : CuBit.Location.Location_Record;
      OK  : Boolean);

   procedure Set_Auto_Location (M : in out Model_State; Enabled : Boolean);
   procedure Set_Auto_TZ (M : in out Model_State; Enabled : Boolean);

   --  Filtered IANA time zones (case-insensitive substring match on Zone_Filter).
   function Filtered_Zone_Count (M : Model_State) return Natural;
   function Filtered_Zone_At (M : Model_State; Position : Positive) return Time_Zones.Time_Zone;
   function Filtered_Zone_Position (M : Model_State; Zone : Time_Zones.Time_Zone) return Natural;

   --  Snapshot listing parser (parses CuBit.Snapshot_Client.List text).
   procedure Set_Snapshots_Listing
     (M       : in out Model_State;
      Listing : String;
      Current : Natural);

   function Selected_Snapshot_Number (M : Model_State) return Natural;

   --  HTTP response helper (extracts JSON body after CRLF CRLF) + Geo-IP parser.
   procedure Parse_GeoIP_HTTP_Response
     (Response : String;
      Loc      : out CuBit.Location.Location_Record;
      OK       : out Boolean);

   procedure Set_Status (M : in out Model_State; Text : String; Is_Error : Boolean := False);

   --  Saved Display Scene helpers
   procedure Clear_Display_Scenes (M : in out Model_State);
   procedure Add_Display_Scene
     (M     : in out Model_State;
      Key   : String;
      Value : String);
   function Scene_Row_Label (Row : Display_Scene_Row) return String;

   --  Per-output hardware mode helpers (CuBit.Output_Modes)
   procedure Clear_Output_Modes (M : in out Model_State);
   procedure Set_Output_Modes_Header
     (M       : in out Model_State;
      Summary : Desktop_Config_Notify.Output_Modes_Summary;
      Reset_Selection : Boolean := True);
   procedure Add_Output_Mode
     (M    : in out Model_State;
      Item : CuBit.Output_Modes.Listed_Mode);
   function Mode_Row_Selectable (M : Model_State; Row : Mode_Row_Count) return Boolean;
   function Auto_Mode_Label (M : Model_State) return String;
   function Mode_Row_Label
     (Row      : CuBit.Output_Modes.Listed_Mode;
      Is_Saved : Boolean) return String;
   function Trial_Status_Text (M : Model_State) return String;

   --  Screen Saver & DPMS timeout preset helpers.
   function Step_Timeout
     (Current : CuBit.Screen_Power.Timeout_Seconds;
      Forward : Boolean) return CuBit.Screen_Power.Timeout_Seconds;
   function Timeout_Label (Seconds : CuBit.Screen_Power.Timeout_Seconds) return String;

   --  Bluetooth device table helpers
   procedure Clear_BT_Devices
     (M               : in out Model_State;
      Preserve_Scroll : Boolean := False);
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
      Phase       : BT_Peer_Phase := BT_Phase_Discovered);
   procedure Sort_BT_Devices
     (M         : in out Model_State;
      Keep_Addr : Interfaces.Unsigned_64 := 0);
end Settings_Model;
