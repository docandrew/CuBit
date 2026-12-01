--  Generated from userspace/ccl/interfaces/settings/ by
--  ccl-manifest --setting-kinds (CAP-003); do not edit. Regenerate with
--  make -C kernel setting-kinds after changing the catalog.
pragma Ada_2022;
with CCL.Interfaces.Calc_Types;
with CCL.Interfaces.Browser_Agent;
with CCL.Interfaces.Desktop_Display;
with CCL.Interfaces.Desktop_Launch;
with CCL.Interfaces.Desktop_Input;
with CCL.Interfaces.GPU_Power;
with CCL.Interfaces.Net_Interface;
with CCL.Interfaces.Log_Retention;
with CCL.Interfaces.System_Policy;

--  The settings whose values are CCL values of a declared type, by key
--  (a family's members included), with each type's declarations and root.
package CCL.Setting_Kinds with SPARK_Mode, Pure is
   type Setting_Kind is
     (Untyped,
      Calc_Options_Setting,
      Browser_User_Agent_Setting,
      Site_User_Agent_Setting,
      Appearance_Setting,
      Launch_Entry_Setting,
      Key_Repeat_Setting,
      Shortcut_Hints_Setting,
      Keymap_Override_Setting,
      Display_Scale_Setting,
      Display_Mode_Setting,
      Display_Modeset_Setting,
      GPU_Waitboost_Setting,
      Desktop_Composition_Setting,
      Net_Interface_Setting,
      Log_Retention_Setting,
      GPU_Rendering_Setting,
      System_Policy_Setting);

   function Starts (Key, Prefix : String) return Boolean is
     (Key'Length > Prefix'Length
      and then Key (Key'First .. Key'First + Prefix'Length - 1) = Prefix);

   function Kind_Of (Key : String) return Setting_Kind is
     (if Key = "calculator.options" then Calc_Options_Setting
      elsif Key = "browser.servo.user-agent" then Browser_User_Agent_Setting
      elsif Starts (Key, "browser.servo.site-agent.") then Site_User_Agent_Setting
      elsif Key = "desktop.appearance.v2" then Appearance_Setting
      elsif Starts (Key, "desktop.launch.") then Launch_Entry_Setting
      elsif Key = "desktop.input.key-repeat" then Key_Repeat_Setting
      elsif Key = "desktop.input.show-shortcut-hints" then Shortcut_Hints_Setting
      elsif Starts (Key, "desktop.input.keymap.") then Keymap_Override_Setting
      elsif Key = "desktop.display.scale" then Display_Scale_Setting
      elsif Starts (Key, "desktop.display.mode.") then Display_Mode_Setting
      elsif Key = "desktop.display.modeset" then Display_Modeset_Setting
      elsif Key = "gpu.power.waitboost" then GPU_Waitboost_Setting
      elsif Key = "desktop.composition" then Desktop_Composition_Setting
      elsif Starts (Key, "net.interface.") then Net_Interface_Setting
      elsif Key = "logs.retention" then Log_Retention_Setting
      elsif Key = "desktop.render.gpu" then GPU_Rendering_Setting
      elsif Key = "system.policy" then System_Policy_Setting
      else Untyped);

   --  The type's declarations, and its root type's name.
   function Schema (Kind : Setting_Kind) return String is
     (case Kind is
         when Calc_Options_Setting => CCL.Interfaces.Calc_Types.TYPE_SOURCE,
         when Browser_User_Agent_Setting => CCL.Interfaces.Browser_Agent.TYPE_SOURCE,
         when Site_User_Agent_Setting => CCL.Interfaces.Browser_Agent.SITE_TYPE_SOURCE,
         when Appearance_Setting => CCL.Interfaces.Desktop_Display.APPEARANCE_TYPE_SOURCE,
         when Launch_Entry_Setting => CCL.Interfaces.Desktop_Launch.TYPE_SOURCE,
         when Key_Repeat_Setting => CCL.Interfaces.Desktop_Input.TYPE_SOURCE,
         when Shortcut_Hints_Setting => CCL.Interfaces.Desktop_Input.SHORTCUT_HINTS_TYPE_SOURCE,
         when Keymap_Override_Setting => CCL.Interfaces.Desktop_Input.KEYMAP_OVERRIDE_TYPE_SOURCE,
         when Display_Scale_Setting => CCL.Interfaces.Desktop_Display.TYPE_SOURCE,
         when Display_Mode_Setting => CCL.Interfaces.Desktop_Display.MODE_TYPE_SOURCE,
         when Display_Modeset_Setting => CCL.Interfaces.Desktop_Display.MODESET_TYPE_SOURCE,
         when GPU_Waitboost_Setting => CCL.Interfaces.GPU_Power.TYPE_SOURCE,
         when Desktop_Composition_Setting => CCL.Interfaces.GPU_Power.COMPOSITION_TYPE_SOURCE,
         when Net_Interface_Setting => CCL.Interfaces.Net_Interface.TYPE_SOURCE,
         when Log_Retention_Setting => CCL.Interfaces.Log_Retention.TYPE_SOURCE,
         when GPU_Rendering_Setting => CCL.Interfaces.GPU_Power.RENDERING_TYPE_SOURCE,
         when System_Policy_Setting => CCL.Interfaces.System_Policy.TYPE_SOURCE,
         when Untyped => "");
   function Root_Name (Kind : Setting_Kind) return String is
     (case Kind is
         when Calc_Options_Setting => "Calc_Options",
         when Browser_User_Agent_Setting => "Browser_User_Agent",
         when Site_User_Agent_Setting => "Site_User_Agent",
         when Appearance_Setting => "Appearance",
         when Launch_Entry_Setting => "Launch_Entry",
         when Key_Repeat_Setting => "Key_Repeat",
         when Shortcut_Hints_Setting => "Shortcut_Hints",
         when Keymap_Override_Setting => "Keymap_Override",
         when Display_Scale_Setting => "Display_Scale",
         when Display_Mode_Setting => "Display_Mode",
         when Display_Modeset_Setting => "Display_Modeset",
         when GPU_Waitboost_Setting => "GPU_Waitboost",
         when Desktop_Composition_Setting => "Desktop_Composition",
         when Net_Interface_Setting => "Net_Interface",
         when Log_Retention_Setting => "Log_Retention",
         when GPU_Rendering_Setting => "GPU_Rendering",
         when System_Policy_Setting => "System_Policy",
         when Untyped => "");
end CCL.Setting_Kinds;
