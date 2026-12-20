------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Settings;
with Desktop_Async_Worker;
with Startup;

package body Desktop_Config_Sync is
   package AW renames Desktop_Async_Worker;
   package DS renames Desktop_Settings;
   use all type CuBit.Settings.Outcome;

   Worker_Started : Boolean := False;
   Step_Index     : Natural range 0 .. 10 := 0;
   Active_Key     : CuBit.Display_Scenes.Scene_Key := CuBit.Display_Scenes.Empty_Scene_Key;
   Scratch        : Snapshot;
   Staged         : Snapshot;
   Staged_Ready   : Boolean := False;

   function Parse_Sensitivity
     (Raw     : String;
      Default : DS.Sensitivity_Percent) return DS.Sensitivity_Percent
   is
      Val : Natural := 0;
   begin
      if Raw'Length = 0 or else Raw'Length > 4 then
         return Default;
      end if;
      for Ch of Raw loop
         if Ch not in '0' .. '9' then
            return Default;
         end if;
         Val := Val * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
      end loop;
      if Val in DS.Sensitivity_Percent then
         return DS.Sensitivity_Percent (Val);
      end if;
      return Default;
   end Parse_Sensitivity;

   --  Cooperative 1-RPC-per-step Lane 2 handler: yields between keys so
   --  Lane 0/1 interactive work is never delayed behind background config sync.
   procedure Step_Config_Sync (More_Work : out Boolean; Notify_Main : out Boolean) is
   begin
      More_Work := False;
      Notify_Main := False;

      case Step_Index is
         when 0 =>
            Scratch := (others => <>);
            declare
               R : constant Startup.Settings.Desktop_Appearance_V2.Reading :=
                 Startup.Settings.Desktop_Appearance_V2.Read;
            begin
               if R.Kind = Present then
                  Scratch.Has_Appearance := True;
                  Scratch.Appearance := R.Item;
               end if;
            end;
            Step_Index := 1;
            More_Work := True;

         when 1 =>
            declare
               R : constant Startup.Settings.Desktop_Input_Mouse_Sensitivity.Reading :=
                 Startup.Settings.Desktop_Input_Mouse_Sensitivity.Read;
            begin
               if R.Kind = Present then
                  Scratch.Has_Input := True;
                  Scratch.Input.Mouse_Sensitivity :=
                    Parse_Sensitivity (CuBit.Settings.Image (R.Item), DS.Sensitivity_Default);
               end if;
            end;
            Step_Index := 2;
            More_Work := True;

         when 2 =>
            declare
               R : constant Startup.Settings.Desktop_Input_Touchpad_Sensitivity.Reading :=
                 Startup.Settings.Desktop_Input_Touchpad_Sensitivity.Read;
            begin
               if R.Kind = Present then
                  Scratch.Has_Input := True;
                  Scratch.Input.Touchpad_Sensitivity :=
                    Parse_Sensitivity (CuBit.Settings.Image (R.Item), DS.Sensitivity_Default);
               end if;
            end;
            Step_Index := 3;
            More_Work := True;

         when 3 =>
            declare
               R : constant Startup.Settings.Desktop_Input_Invert_Scroll.Reading :=
                 Startup.Settings.Desktop_Input_Invert_Scroll.Read;
            begin
               if R.Kind = Present then
                  Scratch.Has_Input := True;
                  Scratch.Input.Invert_Scroll := CuBit.Settings.Image (R.Item) = "true";
               end if;
            end;
            Step_Index := 4;
            More_Work := True;

         when 4 =>
            declare
               R : constant Startup.Settings.Desktop_Input_Two_Finger_Scroll.Reading :=
                 Startup.Settings.Desktop_Input_Two_Finger_Scroll.Read;
            begin
               if R.Kind = Present then
                  Scratch.Has_Input := True;
                  Scratch.Input.Two_Finger_Scroll := CuBit.Settings.Image (R.Item) /= "false";
               end if;
            end;
            Step_Index := 5;
            More_Work := True;

         when 5 =>
            declare
               R : constant Startup.Settings.Desktop_Input_Key_Repeat.Reading :=
                 Startup.Settings.Desktop_Input_Key_Repeat.Read;
            begin
               if R.Kind = Present then
                  Scratch.Has_Input := True;
                  Scratch.Input.Key_Repeat_Enabled := R.Item.Enabled;
                  Scratch.Input.Key_Repeat_Delay_Ms :=
                    DS.Repeat_Delay_Ms
                      (Natural'Max (DS.Repeat_Delay_Min,
                                    Natural'Min (DS.Repeat_Delay_Max,
                                                 Natural (R.Item.Initial_Delay))));
                  Scratch.Input.Key_Repeat_Rate_Hz :=
                    DS.Repeat_Rate_Hz
                      (Natural'Max (DS.Repeat_Rate_Min,
                                    Natural'Min (DS.Repeat_Rate_Max,
                                                 Natural (R.Item.Rate))));
               end if;
            end;
            Step_Index := 6;
            More_Work := True;

         when 6 =>
            declare
               R : constant Startup.Settings.Desktop_Display_Scale.Reading :=
                 Startup.Settings.Desktop_Display_Scale.Read;
            begin
               if R.Kind = Present then
                  Scratch.Has_Scale := True;
                  Scratch.Scale := R.Item;
               end if;
            end;
            Step_Index := 7;
            More_Work := True;

         when 7 =>
            declare
               R   : constant Startup.Settings.Power_Display.Reading :=
                 Startup.Settings.Power_Display.Read ("policy");
               Pol : CuBit.Screen_Power.Policy;
               OK  : Boolean := False;
            begin
               if R.Kind = Present then
                  CuBit.Screen_Power.Decode_Policy (CuBit.Settings.Image (R.Item), Pol, OK);
                  if OK then
                     Scratch.Has_Screen_Power := True;
                     Scratch.Screen_Power := Pol;
                  end if;
               end if;
            end;
            Step_Index := 8;
            More_Work := True;

         when 8 =>
            declare
               R    : constant Startup.Settings.Power_Display.Reading :=
                 Startup.Settings.Power_Display.Read ("action");
               Trig : CuBit.Screen_Power.Trigger_Request;
               OK   : Boolean := False;
            begin
               if R.Kind = Present then
                  CuBit.Screen_Power.Decode_Trigger (CuBit.Settings.Image (R.Item), Trig, OK);
                  if OK then
                     Scratch.Has_Power_Trigger := True;
                     Scratch.Power_Trigger := Trig;
                  end if;
               end if;
            end;
            Step_Index := 9;
            More_Work := True;

         when 9 =>
            declare
               package DSc renames CuBit.Display_Scenes;
               Key_Snap : DSc.Scene_Key;
            begin
               AW.Lock;
               Key_Snap := Active_Key;
               AW.Unlock;
               if Key_Snap.Len > 0 then
                  declare
                     R     : constant Startup.Settings.Desktop_Display_Scene.Reading :=
                       Startup.Settings.Desktop_Display_Scene.Read (DSc.Key_Text (Key_Snap));
                     Sc    : DSc.Scene;
                     Valid : Boolean := False;
                  begin
                     if R.Kind = Present then
                        DSc.Decode (CuBit.Settings.Image (R.Item), Sc, Valid);
                        if Valid then
                           Scratch.Has_Display_Scene := True;
                           Scratch.Display_Scene_Key := Key_Snap;
                           Scratch.Display_Scene := Sc;
                        end if;
                     end if;
                  end;
               end if;
            end;
            Step_Index := 0;
            AW.Lock;
            Staged := Scratch;
            Staged_Ready := True;
            AW.Set_Ready_Locked (AW.Job_Config_Sync, True);
            AW.Unlock;
            Notify_Main := True;

         when 10 =>
            Step_Index := 0;
      end case;
   end Step_Config_Sync;

   procedure Start is
   begin
      AW.Start;
      AW.Lock;
      if not Worker_Started then
         AW.Register_Handler_Locked (AW.Job_Config_Sync, Step_Config_Sync'Access);
         Worker_Started := True;
      end if;
      AW.Unlock;
   end Start;

   procedure Stop is
   begin
      AW.Lock;
      Worker_Started := False;
      Staged_Ready := False;
      AW.Set_Ready_Locked (AW.Job_Config_Sync, False);
      AW.Unlock;
   end Stop;

   procedure Set_Active_Scene_Key (Key : CuBit.Display_Scenes.Scene_Key) is
   begin
      AW.Lock;
      Active_Key := Key;
      AW.Unlock;
   end Set_Active_Scene_Key;

   procedure Request_Poll is
   begin
      AW.Lock;
      if Worker_Started then
         AW.Set_Pending_Locked (AW.Job_Config_Sync, True);
      end if;
      AW.Unlock;
   end Request_Poll;

   function Has_Ready return Boolean is
      Result : Boolean;
   begin
      AW.Lock;
      Result := Staged_Ready;
      AW.Unlock;
      return Result;
   end Has_Ready;

   procedure Take (Data : out Snapshot; Ready : out Boolean) is
   begin
      AW.Lock;
      Data := Staged;
      Ready := Staged_Ready;
      Staged_Ready := False;
      AW.Set_Ready_Locked (AW.Job_Config_Sync, False);
      AW.Unlock;
   end Take;
end Desktop_Config_Sync;
