------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body Boot_Picker_Logic with SPARK_Mode is

   function Initial
     (Count           : Boot_Config.Generation_Index;
      Default_Index   : Boot_Config.Generation_Index;
      Timeout_Seconds : Natural;
      Initial_Mode    : Boot_Config.Boot_Mode) return Picker_State
   is
      Ticks : constant Natural := Timeout_Seconds * Ticks_Per_Second;
   begin
      return
        (Count            => Count,
         Selected         => Default_Index,
         Total_Ticks      => Ticks,
         Remaining_Ticks  => Ticks,
         Countdown_Active         => Ticks > 0,
         Help_Open                => False,
         Firmware_Setup_Requested => False,
         Done                     => Ticks = 0,
         Chosen_Mode      => Initial_Mode);
   end Initial;

   procedure Handle_Key (S : in out Picker_State; Key : Key_Event) is
   begin
      if S.Done or else Key = Key_None then
         return;
      end if;

      if S.Help_Open then
         if Key in Key_Help | Key_Escape | Key_Enter then
            S.Help_Open := False;
         end if;
         return;
      end if;

      case Key is
         when Key_None =>
            null;
         when Key_Up =>
            S.Countdown_Active := False;
            if S.Selected > 1 then
               S.Selected := S.Selected - 1;
            else
               S.Selected := S.Count;
            end if;
         when Key_Down =>
            S.Countdown_Active := False;
            if S.Selected < S.Count then
               S.Selected := S.Selected + 1;
            else
               S.Selected := 1;
            end if;
         when Key_Enter =>
            S.Countdown_Active := False;
            S.Done := True;
         when Key_Converge =>
            S.Countdown_Active := False;
            S.Chosen_Mode := Boot_Config.Converge;
            S.Done := True;
         when Key_Recovery =>
            S.Countdown_Active := False;
            S.Chosen_Mode := Boot_Config.Recovery;
            S.Done := True;
         when Key_Firmware_Setup =>
            S.Countdown_Active := False;
            S.Firmware_Setup_Requested := True;
            S.Done := True;
         when Key_Help =>
            S.Countdown_Active := False;
            S.Help_Open := True;
         when Key_Escape | Key_Other =>
            S.Countdown_Active := False;
      end case;
   end Handle_Key;

   procedure Tick (S : in out Picker_State) is
   begin
      if S.Done or else S.Help_Open or else not S.Countdown_Active then
         return;
      end if;

      if S.Remaining_Ticks > 1 then
         S.Remaining_Ticks := S.Remaining_Ticks - 1;
      else
         S.Remaining_Ticks := 0;
         S.Countdown_Active := False;
         S.Done := True;
      end if;
   end Tick;

end Boot_Picker_Logic;
