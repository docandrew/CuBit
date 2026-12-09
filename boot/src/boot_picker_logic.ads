------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
--
--  SPARK-proved pure navigation & countdown state machine for the interactive
--  3D-beveled GOP generation picker (BOOT-001.3).
------------------------------------------------------------------------------
pragma Ada_2022;
with Boot_Config;

package Boot_Picker_Logic with SPARK_Mode, Pure is

   type Key_Event is
     (Key_None,
      Key_Up,
      Key_Down,
      Key_Enter,
      Key_Converge,
      Key_Recovery,
      Key_Firmware_Setup,
      Key_Help,
      Key_Escape,
      Key_Other);

   Ticks_Per_Second : constant := 20; --  50 ms poll interval
   Max_Ticks        : constant := 300 * Ticks_Per_Second;

   type Picker_State is record
      Count            : Boot_Config.Generation_Index := 1;
      Selected         : Boot_Config.Generation_Index := 1;
      Total_Ticks      : Natural range 0 .. Max_Ticks := 0;
      Remaining_Ticks  : Natural range 0 .. Max_Ticks := 0;
      Countdown_Active : Boolean                      := False;
      Help_Open                : Boolean                      := False;
      Firmware_Setup_Requested : Boolean                      := False;
      Done                     : Boolean                      := False;
      Chosen_Mode      : Boot_Config.Boot_Mode        := Boot_Config.Normal;
   end record;

   function Valid (S : Picker_State) return Boolean is
     (S.Selected <= S.Count and then S.Remaining_Ticks <= S.Total_Ticks);

   function Initial
     (Count           : Boot_Config.Generation_Index;
      Default_Index   : Boot_Config.Generation_Index;
      Timeout_Seconds : Natural;
      Initial_Mode    : Boot_Config.Boot_Mode) return Picker_State
   with Pre  => Default_Index <= Count and then Timeout_Seconds <= 300,
        Post => Valid (Initial'Result)
                and then Initial'Result.Count = Count
                and then Initial'Result.Selected = Default_Index
                and then (if Timeout_Seconds = 0 then Initial'Result.Done);

   procedure Handle_Key (S : in out Picker_State; Key : Key_Event)
   with Pre  => Valid (S),
        Post => Valid (S) and then S.Count = S'Old.Count;

   procedure Tick (S : in out Picker_State)
   with Pre  => Valid (S),
        Post => Valid (S)
                and then S.Count = S'Old.Count
                and then S.Selected = S'Old.Selected;

end Boot_Picker_Logic;
