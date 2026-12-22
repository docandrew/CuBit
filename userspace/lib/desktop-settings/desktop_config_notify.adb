------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body Desktop_Config_Notify with SPARK_Mode is
   use Interfaces;

   Flag_Mirror_Active : constant Unsigned_64 := 16#01#;
   Flag_Has_Secondary : constant Unsigned_64 := 16#02#;
   Flag_Auto_Scale    : constant Unsigned_64 := 16#04#;

   Flag_Is_Primary    : constant Unsigned_64 := 16#01#;

   Origin_Bias        : constant Long_Long_Integer := 2 ** 24;
   Origin_Max_Biased  : constant Unsigned_64 := 2 ** 25;

   function Encode_Summary (Info : Display_Summary) return Wire_Words is
      Flags : Unsigned_64 := 0;
   begin
      if Info.Mirror_Active then
         Flags := Flags or Flag_Mirror_Active;
      end if;
      if Info.Has_Secondary then
         Flags := Flags or Flag_Has_Secondary;
      end if;
      if Info.Auto_Scale then
         Flags := Flags or Flag_Auto_Scale;
      end if;
      return
        [0 => Unsigned_64 (Info.Active_Count)
              or Shift_Left (Unsigned_64 (Info.Primary_Index), 8)
              or Shift_Left (Flags, 16),
         1 => Unsigned_64 (Info.Primary_Display),
         2 => Unsigned_64 (Info.Connected_Count),
         3 => 0];
   end Encode_Summary;

   procedure Decode_Summary
     (Words : Wire_Words;
      Info  : out Display_Summary;
      Valid : out Boolean)
   is
      Raw_Active : constant Unsigned_64 := Words (0) and 16#FF#;
      Raw_Prim   : constant Unsigned_64 := Shift_Right (Words (0), 8) and 16#FF#;
      Flags      : constant Unsigned_64 := Shift_Right (Words (0), 16) and 16#FF#;
      Raw_Disp   : constant Unsigned_64 := Words (1);
      Raw_Conn   : constant Unsigned_64 := Words (2);
   begin
      Info := (others => <>);
      Valid := False;
      if Raw_Active > Unsigned_64 (DS.Max_Scene_Outputs)
        or else Raw_Conn > Unsigned_64 (DS.Max_Scene_Outputs)
        or else Raw_Prim > Raw_Active
        or else Raw_Disp = 0
      then
         return;
      end if;
      Info :=
        (Active_Count    => DS.Scene_Output_Count (Raw_Active),
         Connected_Count => DS.Scene_Output_Count (Raw_Conn),
         Primary_Index   => DS.Scene_Output_Count (Raw_Prim),
         Primary_Display => DL.Named_Display_ID (Raw_Disp),
         Mirror_Active   => (Flags and Flag_Mirror_Active) /= 0,
         Has_Secondary   => (Flags and Flag_Has_Secondary) /= 0,
         Auto_Scale      => (Flags and Flag_Auto_Scale) /= 0);
      Valid := True;
   end Decode_Summary;

   function Encode_Output_Geometry (Item : Output_Geometry_Snapshot) return Wire_Words is
      BX : constant Unsigned_64 :=
        Unsigned_64 (Long_Long_Integer (Item.Geometry.X) + Origin_Bias);
      BY : constant Unsigned_64 :=
        Unsigned_64 (Long_Long_Integer (Item.Geometry.Y) + Origin_Bias);
      W2 : constant Unsigned_64 :=
        Unsigned_64 (Item.Geometry.Width)
        or Shift_Left (Unsigned_64 (Item.Geometry.Height), 16)
        or Shift_Left (Unsigned_64 (Item.Geometry.Scale.Numerator), 32)
        or Shift_Left (Unsigned_64 (Item.Geometry.Scale.Denominator), 40)
        or Shift_Left (Unsigned_64 (DG.Orientation'Pos (Item.Geometry.Rotation)), 48);
      W3 : constant Unsigned_64 := (if Item.Is_Primary then Flag_Is_Primary else 0);
   begin
      return
        [0 => Unsigned_64 (Item.Display),
         1 => BX or Shift_Left (BY, 32),
         2 => W2,
         3 => W3];
   end Encode_Output_Geometry;

   procedure Decode_Output_Geometry
     (Words : Wire_Words;
      Item  : out Output_Geometry_Snapshot;
      Valid : out Boolean)
   is
      Raw_Disp : constant Unsigned_64 := Words (0);
      BX       : constant Unsigned_64 := Words (1) and 16#FFFF_FFFF#;
      BY       : constant Unsigned_64 := Shift_Right (Words (1), 32) and 16#FFFF_FFFF#;
      Raw_W    : constant Unsigned_64 := Words (2) and 16#FFFF#;
      Raw_H    : constant Unsigned_64 := Shift_Right (Words (2), 16) and 16#FFFF#;
      Raw_SN   : constant Unsigned_64 := Shift_Right (Words (2), 32) and 16#FF#;
      Raw_SD   : constant Unsigned_64 := Shift_Right (Words (2), 40) and 16#FF#;
      Raw_Rot  : constant Unsigned_64 := Shift_Right (Words (2), 48) and 16#FF#;
   begin
      Item := (others => <>);
      Valid := False;
      if Raw_Disp = 0
        or else BX > Origin_Max_Biased
        or else BY > Origin_Max_Biased
        or else Raw_W < Unsigned_64 (DG.Physical_Extent'First)
        or else Raw_W > Unsigned_64 (DG.Physical_Extent'Last)
        or else Raw_H < Unsigned_64 (DG.Physical_Extent'First)
        or else Raw_H > Unsigned_64 (DG.Physical_Extent'Last)
        or else Raw_SN < Unsigned_64 (DG.Scale_Component'First)
        or else Raw_SN > Unsigned_64 (DG.Scale_Component'Last)
        or else Raw_SD < Unsigned_64 (DG.Scale_Component'First)
        or else Raw_SD > Unsigned_64 (DG.Scale_Component'Last)
        or else Raw_Rot > Unsigned_64 (DG.Orientation'Pos (DG.Orientation'Last))
      then
         return;
      end if;
      Item :=
        (Display    => DL.Named_Display_ID (Raw_Disp),
         Geometry   =>
           (Width    => DG.Physical_Extent (Raw_W),
            Height   => DG.Physical_Extent (Raw_H),
            Rotation => DG.Orientation'Val (Natural (Raw_Rot)),
            Scale    =>
              (Numerator   => DG.Scale_Component (Raw_SN),
               Denominator => DG.Scale_Component (Raw_SD)),
            X        => DG.Output_Origin (Long_Long_Integer (BX) - Origin_Bias),
            Y        => DG.Output_Origin (Long_Long_Integer (BY) - Origin_Bias)),
         Is_Primary => (Words (3) and Flag_Is_Primary) /= 0);
      Valid := True;
   end Decode_Output_Geometry;

   function Encode_Monitor_Key (Key : DS.Monitor_Key) return Wire_Words is
      W0 : Unsigned_64 := 0;
      W1 : Unsigned_64 := 0;
      W2 : Unsigned_64;
   begin
      for I in 1 .. 8 loop
         W0 := W0 or Shift_Left (Unsigned_64 (Character'Pos (Key (I))), 8 * (I - 1));
      end loop;
      for I in 9 .. 16 loop
         W1 := W1 or Shift_Left (Unsigned_64 (Character'Pos (Key (I))), 8 * (I - 9));
      end loop;
      W2 := Unsigned_64 (Character'Pos (Key (17)))
            or Shift_Left (Unsigned_64 (DS.Monitor_Key_Length), 8);
      return [0 => W0, 1 => W1, 2 => W2, 3 => 0];
   end Encode_Monitor_Key;

   procedure Decode_Monitor_Key
     (Words : Wire_Words;
      Key   : out DS.Monitor_Key;
      Valid : out Boolean)
   is
      Raw_Len : constant Unsigned_64 := Shift_Right (Words (2), 8) and 16#FF#;
      B       : Unsigned_64;
   begin
      Key := DS.Unknown_Monitor;
      Valid := False;
      if Raw_Len /= Unsigned_64 (DS.Monitor_Key_Length) then
         return;
      end if;
      for I in 1 .. 8 loop
         B := Shift_Right (Words (0), 8 * (I - 1)) and 16#FF#;
         if B < 32 or else B > 126 then
            return;
         end if;
         Key (I) := Character'Val (Natural (B));
      end loop;
      for I in 9 .. 16 loop
         B := Shift_Right (Words (1), 8 * (I - 9)) and 16#FF#;
         if B < 32 or else B > 126 then
            return;
         end if;
         Key (I) := Character'Val (Natural (B));
      end loop;
      B := Words (2) and 16#FF#;
      if B < 32 or else B > 126 then
         return;
      end if;
      Key (17) := Character'Val (Natural (B));
      Valid := True;
   end Decode_Monitor_Key;

   Flag_Saved_Auto   : constant Unsigned_64 := 16#01#;
   Flag_Identified   : constant Unsigned_64 := 16#02#;
   Flag_Modeset_Auto : constant Unsigned_64 := 16#04#;

   Flag_Cmd_Auto       : constant Unsigned_64 := 16#01#;
   Flag_Cmd_Exact_Rate : constant Unsigned_64 := 16#02#;

   function Encode_Modes_Summary (Info : Output_Modes_Summary) return Wire_Words is
      Flags : Unsigned_64 := 0;
   begin
      if Info.Saved_Auto then
         Flags := Flags or Flag_Saved_Auto;
      end if;
      if Info.Identified then
         Flags := Flags or Flag_Identified;
      end if;
      if Info.Modeset_Auto then
         Flags := Flags or Flag_Modeset_Auto;
      end if;
      return
        [0 => Unsigned_64 (Info.Mode_Count)
              or Shift_Left (Unsigned_64 (Info.Current_Row), 16)
              or Shift_Left (Unsigned_64 (Info.Saved_Row), 32)
              or Shift_Left (Flags, 48),
         1 => Mode_Trial_Status'Enum_Rep (Info.Trial_Status)
              or Shift_Left (Unsigned_64 (Info.Trial_Seconds), 8),
         2 => 0,
         3 => 0];
   end Encode_Modes_Summary;

   procedure Decode_Modes_Summary
     (Words : Wire_Words;
      Info  : out Output_Modes_Summary;
      Valid : out Boolean)
   is
      Raw_Count : constant Unsigned_64 := Words (0) and 16#FFFF#;
      Raw_Cur   : constant Unsigned_64 := Shift_Right (Words (0), 16) and 16#FFFF#;
      Raw_Saved : constant Unsigned_64 := Shift_Right (Words (0), 32) and 16#FFFF#;
      Flags     : constant Unsigned_64 := Shift_Right (Words (0), 48) and 16#FF#;
      Raw_State : constant Unsigned_64 := Words (1) and 16#FF#;
      Raw_Secs  : constant Unsigned_64 := Shift_Right (Words (1), 8) and 16#FF#;
   begin
      Info := (others => <>);
      Valid := False;
      if Raw_Cur > Raw_Count
        or else Raw_Saved > Raw_Count
        or else Raw_State > Mode_Trial_Status'Enum_Rep (Mode_Trial_Status'Last)
        or else Raw_Secs > Unsigned_64 (Trial_Countdown'Last)
      then
         return;
      end if;
      Info :=
        (Mode_Count    => OM.Mode_Count (Raw_Count),
         Current_Row   => OM.Mode_Count (Raw_Cur),
         Saved_Row     => OM.Mode_Count (Raw_Saved),
         Saved_Auto    => (Flags and Flag_Saved_Auto) /= 0,
         Identified    => (Flags and Flag_Identified) /= 0,
         Modeset_Auto  => (Flags and Flag_Modeset_Auto) /= 0,
         Trial_Status  =>
           (case Raw_State is
              when 0 => Trial_Idle,
              when 1 => Trial_Switching,
              when 2 => Trial_Asking,
              when 3 => Trial_Kept,
              when 4 => Trial_Refused,
              when 5 => Trial_Reverted,
              when 6 => Trial_Timed_Out,
              when others => Trial_Session_Only),
         Trial_Seconds => Trial_Countdown (Raw_Secs));
      Valid := True;
   end Decode_Modes_Summary;

   function Encode_Mode_Command (Cmd : Output_Mode_Command) return Wire_Words is
      use type OM.Rate_Choice;
      Flags : Unsigned_64 := 0;
   begin
      if Cmd.Auto then
         Flags := Flags or Flag_Cmd_Auto;
      end if;
      if Cmd.Request.Rate = OM.Exact_Rate then
         Flags := Flags or Flag_Cmd_Exact_Rate;
      end if;
      return
        [0 => Output_Slot'Enum_Rep (Cmd.Target) or Shift_Left (Flags, 8),
         1 => Unsigned_64 (Cmd.Request.Size.Width),
         2 => Unsigned_64 (Cmd.Request.Size.Height),
         3 => (case Cmd.Request.Rate is
                 when OM.Exact_Rate => Unsigned_64 (Cmd.Request.Refresh),
                 when OM.Best_Rate  => 0)];
   end Encode_Mode_Command;

   procedure Decode_Mode_Command
     (Words : Wire_Words;
      Cmd   : out Output_Mode_Command;
      Valid : out Boolean)
   is
      Raw_Slot : constant Unsigned_64 := Words (0) and 16#FF#;
      Flags    : constant Unsigned_64 := Shift_Right (Words (0), 8) and 16#FF#;
      Raw_W    : constant Unsigned_64 := Words (1);
      Raw_H    : constant Unsigned_64 := Words (2);
      Raw_MHz  : constant Unsigned_64 := Words (3);
      Is_Auto  : constant Boolean := (Flags and Flag_Cmd_Auto) /= 0;
      Is_Exact : constant Boolean := (Flags and Flag_Cmd_Exact_Rate) /= 0;
   begin
      Cmd := (others => <>);
      Valid := False;
      if Raw_Slot > 1 then
         return;
      end if;
      if Is_Auto then
         Cmd :=
           (Target  => (if Raw_Slot = 0 then Primary_Output else Secondary_Output),
            Auto    => True,
            Request => (OM.Best_Rate, (1, 1)));
         Valid := True;
         return;
      end if;
      if Raw_W < Unsigned_64 (OD.Extent'First) or else Raw_W > Unsigned_64 (OD.Extent'Last)
        or else Raw_H < Unsigned_64 (OD.Extent'First) or else Raw_H > Unsigned_64 (OD.Extent'Last)
      then
         return;
      end if;
      if Is_Exact then
         if Raw_MHz < Unsigned_64 (OM.Millihertz'First)
           or else Raw_MHz > Unsigned_64 (OM.Millihertz'Last)
         then
            return;
         end if;
         Cmd :=
           (Target  => (if Raw_Slot = 0 then Primary_Output else Secondary_Output),
            Auto    => False,
            Request => (Rate    => OM.Exact_Rate,
                        Size    => (Width => OD.Extent (Raw_W), Height => OD.Extent (Raw_H)),
                        Refresh => OM.Millihertz (Raw_MHz)));
      else
         Cmd :=
           (Target  => (if Raw_Slot = 0 then Primary_Output else Secondary_Output),
            Auto    => False,
            Request => (Rate => OM.Best_Rate,
                        Size => (Width => OD.Extent (Raw_W), Height => OD.Extent (Raw_H))));
      end if;
      Valid := True;
   end Decode_Mode_Command;
end Desktop_Config_Notify;
