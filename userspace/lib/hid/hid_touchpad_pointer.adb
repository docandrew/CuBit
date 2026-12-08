pragma Ada_2022;
with HID_Axis_Motion;
package body HID_Touchpad_Pointer with SPARK_Mode is
   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;
   use type Pointer_Pending.Button_State;
   Empty_Report : constant HID_Motion_Fragments.Frame := (Buttons => 0, X => 0, Y => 0, Wheel => 0, Flags => 0);
   function Admissible (Range_Value : Axis_Range; Scale : Gain) return Boolean is
      pragma Unreferenced (Scale);
   begin
      return Range_Value.Minimum < Range_Value.Maximum
        and then Motion_Math (Range_Value.Maximum) - Motion_Math (Range_Value.Minimum)
          <= Maximum_Axis_Span;
   end Admissible;
   procedure Clear_Contact (S : in out State) is
   begin
      S.Has_Primary := False; S.ID := 0; S.Last_X := 0; S.Last_Y := 0; S.Remainder_X := 0; S.Remainder_Y := 0;
      S.Two_Finger := False; S.Scroll_Y := 0; S.Scroll_Axis_Rem := 0; S.Scroll_Rem := 0;
   end Clear_Contact;
   procedure Rebase (S : in out State) is
   begin Clear_Contact (S); end Rebase;
   procedure Reset (S : in out State; Result : out Decision) is
   begin
      Result := (Outcome => Reset_Done, Emit => S.Buttons /= 0, Data => Empty_Report);
      Clear_Contact (S); S.Buttons := 0;
   end Reset;
   procedure Configure
     (S : in out State; X_Range, Y_Range : Axis_Range;
      X_Gain, Y_Gain : Gain; X_Direction, Y_Direction : Direction;
      Confidence : Confidence_Policy; Result : out Decision) is
   begin
      Reset (S, Result); S.Configured := False; Result.Outcome := Invalid_Configuration;
      if X_Range.Minimum >= X_Range.Maximum or else Y_Range.Minimum >= Y_Range.Maximum then return; end if;
      if not Admissible (X_Range, X_Gain) or else not Admissible (Y_Range, Y_Gain) then Result.Outcome := Scale_Refused; return; end if;
      S.X_Range := X_Range; S.Y_Range := Y_Range; S.X_Gain := X_Gain; S.Y_Gain := Y_Gain;
      S.X_Direction := X_Direction; S.Y_Direction := Y_Direction; S.Confidence := Confidence;
      S.Configured := True; Result.Outcome := Policy_Configured;
   end Configure;
   procedure Update
     (S : in out State; Samples : Contact_Array;
      Known_Buttons, Pressed_Buttons : Pointer_Pending.Button_State;
      Result : out Decision)
   is
      Selected : Boolean := False;
      ID : Interfaces.Unsigned_32 := 0;
      X, Y : Coordinate := 0;
      Upper_Selected : Boolean := False;
      Upper_ID : Interfaces.Unsigned_32 := 0;
      Upper_X, Upper_Y : Coordinate := 0;
      Eligible_Count : Natural := 0;
      Scroll_Y1, Scroll_Y2 : Coordinate := 0;
      Raw_X, Raw_Y : Long_Long_Integer;
      Candidate_ID : Interfaces.Unsigned_32;
      Known, Certain, Eligible : Boolean;
      Old_Buttons : constant Pointer_Pending.Button_State := S.Buttons;
      Buttons : Pointer_Pending.Button_State;
      DX, DY : Motion_Math := 0;
      Rem_X, Rem_Y : Motion_Math := 0;
      DZ : Pointer_Pending.Wheel_Steps := 0;
      Flags : Pointer_Pending.Device_Flags := 0;
      Scroll_DY : Motion_Math;
      Rem_Scroll_Axis : Motion_Math := 0;
      Avg_Y : Coordinate;
      Clamped_Scroll, Total_Scroll, Notches : Motion_Math;
      Scroll_Clamp : constant Motion_Math := 2 ** 50;
      procedure Refuse is
      begin Reset (S, Result); Result.Outcome := Invalid_Frame; end Refuse;
      procedure Scale_Delta
        (Delta_Value : Motion_Math; Scale : Gain; Orientation : Direction;
         Previous : Motion_Math; Displacement, Remainder : out Motion_Math)
      is
         Safe_Delta : constant Motion_Math :=
           (if Delta_Value > Maximum_Axis_Span then Maximum_Axis_Span
            elsif Delta_Value < -Maximum_Axis_Span then -Maximum_Axis_Span
            else Delta_Value);
         Safe_Prev : constant Motion_Math :=
           (if abs Previous < Motion_Math (Scale.Denominator) then Previous else 0);
      begin
         HID_Axis_Motion.Scale (Long_Long_Integer (Safe_Delta),
           (Scale.Numerator, Scale.Denominator), Orientation = Reversed,
           Safe_Prev, Displacement, Remainder);
      end Scale_Delta;
   begin
      Result := (Outcome => Policy_Not_Configured, Emit => False, Data => Empty_Report);
      if not S.Configured then return; end if;
      if Interfaces.Unsigned_64 (Samples'Length) > Interfaces.Unsigned_64 (Maximum_Contacts) or else
         (Pressed_Buttons and not Known_Buttons) /= 0 then Refuse; return; end if;
      for N in Samples'Range loop
         Candidate_ID := Identity (Samples (N));
         for J in Samples'First .. N - 1 loop
            if Candidate_ID = Identity (Samples (J)) then Refuse; return; end if;
         end loop;
         Known := Confidence_Known (Samples (N)); Certain := Confident (Samples (N));
         if Certain and then not Known then Refuse; return; end if;
         if Active (Samples (N)) and then not Positioned (Samples (N)) then Refuse; return; end if;
         Eligible := Active (Samples (N)) and then Positioned (Samples (N)) and then
           ((Known and then Certain) or else (not Known and then S.Confidence = Accept_Unknown));
         if Eligible then
            Raw_X := X_Value (Samples (N)); Raw_Y := Y_Value (Samples (N));
            if Raw_X < Long_Long_Integer (S.X_Range.Minimum) or else Raw_X > Long_Long_Integer (S.X_Range.Maximum) or else
               Raw_Y < Long_Long_Integer (S.Y_Range.Minimum) or else Raw_Y > Long_Long_Integer (S.Y_Range.Maximum)
            then Refuse; return; end if;
            if Eligible_Count = 0 then
               Scroll_Y1 := Coordinate (Raw_Y);
               Eligible_Count := 1;
            elsif Eligible_Count = 1 then
               Scroll_Y2 := Coordinate (Raw_Y);
               Eligible_Count := 2;
            end if;
            if not Upper_Selected or else Coordinate (Raw_Y) < Upper_Y then
               Upper_Selected := True;
               Upper_ID := Candidate_ID;
               Upper_X := Coordinate (Raw_X);
               Upper_Y := Coordinate (Raw_Y);
            end if;
            if not Selected or else (S.Has_Primary and then Candidate_ID = S.ID) then
               Selected := True; ID := Candidate_ID; X := Coordinate (Raw_X); Y := Coordinate (Raw_Y);
            end if;
         end if;
      end loop;
      Buttons := (Old_Buttons and not Known_Buttons) or Pressed_Buttons;
      if Eligible_Count >= 2 and then Buttons = 0 then
         Avg_Y := Coordinate ((Motion_Math (Scroll_Y1) + Motion_Math (Scroll_Y2)) / 2);
         S.Has_Primary := False; S.ID := 0; S.Last_X := 0; S.Last_Y := 0; S.Remainder_X := 0; S.Remainder_Y := 0;
         if S.Two_Finger then
            Scale_Delta (Motion_Math (Avg_Y) - Motion_Math (S.Scroll_Y),
              S.Y_Gain, S.Y_Direction, S.Scroll_Axis_Rem, Scroll_DY, Rem_Scroll_Axis);
            Clamped_Scroll :=
              (if Scroll_DY > Scroll_Clamp then Scroll_Clamp
               elsif Scroll_DY < -Scroll_Clamp then -Scroll_Clamp
               else Scroll_DY);
            Total_Scroll := S.Scroll_Rem + Clamped_Scroll;
            Notches := Total_Scroll / Scroll_Notch_Step;
            S.Scroll_Rem := Total_Scroll rem Scroll_Notch_Step;
            if Notches > Motion_Math (Pointer_Pending.Wheel_Steps'Last) then
               DZ := Pointer_Pending.Wheel_Steps'Last;
            elsif Notches < Motion_Math (Pointer_Pending.Wheel_Steps'First) then
               DZ := Pointer_Pending.Wheel_Steps'First;
            else
               DZ := Pointer_Pending.Wheel_Steps (Notches);
            end if;
            if DZ /= 0 then
               Flags := Pointer_Pending.Flag_Has_Wheel;
            end if;
         else
            S.Scroll_Rem := 0;
         end if;
         S.Two_Finger := True; S.Scroll_Y := Avg_Y; S.Scroll_Axis_Rem := Rem_Scroll_Axis;
      elsif Selected then
         --  Clickpad click-and-drag: when a button is held with 2+ contacts,
         --  the thumb holding the physical click zone sits at the bottom
         --  (largest Y), so track the uppermost (smallest Y) dragging finger.
         if Buttons /= 0 and then Eligible_Count >= 2 and then Upper_Selected then
            ID := Upper_ID; X := Upper_X; Y := Upper_Y;
         end if;
         S.Two_Finger := False; S.Scroll_Y := 0; S.Scroll_Axis_Rem := 0; S.Scroll_Rem := 0;
         if S.Has_Primary and then ID = S.ID then
            Scale_Delta (Motion_Math (X) - Motion_Math (S.Last_X), S.X_Gain, S.X_Direction, S.Remainder_X, DX, Rem_X);
            Scale_Delta (Motion_Math (Y) - Motion_Math (S.Last_Y), S.Y_Gain, S.Y_Direction, S.Remainder_Y, DY, Rem_Y);
         end if;
         S.Has_Primary := True; S.ID := ID; S.Last_X := X; S.Last_Y := Y; S.Remainder_X := Rem_X; S.Remainder_Y := Rem_Y;
      else Clear_Contact (S);
      end if;
      S.Buttons := Buttons;
      Result.Data := (Buttons => Buttons, X => DX, Y => DY, Wheel => DZ, Flags => Flags);
      Result.Emit := Buttons /= Old_Buttons or else DX /= 0 or else DY /= 0 or else DZ /= 0;
      Result.Outcome := (if Result.Emit then Pointer_Changed else Pointer_Unchanged);
   end Update;
end HID_Touchpad_Pointer;
