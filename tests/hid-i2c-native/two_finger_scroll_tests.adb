pragma Ada_2022;
with Ada.Text_IO;
with Interfaces;
with HID_Touchpad_Pointer;
with HID_Motion_Fragments;
with Pointer_Pending;

procedure Two_Finger_Scroll_Tests is
   use type Interfaces.Unsigned_32;
   use type HID_Motion_Fragments.Motion;
   use type Pointer_Pending.Button_State;

   type Test_Contact is record
      ID        : Interfaces.Unsigned_32 := 0;
      Active    : Boolean := False;
      Pos       : Boolean := True;
      Known     : Boolean := True;
      Confident : Boolean := True;
      X, Y      : Long_Long_Integer := 0;
   end record;

   function Get_ID (C : Test_Contact) return Interfaces.Unsigned_32 is (C.ID);
   function Get_Active (C : Test_Contact) return Boolean is (C.Active);
   function Get_Pos (C : Test_Contact) return Boolean is (C.Pos);
   function Get_Known (C : Test_Contact) return Boolean is (C.Known);
   function Get_Conf (C : Test_Contact) return Boolean is (C.Confident);
   function Get_X (C : Test_Contact) return Long_Long_Integer is (C.X);
   function Get_Y (C : Test_Contact) return Long_Long_Integer is (C.Y);

   package TP is new HID_Touchpad_Pointer
     (5, Test_Contact, Get_ID, Get_Active, Get_Pos, Get_Known, Get_Conf, Get_X, Get_Y);
   use type TP.Status;

   S      : TP.State;
   Dec    : TP.Decision;
   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Name : String) is
   begin
      if Cond then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Name);
      end if;
   end Check;
begin
   --  Configure touchpad with 1:1 gain, Y reversed (HID down -> PS/2 up).
   TP.Configure
     (S, X_Range => (0, 4095), Y_Range => (0, 2047),
      X_Gain => (1, 1), Y_Gain => (1, 1),
      X_Direction => TP.As_Reported, Y_Direction => TP.Reversed,
      Confidence => TP.Require_Confident, Result => Dec);
   Check (Dec.Outcome = TP.Policy_Configured, "configure");

   --  1. Single-finger anchor and motion.
   TP.Update (S, [1 => (ID => 1, Active => True, X => 500, Y => 500, others => <>)], 0, 0, Dec);
   Check (not Dec.Emit, "single finger initial anchor emits nothing");

   TP.Update (S, [1 => (ID => 1, Active => True, X => 510, Y => 520, others => <>)], 0, 0, Dec);
   Check (Dec.Emit and then Dec.Data.X = 10 and then Dec.Data.Y = -20 and then Dec.Data.Wheel = 0,
          "single finger moves cursor with Y reversed");

   --  2. Second finger lands: enters two-finger scroll mode, anchors with no motion or wheel.
   TP.Update
     (S,
      [1 => (ID => 1, Active => True, X => 510, Y => 520, others => <>),
       2 => (ID => 2, Active => True, X => 610, Y => 540, others => <>)],
      0, 0, Dec);
   Check (not Dec.Emit and then Dec.Data.X = 0 and then Dec.Data.Y = 0 and then Dec.Data.Wheel = 0,
          "two-finger entry establishes scroll anchor without cursor jump");

   --  3. Two fingers drag up (decreasing HID Y by 30 -> Reversed +30 -> +1 wheel notch, rem +6).
   TP.Update
     (S,
      [1 => (ID => 1, Active => True, X => 530, Y => 490, others => <>),
       2 => (ID => 2, Active => True, X => 630, Y => 510, others => <>)],
      0, 0, Dec);
   Check (Dec.Emit and then Dec.Data.X = 0 and then Dec.Data.Y = 0
          and then Dec.Data.Wheel = 1 and then Dec.Data.Flags = Pointer_Pending.Flag_Has_Wheel,
          "two-finger drag up emits +1 wheel notch and zero X/Y");

   --  4. Small drag up by 18 more (+6 rem + 18 = 24 -> +1 notch).
   TP.Update
     (S,
      [1 => (ID => 1, Active => True, X => 535, Y => 472, others => <>),
       2 => (ID => 2, Active => True, X => 635, Y => 492, others => <>)],
      0, 0, Dec);
   Check (Dec.Emit and then Dec.Data.Wheel = 1 and then Dec.Data.X = 0 and then Dec.Data.Y = 0,
          "remainder accumulates cleanly to next notch");

   --  5. Two fingers drag down by 48 (increasing HID Y -> Reversed -48 -> -2 notches).
   TP.Update
     (S,
      [1 => (ID => 1, Active => True, X => 540, Y => 520, others => <>),
       2 => (ID => 2, Active => True, X => 640, Y => 540, others => <>)],
      0, 0, Dec);
   Check (Dec.Emit and then Dec.Data.Wheel = -2 and then Dec.Data.X = 0 and then Dec.Data.Y = 0,
          "two-finger drag down emits -2 wheel notches");

   --  6. Lift second finger: remaining finger rebases cleanly with ZERO cursor jump!
   TP.Update (S, [1 => (ID => 1, Active => True, X => 540, Y => 520, others => <>)], 0, 0, Dec);
   Check (not Dec.Emit and then Dec.Data.X = 0 and then Dec.Data.Y = 0 and then Dec.Data.Wheel = 0,
          "lifting back to one finger rebases without cursor jump");

   --  7. Subsequent single-finger motion resumes normally from new anchor.
   TP.Update (S, [1 => (ID => 1, Active => True, X => 555, Y => 515, others => <>)], 0, 0, Dec);
   Check (Dec.Emit and then Dec.Data.X = 15 and then Dec.Data.Y = 5 and then Dec.Data.Wheel = 0,
          "single-finger cursor resumes cleanly after two-finger scroll");

   --  8. Clickpad single-finger press and drag (Buttons = 1, 1 finger).
   TP.Update (S, [1 => (ID => 1, Active => True, X => 560, Y => 1800, others => <>)], 1, 1, Dec);
   Check (Dec.Emit and then Dec.Data.Buttons = 1 and then Dec.Data.Wheel = 0,
          "single-finger clickpad press emits button 1");
   TP.Update (S, [1 => (ID => 1, Active => True, X => 580, Y => 1790, others => <>)], 1, 1, Dec);
   Check (Dec.Emit and then Dec.Data.Buttons = 1 and then Dec.Data.X = 20
          and then Dec.Data.Y = 10 and then Dec.Data.Wheel = 0,
          "single-finger click-and-drag moves pointer");

   --  9. Two-finger clickpad drag: thumb holds bottom button (ID 1, Y=1800)
   --     while index finger lands above it (ID 2, Y=600) and slides.
   TP.Update
     (S,
      [1 => (ID => 1, Active => True, X => 580, Y => 1800, others => <>),
       2 => (ID => 2, Active => True, X => 1000, Y => 600, others => <>)],
      1, 1, Dec);
   Check (not Dec.Emit and then Dec.Data.X = 0 and then Dec.Data.Y = 0 and then Dec.Data.Wheel = 0,
          "two-finger clickpad drag switches to upper finger without cursor jump");

   TP.Update
     (S,
      [1 => (ID => 1, Active => True, X => 582, Y => 1805, others => <>),
       2 => (ID => 2, Active => True, X => 1050, Y => 570, others => <>)],
      1, 1, Dec);
   Check (Dec.Emit and then Dec.Data.Buttons = 1 and then Dec.Data.X = 50
          and then Dec.Data.Y = 30 and then Dec.Data.Wheel = 0,
          "two-finger clickpad drag moves pointer via upper finger, not wheel");

   --  10. Release clickpad button cleanly.
   TP.Update
     (S,
      [1 => (ID => 1, Active => True, X => 582, Y => 1805, others => <>),
       2 => (ID => 2, Active => True, X => 1050, Y => 570, others => <>)],
      1, 0, Dec);
   Check (Dec.Emit and then Dec.Data.Buttons = 0 and then Dec.Data.X = 0 and then Dec.Data.Y = 0,
          "releasing clickpad button emits button 0 cleanly");

   Ada.Text_IO.Put_Line
     ("two-finger-scroll:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed");
   if Failed > 0 then
      raise Program_Error with "two-finger scroll test failed";
   end if;
end Two_Finger_Scroll_Tests;
