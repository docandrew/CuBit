pragma Ada_2022;
with Interfaces;
with HID_Touchpad_Pointer;

package Two_Finger_Scroll_Proof with SPARK_Mode is
   type Contact is record
      ID        : Interfaces.Unsigned_32 := 0;
      Active    : Boolean := False;
      Pos       : Boolean := True;
      Known     : Boolean := True;
      Confident : Boolean := True;
      X, Y      : Long_Long_Integer := 0;
   end record;

   function Get_ID (C : Contact) return Interfaces.Unsigned_32 is (C.ID);
   function Get_Active (C : Contact) return Boolean is (C.Active);
   function Get_Pos (C : Contact) return Boolean is (C.Pos);
   function Get_Known (C : Contact) return Boolean is (C.Known);
   function Get_Conf (C : Contact) return Boolean is (C.Confident);
   function Get_X (C : Contact) return Long_Long_Integer is (C.X);
   function Get_Y (C : Contact) return Long_Long_Integer is (C.Y);

   package TP is new HID_Touchpad_Pointer
     (5, Contact, Get_ID, Get_Active, Get_Pos, Get_Known, Get_Conf, Get_X, Get_Y);
end Two_Finger_Scroll_Proof;
