pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with USB_Mouse_Report;

procedure Mouse_Report_Tests is
   package MR renames USB_Mouse_Report;
   Passed, Failed : Natural := 0;

   procedure Check (Name : String; OK : Boolean) is
   begin
      if OK then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Put_Line ("FAIL: " & Name);
      end if;
   end Check;

   --  1. Standard 4-byte USB wheel mouse descriptor (no Report ID, 8-bit X/Y/Wheel).
   Std_Wheel_Desc : constant MR.Byte_Array :=
     [16#05#, 16#01#,        --  Usage Page (Generic Desktop)
      16#09#, 16#02#,        --  Usage (Mouse)
      16#A1#, 16#01#,        --  Collection (Application)
      16#09#, 16#01#,        --  Usage (Pointer)
      16#A1#, 16#00#,        --  Collection (Physical)
      16#05#, 16#09#,        --  Usage Page (Button)
      16#19#, 16#01#,        --  Usage Minimum (1)
      16#29#, 16#03#,        --  Usage Maximum (3)
      16#15#, 16#00#,        --  Logical Minimum (0)
      16#25#, 16#01#,        --  Logical Maximum (1)
      16#95#, 16#03#,        --  Report Count (3)
      16#75#, 16#01#,        --  Report Size (1)
      16#81#, 16#02#,        --  Input (Data, Var, Abs)
      16#95#, 16#01#,        --  Report Count (1)
      16#75#, 16#05#,        --  Report Size (5)
      16#81#, 16#03#,        --  Input (Const, Var, Abs)
      16#05#, 16#01#,        --  Usage Page (Generic Desktop)
      16#09#, 16#30#,        --  Usage (X)
      16#09#, 16#31#,        --  Usage (Y)
      16#09#, 16#38#,        --  Usage (Wheel)
      16#15#, 16#81#,        --  Logical Minimum (-127)
      16#25#, 16#7F#,        --  Logical Maximum (127)
      16#75#, 16#08#,        --  Report Size (8)
      16#95#, 16#03#,        --  Report Count (3)
      16#81#, 16#06#,        --  Input (Data, Var, Rel)
      16#C0#, 16#C0#];

   --  2. Logitech-style wireless mouse descriptor: Report ID 2, 16 buttons,
   --     12-bit signed X/Y, 8-bit signed Wheel.
   Logitech_12bit_Desc : constant MR.Byte_Array :=
     [16#05#, 16#01#,        --  Usage Page (Generic Desktop)
      16#09#, 16#02#,        --  Usage (Mouse)
      16#A1#, 16#01#,        --  Collection (Application)
      16#85#, 16#02#,        --  Report ID (2)
      16#09#, 16#01#,        --  Usage (Pointer)
      16#A1#, 16#00#,        --  Collection (Physical)
      16#05#, 16#09#,        --  Usage Page (Button)
      16#19#, 16#01#,        --  Usage Minimum (1)
      16#29#, 16#10#,        --  Usage Maximum (16)
      16#95#, 16#10#,        --  Report Count (16)
      16#75#, 16#01#,        --  Report Size (1)
      16#81#, 16#02#,        --  Input (Data, Var, Abs)
      16#05#, 16#01#,        --  Usage Page (Generic Desktop)
      16#09#, 16#30#,        --  Usage (X)
      16#09#, 16#31#,        --  Usage (Y)
      16#75#, 16#0C#,        --  Report Size (12)
      16#95#, 16#02#,        --  Report Count (2)
      16#81#, 16#06#,        --  Input (Data, Var, Rel)
      16#09#, 16#38#,        --  Usage (Wheel)
      16#75#, 16#08#,        --  Report Size (8)
      16#95#, 16#01#,        --  Report Count (1)
      16#81#, 16#06#,        --  Input (Data, Var, Rel)
      16#C0#, 16#C0#];

   --  3. 3-byte boot mouse with NO wheel: should fall back (Valid = False).
   No_Wheel_Desc : constant MR.Byte_Array :=
     [16#05#, 16#01#, 16#09#, 16#02#, 16#A1#, 16#01#,
      16#05#, 16#09#, 16#19#, 16#01#, 16#29#, 16#03#,
      16#95#, 16#03#, 16#75#, 16#01#, 16#81#, 16#02#,
      16#95#, 16#01#, 16#75#, 16#05#, 16#81#, 16#03#,
      16#05#, 16#01#, 16#09#, 16#30#, 16#09#, 16#31#,
      16#75#, 16#08#, 16#95#, 16#02#, 16#81#, 16#06#,
      16#C0#];

   L : MR.Layout;
   Btns : Unsigned_8;
   DX, DY, DZ : Integer;
   OK : Boolean;
begin
   --  Test 1: standard 4-byte wheel mouse
   MR.Parse (Std_Wheel_Desc, L);
   Check ("std wheel: parsed valid", L.Valid and then not L.Has_Report_ID and then L.Min_Bytes = 4);
   MR.Decode (L, [16#01#, 16#0A#, 16#FB#, 16#FF#], Btns, DX, DY, DZ, OK);
   Check ("std wheel: decode left btn, +10, -5, wheel -1",
          OK and then Btns = 1 and then DX = 10 and then DY = -5 and then DZ = -1);
   MR.Decode (L, [16#00#, 16#00#, 16#00#, 16#02#], Btns, DX, DY, DZ, OK);
   Check ("std wheel: decode wheel +2", OK and then Btns = 0 and then DZ = 2);

   --  Test 2: Logitech-style Report ID 2 + 12-bit X/Y + 8-bit Wheel
   MR.Parse (Logitech_12bit_Desc, L);
   Check ("12-bit wheel: parsed valid with Report ID 2",
          L.Valid and then L.Has_Report_ID and then L.Report_ID = 2
          and then L.X_Size = 12 and then L.Y_Size = 12 and then L.Min_Bytes = 7);
   --  Packet: ID=2, btns=0x0002 (right), X=-10 (0xFF6), Y=+20 (0x014), Wheel=+1
   --  Bits 24..35 = X = 0xFF6 -> byte3 = 0xF6, low nibble byte4 = 0xF
   --  Bits 36..47 = Y = 0x014 -> high nibble byte4 = 0x4, byte5 = 0x01
   --  Byte6 = Wheel = 0x01
   MR.Decode (L, [16#02#, 16#02#, 16#00#, 16#F6#, 16#4F#, 16#01#, 16#01#], Btns, DX, DY, DZ, OK);
   Check ("12-bit wheel: decode right btn, X=-10, Y=+20, wheel=+1",
          OK and then Btns = 2 and then DX = -10 and then DY = 20 and then DZ = 1);
   --  Wrong Report ID (e.g. Report ID 3 consumer control) ignored cleanly.
   MR.Decode (L, [16#03#, 16#01#, 16#00#, 16#00#, 16#00#, 16#00#, 16#00#], Btns, DX, DY, DZ, OK);
   Check ("12-bit wheel: ignores non-mouse report ID", not OK);

   --  Test 3: no wheel falls back to boot protocol
   MR.Parse (No_Wheel_Desc, L);
   Check ("no wheel: falls back to boot protocol", not L.Valid);

   Put_Line ("usb-mouse-report:" & Passed'Image & " passed," & Failed'Image & " failed");
   if Failed > 0 then
      raise Program_Error;
   end if;
end Mouse_Report_Tests;
