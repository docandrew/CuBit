pragma Ada_2022;

package body CuBit.Doom_Keys with SPARK_Mode is

   package CK renames CuBit.Keys;
   type Key_Table is array (CK.Key) of Key;

   --  Navigation keys and keypad equivalents map to DOOM's movement/editing
   --  keys. Ctrl fires, Alt strafes, Shift runs, Space uses.
   Keys : constant Key_Table :=
     [CK.Escape          => Key_Escape,
      CK.Digit_1         => Character'Pos ('1'),
      CK.Digit_2         => Character'Pos ('2'),
      CK.Digit_3         => Character'Pos ('3'),
      CK.Digit_4         => Character'Pos ('4'),
      CK.Digit_5         => Character'Pos ('5'),
      CK.Digit_6         => Character'Pos ('6'),
      CK.Digit_7         => Character'Pos ('7'),
      CK.Digit_8         => Character'Pos ('8'),
      CK.Digit_9         => Character'Pos ('9'),
      CK.Digit_0         => Character'Pos ('0'),
      CK.Minus           => Key_Minus,
      CK.Equals          => Key_Equals,
      CK.Backspace       => Key_Backspace,
      CK.Tab             => Key_Tab,
      CK.Q               => Character'Pos ('q'),
      CK.W               => Character'Pos ('w'),
      CK.E               => Character'Pos ('e'),
      CK.R               => Character'Pos ('r'),
      CK.T               => Character'Pos ('t'),
      CK.Y               => Character'Pos ('y'),
      CK.U               => Character'Pos ('u'),
      CK.I               => Character'Pos ('i'),
      CK.O               => Character'Pos ('o'),
      CK.P               => Character'Pos ('p'),
      CK.Left_Bracket    => Character'Pos ('['),
      CK.Right_Bracket   => Character'Pos (']'),
      CK.Enter           => Key_Enter,
      CK.Keypad_Enter    => Key_Enter,
      CK.Left_Control    => Key_Fire,
      CK.Right_Control   => Key_Fire,
      CK.A               => Character'Pos ('a'),
      CK.S               => Character'Pos ('s'),
      CK.D               => Character'Pos ('d'),
      CK.F               => Character'Pos ('f'),
      CK.G               => Character'Pos ('g'),
      CK.H               => Character'Pos ('h'),
      CK.J               => Character'Pos ('j'),
      CK.K               => Character'Pos ('k'),
      CK.L               => Character'Pos ('l'),
      CK.Semicolon       => Character'Pos (';'),
      CK.Apostrophe      => Character'Pos ('''),
      CK.Grave           => Character'Pos ('`'),
      CK.Left_Shift      => Key_Right_Shift,
      CK.Right_Shift     => Key_Right_Shift,
      CK.Backslash       => Character'Pos ('\'),
      CK.Z               => Character'Pos ('z'),
      CK.X               => Character'Pos ('x'),
      CK.C               => Character'Pos ('c'),
      CK.V               => Character'Pos ('v'),
      CK.B               => Character'Pos ('b'),
      CK.N               => Character'Pos ('n'),
      CK.M               => Character'Pos ('m'),
      CK.Comma           => Character'Pos (','),
      CK.Period          => Character'Pos ('.'),
      CK.Slash           => Character'Pos ('/'),
      CK.Keypad_Multiply => Character'Pos ('*'),
      CK.Left_Alt        => Key_Right_Alt,
      CK.Right_Alt       => Key_Right_Alt,
      CK.Space           => Key_Use,
      CK.Caps_Lock       => Key_Caps_Lock,
      CK.F1              => Key_F1,
      CK.F2              => Key_F2,
      CK.F3              => Key_F3,
      CK.F4              => Key_F4,
      CK.F5              => Key_F5,
      CK.F6              => Key_F6,
      CK.F7              => Key_F7,
      CK.F8              => Key_F8,
      CK.F9              => Key_F9,
      CK.F10             => Key_F10,
      CK.F11             => Key_F11,
      CK.F12             => Key_F12,
      CK.Num_Lock        => Key_Num_Lock,
      CK.Scroll_Lock     => Key_Scroll_Lock,
      CK.Home            => Key_Home,
      CK.Keypad_7        => Key_Home,
      CK.Up              => Key_Up_Arrow,
      CK.Keypad_8        => Key_Up_Arrow,
      CK.Page_Up         => Key_Page_Up,
      CK.Keypad_9        => Key_Page_Up,
      CK.Keypad_Minus    => Key_Minus,
      CK.Left            => Key_Left_Arrow,
      CK.Keypad_4        => Key_Left_Arrow,
      CK.Keypad_5        => Character'Pos ('5'),
      CK.Right           => Key_Right_Arrow,
      CK.Keypad_6        => Key_Right_Arrow,
      CK.Keypad_Plus     => Key_Equals,
      CK.End_Key         => Key_End,
      CK.Keypad_1        => Key_End,
      CK.Down            => Key_Down_Arrow,
      CK.Keypad_2        => Key_Down_Arrow,
      CK.Page_Down       => Key_Page_Down,
      CK.Keypad_3        => Key_Page_Down,
      CK.Insert          => Key_Insert,
      CK.Keypad_0        => Key_Insert,
      CK.Delete          => Key_Delete,
      CK.Keypad_Decimal  => Key_Delete,
      others             => No_Key];

   function Translate (Code : CuBit.Keys.Key) return Key is (Keys (Code));

   procedure Push (Q : in out Queue; Item : Event) is
   begin
      if Item.Code /= No_Key and then Q.Count < Queue_Capacity then
         Q.Items (Q.First + Slot (Q.Count)) := Item;
         Q.Count := Q.Count + 1;
      end if;
   end Push;

   procedure Pop (Q : in out Queue; Item : out Event; Found : out Boolean) is
   begin
      if Q.Count = 0 then
         Item := (Code => No_Key, Pressed => False);
         Found := False;
      else
         Item := Q.Items (Q.First);
         Q.First := Q.First + 1;
         Q.Count := Q.Count - 1;
         Found := True;
      end if;
   end Pop;

end CuBit.Doom_Keys;
