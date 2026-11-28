------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
package body CuBit.Keys with SPARK_Mode is
   use type Interfaces.Unsigned_64;

   --  O(1) decode table indexed by Wire_Code:
   --    0 .. 16#7F#  : non-extended Set-1 make codes (Keypad_0 .. Keypad_Decimal
   --                   distinct from E0 navigation keys).
   --    16#80#..16#FF#: E0-prefixed Set-1 make codes (16#80# or Code), plus
   --                    Pause normalized to 16#C5# (16#80# or 16#45#).
   type Wire_Decode_Table is array (Wire_Code) of Key;
   WIRE_DECODE : constant Wire_Decode_Table :=
     [16#01# => Escape,
      16#02# => Digit_1, 16#03# => Digit_2, 16#04# => Digit_3, 16#05# => Digit_4,
      16#06# => Digit_5, 16#07# => Digit_6, 16#08# => Digit_7, 16#09# => Digit_8,
      16#0A# => Digit_9, 16#0B# => Digit_0, 16#0C# => Minus, 16#0D# => Equals,
      16#0E# => Backspace, 16#0F# => Tab,
      16#10# => Q, 16#11# => W, 16#12# => E, 16#13# => R, 16#14# => T,
      16#15# => Y, 16#16# => U, 16#17# => I, 16#18# => O, 16#19# => P,
      16#1A# => Left_Bracket, 16#1B# => Right_Bracket, 16#1C# => Enter,
      16#1D# => Left_Control,
      16#1E# => A, 16#1F# => S, 16#20# => D, 16#21# => F, 16#22# => G,
      16#23# => H, 16#24# => J, 16#25# => K, 16#26# => L,
      16#27# => Semicolon, 16#28# => Apostrophe, 16#29# => Grave,
      16#2A# => Left_Shift, 16#2B# => Backslash,
      16#2C# => Z, 16#2D# => X, 16#2E# => C, 16#2F# => V, 16#30# => B,
      16#31# => N, 16#32# => M,
      16#33# => Comma, 16#34# => Period, 16#35# => Slash, 16#36# => Right_Shift,
      16#37# => Keypad_Multiply, 16#38# => Left_Alt, 16#39# => Space, 16#3A# => Caps_Lock,
      16#3B# => F1, 16#3C# => F2, 16#3D# => F3, 16#3E# => F4, 16#3F# => F5,
      16#40# => F6, 16#41# => F7, 16#42# => F8, 16#43# => F9, 16#44# => F10,
      16#45# => Num_Lock, 16#46# => Scroll_Lock,
      16#47# => Keypad_7, 16#48# => Keypad_8, 16#49# => Keypad_9, 16#4A# => Keypad_Minus,
      16#4B# => Keypad_4, 16#4C# => Keypad_5, 16#4D# => Keypad_6, 16#4E# => Keypad_Plus,
      16#4F# => Keypad_1, 16#50# => Keypad_2, 16#51# => Keypad_3,
      16#52# => Keypad_0, 16#53# => Keypad_Decimal,
      16#56# => Intl_Backslash,
      16#57# => F11, 16#58# => F12, 16#59# => Keypad_Equals,
      16#64# => F13, 16#65# => F14, 16#66# => F15, 16#67# => F16,
      16#68# => F17, 16#69# => F18, 16#6A# => F19, 16#6B# => F20,
      16#6C# => F21, 16#6D# => F22, 16#6E# => F23, 16#6F# => F24,
      16#70# => Katakana_Hiragana, 16#73# => Intl_Ro,
      16#79# => Henkan, 16#7B# => Muhenkan, 16#7D# => Intl_Yen,
      --  E0-prefixed Set-1 make codes (bit 7 = 16#80#).
      --  16#AA# (E0 2A) and 16#B6# (E0 36) are PS/2 fake shifts and remain Unknown.
      16#90# => Media_Prev,
      16#98# => Media_Rewind,
      16#99# => Media_Next,
      16#9A# => Media_Fast_Forward,
      16#9B# => Media_Record,
      16#9C# => Keypad_Enter,
      16#9D# => Right_Control,
      16#A0# => Mute,
      16#A1# => Calculator,
      16#A2# => Media_Play_Pause,
      16#A4# => Media_Stop,
      16#AC# => Media_Eject,
      16#AE# => Volume_Down,
      16#B0# => Volume_Up,
      16#B2# => Browser_Home,
      16#B5# => Keypad_Divide,
      16#B7# => Print_Screen,
      16#B8# => Right_Alt,
      16#C5# => Pause,
      16#C7# => Home,
      16#C8# => Up,
      16#C9# => Page_Up,
      16#CB# => Left,
      16#CC# => Brightness_Down,
      16#CD# => Right,
      16#CF# => End_Key,
      16#D0# => Down,
      16#D1# => Page_Down,
      16#D2# => Insert,
      16#D3# => Delete,
      16#D4# => Brightness_Up,
      16#DB# => Left_Super,
      16#DC# => Right_Super,
      16#DD# => Menu,
      16#DE# => Power,
      16#DF# => Sleep,
      16#E3# => Wake,
      16#E5# => Search,
      16#E6# => Browser_Favorites,
      16#E7# => Browser_Refresh,
      16#E8# => Browser_Stop,
      16#E9# => Browser_Forward,
      16#EA# => Browser_Back,
      16#EB# => Files,
      16#EC# => Mail,
      16#ED# => Media_Select,
      16#EE# => Assistant,
      16#EF# => Emoji,
      16#F0# => Dictation,
      16#F1# => Mic_Mute,
      16#F2# => Camera_Mute,
      16#F3# => Airplane_Mode,
      16#F4# => Kbd_Brightness_Down,
      16#F5# => Kbd_Brightness_Up,
      16#F6# => Kbd_Brightness_Toggle,
      16#F7# => Display_Toggle,
      16#F8# => Touchpad_Toggle,
      16#F9# => Screen_Snip,
      16#FA# => Lock_Screen,
      16#FB# => Settings,
      16#FC# => Do_Not_Disturb,
      16#FD# => Fn_Lock,
      16#FE# => Privacy_Screen,
      others => Unknown];

   --  O(1) inverse table: Wire_Code of each physical Key.
   type Wire_Encode_Table is array (Key) of Wire_Code;
   WIRE_ENCODE : constant Wire_Encode_Table :=
     [Unknown => 16#00#,
      A => 16#1E#, B => 16#30#, C => 16#2E#, D => 16#20#, E => 16#12#, F => 16#21#,
      G => 16#22#, H => 16#23#, I => 16#17#, J => 16#24#, K => 16#25#, L => 16#26#,
      M => 16#32#, N => 16#31#, O => 16#18#, P => 16#19#, Q => 16#10#, R => 16#13#,
      S => 16#1F#, T => 16#14#, U => 16#16#, V => 16#2F#, W => 16#11#, X => 16#2D#,
      Y => 16#15#, Z => 16#2C#,
      Digit_0 => 16#0B#, Digit_1 => 16#02#, Digit_2 => 16#03#, Digit_3 => 16#04#,
      Digit_4 => 16#05#, Digit_5 => 16#06#, Digit_6 => 16#07#, Digit_7 => 16#08#,
      Digit_8 => 16#09#, Digit_9 => 16#0A#,
      F1 => 16#3B#, F2 => 16#3C#, F3 => 16#3D#, F4 => 16#3E#, F5 => 16#3F#, F6 => 16#40#,
      F7 => 16#41#, F8 => 16#42#, F9 => 16#43#, F10 => 16#44#, F11 => 16#57#, F12 => 16#58#,
      F13 => 16#64#, F14 => 16#65#, F15 => 16#66#, F16 => 16#67#, F17 => 16#68#, F18 => 16#69#,
      F19 => 16#6A#, F20 => 16#6B#, F21 => 16#6C#, F22 => 16#6D#, F23 => 16#6E#, F24 => 16#6F#,
      Escape => 16#01#, Tab => 16#0F#, Backspace => 16#0E#, Enter => 16#1C#, Space => 16#39#,
      Insert => 16#D2#, Delete => 16#D3#, Home => 16#C7#, End_Key => 16#CF#,
      Page_Up => 16#C9#, Page_Down => 16#D1#, Up => 16#C8#, Down => 16#D0#,
      Left => 16#CB#, Right => 16#CD#,
      Minus => 16#0C#, Equals => 16#0D#, Left_Bracket => 16#1A#, Right_Bracket => 16#1B#,
      Backslash => 16#2B#, Semicolon => 16#27#, Apostrophe => 16#28#, Grave => 16#29#,
      Comma => 16#33#, Period => 16#34#, Slash => 16#35#,
      Intl_Backslash => 16#56#, Intl_Ro => 16#73#, Intl_Yen => 16#7D#,
      Katakana_Hiragana => 16#70#, Henkan => 16#79#, Muhenkan => 16#7B#,
      Keypad_0 => 16#52#, Keypad_1 => 16#4F#, Keypad_2 => 16#50#, Keypad_3 => 16#51#,
      Keypad_4 => 16#4B#, Keypad_5 => 16#4C#, Keypad_6 => 16#4D#, Keypad_7 => 16#47#,
      Keypad_8 => 16#48#, Keypad_9 => 16#49#, Keypad_Decimal => 16#53#,
      Keypad_Enter => 16#9C#, Keypad_Divide => 16#B5#, Keypad_Multiply => 16#37#,
      Keypad_Minus => 16#4A#, Keypad_Plus => 16#4E#, Keypad_Equals => 16#59#,
      Left_Shift => 16#2A#, Right_Shift => 16#36#,
      Left_Control => 16#1D#, Right_Control => 16#9D#,
      Left_Alt => 16#38#, Right_Alt => 16#B8#,
      Left_Super => 16#DB#, Right_Super => 16#DC#,
      Caps_Lock => 16#3A#, Num_Lock => 16#45#, Scroll_Lock => 16#46#,
      Print_Screen => 16#B7#, Pause => 16#C5#, Menu => 16#DD#,
      Mute => 16#A0#, Volume_Down => 16#AE#, Volume_Up => 16#B0#,
      Media_Play_Pause => 16#A2#, Media_Stop => 16#A4#,
      Media_Prev => 16#90#, Media_Next => 16#99#,
      Media_Rewind => 16#98#, Media_Fast_Forward => 16#9A#,
      Media_Record => 16#9B#, Media_Eject => 16#AC#,
      Mic_Mute => 16#F1#, Camera_Mute => 16#F2#,
      Brightness_Down => 16#CC#, Brightness_Up => 16#D4#,
      Kbd_Brightness_Down => 16#F4#, Kbd_Brightness_Up => 16#F5#,
      Kbd_Brightness_Toggle => 16#F6#,
      Airplane_Mode => 16#F3#, Display_Toggle => 16#F7#, Touchpad_Toggle => 16#F8#,
      Do_Not_Disturb => 16#FC#, Fn_Lock => 16#FD#, Privacy_Screen => 16#FE#,
      Power => 16#DE#, Sleep => 16#DF#, Wake => 16#E3#,
      Screen_Snip => 16#F9#, Lock_Screen => 16#FA#, Settings => 16#FB#,
      Calculator => 16#A1#, Search => 16#E5#, Files => 16#EB#,
      Browser_Home => 16#B2#, Browser_Back => 16#EA#, Browser_Forward => 16#E9#,
      Browser_Refresh => 16#E7#, Browser_Stop => 16#E8#, Browser_Favorites => 16#E6#,
      Mail => 16#EC#, Media_Select => 16#ED#, Dictation => 16#F0#,
      Emoji => 16#EF#, Assistant => 16#EE#];

   --  Desktop wire compatibility table while Desktop strips the E0 prefix on
   --  0 .. 127: shared navigation codes map to Home .. Delete and 16#5B#..5D#
   --  map to Left_Super/Right_Super/Menu; 128 .. 255 match WIRE_DECODE.
   DESKTOP_WIRE_DECODE : constant Wire_Decode_Table :=
     [16#01# => Escape,
      16#02# => Digit_1, 16#03# => Digit_2, 16#04# => Digit_3, 16#05# => Digit_4,
      16#06# => Digit_5, 16#07# => Digit_6, 16#08# => Digit_7, 16#09# => Digit_8,
      16#0A# => Digit_9, 16#0B# => Digit_0, 16#0C# => Minus, 16#0D# => Equals,
      16#0E# => Backspace, 16#0F# => Tab,
      16#10# => Q, 16#11# => W, 16#12# => E, 16#13# => R, 16#14# => T,
      16#15# => Y, 16#16# => U, 16#17# => I, 16#18# => O, 16#19# => P,
      16#1A# => Left_Bracket, 16#1B# => Right_Bracket, 16#1C# => Enter,
      16#1D# => Left_Control,
      16#1E# => A, 16#1F# => S, 16#20# => D, 16#21# => F, 16#22# => G,
      16#23# => H, 16#24# => J, 16#25# => K, 16#26# => L,
      16#27# => Semicolon, 16#28# => Apostrophe, 16#29# => Grave,
      16#2A# => Left_Shift, 16#2B# => Backslash,
      16#2C# => Z, 16#2D# => X, 16#2E# => C, 16#2F# => V, 16#30# => B,
      16#31# => N, 16#32# => M,
      16#33# => Comma, 16#34# => Period, 16#35# => Slash, 16#36# => Right_Shift,
      16#37# => Keypad_Multiply, 16#38# => Left_Alt, 16#39# => Space, 16#3A# => Caps_Lock,
      16#3B# => F1, 16#3C# => F2, 16#3D# => F3, 16#3E# => F4, 16#3F# => F5,
      16#40# => F6, 16#41# => F7, 16#42# => F8, 16#43# => F9, 16#44# => F10,
      16#45# => Num_Lock, 16#46# => Scroll_Lock,
      16#47# => Home, 16#48# => Up, 16#49# => Page_Up, 16#4A# => Keypad_Minus,
      16#4B# => Left, 16#4C# => Keypad_5, 16#4D# => Right, 16#4E# => Keypad_Plus,
      16#4F# => End_Key, 16#50# => Down, 16#51# => Page_Down,
      16#52# => Insert, 16#53# => Delete,
      16#56# => Intl_Backslash,
      16#57# => F11, 16#58# => F12, 16#59# => Keypad_Equals,
      16#5B# => Left_Super, 16#5C# => Right_Super, 16#5D# => Menu,
      16#64# => F13, 16#65# => F14, 16#66# => F15, 16#67# => F16,
      16#68# => F17, 16#69# => F18, 16#6A# => F19, 16#6B# => F20,
      16#6C# => F21, 16#6D# => F22, 16#6E# => F23, 16#6F# => F24,
      16#70# => Katakana_Hiragana, 16#73# => Intl_Ro,
      16#79# => Henkan, 16#7B# => Muhenkan, 16#7D# => Intl_Yen,
      16#90# => Media_Prev, 16#98# => Media_Rewind, 16#99# => Media_Next,
      16#9A# => Media_Fast_Forward, 16#9B# => Media_Record,
      16#9C# => Keypad_Enter, 16#9D# => Right_Control,
      16#A0# => Mute, 16#A1# => Calculator, 16#A2# => Media_Play_Pause, 16#A4# => Media_Stop,
      16#AC# => Media_Eject, 16#AE# => Volume_Down, 16#B0# => Volume_Up, 16#B2# => Browser_Home,
      16#B5# => Keypad_Divide, 16#B7# => Print_Screen, 16#B8# => Right_Alt,
      16#C5# => Pause,
      16#C7# => Home, 16#C8# => Up, 16#C9# => Page_Up, 16#CB# => Left,
      16#CC# => Brightness_Down, 16#CD# => Right,
      16#CF# => End_Key, 16#D0# => Down, 16#D1# => Page_Down,
      16#D2# => Insert, 16#D3# => Delete, 16#D4# => Brightness_Up,
      16#DB# => Left_Super, 16#DC# => Right_Super, 16#DD# => Menu,
      16#DE# => Power, 16#DF# => Sleep, 16#E3# => Wake,
      16#E5# => Search, 16#E6# => Browser_Favorites, 16#E7# => Browser_Refresh,
      16#E8# => Browser_Stop, 16#E9# => Browser_Forward, 16#EA# => Browser_Back,
      16#EB# => Files, 16#EC# => Mail, 16#ED# => Media_Select,
      16#EE# => Assistant, 16#EF# => Emoji, 16#F0# => Dictation,
      16#F1# => Mic_Mute, 16#F2# => Camera_Mute, 16#F3# => Airplane_Mode,
      16#F4# => Kbd_Brightness_Down, 16#F5# => Kbd_Brightness_Up, 16#F6# => Kbd_Brightness_Toggle,
      16#F7# => Display_Toggle, 16#F8# => Touchpad_Toggle, 16#F9# => Screen_Snip,
      16#FA# => Lock_Screen, 16#FB# => Settings,
      16#FC# => Do_Not_Disturb, 16#FD# => Fn_Lock, 16#FE# => Privacy_Screen,
      others => Unknown];

   function Letter_Of (Item : Letter_Key) return Lower_Letter is
     (Character'Val (Character'Pos ('a') + (Key'Pos (Item) - Key'Pos (A))));

   function Key_Of_Letter (Letter : Character) return Key is
     (if Letter in 'a' .. 'z' then
        Key'Val (Key'Pos (A) + (Character'Pos (Letter) - Character'Pos ('a')))
      elsif Letter in 'A' .. 'Z' then
        Key'Val (Key'Pos (A) + (Character'Pos (Letter) - Character'Pos ('A')))
      else Unknown);

   function From_Wire_Code (Code : Wire_Code) return Key is (WIRE_DECODE (Code));

   function Wire_Code_Of (Item : Key) return Wire_Code is (WIRE_ENCODE (Item));

   function From_Set1 (Code : Set1_Code; Extended : Boolean := False) return Key is
     (WIRE_DECODE (if Extended then Code or EXTENDED_BIT else Code));

   function Set1_Of (Item : Key) return Set1_Key is
      W   : constant Wire_Code := Wire_Code_Of (Item);
      Low : constant Set1_Code := W and MAXIMUM_SET1_CODE;
      Ext : constant Boolean := (W and EXTENDED_BIT) /= 0;
   begin
      pragma Assert ((if Ext then Low or EXTENDED_BIT else Low) = W);
      pragma Assert (From_Set1 (Low, Ext) = From_Wire_Code (W));
      return (Code => Low, Extended => Ext);
   end Set1_Of;

   function Key_Of (Code : Interfaces.Unsigned_64) return Key is
     (if Code <= Interfaces.Unsigned_64 (Wire_Code'Last) then
        DESKTOP_WIRE_DECODE (Wire_Code (Code))
      else Unknown);

   function Modifier_Of (Item : Key) return Modifier is
     (case Item is
         when Left_Shift | Right_Shift => Shift,
         when Left_Control | Right_Control => Ctrl,
         when Left_Alt | Right_Alt => Alt,
         when others => Super);

   function Modifiers_Of (Bits : Interfaces.Unsigned_64) return Modifier_Set is
     [Shift => (Bits and WIRE_SHIFT) /= 0,
      Ctrl  => (Bits and WIRE_CTRL) /= 0,
      Alt   => (Bits and WIRE_ALT) /= 0,
      Super => False];

   function Locks_Of (Bits : Interfaces.Unsigned_64) return Lock_Set is
     [Caps_Lock_On   => (Bits and WIRE_CAPS) /= 0,
      Num_Lock_On    => False,
      Scroll_Lock_On => False];

   function "+" (Left, Right : Modifier) return Modifier_Set is
      Result : Modifier_Set := No_Modifiers;
   begin
      Result (Left) := True;
      Result (Right) := True;
      return Result;
   end "+";

   function "+" (Left : Modifier_Set; Right : Modifier) return Modifier_Set is
      Result : Modifier_Set := Left;
   begin
      Result (Right) := True;
      return Result;
   end "+";

   function "+" (Left : Modifier; Right : Modifier_Set) return Modifier_Set is (Right + Left);

   function "+" (Item : Key) return Chord is ((Modifiers => No_Modifiers, Pressed => Item));

   function "+" (Left : Modifier; Right : Key) return Chord is
      Result : Chord := (Modifiers => No_Modifiers, Pressed => Right);
   begin
      Result.Modifiers (Left) := True;
      return Result;
   end "+";

   function "+" (Left : Key; Right : Modifier) return Chord is (Right + Left);

   function "+" (Left : Modifier_Set; Right : Key) return Chord is ((Modifiers => Left, Pressed => Right));

   function "+" (Left : Chord; Right : Modifier) return Chord is
     ((Modifiers => Left.Modifiers + Right, Pressed => Left.Pressed));

   function "+" (Left : Modifier; Right : Chord) return Chord is (Right + Left);

   function Chord_Of (Code, Modifier_Bits : Interfaces.Unsigned_64) return Chord is
     ((Modifiers => Modifiers_Of (Modifier_Bits), Pressed => Key_Of (Code)));

   function Label (Item : Key) return String is
     (case Item is
         when Unknown => "?",
         when A => "A", when B => "B", when C => "C", when D => "D", when E => "E", when F => "F",
         when G => "G", when H => "H", when I => "I", when J => "J", when K => "K", when L => "L",
         when M => "M", when N => "N", when O => "O", when P => "P", when Q => "Q", when R => "R",
         when S => "S", when T => "T", when U => "U", when V => "V", when W => "W", when X => "X",
         when Y => "Y", when Z => "Z",
         when Digit_0 => "0", when Digit_1 => "1", when Digit_2 => "2", when Digit_3 => "3",
         when Digit_4 => "4", when Digit_5 => "5", when Digit_6 => "6", when Digit_7 => "7",
         when Digit_8 => "8", when Digit_9 => "9",
         when F1 => "F1", when F2 => "F2", when F3 => "F3", when F4 => "F4", when F5 => "F5",
         when F6 => "F6", when F7 => "F7", when F8 => "F8", when F9 => "F9", when F10 => "F10",
         when F11 => "F11", when F12 => "F12",
         when F13 => "F13", when F14 => "F14", when F15 => "F15", when F16 => "F16",
         when F17 => "F17", when F18 => "F18", when F19 => "F19", when F20 => "F20",
         when F21 => "F21", when F22 => "F22", when F23 => "F23", when F24 => "F24",
         when Escape => "Esc", when Tab => "Tab", when Backspace => "Backspace",
         when Enter => "Enter", when Space => "Space",
         when Insert => "Ins", when Delete => "Del", when Home => "Home", when End_Key => "End",
         when Page_Up => "PgUp", when Page_Down => "PgDn",
         when Up => "Up", when Down => "Down", when Left => "Left", when Right => "Right",
         when Minus => "-", when Equals => "=", when Left_Bracket => "[", when Right_Bracket => "]",
         when Backslash => "\", when Semicolon => ";", when Apostrophe => "'", when Grave => "`",
         when Comma => ",", when Period => ".", when Slash => "/",
         when Intl_Backslash => "Intl \", when Intl_Ro => "Intl Ro", when Intl_Yen => "Yen",
         when Katakana_Hiragana => "Kana", when Henkan => "Henkan", when Muhenkan => "Muhenkan",
         when Keypad_0 => "Num 0", when Keypad_1 => "Num 1", when Keypad_2 => "Num 2",
         when Keypad_3 => "Num 3", when Keypad_4 => "Num 4", when Keypad_5 => "Num 5",
         when Keypad_6 => "Num 6", when Keypad_7 => "Num 7", when Keypad_8 => "Num 8",
         when Keypad_9 => "Num 9", when Keypad_Decimal => "Num .", when Keypad_Enter => "Num Enter",
         when Keypad_Divide => "Num /", when Keypad_Multiply => "Num *",
         when Keypad_Minus => "Num -", when Keypad_Plus => "Num +", when Keypad_Equals => "Num =",
         when Left_Shift | Right_Shift => "Shift",
         when Left_Control | Right_Control => "Ctrl",
         when Left_Alt | Right_Alt => "Alt",
         when Left_Super | Right_Super => "Super",
         when Caps_Lock => "Caps Lock", when Num_Lock => "Num Lock", when Scroll_Lock => "Scr Lock",
         when Print_Screen => "PrtSc", when Pause => "Pause", when Menu => "Menu",
         when Mute => "Mute", when Volume_Down => "Vol -", when Volume_Up => "Vol +",
         when Media_Play_Pause => "Play", when Media_Stop => "Stop",
         when Media_Prev => "Prev", when Media_Next => "Next",
         when Media_Rewind => "Rewind", when Media_Fast_Forward => "Fast Fwd",
         when Media_Record => "Record", when Media_Eject => "Eject",
         when Mic_Mute => "Mic Mute", when Camera_Mute => "Cam Mute",
         when Brightness_Down => "Bright -", when Brightness_Up => "Bright +",
         when Kbd_Brightness_Down => "Kbd Br -", when Kbd_Brightness_Up => "Kbd Br +",
         when Kbd_Brightness_Toggle => "Kbd Light",
         when Airplane_Mode => "Airplane", when Display_Toggle => "Display",
         when Touchpad_Toggle => "Touchpad",
         when Do_Not_Disturb => "DND", when Fn_Lock => "Fn Lock", when Privacy_Screen => "Privacy",
         when Power => "Power", when Sleep => "Sleep", when Wake => "Wake",
         when Screen_Snip => "Snip", when Lock_Screen => "Lock",
         when Settings => "Settings", when Calculator => "Calc",
         when Search => "Search", when Files => "Files",
         when Browser_Home => "Web Home", when Browser_Back => "Web Back",
         when Browser_Forward => "Web Fwd", when Browser_Refresh => "Refresh",
         when Browser_Stop => "Web Stop", when Browser_Favorites => "Web Fav",
         when Mail => "Mail", when Media_Select => "Media",
         when Dictation => "Dictate", when Emoji => "Emoji", when Assistant => "Assist");

   function Label (Item : Modifier) return String is
     (case Item is
         when Shift => "Shift", when Ctrl => "Ctrl", when Alt => "Alt", when Super => "Super");

   function Image (Item : Chord) return String is
      PART : constant := MAXIMUM_LABEL + 1;  --  a label and its "+"
      Buffer : String (1 .. DISPLAY_ORDER'Length * PART + MAXIMUM_LABEL) := [others => ' '];
      Last : Natural range 0 .. DISPLAY_ORDER'Length * PART := 0;
   begin
      if not Is_Chord (Item) then
         return "";
      end if;
      for Position in DISPLAY_ORDER'Range loop
         pragma Loop_Invariant (Last <= (Position - 1) * PART);
         if Item.Modifiers (DISPLAY_ORDER (Position)) then
            declare
               Text : constant String := Label (DISPLAY_ORDER (Position)) & "+";
            begin
               Buffer (Last + 1 .. Last + Text'Length) := Text;
               Last := Last + Text'Length;
            end;
         end if;
      end loop;
      declare
         Text : constant String := Label (Item.Pressed);
      begin
         Buffer (Last + 1 .. Last + Text'Length) := Text;
         return Buffer (1 .. Last + Text'Length);
      end;
   end Image;
end CuBit.Keys;
