------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Keys.Labels with SPARK_Mode is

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
end CuBit.Keys.Labels;
