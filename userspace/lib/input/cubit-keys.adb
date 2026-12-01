------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Keys with SPARK_Mode is

   ---------------------------------------------------------------------------
   --  USB HID Usage Tables v1.5 <-> Key bijection (O(1)).
   ---------------------------------------------------------------------------
   type HID_Encode_Table is array (Key) of HID_Usage;
   HID_ENCODE : constant HID_Encode_Table :=
     [Unknown               => (0, 0),
      --  Page 16#0007# Keyboard / Keypad (USB HUT v1.5 §10)
      A                     => (16#0004#, HID_Page_Keyboard),
      B                     => (16#0005#, HID_Page_Keyboard),
      C                     => (16#0006#, HID_Page_Keyboard),
      D                     => (16#0007#, HID_Page_Keyboard),
      E                     => (16#0008#, HID_Page_Keyboard),
      F                     => (16#0009#, HID_Page_Keyboard),
      G                     => (16#000A#, HID_Page_Keyboard),
      H                     => (16#000B#, HID_Page_Keyboard),
      I                     => (16#000C#, HID_Page_Keyboard),
      J                     => (16#000D#, HID_Page_Keyboard),
      K                     => (16#000E#, HID_Page_Keyboard),
      L                     => (16#000F#, HID_Page_Keyboard),
      M                     => (16#0010#, HID_Page_Keyboard),
      N                     => (16#0011#, HID_Page_Keyboard),
      O                     => (16#0012#, HID_Page_Keyboard),
      P                     => (16#0013#, HID_Page_Keyboard),
      Q                     => (16#0014#, HID_Page_Keyboard),
      R                     => (16#0015#, HID_Page_Keyboard),
      S                     => (16#0016#, HID_Page_Keyboard),
      T                     => (16#0017#, HID_Page_Keyboard),
      U                     => (16#0018#, HID_Page_Keyboard),
      V                     => (16#0019#, HID_Page_Keyboard),
      W                     => (16#001A#, HID_Page_Keyboard),
      X                     => (16#001B#, HID_Page_Keyboard),
      Y                     => (16#001C#, HID_Page_Keyboard),
      Z                     => (16#001D#, HID_Page_Keyboard),
      Digit_1               => (16#001E#, HID_Page_Keyboard),
      Digit_2               => (16#001F#, HID_Page_Keyboard),
      Digit_3               => (16#0020#, HID_Page_Keyboard),
      Digit_4               => (16#0021#, HID_Page_Keyboard),
      Digit_5               => (16#0022#, HID_Page_Keyboard),
      Digit_6               => (16#0023#, HID_Page_Keyboard),
      Digit_7               => (16#0024#, HID_Page_Keyboard),
      Digit_8               => (16#0025#, HID_Page_Keyboard),
      Digit_9               => (16#0026#, HID_Page_Keyboard),
      Digit_0               => (16#0027#, HID_Page_Keyboard),
      Enter                 => (16#0028#, HID_Page_Keyboard),
      Escape                => (16#0029#, HID_Page_Keyboard),
      Backspace             => (16#002A#, HID_Page_Keyboard),
      Tab                   => (16#002B#, HID_Page_Keyboard),
      Space                 => (16#002C#, HID_Page_Keyboard),
      Minus                 => (16#002D#, HID_Page_Keyboard),
      Equals                => (16#002E#, HID_Page_Keyboard),
      Left_Bracket          => (16#002F#, HID_Page_Keyboard),
      Right_Bracket         => (16#0030#, HID_Page_Keyboard),
      Backslash             => (16#0031#, HID_Page_Keyboard),
      Semicolon             => (16#0033#, HID_Page_Keyboard),
      Apostrophe            => (16#0034#, HID_Page_Keyboard),
      Grave                 => (16#0035#, HID_Page_Keyboard),
      Comma                 => (16#0036#, HID_Page_Keyboard),
      Period                => (16#0037#, HID_Page_Keyboard),
      Slash                 => (16#0038#, HID_Page_Keyboard),
      Caps_Lock             => (16#0039#, HID_Page_Keyboard),
      F1                    => (16#003A#, HID_Page_Keyboard),
      F2                    => (16#003B#, HID_Page_Keyboard),
      F3                    => (16#003C#, HID_Page_Keyboard),
      F4                    => (16#003D#, HID_Page_Keyboard),
      F5                    => (16#003E#, HID_Page_Keyboard),
      F6                    => (16#003F#, HID_Page_Keyboard),
      F7                    => (16#0040#, HID_Page_Keyboard),
      F8                    => (16#0041#, HID_Page_Keyboard),
      F9                    => (16#0042#, HID_Page_Keyboard),
      F10                   => (16#0043#, HID_Page_Keyboard),
      F11                   => (16#0044#, HID_Page_Keyboard),
      F12                   => (16#0045#, HID_Page_Keyboard),
      Print_Screen          => (16#0046#, HID_Page_Keyboard),
      Scroll_Lock           => (16#0047#, HID_Page_Keyboard),
      Pause                 => (16#0048#, HID_Page_Keyboard),
      Insert                => (16#0049#, HID_Page_Keyboard),
      Home                  => (16#004A#, HID_Page_Keyboard),
      Page_Up               => (16#004B#, HID_Page_Keyboard),
      Delete                => (16#004C#, HID_Page_Keyboard),
      End_Key               => (16#004D#, HID_Page_Keyboard),
      Page_Down             => (16#004E#, HID_Page_Keyboard),
      Right                 => (16#004F#, HID_Page_Keyboard),
      Left                  => (16#0050#, HID_Page_Keyboard),
      Down                  => (16#0051#, HID_Page_Keyboard),
      Up                    => (16#0052#, HID_Page_Keyboard),
      Num_Lock              => (16#0053#, HID_Page_Keyboard),
      Keypad_Divide         => (16#0054#, HID_Page_Keyboard),
      Keypad_Multiply       => (16#0055#, HID_Page_Keyboard),
      Keypad_Minus          => (16#0056#, HID_Page_Keyboard),
      Keypad_Plus           => (16#0057#, HID_Page_Keyboard),
      Keypad_Enter          => (16#0058#, HID_Page_Keyboard),
      Keypad_1              => (16#0059#, HID_Page_Keyboard),
      Keypad_2              => (16#005A#, HID_Page_Keyboard),
      Keypad_3              => (16#005B#, HID_Page_Keyboard),
      Keypad_4              => (16#005C#, HID_Page_Keyboard),
      Keypad_5              => (16#005D#, HID_Page_Keyboard),
      Keypad_6              => (16#005E#, HID_Page_Keyboard),
      Keypad_7              => (16#005F#, HID_Page_Keyboard),
      Keypad_8              => (16#0060#, HID_Page_Keyboard),
      Keypad_9              => (16#0061#, HID_Page_Keyboard),
      Keypad_0              => (16#0062#, HID_Page_Keyboard),
      Keypad_Decimal        => (16#0063#, HID_Page_Keyboard),
      Intl_Backslash        => (16#0064#, HID_Page_Keyboard),
      Menu                  => (16#0065#, HID_Page_Keyboard),
      Keypad_Equals         => (16#0067#, HID_Page_Keyboard),
      F13                   => (16#0068#, HID_Page_Keyboard),
      F14                   => (16#0069#, HID_Page_Keyboard),
      F15                   => (16#006A#, HID_Page_Keyboard),
      F16                   => (16#006B#, HID_Page_Keyboard),
      F17                   => (16#006C#, HID_Page_Keyboard),
      F18                   => (16#006D#, HID_Page_Keyboard),
      F19                   => (16#006E#, HID_Page_Keyboard),
      F20                   => (16#006F#, HID_Page_Keyboard),
      F21                   => (16#0070#, HID_Page_Keyboard),
      F22                   => (16#0071#, HID_Page_Keyboard),
      F23                   => (16#0072#, HID_Page_Keyboard),
      F24                   => (16#0073#, HID_Page_Keyboard),
      Intl_Ro               => (16#0087#, HID_Page_Keyboard),
      Katakana_Hiragana     => (16#0088#, HID_Page_Keyboard),
      Intl_Yen              => (16#0089#, HID_Page_Keyboard),
      Henkan                => (16#008A#, HID_Page_Keyboard),
      Muhenkan              => (16#008B#, HID_Page_Keyboard),
      Left_Control          => (16#00E0#, HID_Page_Keyboard),
      Left_Shift            => (16#00E1#, HID_Page_Keyboard),
      Left_Alt              => (16#00E2#, HID_Page_Keyboard),
      Left_Super            => (16#00E3#, HID_Page_Keyboard),
      Right_Control         => (16#00E4#, HID_Page_Keyboard),
      Right_Shift           => (16#00E5#, HID_Page_Keyboard),
      Right_Alt             => (16#00E6#, HID_Page_Keyboard),
      Right_Super           => (16#00E7#, HID_Page_Keyboard),
      --  Page 16#0001# Generic Desktop (USB HUT v1.5 §4)
      Power                 => (16#0081#, HID_Page_Generic_Desktop),
      Sleep                 => (16#0082#, HID_Page_Generic_Desktop),
      Wake                  => (16#0083#, HID_Page_Generic_Desktop),
      Do_Not_Disturb        => (16#009B#, HID_Page_Generic_Desktop),
      Display_Toggle        => (16#00B5#, HID_Page_Generic_Desktop),
      --  Page 16#000C# Consumer (USB HUT v1.5 §15)
      Brightness_Up         => (16#006F#, HID_Page_Consumer),
      Brightness_Down       => (16#0070#, HID_Page_Consumer),
      Kbd_Brightness_Up     => (16#0079#, HID_Page_Consumer),
      Kbd_Brightness_Down   => (16#007A#, HID_Page_Consumer),
      Kbd_Brightness_Toggle => (16#007C#, HID_Page_Consumer),
      Media_Record          => (16#00B2#, HID_Page_Consumer),
      Media_Fast_Forward    => (16#00B3#, HID_Page_Consumer),
      Media_Rewind          => (16#00B4#, HID_Page_Consumer),
      Media_Next            => (16#00B5#, HID_Page_Consumer),
      Media_Prev            => (16#00B6#, HID_Page_Consumer),
      Media_Stop            => (16#00B7#, HID_Page_Consumer),
      Media_Eject           => (16#00B8#, HID_Page_Consumer),
      Media_Play_Pause      => (16#00CD#, HID_Page_Consumer),
      Dictation             => (16#00CF#, HID_Page_Consumer),
      Mute                  => (16#00E2#, HID_Page_Consumer),
      Volume_Up             => (16#00E9#, HID_Page_Consumer),
      Volume_Down           => (16#00EA#, HID_Page_Consumer),
      Media_Select          => (16#0183#, HID_Page_Consumer),
      Mail                  => (16#018A#, HID_Page_Consumer),
      Calculator            => (16#0192#, HID_Page_Consumer),
      Files                 => (16#0194#, HID_Page_Consumer),
      Lock_Screen           => (16#019E#, HID_Page_Consumer),
      Search                => (16#0221#, HID_Page_Consumer),
      Browser_Home          => (16#0223#, HID_Page_Consumer),
      Browser_Back          => (16#0224#, HID_Page_Consumer),
      Browser_Forward       => (16#0225#, HID_Page_Consumer),
      Browser_Stop          => (16#0226#, HID_Page_Consumer),
      Browser_Refresh       => (16#0227#, HID_Page_Consumer),
      Browser_Favorites     => (16#022A#, HID_Page_Consumer),
      --  Page 16#FF00# CuBit-defined Vendor Usages
      Mic_Mute              => (CuBit_Usage_Mic_Mute,        HID_Page_Vendor_CuBit),
      Camera_Mute           => (CuBit_Usage_Camera_Mute,     HID_Page_Vendor_CuBit),
      Airplane_Mode         => (CuBit_Usage_Airplane_Mode,   HID_Page_Vendor_CuBit),
      Touchpad_Toggle       => (CuBit_Usage_Touchpad_Toggle, HID_Page_Vendor_CuBit),
      Fn_Lock               => (CuBit_Usage_Fn_Lock,         HID_Page_Vendor_CuBit),
      Privacy_Screen        => (CuBit_Usage_Privacy_Screen,  HID_Page_Vendor_CuBit),
      Screen_Snip           => (CuBit_Usage_Screen_Snip,     HID_Page_Vendor_CuBit),
      Settings              => (CuBit_Usage_Settings,        HID_Page_Vendor_CuBit),
      Emoji                 => (CuBit_Usage_Emoji,           HID_Page_Vendor_CuBit),
      Assistant             => (CuBit_Usage_Assistant,       HID_Page_Vendor_CuBit)];

   type Kbd_Decode_Table is array (HID_Usage_ID range 0 .. 16#00FF#) of Key;
   KBD_DECODE : constant Kbd_Decode_Table :=
     [16#0004# => A, 16#0005# => B, 16#0006# => C, 16#0007# => D,
      16#0008# => E, 16#0009# => F, 16#000A# => G, 16#000B# => H,
      16#000C# => I, 16#000D# => J, 16#000E# => K, 16#000F# => L,
      16#0010# => M, 16#0011# => N, 16#0012# => O, 16#0013# => P,
      16#0014# => Q, 16#0015# => R, 16#0016# => S, 16#0017# => T,
      16#0018# => U, 16#0019# => V, 16#001A# => W, 16#001B# => X,
      16#001C# => Y, 16#001D# => Z,
      16#001E# => Digit_1, 16#001F# => Digit_2, 16#0020# => Digit_3,
      16#0021# => Digit_4, 16#0022# => Digit_5, 16#0023# => Digit_6,
      16#0024# => Digit_7, 16#0025# => Digit_8, 16#0026# => Digit_9,
      16#0027# => Digit_0,
      16#0028# => Enter, 16#0029# => Escape, 16#002A# => Backspace,
      16#002B# => Tab, 16#002C# => Space,
      16#002D# => Minus, 16#002E# => Equals, 16#002F# => Left_Bracket,
      16#0030# => Right_Bracket, 16#0031# => Backslash,
      16#0033# => Semicolon, 16#0034# => Apostrophe, 16#0035# => Grave,
      16#0036# => Comma, 16#0037# => Period, 16#0038# => Slash,
      16#0039# => Caps_Lock,
      16#003A# => F1, 16#003B# => F2, 16#003C# => F3, 16#003D# => F4,
      16#003E# => F5, 16#003F# => F6, 16#0040# => F7, 16#0041# => F8,
      16#0042# => F9, 16#0043# => F10, 16#0044# => F11, 16#0045# => F12,
      16#0046# => Print_Screen, 16#0047# => Scroll_Lock, 16#0048# => Pause,
      16#0049# => Insert, 16#004A# => Home, 16#004B# => Page_Up,
      16#004C# => Delete, 16#004D# => End_Key, 16#004E# => Page_Down,
      16#004F# => Right, 16#0050# => Left, 16#0051# => Down, 16#0052# => Up,
      16#0053# => Num_Lock,
      16#0054# => Keypad_Divide, 16#0055# => Keypad_Multiply,
      16#0056# => Keypad_Minus, 16#0057# => Keypad_Plus,
      16#0058# => Keypad_Enter,
      16#0059# => Keypad_1, 16#005A# => Keypad_2, 16#005B# => Keypad_3,
      16#005C# => Keypad_4, 16#005D# => Keypad_5, 16#005E# => Keypad_6,
      16#005F# => Keypad_7, 16#0060# => Keypad_8, 16#0061# => Keypad_9,
      16#0062# => Keypad_0, 16#0063# => Keypad_Decimal,
      16#0064# => Intl_Backslash, 16#0065# => Menu, 16#0067# => Keypad_Equals,
      16#0068# => F13, 16#0069# => F14, 16#006A# => F15, 16#006B# => F16,
      16#006C# => F17, 16#006D# => F18, 16#006E# => F19, 16#006F# => F20,
      16#0070# => F21, 16#0071# => F22, 16#0072# => F23, 16#0073# => F24,
      16#0087# => Intl_Ro, 16#0088# => Katakana_Hiragana,
      16#0089# => Intl_Yen, 16#008A# => Henkan, 16#008B# => Muhenkan,
      16#00E0# => Left_Control, 16#00E1# => Left_Shift,
      16#00E2# => Left_Alt, 16#00E3# => Left_Super,
      16#00E4# => Right_Control, 16#00E5# => Right_Shift,
      16#00E6# => Right_Alt, 16#00E7# => Right_Super,
      others   => Unknown];

   function From_HID (Usage : HID_Usage) return Key is
     (if Usage.Usage_Page = HID_Page_Keyboard then
        (if Usage.Usage_ID <= Kbd_Decode_Table'Last then
           KBD_DECODE (Usage.Usage_ID)
         else Unknown)
      elsif Usage.Usage_Page = HID_Page_Generic_Desktop then
        (case Usage.Usage_ID is
            when 16#0081# => Power,
            when 16#0082# => Sleep,
            when 16#0083# => Wake,
            when 16#009B# => Do_Not_Disturb,
            when 16#00B5# => Display_Toggle,
            when others   => Unknown)
      elsif Usage.Usage_Page = HID_Page_Consumer then
        (case Usage.Usage_ID is
            when 16#006F# => Brightness_Up,
            when 16#0070# => Brightness_Down,
            when 16#0079# => Kbd_Brightness_Up,
            when 16#007A# => Kbd_Brightness_Down,
            when 16#007C# => Kbd_Brightness_Toggle,
            when 16#00B2# => Media_Record,
            when 16#00B3# => Media_Fast_Forward,
            when 16#00B4# => Media_Rewind,
            when 16#00B5# => Media_Next,
            when 16#00B6# => Media_Prev,
            when 16#00B7# => Media_Stop,
            when 16#00B8# => Media_Eject,
            when 16#00CD# => Media_Play_Pause,
            when 16#00CF# => Dictation,
            when 16#00E2# => Mute,
            when 16#00E9# => Volume_Up,
            when 16#00EA# => Volume_Down,
            when 16#0183# => Media_Select,
            when 16#018A# => Mail,
            when 16#0192# => Calculator,
            when 16#0194# => Files,
            when 16#019E# => Lock_Screen,
            when 16#0221# => Search,
            when 16#0223# => Browser_Home,
            when 16#0224# => Browser_Back,
            when 16#0225# => Browser_Forward,
            when 16#0226# => Browser_Stop,
            when 16#0227# => Browser_Refresh,
            when 16#022A# => Browser_Favorites,
            when others   => Unknown)
      elsif Usage.Usage_Page = HID_Page_Vendor_CuBit then
        (case Usage.Usage_ID is
            when CuBit_Usage_Mic_Mute        => Mic_Mute,
            when CuBit_Usage_Camera_Mute     => Camera_Mute,
            when CuBit_Usage_Airplane_Mode   => Airplane_Mode,
            when CuBit_Usage_Touchpad_Toggle => Touchpad_Toggle,
            when CuBit_Usage_Fn_Lock         => Fn_Lock,
            when CuBit_Usage_Privacy_Screen  => Privacy_Screen,
            when CuBit_Usage_Screen_Snip     => Screen_Snip,
            when CuBit_Usage_Settings        => Settings,
            when CuBit_Usage_Emoji           => Emoji,
            when CuBit_Usage_Assistant       => Assistant,
            when others                      => Unknown)
      else Unknown);

   function HID_Usage_Of (Item : Key) return HID_Usage is (HID_ENCODE (Item));

   ---------------------------------------------------------------------------
   --  Internal PS/2 Set-1 intake tables (Desktop intake + legacy bridges).
   ---------------------------------------------------------------------------
   subtype Set1_Packed is Interfaces.Unsigned_8;
   type Set1_Decode_Table is array (Set1_Packed) of Key;
   SET1_DECODE : constant Set1_Decode_Table :=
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

   type Set1_Encode_Table is array (Key) of Set1_Packed;
   SET1_ENCODE : constant Set1_Encode_Table :=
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

   function Letter_Of (Item : Letter_Key) return Lower_Letter is
     (Character'Val (Character'Pos ('a') + (Key'Pos (Item) - Key'Pos (A))));

   function Key_Of_Letter (Letter : Character) return Key is
     (if Letter in 'a' .. 'z' then
        Key'Val (Key'Pos (A) + (Character'Pos (Letter) - Character'Pos ('a')))
      elsif Letter in 'A' .. 'Z' then
        Key'Val (Key'Pos (A) + (Character'Pos (Letter) - Character'Pos ('A')))
      else Unknown);

   function From_Set1 (Code : Set1_Code; Extended : Boolean := False) return Key is
     (SET1_DECODE (if Extended then Code or EXTENDED_BIT else Code));

   function Encode_Set1_Packed (Item : Key) return Set1_Packed is (SET1_ENCODE (Item))
     with Post =>
       (if Item = Unknown then Encode_Set1_Packed'Result = 0
        else Encode_Set1_Packed'Result /= 0
             and then SET1_DECODE (Encode_Set1_Packed'Result) = Item);

   function Set1_Of (Item : Key) return Set1_Key is
      W   : constant Set1_Packed := Encode_Set1_Packed (Item);
      Low : constant Set1_Code := W and MAXIMUM_SET1_CODE;
      Ext : constant Boolean := (W and EXTENDED_BIT) /= 0;
   begin
      pragma Assert ((if Ext then Low or EXTENDED_BIT else Low) = W);
      pragma Assert (From_Set1 (Low, Ext) = SET1_DECODE (W));
      return (Code => Low, Extended => Ext);
   end Set1_Of;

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
      Num_Lock_On    => (Bits and WIRE_NUM_LOCK) /= 0,
      Scroll_Lock_On => (Bits and WIRE_SCROLL_LOCK) /= 0];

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
end CuBit.Keys;
