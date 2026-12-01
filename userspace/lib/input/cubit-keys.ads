------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  One typed physical key vocabulary (UI-049): physical keys, USB HID Usage
--  Tables v1.5 64-bit wire records, modifier sets, lock states, Set-1 intake
--  decoding, letter mapping and chords.
--
--  @description
--  Pure SPARK with zero secondary-stack usage (No_Secondary_Stack clean for
--  freestanding ports and drivers). Human-readable labels and chord images
--  live in the child package CuBit.Keys.Labels.
--
--  A Key is a physical position, not a letter: Keys.W is the key in the
--  QWERTY W position whatever the layout, so WASD works on any layout.
--  Typed characters arrive separately as text events after layout decoding.
--
--  Chords are values built with "+": a modifier and a key, a key and a
--  modifier, two modifiers (a Modifier_Set) and a key, a chord and one more
--  modifier. Key + Key is not defined, so it does not compile. Adding a
--  modifier is idempotent and order-independent.
--
--  Two layers (UI-052): chords with Super belong to the environment (Desktop
--  owns them; apps never see them and cannot bind them); Ctrl, Alt and the
--  function keys are the application's. The secure attention chord (UI-045)
--  belongs to neither: nobody can bind it.
--
--  Proved (tests/ui-keys, level 2, zero assumptions): total O(1) decoding,
--  bijective USB HID wire round-trip and Set-1 round-trip for every
--  Known_Key, exact 64-bit Key_Payload / Modifier_Payload round-trip,
--  Letter_Of / Key_Of_Letter round-trip, and chord operator postconditions.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with System;

package CuBit.Keys with SPARK_Mode, Pure is
   use type Interfaces.Unsigned_8;
   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;

   --  Physical keys, grouped into contiguous categories so tight subtypes
   --  express valid ranges directly. Modifier keys distinguish left/right and
   --  navigation keys are distinct from their keypad counterparts.
   type Key is
     (Unknown,
      --  Letters (physical QWERTY positions, contiguous A .. Z).
      A, B, C, D, E, F, G, H, I, J, K, L, M,
      N, O, P, Q, R, S, T, U, V, W, X, Y, Z,
      --  Top-row digits (contiguous Digit_0 .. Digit_9).
      Digit_0, Digit_1, Digit_2, Digit_3, Digit_4,
      Digit_5, Digit_6, Digit_7, Digit_8, Digit_9,
      --  Function keys (contiguous F1 .. F24).
      F1, F2, F3, F4, F5, F6, F7, F8, F9, F10, F11, F12,
      F13, F14, F15, F16, F17, F18, F19, F20, F21, F22, F23, F24,
      --  Core control and navigation keys.
      Escape, Tab, Backspace, Enter, Space,
      Insert, Delete, Home, End_Key, Page_Up, Page_Down,
      Up, Down, Left, Right,
      --  Punctuation, symbols, and ISO/JIS international keys.
      Minus, Equals, Left_Bracket, Right_Bracket, Backslash,
      Semicolon, Apostrophe, Grave, Comma, Period, Slash,
      Intl_Backslash, Intl_Ro, Intl_Yen,
      Katakana_Hiragana, Henkan, Muhenkan,
      --  Keypad keys (distinct from arrows/navigation).
      Keypad_0, Keypad_1, Keypad_2, Keypad_3, Keypad_4,
      Keypad_5, Keypad_6, Keypad_7, Keypad_8, Keypad_9,
      Keypad_Decimal, Keypad_Enter, Keypad_Divide,
      Keypad_Multiply, Keypad_Minus, Keypad_Plus, Keypad_Equals,
      --  Modifier keys (left and right distinct).
      Left_Shift, Right_Shift,
      Left_Control, Right_Control,
      Left_Alt, Right_Alt,
      Left_Super, Right_Super,
      --  Lock and system keys.
      Caps_Lock, Num_Lock, Scroll_Lock,
      Print_Screen, Pause, Menu,
      --  Media and privacy keys (contiguous Media_Key).
      Mute, Volume_Down, Volume_Up,
      Media_Play_Pause, Media_Stop, Media_Prev, Media_Next,
      Media_Rewind, Media_Fast_Forward, Media_Record, Media_Eject,
      Mic_Mute, Camera_Mute,
      --  Hardware and laptop control keys (contiguous Hardware_Key).
      Brightness_Down, Brightness_Up,
      Kbd_Brightness_Down, Kbd_Brightness_Up, Kbd_Brightness_Toggle,
      Airplane_Mode, Display_Toggle, Touchpad_Toggle,
      Do_Not_Disturb, Fn_Lock, Privacy_Screen,
      Power, Sleep, Wake,
      --  Quick-action and application launch keys (contiguous Action_Key).
      Screen_Snip, Lock_Screen, Settings, Calculator,
      Search, Files, Browser_Home, Browser_Back, Browser_Forward,
      Browser_Refresh, Browser_Stop, Browser_Favorites,
      Mail, Media_Select, Dictation, Emoji, Assistant);

   subtype Known_Key      is Key range A .. Key'Last;
   subtype Letter_Key     is Key range A .. Z;
   subtype Digit_Key      is Key range Digit_0 .. Digit_9;
   subtype Function_Key   is Key range F1 .. F24;
   subtype Arrow_Key      is Key range Up .. Right;
   subtype Navigation_Key is Key range Insert .. Right;
   subtype Keypad_Key     is Key range Keypad_0 .. Keypad_Equals;
   subtype Modifier_Key   is Key range Left_Shift .. Right_Super;
   subtype Lock_Key       is Key range Caps_Lock .. Scroll_Lock;
   subtype Media_Key      is Key range Mute .. Camera_Mute;
   subtype Hardware_Key   is Key range Brightness_Down .. Wake;
   subtype Action_Key     is Key range Screen_Snip .. Assistant;

   function Is_Function_Key (Item : Key) return Boolean is (Item in Function_Key);

   --  US physical-key letter mapping (a .. z), for mnemonics, serial
   --  terminals and type-to-jump lists without per-app QWERTY tables.
   subtype Lower_Letter is Character range 'a' .. 'z';
   function Letter_Of (Item : Letter_Key) return Lower_Letter;
   function Key_Of_Letter (Letter : Character) return Key
   with Post =>
     (if Letter in 'a' .. 'z' then
        Key_Of_Letter'Result in Letter_Key and then Letter_Of (Key_Of_Letter'Result) = Letter
      elsif Letter in 'A' .. 'Z' then
        Key_Of_Letter'Result in Letter_Key
        and then Character'Pos (Letter_Of (Key_Of_Letter'Result))
                 = Character'Pos (Letter) + (Character'Pos ('a') - Character'Pos ('A'))
      else Key_Of_Letter'Result = Unknown);

   ---------------------------------------------------------------------------
   --  USB HID Usage Tables v1.5 64-bit wire records (Packet 2b).
   --  Layout matches CuBit.Desktop_Protocol bit-for-bit.
   ---------------------------------------------------------------------------
   type HID_Page     is new Interfaces.Unsigned_16;
   type HID_Usage_ID is new Interfaces.Unsigned_16;

   HID_Page_Generic_Desktop : constant HID_Page := 16#0001#;
   HID_Page_Keyboard        : constant HID_Page := 16#0007#;
   HID_Page_Consumer        : constant HID_Page := 16#000C#;
   --  CuBit-defined Vendor Page for laptop/OS keys without a single universal
   --  USB HUT code. Every usage on this page is named in one table below.
   HID_Page_Vendor_CuBit    : constant HID_Page := 16#FF00#;

   CuBit_Usage_Mic_Mute        : constant HID_Usage_ID := 16#0001#;
   CuBit_Usage_Camera_Mute     : constant HID_Usage_ID := 16#0002#;
   CuBit_Usage_Airplane_Mode   : constant HID_Usage_ID := 16#0003#;
   CuBit_Usage_Touchpad_Toggle : constant HID_Usage_ID := 16#0004#;
   CuBit_Usage_Fn_Lock         : constant HID_Usage_ID := 16#0005#;
   CuBit_Usage_Privacy_Screen  : constant HID_Usage_ID := 16#0006#;
   CuBit_Usage_Screen_Snip     : constant HID_Usage_ID := 16#0007#;
   CuBit_Usage_Settings        : constant HID_Usage_ID := 16#0008#;
   CuBit_Usage_Emoji           : constant HID_Usage_ID := 16#0009#;
   CuBit_Usage_Assistant       : constant HID_Usage_ID := 16#000A#;

   type HID_Usage is record
      Usage_ID   : HID_Usage_ID := 0;
      Usage_Page : HID_Page     := 0;
   end record
     with Size => 32, Object_Size => 32,
          Bit_Order => System.Low_Order_First;
   for HID_Usage use record
      Usage_ID   at 0 range 0 .. 15;
      Usage_Page at 0 range 16 .. 31;
   end record;

   No_HID_Usage : constant HID_Usage := (Usage_ID => 0, Usage_Page => 0);

   type Key_Payload is record
      Usage    : HID_Usage              := No_HID_Usage;
      Reserved : Interfaces.Unsigned_32 := 0;
   end record
     with Size => 64, Object_Size => 64,
          Bit_Order => System.Low_Order_First;
   for Key_Payload use record
      Usage    at 0 range 0 .. 31;
      Reserved at 0 range 32 .. 63;
   end record;

   type Reserved_Mod_Bits  is mod 2 ** 25 with Size => 25;
   type Reserved_High_Bits is mod 2 ** 31 with Size => 31;

   type Modifier_Payload is record
      Shift         : Boolean            := False;
      Ctrl          : Boolean            := False;
      Alt           : Boolean            := False;
      Caps_Lock     : Boolean            := False;
      Num_Lock      : Boolean            := False;
      Scroll_Lock   : Boolean            := False;
      Super         : Boolean            := False;
      Reserved_Mods : Reserved_Mod_Bits  := 0;
      Repeat        : Boolean            := False;
      Reserved_High : Reserved_High_Bits := 0;
   end record
     with Size => 64, Object_Size => 64,
          Bit_Order => System.Low_Order_First;
   for Modifier_Payload use record
      Shift         at 0 range 0 .. 0;
      Ctrl          at 0 range 1 .. 1;
      Alt           at 0 range 2 .. 2;
      Caps_Lock     at 0 range 3 .. 3;
      Num_Lock      at 0 range 4 .. 4;
      Scroll_Lock   at 0 range 5 .. 5;
      Super         at 0 range 6 .. 6;
      Reserved_Mods at 0 range 7 .. 31;
      Repeat        at 0 range 32 .. 32;
      Reserved_High at 0 range 33 .. 63;
   end record;

   --  O(1) bijective USB HID Usage Tables v1.5 <-> Key mapping.
   function From_HID (Usage : HID_Usage) return Key;
   function HID_Usage_Of (Item : Key) return HID_Usage
   with Post =>
     (if Item = Unknown then HID_Usage_Of'Result = No_HID_Usage
      else HID_Usage_Of'Result /= No_HID_Usage
           and then From_HID (HID_Usage_Of'Result) = Item);

   function Encode_Key_Payload (Item : Key_Payload) return Interfaces.Unsigned_64 is
     (Interfaces.Unsigned_64 (Item.Usage.Usage_ID)
      or Interfaces.Shift_Left (Interfaces.Unsigned_64 (Item.Usage.Usage_Page), 16)
      or Interfaces.Shift_Left (Interfaces.Unsigned_64 (Item.Reserved), 32));

   function Decode_Key_Payload (Word : Interfaces.Unsigned_64) return Key_Payload is
     ((Usage    => (Usage_ID   => HID_Usage_ID (Word and 16#FFFF#),
                    Usage_Page => HID_Page (Interfaces.Shift_Right (Word, 16) and 16#FFFF#)),
       Reserved => Interfaces.Unsigned_32 (Interfaces.Shift_Right (Word, 32))))
   with Post => Encode_Key_Payload (Decode_Key_Payload'Result) = Word;

   --  Strict Class G validator for desktop wire key payloads: Reserved must
   --  be zero and the HID usage must map to a Known_Key.
   function Valid_Key_Word (Word : Interfaces.Unsigned_64) return Boolean is
     (Decode_Key_Payload (Word).Reserved = 0
      and then From_HID (Decode_Key_Payload (Word).Usage) /= Unknown);

   --  Desktop wire payload0 decoder (O(1), strict Class G).
   function Key_Of (Word : Interfaces.Unsigned_64) return Key is
     (if Decode_Key_Payload (Word).Reserved = 0 then
        From_HID (Decode_Key_Payload (Word).Usage)
      else Unknown)
   with Post => (Key_Of'Result /= Unknown) = Valid_Key_Word (Word);

   function Wire_Word_Of (Item : Key) return Interfaces.Unsigned_64 is
     (Encode_Key_Payload ((Usage => HID_Usage_Of (Item), Reserved => 0)))
   with Post =>
     (if Item = Unknown then Wire_Word_Of'Result = 0
      else Valid_Key_Word (Wire_Word_Of'Result)
           and then Key_Of (Wire_Word_Of'Result) = Item);

   function Encode_Modifier_Payload (Item : Modifier_Payload) return Interfaces.Unsigned_64 is
     ((if Item.Shift then Interfaces.Unsigned_64 (1) else 0)
      or (if Item.Ctrl then Interfaces.Shift_Left (1, 1) else 0)
      or (if Item.Alt then Interfaces.Shift_Left (1, 2) else 0)
      or (if Item.Caps_Lock then Interfaces.Shift_Left (1, 3) else 0)
      or (if Item.Num_Lock then Interfaces.Shift_Left (1, 4) else 0)
      or (if Item.Scroll_Lock then Interfaces.Shift_Left (1, 5) else 0)
      or (if Item.Super then Interfaces.Shift_Left (1, 6) else 0)
      or Interfaces.Shift_Left (Interfaces.Unsigned_64 (Item.Reserved_Mods), 7)
      or (if Item.Repeat then Interfaces.Shift_Left (1, 32) else 0)
      or Interfaces.Shift_Left (Interfaces.Unsigned_64 (Item.Reserved_High), 33));

   function Decode_Modifier_Payload (Word : Interfaces.Unsigned_64) return Modifier_Payload is
     ((Shift         => (Word and 1) /= 0,
       Ctrl          => (Word and Interfaces.Shift_Left (1, 1)) /= 0,
       Alt           => (Word and Interfaces.Shift_Left (1, 2)) /= 0,
       Caps_Lock     => (Word and Interfaces.Shift_Left (1, 3)) /= 0,
       Num_Lock      => (Word and Interfaces.Shift_Left (1, 4)) /= 0,
       Scroll_Lock   => (Word and Interfaces.Shift_Left (1, 5)) /= 0,
       Super         => (Word and Interfaces.Shift_Left (1, 6)) /= 0,
       Reserved_Mods => Reserved_Mod_Bits (Interfaces.Shift_Right (Word, 7) and 16#01FF_FFFF#),
       Repeat        => (Word and Interfaces.Shift_Left (1, 32)) /= 0,
       Reserved_High => Reserved_High_Bits (Interfaces.Shift_Right (Word, 33))))
   with Post => Encode_Modifier_Payload (Decode_Modifier_Payload'Result) = Word;

   function Valid_App_Modifier_Word
     (Word : Interfaces.Unsigned_64; Allow_Repeat : Boolean) return Boolean
   is
     (not Decode_Modifier_Payload (Word).Super
      and then Decode_Modifier_Payload (Word).Reserved_Mods = 0
      and then Decode_Modifier_Payload (Word).Reserved_High = 0
      and then (Allow_Repeat or else not Decode_Modifier_Payload (Word).Repeat));

   --  Canonical Set-1 make code (0 .. 16#7F#) plus E0-extended context.
   --  Used ONLY at Desktop's PS/2 driver intake (and external legacy bridges),
   --  never on the Desktop <-> app wire.
   MAXIMUM_SET1_CODE : constant := 16#7F#;
   subtype Set1_Code is Interfaces.Unsigned_8 range 0 .. MAXIMUM_SET1_CODE;
   EXTENDED_BIT : constant Interfaces.Unsigned_8 := 16#80#;

   type Set1_Key is record
      Code     : Set1_Code := 0;
      Extended : Boolean := False;
   end record;

   function From_Set1 (Code : Set1_Code; Extended : Boolean := False) return Key;
   function Set1_Of (Item : Key) return Set1_Key
   with Post =>
     (if Item = Unknown then Set1_Of'Result = (Code => 0, Extended => False)
      else Set1_Of'Result.Code /= 0
           and then From_Set1 (Set1_Of'Result.Code, Set1_Of'Result.Extended) = Item);

   --  Modifiers and lock states.
   type Modifier is (Shift, Ctrl, Alt, Super);
   type Modifier_Set is array (Modifier) of Boolean with Pack;
   No_Modifiers : constant Modifier_Set := [others => False];

   function Is_Empty (Set : Modifier_Set) return Boolean is (Set = No_Modifiers);

   type Lock is (Caps_Lock_On, Num_Lock_On, Scroll_Lock_On);
   type Lock_Set is array (Lock) of Boolean with Pack;
   No_Locks : constant Lock_Set := [others => False];

   --  The modifier a modifier key holds, if it is one.
   function Is_Modifier_Key (Item : Key) return Boolean is (Item in Modifier_Key);
   function Modifier_Of (Item : Key) return Modifier
   with Pre => Is_Modifier_Key (Item);

   --  The desktop protocol's modifier bits (payload1's low word of a key
   --  event, the high word of a pointer event's). Super never travels to
   --  an app: Desktop owns it.
   WIRE_SHIFT       : constant Interfaces.Unsigned_64 := 1;
   WIRE_CTRL        : constant Interfaces.Unsigned_64 := 2;
   WIRE_ALT         : constant Interfaces.Unsigned_64 := 4;
   WIRE_CAPS        : constant Interfaces.Unsigned_64 := 8;
   WIRE_NUM_LOCK    : constant Interfaces.Unsigned_64 := 16;
   WIRE_SCROLL_LOCK : constant Interfaces.Unsigned_64 := 32;

   function Modifiers_Of (Bits : Interfaces.Unsigned_64) return Modifier_Set
   with Post => not Modifiers_Of'Result (Super);

   function Locks_Of (Bits : Interfaces.Unsigned_64) return Lock_Set;

   --  A chord: modifiers held and one key pressed. No_Chord is "none".
   type Chord is record
      Modifiers : Modifier_Set := No_Modifiers;
      Pressed   : Key := Unknown;
   end record;
   No_Chord : constant Chord := (Modifiers => [others => False], Pressed => Unknown);

   --  A chord names a key (not Unknown, not a modifier key by itself).
   function Is_Chord (Item : Chord) return Boolean is
     (Item.Pressed /= Unknown and then not Is_Modifier_Key (Item.Pressed));

   --  Building chords.
   function "+" (Left, Right : Modifier) return Modifier_Set
   with Post => (for all M in Modifier => "+"'Result (M) = (M = Left or else M = Right));
   function "+" (Left : Modifier_Set; Right : Modifier) return Modifier_Set
   with Post => (for all M in Modifier => "+"'Result (M) = (Left (M) or else M = Right));
   function "+" (Left : Modifier; Right : Modifier_Set) return Modifier_Set
   with Post => (for all M in Modifier => "+"'Result (M) = (Right (M) or else M = Left));
   function "+" (Item : Key) return Chord
   with Post => "+"'Result = (Modifiers => No_Modifiers, Pressed => Item);
   function "+" (Left : Modifier; Right : Key) return Chord
   with Post => "+"'Result.Pressed = Right
     and then (for all M in Modifier => "+"'Result.Modifiers (M) = (M = Left));
   function "+" (Left : Key; Right : Modifier) return Chord
   with Post => "+"'Result = Right + Left;
   function "+" (Left : Modifier_Set; Right : Key) return Chord
   with Post => "+"'Result = (Modifiers => Left, Pressed => Right);
   function "+" (Left : Chord; Right : Modifier) return Chord
   with Post => "+"'Result = (Modifiers => Left.Modifiers + Right, Pressed => Left.Pressed);
   function "+" (Left : Modifier; Right : Chord) return Chord
   with Post => "+"'Result = Right + Left;

   --  A key event's chord: its key and the modifiers held.
   function Chord_Of (Code, Modifier_Bits : Interfaces.Unsigned_64) return Chord
   with Post => Chord_Of'Result = (Modifiers => Modifiers_Of (Modifier_Bits), Pressed => Key_Of (Code));

   --  The layers (UI-052). The environment's chords hold Super; the
   --  application's never do.
   type Layer is (Application_Layer, Environment_Layer);
   function Layer_Of (Item : Chord) return Layer is
     (if Item.Modifiers (Super) then Environment_Layer else Application_Layer);

   --  The secure attention chord (UI-045): always the trusted path's,
   --  never any keymap's.
   Secure_Attention : constant Chord :=
     (Modifiers => [Ctrl | Alt => True, others => False], Pressed => Delete);
   function Is_Reserved (Item : Chord) return Boolean is (Item = Secure_Attention);

   --  Display constants shared with CuBit.Keys.Labels and keycap renderers.
   MAXIMUM_LABEL : constant := 9;
   type Modifier_Order is array (Positive range 1 .. 4) of Modifier;
   DISPLAY_ORDER : constant Modifier_Order := [Super, Ctrl, Alt, Shift];
end CuBit.Keys;
