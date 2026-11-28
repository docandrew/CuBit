------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  One typed physical key vocabulary (UI-049): physical keys, modifier sets,
--  lock states, set-1/wire decoding, letter mapping and chords.
--
--  @description
--  Pure SPARK, depending only on Interfaces so Desktop, Key_Repeat,
--  Clipboard_Chords, drivers, the CLI shell, ports and the UI toolkit all
--  share one vocabulary without pulling in graphics or IPC.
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
--  bijective Set-1 / Wire_Code round-trip for every Known_Key, Letter_Of /
--  Key_Of_Letter round-trip, and chord operator postconditions.
------------------------------------------------------------------------------
with Interfaces;

package CuBit.Keys with SPARK_Mode, Pure is
   use type Interfaces.Unsigned_8;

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
      --  Keypad keys (distinct from arrows/navigation once E0 is preserved).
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

   --  Canonical Set-1 make code (0 .. 16#7F#) plus E0-extended context, and
   --  the 8-bit Wire_Code packing Extended into bit 7 (16#80#).
   MAXIMUM_SET1_CODE : constant := 16#7F#;
   subtype Set1_Code is Interfaces.Unsigned_8 range 0 .. MAXIMUM_SET1_CODE;
   EXTENDED_BIT : constant Interfaces.Unsigned_8 := 16#80#;
   subtype Wire_Code is Interfaces.Unsigned_8;

   type Set1_Key is record
      Code     : Set1_Code := 0;
      Extended : Boolean := False;
   end record;

   --  O(1) table decoding between Set-1 / Wire_Code and physical Key.
   function From_Wire_Code (Code : Wire_Code) return Key;
   function Wire_Code_Of (Item : Key) return Wire_Code
   with Post =>
     (if Item = Unknown then Wire_Code_Of'Result = 0
      else Wire_Code_Of'Result /= 0 and then From_Wire_Code (Wire_Code_Of'Result) = Item);

   function From_Set1 (Code : Set1_Code; Extended : Boolean := False) return Key;
   function Set1_Of (Item : Key) return Set1_Key
   with Post =>
     (if Item = Unknown then Set1_Of'Result = (Code => 0, Extended => False)
      else Set1_Of'Result.Code /= 0
           and then From_Set1 (Set1_Of'Result.Code, Set1_Of'Result.Extended) = Item);

   --  Desktop wire payload0 decoder (O(1)). While Desktop strips the E0 prefix
   --  on the wire (until BUG-005 wire widening lands), codes 0 .. 127 map the
   --  shared navigation codes (16#47#..16#53#) to Home .. Delete and
   --  16#5B#/5C#/5D# to Left_Super/Right_Super/Menu; codes 128 .. 255 decode
   --  via From_Wire_Code; codes above 255 decode to Unknown.
   function Key_Of (Code : Interfaces.Unsigned_64) return Key;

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
   WIRE_SHIFT : constant Interfaces.Unsigned_64 := 1;
   WIRE_CTRL  : constant Interfaces.Unsigned_64 := 2;
   WIRE_ALT   : constant Interfaces.Unsigned_64 := 4;
   WIRE_CAPS  : constant Interfaces.Unsigned_64 := 8;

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

   --  What a keycap shows for a key ("F5", "Ctrl", "Esc", "Left") and for a
   --  modifier, and a chord as text ("Ctrl+Shift+C") for accessibility
   --  data and logs; never typed by hand.
   MAXIMUM_LABEL : constant := 9;
   function Label (Item : Key) return String
   with Post => Label'Result'Length in 1 .. MAXIMUM_LABEL and then Label'Result'First = 1;
   function Label (Item : Modifier) return String
   with Post => Label'Result'Length in 1 .. MAXIMUM_LABEL and then Label'Result'First = 1;

   --  The modifiers of a chord in display order (Super, Ctrl, Alt, Shift).
   type Modifier_Order is array (Positive range 1 .. 4) of Modifier;
   DISPLAY_ORDER : constant Modifier_Order := [Super, Ctrl, Alt, Shift];
   function Image (Item : Chord) return String;
end CuBit.Keys;
