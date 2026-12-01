------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted tests of the toolkit's keys (UI-049, UI-051, UI-052): decoding,
--  chords, the keymap (a remap moves dispatch and every hint; conflicts,
--  the other layer, the secure attention chord and menu mnemonics are
--  refused), the modifier reveal's timing, the button bar (keycaps,
--  icon-only buttons, reveals, never truncating, wrapping) and the menu
--  bar's keys through Handle_Chord. Measured with the real font.
------------------------------------------------------------------------------
with Ada.Text_IO;
with Ada.Unchecked_Conversion;
with Interfaces; use Interfaces;
with CuBit.UI; use CuBit.UI;
with Clipboard_Chords;
with CuBit.UI.Button_Bars;
with CuBit.UI.Commands;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Input;
with CuBit.UI.Keycaps;
with CuBit.UI.Keymap_Settings;
with CuBit.UI.Keymaps;
with CuBit.Keys;
with CuBit.Keys.Labels;
with CuBit.Key_State;
with CuBit.UI.Menus;
with CuBit.UI.Modifier_Reveal;
with CuBit.UI.Popup_Menus;
with CuBit.UI.Shortcut_Hint_Settings;
with CuBit.UI.Standard_Keys;
with CuBit.UI.Status_Lines;
with CuBit.UI.Tooltips;
with Desktop_Key_Policy;
with Desktop_Super_Keys;

procedure Keys_Tests is
   package Keys renames CuBit.Keys;
   package Controls renames CuBit.UI.Controls;
   use type Keys.Chord, Keys.Modifier, Keys.Modifier_Set, Keys.Key;

   Failures, Checks : Natural := 0;
   procedure Check (Condition : Boolean; Name : String) is
   begin
      Checks := Checks + 1;
      if not Condition then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Name);
      end if;
   end Check;

   WIDTH : constant := 900;
   HEIGHT : constant := 300;
   BYTES_PER_PIXEL : constant := 4;
   Pixels : aliased array (0 .. WIDTH * HEIGHT - 1) of Unsigned_32 := [others => 0];
   Screen : constant Canvas := (addr => Pixels'Address, width => WIDTH, height => HEIGHT,
                                pitch => WIDTH * BYTES_PER_PIXEL, others => <>);
   Window : constant Rect := (0, 0, WIDTH, HEIGHT);
   Colors : constant Theme := CuBit_Alloy;

   --  An app's commands, defaults declared in one place.
   type Command is (Refresh, Copy, Delete, Sort_Name, Help, Back, Save, Quit);
   package Map_Of is new CuBit.UI.Keymaps (Command);
   use type Map_Of.Bind_Result;
   DEFAULTS : constant Map_Of.Binding_List :=
     [(+Keys.F2, Refresh), (Keys.Ctrl + Keys.R, Refresh), (+Keys.F5, Copy), (+Keys.F8, Delete),
      (+Keys.Delete, Delete), (Keys.Ctrl + Keys.F3, Sort_Name), (+Keys.F1, Help),
      (Keys.Alt + Keys.Left, Back), (Keys.Ctrl + Keys.S, Save), (+Keys.F10, Quit)];

   function Caption (Item : Command) return String is
     (case Item is
         when Refresh => "Refresh", when Copy => "Copy", when Delete => "Delete", when Sort_Name => "Name",
         when Help => "Help", when Back => "Back", when Save => "Save", when Quit => "Quit");
   function Description (Item : Command) return String is ("Run " & Caption (Item));
   function Enabled (Item : Command) return Boolean is (Item /= Help);
   function Checked (Item : Command) return Boolean is (Item = Quit and then False);
   function Shade (Item : Command) return CuBit.UI.Keycaps.Tone is
     (if Item = Delete then CuBit.UI.Keycaps.Danger else CuBit.UI.Keycaps.Accent);
   function Picture (Item : Command) return CuBit.UI.Icons.Icon is
     (if Item = Save then CuBit.UI.Icons.Refresh else CuBit.UI.Icons.Copy);
   package Bars is new CuBit.UI.Button_Bars
     (Map_Of, Caption, Description, Enabled, Checked, Shade, Picture);

   Map : Map_Of.Keymap;
   Refused : Natural;
   Result : Map_Of.Bind_Result;
   Found : Boolean;
   Target : Command;

   procedure Decoding is
      package Key_Labels renames CuBit.Keys.Labels;
      use type Keys.Set1_Key, Keys.HID_Usage, Keys.HID_Page, Keys.HID_Usage_ID;
      function Key_To_Word is new Ada.Unchecked_Conversion (Keys.Key_Payload, Unsigned_64);
      function Mod_To_Word is new Ada.Unchecked_Conversion (Keys.Modifier_Payload, Unsigned_64);
   begin
      --  Bijective USB HID 64-bit wire & Set-1 intake round trip for every Known_Key.
      Check (Keys.Wire_Word_Of (Keys.Unknown) = 0, "Unknown wire word is 0");
      Check (Keys.Key_Of (0) = Keys.Unknown, "wire word 0 is Unknown");
      Check (Keys.HID_Usage_Of (Keys.Unknown) = Keys.No_HID_Usage, "Unknown HID usage is (0, 0)");
      Check (Keys.Set1_Of (Keys.Unknown) = (Code => 0, Extended => False), "Unknown Set-1 is (0, False)");
      for K in Keys.Known_Key loop
         declare
            H : constant Keys.HID_Usage := Keys.HID_Usage_Of (K);
            W : constant Unsigned_64 := Keys.Wire_Word_Of (K);
            P : constant Keys.Key_Payload := (Usage => H, Reserved => 0);
            S : constant Keys.Set1_Key := Keys.Set1_Of (K);
         begin
            Check (H /= Keys.No_HID_Usage and then Keys.From_HID (H) = K, "HID round trip " & K'Image);
            Check (W /= 0 and then Keys.Valid_Key_Word (W) and then Keys.Key_Of (W) = K,
                   "HID wire round trip " & K'Image);
            Check (Key_To_Word (P) = W, "64-bit Key_Payload layout parity " & K'Image);
            Check (Keys.Key_Of (W or Shift_Left (Unsigned_64 (1), 32)) = Keys.Unknown,
                   "nonzero reserved bit rejected " & K'Image);
            Check (S.Code /= 0 and then Keys.From_Set1 (S.Code, S.Extended) = K, "Set-1 round trip " & K'Image);
            Check (Key_Labels.Label (K)'Length in 1 .. Keys.MAXIMUM_LABEL
                   and then Key_Labels.Label (K)'First = 1,
                   "label bounds " & K'Image);
         end;
      end loop;
      --  Verify 64-bit Modifier_Payload layout parity for all 64 bits.
      for Bit in 0 .. 63 loop
         declare
            W : constant Unsigned_64 := Shift_Left (Unsigned_64 (1), Bit);
            M : constant Keys.Modifier_Payload := Keys.Decode_Modifier_Payload (W);
         begin
            Check (Mod_To_Word (M) = W and then Keys.Encode_Modifier_Payload (M) = W,
                   "Modifier_Payload bit parity" & Bit'Image);
         end;
      end loop;
      --  E0 extended keys are distinct from their keypad and left-modifier twins.
      Check (Keys.From_Set1 (16#48#, False) = Keys.Keypad_8
             and then Keys.From_Set1 (16#48#, True) = Keys.Up,
             "Up (E0 48) is distinct from Keypad_8 (48)");
      Check (Keys.From_Set1 (16#1C#, False) = Keys.Enter
             and then Keys.From_Set1 (16#1C#, True) = Keys.Keypad_Enter,
             "Keypad_Enter (E0 1C) is distinct from Enter (1C)");
      Check (Keys.From_Set1 (16#1D#, False) = Keys.Left_Control
             and then Keys.From_Set1 (16#1D#, True) = Keys.Right_Control,
             "Right_Control (E0 1D) is distinct from Left_Control (1D)");
      Check (Keys.From_Set1 (16#38#, False) = Keys.Left_Alt
             and then Keys.From_Set1 (16#38#, True) = Keys.Right_Alt,
             "Right_Alt (E0 38) is distinct from Left_Alt (38)");
      Check (Keys.From_Set1 (16#5B#, True) = Keys.Left_Super
             and then Keys.From_Set1 (16#5C#, True) = Keys.Right_Super,
             "Left_Super and Right_Super decode from E0 5B/5C");
      Check (Keys.From_Set1 (16#20#, True) = Keys.Mute
             and then Keys.From_Set1 (16#2E#, True) = Keys.Volume_Down
             and then Keys.From_Set1 (16#30#, True) = Keys.Volume_Up
             and then Keys.From_Set1 (16#22#, True) = Keys.Media_Play_Pause
             and then Keys.From_Set1 (16#24#, True) = Keys.Media_Stop
             and then Keys.From_Set1 (16#10#, True) = Keys.Media_Prev
             and then Keys.From_Set1 (16#19#, True) = Keys.Media_Next
             and then Keys.From_Set1 (16#71#, True) = Keys.Mic_Mute
             and then Keys.From_Set1 (16#72#, True) = Keys.Camera_Mute,
             "media and privacy keys decode from E0 codes");
      Check (Keys.From_Set1 (16#4C#, True) = Keys.Brightness_Down
             and then Keys.From_Set1 (16#54#, True) = Keys.Brightness_Up
             and then Keys.From_Set1 (16#74#, True) = Keys.Kbd_Brightness_Down
             and then Keys.From_Set1 (16#75#, True) = Keys.Kbd_Brightness_Up
             and then Keys.From_Set1 (16#76#, True) = Keys.Kbd_Brightness_Toggle
             and then Keys.From_Set1 (16#73#, True) = Keys.Airplane_Mode
             and then Keys.From_Set1 (16#77#, True) = Keys.Display_Toggle
             and then Keys.From_Set1 (16#78#, True) = Keys.Touchpad_Toggle
             and then Keys.From_Set1 (16#5E#, True) = Keys.Power
             and then Keys.From_Set1 (16#5F#, True) = Keys.Sleep
             and then Keys.From_Set1 (16#63#, True) = Keys.Wake,
             "hardware and laptop control keys decode from E0 codes");
      Check (Keys.From_Set1 (16#79#, True) = Keys.Screen_Snip
             and then Keys.From_Set1 (16#7A#, True) = Keys.Lock_Screen
             and then Keys.From_Set1 (16#7B#, True) = Keys.Settings
             and then Keys.From_Set1 (16#21#, True) = Keys.Calculator
             and then Keys.From_Set1 (16#65#, True) = Keys.Search
             and then Keys.From_Set1 (16#6B#, True) = Keys.Files
             and then Keys.From_Set1 (16#32#, True) = Keys.Browser_Home
             and then Keys.From_Set1 (16#6A#, True) = Keys.Browser_Back
             and then Keys.From_Set1 (16#69#, True) = Keys.Browser_Forward
             and then Keys.From_Set1 (16#67#, True) = Keys.Browser_Refresh
             and then Keys.From_Set1 (16#6C#, True) = Keys.Mail,
             "quick-action and launch keys decode from E0 codes");
      Check (Keys.From_Set1 (16#2A#, True) = Keys.Unknown
             and then Keys.From_Set1 (16#36#, True) = Keys.Unknown,
             "E0 2A / E0 36 fake shifts remain Unknown");
      Check (Keys.From_Set1 (16#64#, False) = Keys.F13
             and then Keys.From_Set1 (16#6F#, False) = Keys.F24
             and then Keys.From_Set1 (16#56#, False) = Keys.Intl_Backslash
             and then Keys.From_Set1 (16#59#, False) = Keys.Keypad_Equals
             and then Keys.From_Set1 (16#7D#, False) = Keys.Intl_Yen
             and then Keys.From_Set1 (16#18#, True) = Keys.Media_Rewind
             and then Keys.From_Set1 (16#1A#, True) = Keys.Media_Fast_Forward
             and then Keys.From_Set1 (16#1B#, True) = Keys.Media_Record
             and then Keys.From_Set1 (16#2C#, True) = Keys.Media_Eject
             and then Keys.From_Set1 (16#7C#, True) = Keys.Do_Not_Disturb
             and then Keys.From_Set1 (16#7D#, True) = Keys.Fn_Lock
             and then Keys.From_Set1 (16#7E#, True) = Keys.Privacy_Screen
             and then Keys.From_Set1 (16#6E#, True) = Keys.Assistant
             and then Keys.From_Set1 (16#6F#, True) = Keys.Emoji
             and then Keys.From_Set1 (16#70#, True) = Keys.Dictation,
             "F13..F24, ISO/JIS, extra media, and modern hardware keys decode cleanly");
      --  Letter_Of / Key_Of_Letter round-trip across all 256 Character values.
      for K in Keys.Letter_Key loop
         Check (Keys.Key_Of_Letter (Keys.Letter_Of (K)) = K, "letter round trip " & K'Image);
      end loop;
      for C in Character loop
         if C in 'a' .. 'z' then
            Check (Keys.Key_Of_Letter (C) in Keys.Letter_Key
                   and then Keys.Letter_Of (Keys.Key_Of_Letter (C)) = C,
                   "lowercase letter " & C);
         elsif C in 'A' .. 'Z' then
            Check (Keys.Key_Of_Letter (C) in Keys.Letter_Key
                   and then Character'Pos (Keys.Letter_Of (Keys.Key_Of_Letter (C)))
                            = Character'Pos (C) + 32,
                   "uppercase letter " & C);
         else
            Check (Keys.Key_Of_Letter (C) = Keys.Unknown, "non-letter is Unknown");
         end if;
      end loop;
      --  Desktop 64-bit USB HID wire payload0 decoding.
      Check (Keys.Key_Of (Keys.Wire_Word_Of (Keys.R)) = Keys.R, "HID R decodes");
      Check (Keys.Key_Of (Keys.Wire_Word_Of (Keys.F5)) = Keys.F5, "HID F5 decodes");
      Check (Keys.Key_Of (Keys.Wire_Word_Of (Keys.F12)) = Keys.F12, "HID F12 decodes");
      Check (Keys.Key_Of (Keys.Wire_Word_Of (Keys.Up)) = Keys.Up
             and then Keys.Key_Of (Keys.Wire_Word_Of (Keys.Keypad_8)) = Keys.Keypad_8
             and then Keys.Wire_Word_Of (Keys.Up) /= Keys.Wire_Word_Of (Keys.Keypad_8),
             "Up and Keypad_8 have distinct HID wire words");
      Check (Keys.Key_Of (Keys.Wire_Word_Of (Keys.Screen_Snip)) = Keys.Screen_Snip
             and then Keys.HID_Usage_Of (Keys.Screen_Snip) =
               (Keys.CuBit_Usage_Screen_Snip, Keys.HID_Page_Vendor_CuBit),
             "Vendor Page 0xFF00 Screen_Snip decodes");
      Check (Keys.Key_Of (16#7F#) = Keys.Unknown and then Keys.Key_Of (16#1_0000#) = Keys.Unknown,
             "raw Set-1 bytes and unassigned pages are Unknown");
      Check (Keys.Locks_Of (Keys.WIRE_CAPS) (Keys.Caps_Lock_On)
             and then Keys.Locks_Of (Keys.WIRE_NUM_LOCK) (Keys.Num_Lock_On)
             and then Keys.Locks_Of (Keys.WIRE_SCROLL_LOCK) (Keys.Scroll_Lock_On)
             and then not Keys.Locks_Of (0) (Keys.Caps_Lock_On),
             "Caps/Num/Scroll Lock decode separately from chord modifiers");
      Check (Keys.Chord_Of (Keys.Wire_Word_Of (Keys.R), Keys.WIRE_CTRL) = Keys.Ctrl + Keys.R,
             "a wire key event decodes to Ctrl+R");
      Check (Keys.Chord_Of (Keys.Wire_Word_Of (Keys.C), Keys.WIRE_CTRL or Keys.WIRE_SHIFT)
             = Keys.Ctrl + Keys.Shift + Keys.C, "Ctrl+Shift+C from the wire");
      Check (Keys.Ctrl + Keys.Shift + Keys.Z = Keys.Shift + Keys.Ctrl + Keys.Z, "modifier order does not matter");
      Check ((Keys.Ctrl + Keys.Ctrl) + Keys.Z = Keys.Ctrl + Keys.Z, "adding a modifier twice is once");
      Check (Keys.Z + Keys.Ctrl = Keys.Ctrl + Keys.Z, "Key + Modifier = Modifier + Key");
      Check ((Keys.Ctrl + Keys.Z) + Keys.Shift = Keys.Ctrl + Keys.Shift + Keys.Z, "Chord + Modifier");
      Check (Key_Labels.Image (Keys.Ctrl + Keys.Shift + Keys.C) = "Ctrl+Shift+C", "accessibility text of a chord");
      Check (Key_Labels.Image (Keys.Super + Keys.N) = "Super+N", "an environment chord's text");
      Check (not Keys.Is_Chord (+Keys.Left_Control) and then not Keys.Is_Chord (+Keys.Right_Control),
             "a modifier key alone is no chord");
      Check (Keys.Modifier_Of (Keys.Right_Control) = Keys.Ctrl
             and then Keys.Modifier_Of (Keys.Right_Alt) = Keys.Alt
             and then Keys.Modifier_Of (Keys.Right_Super) = Keys.Super
             and then Keys.Modifier_Of (Keys.Right_Shift) = Keys.Shift,
             "right modifiers map to their Modifier");
   end Decoding;

   procedure Keymap is
   begin
      Map_Of.Load (Map, DEFAULTS, Refused);
      Check (Refused = 0, "the defaults load without conflicts");
      Map_Of.Find (Map, Keys.Ctrl + Keys.R, Found, Target);
      Check (Found and then Target = Refresh, "Ctrl+R dispatches Refresh");
      Map_Of.Find (Map, +Keys.F2, Found, Target);
      Check (Found and then Target = Refresh, "F2 also dispatches Refresh");
      Check (Map_Of.Hint (Map, Refresh) = +Keys.F2, "the first default is the hint");
      Check (Map_Of.Hint (Map, Delete) = +Keys.F8, "Delete's hint is F8");

      --  Conflicts are refused when made, and change nothing.
      Map_Of.Bind (Map, Keys.Ctrl + Keys.R, Copy, Result);
      Check (Result = Map_Of.Taken, "binding another command's chord is refused");
      Map_Of.Find (Map, Keys.Ctrl + Keys.R, Found, Target);
      Check (Found and then Target = Refresh, "the refused bind left Ctrl+R alone");
      Map_Of.Bind (Map, Keys.Super + Keys.C, Copy, Result);
      Check (Result = Map_Of.Other_Layer, "an app can't bind a Super chord");
      Map_Of.Bind (Map, Keys.Secure_Attention, Quit, Result);
      Check (Result = Map_Of.Reserved_Chord, "nobody binds the secure attention chord");
      Map_Of.Bind (Map, +Keys.Left_Alt, Quit, Result);
      Check (Result = Map_Of.Not_A_Chord, "a modifier key alone can't be bound");

      --  Remap one chord: dispatch and the hint move at once.
      Map_Of.Remap (Map, Refresh, +Keys.F2, +Keys.F11, Result);
      Check (Result = Map_Of.Bound, "F2 -> F11 for Refresh");
      Map_Of.Find (Map, +Keys.F2, Found, Target);
      Check (not Found, "F2 no longer dispatches");
      Map_Of.Find (Map, +Keys.F11, Found, Target);
      Check (Found and then Target = Refresh, "F11 dispatches Refresh");
      Check (Map_Of.Hint (Map, Refresh) = +Keys.F11, "Refresh's hint is now F11");
      Map_Of.Remap (Map, Copy, +Keys.F5, Keys.Ctrl + Keys.R, Result);
      Check (Result = Map_Of.Taken, "a remap onto another command's chord is refused");
      Check (Map_Of.Hint (Map, Copy) = +Keys.F5, "and Copy keeps F5");

      --  Unbinding the last chord leaves no hint (no keycap).
      Map_Of.Unbind (Map, Keys.Ctrl + Keys.S, Save, Result);
      Check (Result = Map_Of.Bound and then Map_Of.Hint (Map, Save) = Keys.No_Chord,
             "a command without a chord has no hint");
      Map_Of.Unbind (Map, +Keys.F8, Delete, Result);
      Check (Map_Of.Hint (Map, Delete) = +Keys.Delete, "the hint falls to the command's other chord");

      --  Menu mnemonics are part of the check, both ways.
      Map_Of.Reserve_Mnemonic (Map, Keys.F, Result);
      Check (Result = Map_Of.Bound, "Alt+F reserved for the File menu");
      Map_Of.Bind (Map, Keys.Alt + Keys.F, Copy, Result);
      Check (Result = Map_Of.Reserved_Taken, "an app command can't take a mnemonic's Alt+F");
      Map_Of.Remap (Map, Back, Keys.Alt + Keys.Left, Keys.Alt + Keys.F, Result);
      Check (Result = Map_Of.Reserved_Taken, "a remap can't take a mnemonic either");
      Map_Of.Find (Map, Keys.Alt + Keys.Left, Found, Target);
      Check (Found and then Target = Back, "Alt+Left stays an app command");
      Map_Of.Reserve_Mnemonic (Map, Keys.Left, Result);
      Check (Result = Map_Of.Taken, "a mnemonic can't take an app command's chord");

      --  User remaps as a typed list over the defaults.
      Map_Of.Load (Map, DEFAULTS, Refused);
      Map_Of.Apply (Map, [(Save, Keys.Ctrl + Keys.S, Keys.Ctrl + Keys.Shift + Keys.S),
                          (Copy, +Keys.F5, +Keys.F8)], Refused);
      Check (Refused = 1, "one of two remaps conflicts and is refused");
      Check (Map_Of.Hint (Map, Save) = Keys.Ctrl + Keys.Shift + Keys.S, "the other applied");
   end Keymap;

   --  Desktop's environment keymap: its defaults load, an app chord is
   --  refused there, and holding Super past the delay reveals its hints.
   procedure Desktop_Layer is
      package SK renames Desktop_Super_Keys;
      use type SK.Map.Bind_Result, SK.Command;
      E : SK.Map.Keymap;
      R : SK.Map.Bind_Result;
      Found : Boolean;
      Item : SK.Command;
   begin
      SK.Map.Load (E, SK.Defaults, Refused);
      Check (Refused = 0, "Desktop's Super keys load");
      SK.Map.Find (E, Keys.Super + Keys.N, Found, Item);
      Check (Found and then Item = SK.Deskbar_Panel, "Super+N dispatches the Deskbar panel");
      Check (SK.Map.Hint (E, SK.Taskbar_Focus) = Keys.Super + Keys.T, "Super+T is the taskbar's hint");
      SK.Map.Bind (E, Keys.Ctrl + Keys.N, SK.Deskbar_Panel, R);
      Check (R = SK.Map.Other_Layer, "the environment can't take an app's Ctrl+N");
      SK.Map.Remap (E, SK.Deskbar_Panel, Keys.Super + Keys.N, Keys.Super + Keys.B, R);
      SK.Map.Find (E, Keys.Super + Keys.B, Found, Item);
      Check (R = SK.Map.Bound and then Found and then Item = SK.Deskbar_Panel
             and then SK.Map.Hint (E, SK.Deskbar_Panel) = Keys.Super + Keys.B,
             "a remap moves the Deskbar panel's dispatch and hint together");
   end Desktop_Layer;

   procedure Environment is
      package Env is new CuBit.UI.Keymaps (Command, Keys.Environment_Layer);
      E : Env.Keymap;
      R : Env.Bind_Result;
      use type Env.Bind_Result;
   begin
      Env.Clear (E);
      Env.Bind (E, Keys.Super + Keys.V, Copy, R);
      Check (R = Env.Bound, "the environment binds Super+V");
      Env.Bind (E, Keys.Ctrl + Keys.V, Copy, R);
      Check (R = Env.Other_Layer, "the environment can't bind an app's Ctrl chord");
   end Environment;

   procedure Reveal is
      package MR renames CuBit.UI.Modifier_Reveal;
      S : MR.State;
      Ctrl_Set : constant Keys.Modifier_Set := [Keys.Ctrl => True, others => False];
      T0 : constant Unsigned_64 := 10_000;
   begin
      MR.Key_Event (S, Keys.Left_Control, True, Ctrl_Set, T0);
      Check (not MR.Is_Revealed (S, T0 + MR.HOLD_DELAY_MS - 1), "no reveal before the hold delay");
      Check (MR.Next_Deadline (S, T0) = T0 + MR.HOLD_DELAY_MS, "the delay is the deadline");
      Check (MR.Revealed (S, T0 + MR.HOLD_DELAY_MS) = Ctrl_Set, "holding Ctrl reveals the Ctrl layer");
      --  Regression (found on CuBit itself): once revealed, no deadline is
      --  pending; a passed one made Desktop and Files spin while held.
      Check (MR.Next_Deadline (S, T0 + MR.HOLD_DELAY_MS) = MR.NEVER, "revealed: nothing pending");
      MR.Key_Event (S, Keys.Left_Shift, True, Ctrl_Set + Keys.Shift, T0 + 2 * MR.HOLD_DELAY_MS);
      Check (MR.Revealed (S, T0 + 2 * MR.HOLD_DELAY_MS) = Ctrl_Set + Keys.Shift,
             "Shift added to a revealed Ctrl switches to Ctrl+Shift at once");
      MR.Key_Event (S, Keys.Left_Shift, False, Ctrl_Set, T0 + 3 * MR.HOLD_DELAY_MS);
      MR.Key_Event (S, Keys.Left_Control, False, Keys.No_Modifiers, T0 + 3 * MR.HOLD_DELAY_MS);
      Check (not MR.Is_Revealed (S, T0 + 4 * MR.HOLD_DELAY_MS), "release hides it");

      --  A quick Ctrl+S: nothing shows, even if Ctrl stays down a while.
      MR.Key_Event (S, Keys.Left_Control, True, Ctrl_Set, T0 + 5_000);
      MR.Key_Event (S, Keys.S, True, Ctrl_Set, T0 + 5_050);
      Check (not MR.Is_Revealed (S, T0 + 5_000 + 2 * MR.HOLD_DELAY_MS), "a quick chord reveals nothing");
      Check (MR.Next_Deadline (S, T0 + 5_100) = MR.NEVER, "and nothing is pending");
      MR.Key_Event (S, Keys.Left_Control, False, Keys.No_Modifiers, T0 + 6_000);
      Check (not MR.Chord_Used (S), "release forgets the chord");

      --  A chord after the reveal hides it until release.
      MR.Key_Event (S, Keys.Left_Alt, True, [Keys.Alt => True, others => False], T0 + 7_000);
      Check (MR.Is_Revealed (S, T0 + 7_000 + MR.HOLD_DELAY_MS), "Alt held reveals");
      MR.Key_Event (S, Keys.Left, True, [Keys.Alt => True, others => False], T0 + 8_000);
      Check (not MR.Is_Revealed (S, T0 + 8_001), "Alt+Left completes the chord: hidden");
   end Reveal;

   procedure Bar_Tests is
      B : Bars.Bar;
      Tips : CuBit.UI.Tooltips.Tip_Table;
      Tip : CuBit.UI.Tooltips.Tooltip;
      Controls_Map : Controls.Control_Map;
      Pointer : constant Pointer_State := (enabled => False, others => <>);
      Ctrl_Set : constant Keys.Modifier_Set := [Keys.Ctrl => True, others => False];
      Alt_Set : constant Keys.Modifier_Set := [Keys.Alt => True, others => False];
      Damage : Rect;
      FIRST_ID : constant := 40;
      Wide : constant Rect := (0, 0, WIDTH, 60);
      procedure Frame (Area : Rect; Revealed : Keys.Modifier_Set) is
      begin
         Controls.Clear (Controls_Map);
         CuBit.UI.Tooltips.Clear (Tips);
         Bars.Draw (Screen, Controls_Map, Tips, B, Map, Area, Colors, Pointer, Revealed, 0);
      end Frame;
   begin
      Map_Of.Load (Map, DEFAULTS, Refused);
      --  A default button, an icon-only one, a function-key cell.
      Bars.Clear (B, FIRST_ID, Bars.Toolbar_Style);
      Bars.Add_Command (B, Copy);
      Bars.Add_Command (B, Save, Bars.Icon_Only);
      Bars.Add_Key (B, Keys.F3, Starts_Cluster => True);
      Frame (Wide, Keys.No_Modifiers);
      Check (Bars.Shows_Keycap (B, Map, 1, Keys.No_Modifiers), "a default button shows its keycap");
      Check (not Bars.Shows_Keycap (B, Map, 2, Keys.No_Modifiers), "an icon-only button doesn't");
      Check (Controls.Shortcut (Controls_Map, Bars.Button_ID (B, 1)) = +Keys.F5
             and then Controls.Shortcut (Controls_Map, Bars.Button_ID (B, 2)) = Keys.Ctrl + Keys.S,
             "both carry their shortcut as accessibility data");
      for K in 1 .. 2 loop
         declare
            Box : constant Rect := Bars.Button_Area (B, K);
         begin
            CuBit.UI.Tooltips.Pointer_At (Tip, Tips, Controls_Map, Box.x + 2, Box.y + 2, 1_000, Damage);
            CuBit.UI.Tooltips.Tick (Tip, Tips, 100_000, Damage);
            Check (CuBit.UI.Tooltips.Hint (Tip, Tips) = (if K = 1 then +Keys.F5 else Keys.Ctrl + Keys.S),
                   "button" & K'Image & "'s tooltip shows its keycap");
            CuBit.UI.Tooltips.Dismiss (Tip, Damage);
         end;
      end loop;
      Check (not Bars.Revealed_At (B, Map, 2, Alt_Set),
             "holding Alt reveals only Alt chords: Save is Ctrl+S, so it stays quiet");
      Check (Bars.Revealed_At (B, Map, 2, Ctrl_Set), "holding Ctrl reveals Save [Ctrl][S]");
      Check (not Bars.Revealed_At (B, Map, 1, Ctrl_Set), "the default button already shows its keycap");
      Check (not Bars.Revealed_At (B, Map, 2, Keys.No_Modifiers), "nothing held, nothing revealed");
      Check (not Is_Empty (Bars.Reveal_Area (B, Map, Ctrl_Set, Window)), "the reveal has an area to draw");
      Check (Bars.Shown_Caption (B, Map, 3, Keys.No_Modifiers) = "", "F3 runs nothing in the base layer");
      Check (Bars.Shown_Caption (B, Map, 3, Ctrl_Set) = "Name", "while Ctrl is held F3 shows Ctrl+F3's Name");

      --  A remap changes the button's hint, the tooltip and the menu at once.
      Map_Of.Remap (Map, Copy, +Keys.F5, Keys.Ctrl + Keys.Shift + Keys.C, Result);
      Frame (Wide, Keys.No_Modifiers);
      Check (Bars.Shown_Chord (B, Map, 1, Keys.No_Modifiers) = Keys.Ctrl + Keys.Shift + Keys.C,
             "the remap shows on the button");
      Check (Controls.Shortcut (Controls_Map, Bars.Button_ID (B, 1)) = Keys.Ctrl + Keys.Shift + Keys.C,
             "and in its accessibility data");
      declare
         Menu : CuBit.UI.Popup_Menus.Model;
      begin
         CuBit.UI.Popup_Menus.Clear (Menu);
         CuBit.UI.Popup_Menus.Add (Menu, CuBit.UI.Popup_Menus.ROOT, "Copy", 1, Map_Of.Hint (Map, Copy));
         Check (CuBit.UI.Popup_Menus.Hint (Menu, CuBit.UI.Popup_Menus.ROOT, 1) = Keys.Ctrl + Keys.Shift + Keys.C,
                "and in the menu built from the keymap");
      end;
      Map_Of.Load (Map, DEFAULTS, Refused);

      --  Flash: a keyboard press flashes its button, briefly.
      Frame (Wide, Keys.No_Modifiers);
      Bars.Flash (B, Map, +Keys.F5, 500, Damage);
      Check (Bars.Flashing (B, 1, 500) and then Damage = Bars.Button_Area (B, 1), "F5 flashes Copy");
      Bars.Tick (B, 500 + Bars.FLASH_MS, Damage);
      Check (not Bars.Flashing (B, 1, 500 + Bars.FLASH_MS), "the flash ends");

      --  The Files F1..F10 bar: never truncated, wraps when narrow.
      Bars.Clear (B, FIRST_ID, Bars.Key_Bar_Style);
      for K in Keys.Key range Keys.F1 .. Keys.F10 loop
         Bars.Add_Key (B, K, Starts_Cluster => K in Keys.F5 | Keys.F9);
      end loop;
      Frame (Wide, Keys.No_Modifiers);
      Check (Bars.Rows (B) = 1, "a wide window: one row");
      for K in 1 .. Bars.Count (B) loop
         declare
            Text : constant String := Bars.Shown_Caption (B, Map, K, Keys.No_Modifiers);
            Box : constant Rect := Bars.Button_Area (B, K);
         begin
            Check (Box.w >= UI_Text_Width (Text) + CuBit.UI.Keycaps.Width (Bars.Shown_Chord (B, Map, K, Keys.No_Modifiers))
                   + 2 * Bars.BUTTON_INSET,
                   "cell" & K'Image & " fits its caption and keycap whole");
            Check (Box.x + Box.w <= WIDTH, "cell" & K'Image & " is inside the bar");
         end;
      end loop;
      Check (UI_Text_Width ("Refresh") > 0, "the real font measures Refresh");
      declare
         Narrow : constant Rect := (0, 0, 320, 120);
      begin
         Frame (Narrow, Keys.No_Modifiers);
         Check (Bars.Rows (B) >= 2, "a narrow window wraps the bar");
         for K in 1 .. Bars.Count (B) loop
            Check (Bars.Button_Area (B, K).w = Bars.Needed_Width (B, Map, K, Keys.No_Modifiers),
                   "narrow: cell" & K'Image & " keeps its width");
            Check (Bars.Button_Area (B, K).x + Bars.Button_Area (B, K).w <= Narrow.w,
                   "narrow: cell" & K'Image & " inside the bar");
         end loop;
         Check (Bars.Button_Area (B, 5).x = Bars.BAR_PADDING, "F5..F8 start the second row together");
         Check (Bars.Height (B, Map, Narrow.w, Keys.No_Modifiers) > Bars.Height (B, Map, WIDTH, Keys.No_Modifiers),
                "the wrapped bar is taller");
      end;
   end Bar_Tests;

   procedure Band_And_Layers is
      B : Bars.Bar;
      Tips : CuBit.UI.Tooltips.Tip_Table;
      Controls_Map : Controls.Control_Map;
      Pointer : constant Pointer_State := (enabled => False, others => <>);
      Alt_Set : constant Keys.Modifier_Set := [Keys.Alt => True, others => False];
      Ctrl_Set : constant Keys.Modifier_Set := [Keys.Ctrl => True, others => False];
      Bar_Area : constant Rect := (0, 0, 400, 36);
      Band : Rect;
   begin
      Map_Of.Load (Map, DEFAULTS, Refused);
      --  Six icon-only buttons side by side, three with long chords.
      Bars.Clear (B, 60, Bars.Toolbar_Style);
      declare
         type Command_List is array (Positive range <>) of Command;
         Row : constant Command_List := [Back, Save, Back, Refresh, Copy, Save];
      begin
         for Item of Row loop
            Bars.Add_Command (B, Item, Bars.Icon_Only);
         end loop;
      end;
      Controls.Clear (Controls_Map);
      Bars.Draw (Screen, Controls_Map, Tips, B, Map, Bar_Area, Colors, Pointer, Keys.No_Modifiers, 0);
      --  Back, Back (Alt+Left twice) and the rest: Alt reveals the Alt
      --  chords, over the bar's own row, never below it, none overlapping;
      --  neighbours too wide for their buttons go compact (the key alone).
      Band := Bars.Reveal_Area (B, Map, Alt_Set, Window);
      Check (not Is_Empty (Band) and then Band.y >= Bar_Area.y and then Band.y + Band.h <= Bar_Area.y + Bar_Area.h,
             "the reveal stays on the bar's row: nothing below it is covered");
      for J in 1 .. Bars.Count (B) loop
         declare
            L : constant Rect := Bars.Reveal_Label (B, Map, J, Alt_Set, Window);
         begin
            Check (Is_Empty (L) = not Bars.Revealed_At (B, Map, J, Alt_Set), "label" & J'Image & " shows iff revealed");
            for I in 1 .. J - 1 loop
               declare
                  O : constant Rect := Bars.Reveal_Label (B, Map, I, Alt_Set, Window);
               begin
                  Check (Is_Empty (O) or else Is_Empty (L) or else O.x + O.w <= L.x or else L.x + L.w <= O.x,
                         "labels" & I'Image & " and" & J'Image & " don't overlap");
               end;
            end loop;
         end;
      end loop;
      Check (Bars.Reveal_Label (B, Map, 1, Alt_Set, Window).w < CuBit.UI.Keycaps.Label_Width ("", Keys.Alt + Keys.Left),
             "adjacent Alt+Left labels go compact: the arrow's cap alone");
      Check (CuBit.UI.Keycaps.Width (Keys.Alt + Keys.Left) < CuBit.UI.Keycaps.Width (Keys.Alt + Keys.F10),
             "an arrow cap is a glyph, narrower than a word");

      --  A key bar's Ctrl layer: one indicator, cells as wide as the plain layer at least.
      Bars.Clear (B, 70, Bars.Key_Bar_Style);
      for K in Keys.Key range Keys.F1 .. Keys.F10 loop
         Bars.Add_Key (B, K, Starts_Cluster => K in Keys.F5 | Keys.F9);
      end loop;
      for K in 1 .. Bars.Count (B) loop
         Check (Bars.Needed_Width (B, Map, K, Ctrl_Set) >= Bars.Needed_Width (B, Map, K, Keys.No_Modifiers),
                "the Ctrl layer keeps cell" & K'Image & "'s plain width at least");
      end loop;
      Controls.Clear (Controls_Map);
      Bars.Draw (Screen, Controls_Map, Tips, B, Map, (0, 0, 300, 120), Colors, Pointer, Ctrl_Set, 0);
      Check (Bars.Button_Area (B, 1).x > Bars.BAR_PADDING, "the layer's [Ctrl] comes first");
      for K in 1 .. Bars.Count (B) loop
         Check (Bars.Button_Area (B, K).x + Bars.Button_Area (B, K).w <= 300,
                "the Ctrl layer wraps: cell" & K'Image & " stays on screen");
      end loop;

      --  A status line of keycap hints drops whole hints from the end.
      declare
         package SL renames CuBit.UI.Status_Lines;
         L : SL.Line;
      begin
         SL.Clear (L);
         SL.Add_Hint (L, +Keys.Tab, "other pane");
         SL.Add_Hint (L, +Keys.Enter, "open");
         SL.Add_Hint (L, Keys.No_Chord, "unbound: left out");
         SL.Add_Text (L, "type to filter");
         Check (SL.Count (L) = 3, "an unbound command's hint is left out");
         Check (SL.Shown ((0, 0, 2000, 25), "", L, "by name") = 3, "a wide line shows every hint");
         Check (SL.Shown ((0, 0, 260, 25), "", L, "by name") in 1 .. 2,
                "a narrow one drops whole hints from the end:" & SL.Shown ((0, 0, 260, 25), "", L, "by name")'Image);
         Check (SL.Shown ((0, 0, 40, 25), "", L, "") = 0, "too narrow for one: none, nothing cut");
      end;
      --  Status lines drop whole hints, never cut one.
      declare
         Line : constant String := "Tab: other pane   Enter: open   Backspace: up";
         Two : constant String := "Tab: other pane   Enter: open";
      begin
         Check (Fit_UI_Parts (Line, UI_Text_Width (Line)) = Line, "a line that fits stays whole");
         Check (Fit_UI_Parts (Line, UI_Text_Width (Two) + 5) = Two, "too narrow: the last hint goes, whole");
         Check (Fit_UI_Parts (Line, UI_Text_Width ("Tab: other pane") + 1) = "Tab: other pane", "down to the first");
      end;
   end Band_And_Layers;

   --  UI-035: the toolkit routes the wheel to the innermost scroll
   --  container under the pointer.
   procedure Wheel_Routing is
      M : Controls.Control_Map;
      Taken : Boolean;
      Damage : Rect;
      Value : Natural;
      Available : Boolean;
      OUTER : constant := 20;
      INNER : constant := 21;
      Outer_Area : constant Rect := (0, 0, 400, 300);
      Inner_Area : constant Rect := (50, 50, 100, 100);
      procedure Frame (Outer_Value, Inner_Value : Natural) is
      begin
         Controls.Clear (M);
         Controls.Add_Vertical_Scrollbar (M, OUTER, (390, 0, 10, 300), Outer_Area, Outer_Value, 0, 999, 10);
         Controls.Set_Wheel_Area (M, OUTER, Outer_Area, 3);
         Controls.Add_Vertical_Scrollbar (M, INNER, (140, 50, 10, 100), Inner_Area, Inner_Value, 0, 99, 10);
         Controls.Set_Wheel_Area (M, INNER, Inner_Area, 3);
      end Frame;
   begin
      Frame (100, 10);
      Controls.Route_Wheel (M, 60, 60, -2, Taken, Damage);
      Check (Taken and then Damage = Inner_Area, "the inner container under the pointer takes the wheel");
      Frame (100, 10);
      Controls.Take_Value (M, INNER, Value, Available);
      Check (Available and then Value = 16, "two notches down: three rows each:" & Value'Image);
      Controls.Take_Value (M, OUTER, Value, Available);
      Check (Value = 100, "the outer one did not move");
      Controls.Route_Wheel (M, 300, 200, 1, Taken, Damage);
      Frame (100, 16);
      Controls.Take_Value (M, OUTER, Value, Available);
      Check (Taken and then Value = 97, "outside the inner one the outer one scrolls");
      Frame (97, 0);
      Controls.Route_Wheel (M, 60, 60, 5, Taken, Damage);
      Check (Taken and then Is_Empty (Damage), "at its top the inner one still takes the wheel (the outer one stays)");
      Controls.Route_Wheel (M, 500, 500, 1, Taken, Damage);
      Check (not Taken, "no container under the pointer: the app gets the wheel");
   end Wheel_Routing;

   procedure Menu_Keys is
      package Menus renames CuBit.UI.Menus;
      File_Caption : aliased constant String := "File";
      Edit_Caption : aliased constant String := "Edit";
      Open_Caption : aliased constant String := "Open";
      Paste_Caption : aliased constant String := "Paste";
      Def : Menus.Model;
      State : Menus.Menu_State;
      Chosen : Natural;
      Handled : Boolean;
   begin
      Def.Menu_Count := 2;
      Def.Menus (1) := (Caption => File_Caption'Unchecked_Access, Mnemonic => 'f');
      Def.Menus (2) := (Caption => Edit_Caption'Unchecked_Access, Mnemonic => 'e');
      Def.Item_Count := 2;
      Def.Items (1) := (Parent => 1, Caption => Open_Caption'Unchecked_Access, Mnemonic => 'o', Command => 10,
                        Hint => Keys.Ctrl + Keys.O, others => <>);
      Def.Items (2) := (Parent => 2, Caption => Paste_Caption'Unchecked_Access, Mnemonic => 'p', Command => 20,
                        others => <>);
      --  The keymap refuses the mnemonics' chords.
      Map_Of.Load (Map, DEFAULTS, Refused);
      for M in 1 .. Def.Menu_Count loop
         Map_Of.Reserve_Mnemonic (Map, Menus.Mnemonic_Key (Def.Menus (M).Mnemonic), Result);
         Check (Result = Map_Of.Bound, "mnemonic" & M'Image & " reserved");
      end loop;
      Map_Of.Bind (Map, Keys.Alt + Keys.E, Copy, Result);
      Check (Result = Map_Of.Reserved_Taken, "Alt+E is the Edit menu's, not a command's");

      Menus.Handle_Chord (State, Def, Keys.Alt + Keys.E, Chosen, Handled);
      Check (Handled and then Menus.Open_Menu (State) = 2, "Alt+E opens the Edit menu");
      Menus.Handle_Chord (State, Def, +Keys.P, Chosen, Handled);
      Check (Handled and then Chosen = 20 and then not Menus.Is_Open (State), "P in the open menu pastes");
      Menus.Handle_Chord (State, Def, +Keys.F10, Chosen, Handled);
      Check (Handled and then Menus.Open_Menu (State) = 1, "F10 activates the bar");
      Menus.Handle_Chord (State, Def, +Keys.Right, Chosen, Handled);
      Check (Menus.Open_Menu (State) = 2, "Right moves to the next menu");
      Menus.Handle_Chord (State, Def, +Keys.Escape, Chosen, Handled);
      Check (not Menus.Is_Open (State), "Escape closes it");
      Menus.Handle_Chord (State, Def, Keys.Ctrl + Keys.R, Chosen, Handled);
      Check (not Handled, "a closed bar leaves the app's chords to its keymap");
      Menus.Handle_Chord (State, Def, Keys.Alt + Keys.Left, Chosen, Handled);
      Check (not Handled, "Alt+Left is not a mnemonic: the app's Back");
      Menus.Alt_Tapped (State, Def);
      Check (Menus.Is_Open (State), "a lone Alt tap activates the bar");
   end Menu_Keys;

   procedure Draws is
      Before : constant Unsigned_32 := Pixels (0);
   begin
      Fill_Rect (Screen, Window, Colors.face);
      CuBit.UI.Keycaps.Draw (Screen, 10, 10, Keys.Ctrl + Keys.Shift + Keys.C, Colors, CuBit.UI.Keycaps.Accent);
      Check (CuBit.UI.Keycaps.Width (Keys.Ctrl + Keys.Shift + Keys.C)
             > CuBit.UI.Keycaps.Width (+Keys.C) + 2 * CuBit.UI.Keycaps.CAP_GAP,
             "a chord is caps side by side");
      Check (CuBit.UI.Keycaps.Width (Keys.No_Chord) = 0, "no chord, no cap");
      Check (Pixels (11 * WIDTH + 12) /= Unsigned_32 (Colors.face) or else Before /= Pixels (0),
             "the cap drew");
   end Draws;

   procedure Key_State_Tests is
      package KS renames CuBit.Key_State;
      use type KS.Timestamp;
      B : KS.Board := KS.Empty_Board;
      Snap : KS.Snapshot;
   begin
      Check (KS.Held_Count (B) = 0, "empty board has zero held keys");
      Check (KS.Modifiers (B) = Keys.No_Modifiers, "empty board has no modifiers");

      --  Unknown is ignored.
      KS.Press (B, Keys.Unknown, False, 100);
      Check (KS.Held_Count (B) = 0, "Unknown press is ignored");

      --  Rollover + tap inside one frame + repeat preservation.
      KS.Press (B, Keys.W, False, 1_000);
      KS.Press (B, Keys.W, True, 2_000);
      KS.Press (B, Keys.Space, False, 3_000);
      KS.Release (B, Keys.Space, 4_000);
      KS.Take_Snapshot (B, Snap);
      Check (KS.Is_Down (Snap, Keys.W) and then Snap.Down_At (Keys.W) = 1_000,
             "repeat does not overwrite Down_At");
      Check (not KS.Is_Down (Snap, Keys.Space) and then KS.Was_Pressed (Snap, Keys.Space)
             and then KS.Was_Released (Snap, Keys.Space) and then KS.Active (Snap, Keys.Space),
             "tap within one frame is Active, Was_Pressed, Was_Released");

      --  Distinct Left/Right modifiers collapse cleanly.
      KS.Press (B, Keys.Left_Control, False, 5_000);
      KS.Press (B, Keys.Right_Control, False, 5_500);
      KS.Release (B, Keys.Left_Control, 6_000);
      Check (KS.Modifiers (B) (Keys.Ctrl), "Ctrl stays active while Right_Control held");
      KS.Press (B, Keys.Right_Alt, False, 6_200);
      KS.Press (B, Keys.Right_Super, False, 6_400);
      KS.Take_Snapshot (B, Snap);
      Check (KS.Modifiers (Snap) = (Keys.Ctrl + Keys.Alt + Keys.Super),
             "Snapshot Modifiers reflects all held Right_* keys");

      --  Release_All clears everything and records release times.
      KS.Release_All (B, 9_000);
      KS.Take_Snapshot (B, Snap);
      Check (KS.Held_Count (B) = 0 and then KS.Modifiers (B) = Keys.No_Modifiers,
             "Release_All leaves zero held keys and no modifiers");
      Check (KS.Was_Released (Snap, Keys.W) and then Snap.Up_At (Keys.W) = 9_000,
             "Release_All records release timestamp");
   end Key_State_Tests;

   procedure Commands_Tests is
      function Cmd_Name (Item : Command) return String is
        (case Item is
            when Help => "test.help",
            when Refresh => "test.refresh",
            when Copy => "test.copy",
            when Delete => "test.delete",
            when Sort_Name => "test.sort-name",
            when Back => "test.back",
            when Save => "test.save",
            when Quit => "test.quit");
      function Cmd_Caption (Item : Command) return String is
        (case Item is
            when Help => "Help",
            when Refresh => "Refresh",
            when Copy => "Copy",
            when Delete => "Delete",
            when Sort_Name => "Sort by name",
            when Back => "Back",
            when Save => "Save",
            when Quit => "Quit");
      function Cmd_Description (Item : Command) return String is
        (case Item is
            when Save => "Save document",
            when others => Cmd_Caption (Item));
      package Cmds is new CuBit.UI.Commands
        (Command     => Command,
         Name        => Cmd_Name,
         Caption     => Cmd_Caption,
         Description => Cmd_Description);
      Defaults : constant Cmds.Default_Table :=
        [Help      => (Primary => +Keys.F1, Alternate => Keys.No_Chord),
         Refresh   => (Primary => +Keys.F2, Alternate => Keys.Ctrl + Keys.R),
         Copy      => (Primary => +Keys.F5, Alternate => Keys.No_Chord),
         Delete    => (Primary => +Keys.F8, Alternate => +Keys.Delete),
         Sort_Name => (Primary => Keys.Ctrl + Keys.F3, Alternate => Keys.No_Chord),
         Back      => (Primary => Keys.Alt + Keys.Left, Alternate => Keys.No_Chord),
         Save      => (Primary => Keys.Ctrl + Keys.S, Alternate => Keys.No_Chord),
         Quit      => (Primary => +Keys.F10, Alternate => Keys.No_Chord)];
      M : Cmds.Map.Keymap;
      Found : Boolean;
      Item : Command;
   begin
      Check (Cmds.Names_Unique, "declarative command names are unique and non-empty");
      Cmds.Load (M, Defaults, Refused);
      Check (Refused = 0, "declarative defaults load without conflict");
      Check (Cmds.Map.Hint (M, Refresh) = +Keys.F2, "Primary chord becomes Hint");
      Cmds.Map.Find (M, Keys.Ctrl + Keys.R, Found, Item);
      Check (Found and then Item = Refresh, "Alternate chord also dispatches");
      Cmds.Find_By_Name ("test.save", Found, Item);
      Check (Found and then Item = Save, "Find_By_Name resolves test.save");
      Cmds.Find_By_Name ("test.nonexistent", Found, Item);
      Check (not Found, "Find_By_Name rejects unknown name");
      Check (Cmds.Describe (M, Keys.Ctrl + Keys.S) = "Ctrl+S: test.save - Save document",
             "Describe formats bound chord: " & Cmds.Describe (M, Keys.Ctrl + Keys.S));
      Check (Cmds.Describe (M, Keys.Ctrl + Keys.Z) = "Ctrl+Z: unbound",
             "Describe formats unbound chord");
      Check (M'Size / 8 < 8_192, "compact Keymap fits easily in L1 cache (<8 KB)");
   end Commands_Tests;

   procedure Settings_Codec_Tests is
      package SH renames CuBit.UI.Shortcut_Hint_Settings;
      package KS renames CuBit.UI.Keymap_Settings;
      use type KS.Value;
      Show : Boolean;
      OK : Boolean;
      Decoded : Keys.Chord;
      Entry_Val, Parsed : KS.Value;
   begin
      --  Shortcut hints setting + Keycaps live toggle.
      SH.Decode (SH.Encode (True), Show, OK);
      Check (OK and then Show, "Shortcut_Hint_Settings true round-trip");
      SH.Decode (SH.Encode (False), Show, OK);
      Check (OK and then not Show, "Shortcut_Hint_Settings false round-trip");
      SH.Decode ("(Shortcut_Hints show => yes)", Show, OK);
      Check (not OK and then Show = SH.DEFAULT, "invalid Shortcut_Hints refused with default");

      Check (CuBit.UI.Keycaps.Persistent_Shown, "persistent keycaps shown by default");
      CuBit.UI.Keycaps.Set_Persistent_Shown (False);
      Check (not CuBit.UI.Keycaps.Persistent_Shown
             and then CuBit.UI.Keycaps.Persistent (Keys.Ctrl + Keys.S) = Keys.No_Chord,
             "hiding persistent keycaps suppresses Persistent(Chord)");
      CuBit.UI.Keycaps.Set_Persistent_Shown (True);
      Check (CuBit.UI.Keycaps.Persistent (Keys.Ctrl + Keys.S) = Keys.Ctrl + Keys.S,
             "restoring persistent keycaps shows Persistent(Chord)");

      --  Exhaustive chord round-trip: every modifier combination x every non-modifier Known_Key.
      for Shift_On in Boolean loop
         for Ctrl_On in Boolean loop
            for Alt_On in Boolean loop
               for Super_On in Boolean loop
                  declare
                     Mods : constant Keys.Modifier_Set :=
                       [Keys.Shift => Shift_On, Keys.Ctrl => Ctrl_On,
                        Keys.Alt => Alt_On, Keys.Super => Super_On];
                  begin
                     for K in Keys.Known_Key loop
                        if K not in Keys.Modifier_Key then
                           declare
                              C : constant Keys.Chord := (Modifiers => Mods, Pressed => K);
                              Encoded : constant String := KS.Encode_Chord (C);
                           begin
                              KS.Decode_Chord (Encoded, Decoded, OK);
                              Check (OK and then Decoded = C,
                                     "chord round-trip " & Encoded);
                           end;
                        end if;
                     end loop;
                  end;
               end loop;
            end loop;
         end loop;
      end loop;

      --  Rejection of malformed, wrong-order, duplicate, or modifier-only chords.
      KS.Decode_Chord ("", Decoded, OK, Allow_Empty => False);
      Check (not OK and then Decoded = Keys.No_Chord, "empty chord refused when disallowed");
      KS.Decode_Chord ("", Decoded, OK, Allow_Empty => True);
      Check (OK and then Decoded = Keys.No_Chord, "empty chord accepted when allowed");
      KS.Decode_Chord ("Shift+Ctrl+C", Decoded, OK);
      Check (not OK, "wrong modifier order rejected");
      KS.Decode_Chord ("Ctrl+Ctrl+C", Decoded, OK);
      Check (not OK, "duplicate modifier rejected");
      KS.Decode_Chord ("Ctrl+", Decoded, OK);
      Check (not OK, "trailing plus rejected");
      KS.Decode_Chord ("Ctrl", Decoded, OK);
      Check (not OK, "modifier key alone rejected");
      KS.Decode_Chord ("Ctrl+Bogus", Decoded, OK);
      Check (not OK, "unknown key rejected");

      --  Keymap_Override canonical CCL round-trip (including backslash and KP+ and unbind).
      Entry_Val := KS.Make ("files.refresh", +Keys.F2, +Keys.F11);
      KS.Decode (KS.Encode (Entry_Val), Parsed, OK);
      Check (OK and then Parsed = Entry_Val and then KS.Command_Of (Parsed) = "files.refresh",
             "Keymap_Override F2->F11 round-trip");

      Entry_Val := KS.Make ("editor.split", Keys.Ctrl + Keys.Backslash, Keys.Ctrl + Keys.Keypad_Plus);
      KS.Decode (KS.Encode (Entry_Val), Parsed, OK);
      Check (OK and then Parsed = Entry_Val, "Keymap_Override backslash and Num + round-trip");

      Entry_Val := KS.Make ("files.quit", +Keys.F10, Keys.No_Chord);
      KS.Decode (KS.Encode (Entry_Val), Parsed, OK);
      Check (OK and then Parsed = Entry_Val and then Parsed.To_Chord = Keys.No_Chord,
             "Keymap_Override unbind round-trip");

      KS.Decode ("(Keymap_Override command => """" from_chord => ""F2"" to_chord => ""F11"")", Parsed, OK);
      Check (not OK and then Parsed = KS.EMPTY_VALUE, "empty command rejected");
      KS.Decode ("(Keymap_Override command => ""x"" from_chord => """" to_chord => ""F11"")", Parsed, OK);
      Check (not OK, "empty from_chord rejected");
      KS.Decode (KS.Encode (Entry_Val) & " extra", Parsed, OK);
      Check (not OK, "trailing text rejected");
   end Settings_Codec_Tests;

   procedure Input_Event_Tests is
      package UII renames CuBit.UI.Input;
      use type UII.Seat_ID, Keys.Lock_Set;
      Raw_Key : constant UII.Input_Event :=
        UII.Decode ((kind => UII.INPUT_KEY_DOWN, serial => 7,
                     payload0 => Keys.Wire_Word_Of (Keys.S),
                     payload1 => Keys.WIRE_CTRL or Keys.WIRE_CAPS or UII.KEY_REPEAT_FLAG,
                     others => <>));
      Typed_Key : constant UII.Input_Event :=
        UII.Key_Event (UII.INPUT_KEY_DOWN, Keys.F5,
                       Modifiers => [Keys.Shift => True, others => False],
                       Repeat => False, Seat => 3);
      Raw_Click : constant UII.Input_Event :=
        UII.Decode ((kind => UII.INPUT_POINTER_DOWN, serial => 8, payload0 => 0,
                     payload1 => 1 or Shift_Left (Keys.WIRE_CTRL or Keys.WIRE_ALT,
                                                  UII.POINTER_MODIFIERS_SHIFT),
                     others => <>));
   begin
      Check (Raw_Key.key = Keys.S and then UII.Key_Of (Raw_Key) = Keys.S,
             "Decode populates typed Key");
      Check (Raw_Key.modifiers = Keys.Modifier_Set'[Keys.Ctrl => True, others => False]
             and then UII.Chord_Of (Raw_Key) = Keys.Ctrl + Keys.S,
             "Decode populates typed Modifiers and Chord_Of");
      Check (Raw_Key.locks = Keys.Lock_Set'[Keys.Caps_Lock_On => True, others => False]
             and then UII.Locks_Of (Raw_Key) (Keys.Caps_Lock_On),
             "Decode populates typed Locks");
      Check (Raw_Key.repeat and then UII.Is_Repeat (Raw_Key),
             "Decode populates Repeat");
      Check (Raw_Key.seat = UII.Human_Seat, "default seat is Human_Seat");
      Check (Typed_Key.key = Keys.F5 and then Typed_Key.seat = 3
             and then UII.Chord_Of (Typed_Key) = Keys.Shift + Keys.F5
             and then not Typed_Key.repeat,
             "Key_Event constructs typed event with seat");
      Check (UII.Modifiers_Of (Raw_Click) = (Keys.Ctrl + Keys.Alt),
             "pointer Decode extracts modifiers from high word");

      --  Standard_Keys and Clipboard_Chords share one typed Chord table.
      declare
         use type Clipboard_Chords.Command, Clipboard_Chords.Ticket;
      begin
         for C of CuBit.UI.Standard_Keys.CLIPBOARD loop
            Check (Clipboard_Chords.Command_Of (C) in
                     Clipboard_Chords.Copy_Command | Clipboard_Chords.Cut_Command | Clipboard_Chords.Paste_Command,
                   "Standard_Keys clipboard chord recognized by Clipboard_Chords");
            Check (Clipboard_Chords.Ticket_Of (C) /= Clipboard_Chords.No_Ticket,
                   "Standard_Keys clipboard chord issues a ticket");
         end loop;
      end;
   end Input_Event_Tests;
   procedure Desktop_Key_Policy_Tests is
      package DKP renames Desktop_Key_Policy;
      use type DKP.Attention_Action;
      S : DKP.State := DKP.Empty_State;
      Decoded : Keys.Key;
      Ignored : Boolean;
      Old_S, Owner : DKP.Surface_ID;
      Rels : DKP.Release_List;
      Count : DKP.Release_Count;

      function Contains (List : DKP.Release_List; N : DKP.Release_Count; K : Keys.Key) return Boolean is
      begin
         for I in 1 .. N loop
            if List (I) = K then
               return True;
            end if;
         end loop;
         return False;
      end Contains;
   begin
      --  1. Fake-shift filtering (E0 2A / E0 36) never touches Shift_Down.
      DKP.Record_Physical (S, 16#2A#, Extended => True, Released => False, Decoded => Decoded, Ignored => Ignored);
      Check (Ignored and then Decoded = Keys.Unknown and then not DKP.Shift_Down (S),
             "E0 2A fake left shift press is ignored");
      DKP.Record_Physical (S, 16#36#, Extended => True, Released => False, Decoded => Decoded, Ignored => Ignored);
      Check (Ignored and then Decoded = Keys.Unknown and then not DKP.Shift_Down (S),
             "E0 36 fake right shift press is ignored");

      --  Real Left_Shift held, then E0 2A release arrives (PS/2 nav-key wrapper): Shift stays down!
      DKP.Record_Physical (S, 16#2A#, Extended => False, Released => False, Decoded => Decoded, Ignored => Ignored);
      Check (not Ignored and then Decoded = Keys.Left_Shift and then DKP.Shift_Down (S),
             "real Left_Shift press sets Shift_Down");
      DKP.Record_Physical (S, 16#2A#, Extended => True, Released => True, Decoded => Decoded, Ignored => Ignored);
      Check (Ignored and then DKP.Shift_Down (S),
             "E0 2A fake shift release does not drop held real Shift");

      --  2. Distinct Left/Right modifiers: Shift, Ctrl, Alt, Super.
      DKP.Record_Physical (S, 16#36#, Extended => False, Released => False, Decoded => Decoded, Ignored => Ignored);
      Check (Decoded = Keys.Right_Shift and then DKP.Shift_Down (S), "Right_Shift held alongside Left_Shift");
      DKP.Record_Physical (S, 16#2A#, Extended => False, Released => True, Decoded => Decoded, Ignored => Ignored);
      Check (DKP.Shift_Down (S), "releasing Left_Shift keeps Shift_Down while Right_Shift is held");
      DKP.Record_Physical (S, 16#36#, Extended => False, Released => True, Decoded => Decoded, Ignored => Ignored);
      Check (not DKP.Shift_Down (S), "releasing both Shifts clears Shift_Down");

      DKP.Record_Physical (S, 16#1D#, Extended => False, Released => False, Decoded => Decoded, Ignored => Ignored);
      DKP.Record_Physical (S, 16#1D#, Extended => True, Released => False, Decoded => Decoded, Ignored => Ignored);
      Check (Decoded = Keys.Right_Control and then DKP.Ctrl_Down (S), "Left and Right Control both held");
      DKP.Record_Physical (S, 16#1D#, Extended => False, Released => True, Decoded => Decoded, Ignored => Ignored);
      Check (DKP.Ctrl_Down (S), "releasing Left_Control keeps Ctrl_Down while Right_Control is held");

      DKP.Record_Physical (S, 16#38#, Extended => False, Released => False, Decoded => Decoded, Ignored => Ignored);
      DKP.Record_Physical (S, 16#38#, Extended => True, Released => False, Decoded => Decoded, Ignored => Ignored);
      Check (Decoded = Keys.Right_Alt and then DKP.Alt_Down (S), "Left and Right Alt both held");
      DKP.Record_Physical (S, 16#38#, Extended => False, Released => True, Decoded => Decoded, Ignored => Ignored);
      Check (DKP.Alt_Down (S), "releasing Left_Alt keeps Alt_Down while Right_Alt is held");

      DKP.Record_Physical (S, 16#5B#, Extended => True, Released => False, Decoded => Decoded, Ignored => Ignored);
      DKP.Record_Physical (S, 16#5C#, Extended => True, Released => False, Decoded => Decoded, Ignored => Ignored);
      Check (Decoded = Keys.Right_Super and then DKP.Super_Down (S), "Left and Right Super both held");
      DKP.Record_Physical (S, 16#5B#, Extended => True, Released => True, Decoded => Decoded, Ignored => Ignored);
      Check (DKP.Super_Down (S), "releasing Left_Super keeps Super_Down while Right_Super is held");
      DKP.Record_Physical (S, 16#5C#, Extended => True, Released => True, Decoded => Decoded, Ignored => Ignored);
      Check (not DKP.Super_Down (S), "releasing both Supers clears Super_Down");

      --  3. Secure_Attention (Ctrl+Alt+Del with Right_Control + Right_Alt still held!):
      --     hardware press -> Trigger_Trusted; non-hardware press -> Swallow_Refused;
      --     release -> Swallow_Release; neither reaches focused app!
      Check (DKP.Classify_Secure_Attention (S, Keys.Delete, Released => False, Hardware_Origin => True)
             = DKP.Trigger_Trusted,
             "hardware Ctrl+Alt+Del triggers trusted attention");
      Check (DKP.Classify_Secure_Attention (S, Keys.Keypad_Decimal, Released => False, Hardware_Origin => True)
             = DKP.Trigger_Trusted,
             "hardware Ctrl+Alt+NumDel triggers trusted attention");
      Check (DKP.Classify_Secure_Attention (S, Keys.Delete, Released => False, Hardware_Origin => False)
             = DKP.Swallow_Refused,
             "non-hardware Ctrl+Alt+Del is swallowed and refused");
      Check (DKP.Classify_Secure_Attention (S, Keys.Delete, Released => True, Hardware_Origin => True)
             = DKP.Swallow_Release
             and then DKP.Classify_Secure_Attention (S, Keys.Delete, Released => True, Hardware_Origin => False)
             = DKP.Swallow_Release,
             "Ctrl+Alt+Del release is swallowed for every origin");
      Check (DKP.Classify_Secure_Attention (S, Keys.A, Released => False, Hardware_Origin => True)
             = DKP.Not_Attention,
             "Ctrl+Alt+A is not Secure_Attention");

      --  4. Focus-loss releases across all 4 Class D paths:
      --  Path 1: Focus switch (Surface 10 -> Surface 20) emits releases to 10, clears board.
      DKP.Switch_Focus (S, New_Surface => 10, Emit_To_Old => True, Old_Surface => Old_S, Releases => Rels, Count => Count);
      Check (Old_S = 0 and then Count = 0 and then S.Surface_Owner = 10, "initial focus to surface 10");
      DKP.Record_Surface_Key (S, 10, Keys.W, Released => False);
      DKP.Record_Surface_Key (S, 10, Keys.Left_Shift, Released => False);
      Check (DKP.Surface_Held_Count (S) = 2, "surface 10 holds 2 keys");
      DKP.Switch_Focus (S, New_Surface => 20, Emit_To_Old => True, Old_Surface => Old_S, Releases => Rels, Count => Count);
      Check (Old_S = 10 and then Count = 2
             and then Contains (Rels, Count, Keys.W)
             and then Contains (Rels, Count, Keys.Left_Shift)
             and then DKP.Surface_Held_Count (S) = 0
             and then S.Surface_Owner = 20
             and then DKP.Ctrl_Down (S) and then DKP.Alt_Down (S),
             "Class D path 1: focus switch emits all held keys to old surface, keeps physical mods");

      --  Path 2: Menu / overlay / Secure_Attention open drains surface 20 without changing focus.
      DKP.Record_Surface_Key (S, 20, Keys.D, Released => False);
      DKP.Release_Surface_Keys (S, Owner => Owner, Releases => Rels, Count => Count);
      Check (Owner = 20 and then Count = 1 and then Rels (1) = Keys.D
             and then DKP.Surface_Held_Count (S) = 0 and then S.Surface_Owner = 20,
             "Class D path 2: menu/overlay open drains held keys to focused surface");

      --  Path 3: App closing / surface destroyed (Emit_To_Old => False) emits 0 releases to dead surface.
      DKP.Record_Surface_Key (S, 20, Keys.Space, Released => False);
      DKP.Switch_Focus (S, New_Surface => 30, Emit_To_Old => False, Old_Surface => Old_S, Releases => Rels, Count => Count);
      Check (Old_S = 0 and then Count = 0 and then DKP.Surface_Held_Count (S) = 0 and then S.Surface_Owner = 30,
             "Class D path 3: closed surface clears held keys with zero releases emitted");

      --  Path 4: Input discontinuity / Desktop restart clears both Physical and Surface_Held.
      DKP.Record_Surface_Key (S, 30, Keys.A, Released => False);
      DKP.Reset_All (S);
      Check (DKP.Physical_Held_Count (S) = 0 and then DKP.Surface_Held_Count (S) = 0
             and then not DKP.Ctrl_Down (S) and then not DKP.Alt_Down (S),
             "Class D path 4: Reset_All clears physical and surface boards");
   end Desktop_Key_Policy_Tests;
begin
   Decoding;
   Keymap;
   Environment;
   Desktop_Layer;
   Reveal;
   Bar_Tests;
   Band_And_Layers;
   Wheel_Routing;
   Menu_Keys;
   Draws;
   Key_State_Tests;
   Commands_Tests;
   Settings_Codec_Tests;
   Input_Event_Tests;
   Desktop_Key_Policy_Tests;
   if Failures = 0 then
      Ada.Text_IO.Put_Line ("PASS: " & Natural'Image (Checks) & " checks");
   else
      Ada.Text_IO.Put_Line ("FAIL:" & Natural'Image (Failures) & " of" & Natural'Image (Checks) & " checks");
   end if;
end Keys_Tests;
