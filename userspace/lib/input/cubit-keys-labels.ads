------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Human-readable keycap labels and chord images for CuBit.Keys.
--
--  Kept in a child package so CuBit.Keys itself stays secondary-stack-free
--  (userspace/libc/libc-ada.adc) for freestanding ports (SameBoy, DOOM) and
--  drivers.
------------------------------------------------------------------------------
pragma Ada_2022;

package CuBit.Keys.Labels with SPARK_Mode, Pure is
   --  What a keycap shows for a key ("F5", "Ctrl", "Esc", "Left") and for a
   --  modifier, and a chord as text ("Ctrl+Shift+C") for accessibility
   --  data and logs; never typed by hand.
   function Label (Item : Key) return String
   with Post => Label'Result'Length in 1 .. MAXIMUM_LABEL and then Label'Result'First = 1;

   function Label (Item : Modifier) return String
   with Post => Label'Result'Length in 1 .. MAXIMUM_LABEL and then Label'Result'First = 1;

   function Image (Item : Chord) return String;
end CuBit.Keys.Labels;
