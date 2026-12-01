------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
package body CuBit.UI.Input is
   use type CuBit.Keys.Key;
   use type CuBit.Keys.Modifier_Set;
   use type CuBit.Keys.Lock_Set;

   function Encode_Wire_Modifiers
     (Modifiers : CuBit.Keys.Modifier_Set;
      Locks     : CuBit.Keys.Lock_Set) return Unsigned_64
   is
      Bits : Unsigned_64 := 0;
   begin
      if Modifiers (CuBit.Keys.Shift) then
         Bits := Bits or CuBit.Keys.WIRE_SHIFT;
      end if;
      if Modifiers (CuBit.Keys.Ctrl) then
         Bits := Bits or CuBit.Keys.WIRE_CTRL;
      end if;
      if Modifiers (CuBit.Keys.Alt) then
         Bits := Bits or CuBit.Keys.WIRE_ALT;
      end if;
      if Locks (CuBit.Keys.Caps_Lock_On) then
         Bits := Bits or CuBit.Keys.WIRE_CAPS;
      end if;
      if Locks (CuBit.Keys.Num_Lock_On) then
         Bits := Bits or CuBit.Keys.WIRE_NUM_LOCK;
      end if;
      if Locks (CuBit.Keys.Scroll_Lock_On) then
         Bits := Bits or CuBit.Keys.WIRE_SCROLL_LOCK;
      end if;
      return Bits;
   end Encode_Wire_Modifiers;

   function Decode (event : Input_Event) return Input_Event is
      Result : Input_Event := event;
   begin
      case event.kind is
         when INPUT_KEY_DOWN | INPUT_KEY_UP =>
            Result.key := CuBit.Keys.Key_Of (event.payload0);
            Result.modifiers := CuBit.Keys.Modifiers_Of (Key_Modifiers (event));
            Result.locks := CuBit.Keys.Locks_Of (Key_Modifiers (event));
            Result.repeat := event.kind = INPUT_KEY_DOWN
              and then (event.payload1 and KEY_REPEAT_FLAG) /= 0;
         when INPUT_TEXT =>
            Result.key := CuBit.Keys.Unknown;
            Result.modifiers := CuBit.Keys.No_Modifiers;
            Result.locks := CuBit.Keys.No_Locks;
            Result.repeat := (event.payload1 and KEY_REPEAT_FLAG) /= 0;
         when INPUT_POINTER_MOVE | INPUT_POINTER_DOWN | INPUT_POINTER_UP | INPUT_RESYNC =>
            Result.key := CuBit.Keys.Unknown;
            Result.modifiers := CuBit.Keys.Modifiers_Of (Pointer_Modifiers (event));
            Result.locks := CuBit.Keys.Locks_Of (Pointer_Modifiers (event));
            Result.repeat := False;
         when others =>
            Result.key := CuBit.Keys.Unknown;
            Result.modifiers := CuBit.Keys.No_Modifiers;
            Result.locks := CuBit.Keys.No_Locks;
            Result.repeat := False;
      end case;
      return Result;
   end Decode;

   function Key_Of (event : Input_Event) return CuBit.Keys.Key is
   begin
      if event.kind not in INPUT_KEY_DOWN | INPUT_KEY_UP then
         return CuBit.Keys.Unknown;
      elsif event.key /= CuBit.Keys.Unknown then
         return event.key;
      end if;
      return CuBit.Keys.Key_Of (event.payload0);
   end Key_Of;

   function Modifiers_Of (event : Input_Event) return CuBit.Keys.Modifier_Set is
   begin
      if event.modifiers /= CuBit.Keys.No_Modifiers then
         return event.modifiers;
      elsif event.kind in INPUT_KEY_DOWN | INPUT_KEY_UP then
         return CuBit.Keys.Modifiers_Of (Key_Modifiers (event));
      elsif event.kind in INPUT_POINTER_MOVE | INPUT_POINTER_DOWN | INPUT_POINTER_UP | INPUT_RESYNC then
         return CuBit.Keys.Modifiers_Of (Pointer_Modifiers (event));
      end if;
      return CuBit.Keys.No_Modifiers;
   end Modifiers_Of;

   function Locks_Of (event : Input_Event) return CuBit.Keys.Lock_Set is
   begin
      if event.locks /= CuBit.Keys.No_Locks then
         return event.locks;
      elsif event.kind in INPUT_KEY_DOWN | INPUT_KEY_UP then
         return CuBit.Keys.Locks_Of (Key_Modifiers (event));
      elsif event.kind in INPUT_POINTER_MOVE | INPUT_POINTER_DOWN | INPUT_POINTER_UP | INPUT_RESYNC then
         return CuBit.Keys.Locks_Of (Pointer_Modifiers (event));
      end if;
      return CuBit.Keys.No_Locks;
   end Locks_Of;

   function Key_Event
     (Kind      : Unsigned_64;
      Key       : CuBit.Keys.Key;
      Modifiers : CuBit.Keys.Modifier_Set := CuBit.Keys.No_Modifiers;
      Locks     : CuBit.Keys.Lock_Set := CuBit.Keys.No_Locks;
      Repeat    : Boolean := False;
      Seat      : Seat_ID := Human_Seat) return Input_Event
   is
      Wire_Mods : constant Unsigned_64 := Encode_Wire_Modifiers (Modifiers, Locks);
      Flags     : constant Unsigned_64 :=
        (if Kind = INPUT_KEY_DOWN and then Repeat then KEY_REPEAT_FLAG else 0);
   begin
      return
        (kind      => Kind,
         serial    => 0,
         payload0  => CuBit.Keys.Wire_Word_Of (Key),
         payload1  => Wire_Mods or Flags,
         seat      => Seat,
         key       => Key,
         modifiers => Modifiers,
         locks     => Locks,
         repeat    => Kind = INPUT_KEY_DOWN and then Repeat);
   end Key_Event;

   function Pointer_Wheel_Delta (event : Input_Event) return Integer is
      raw : constant Unsigned_32 :=
        Unsigned_32 (event.payload1 and 16#FFFF_FFFF#);
      negativeMagnitude : Unsigned_64;
   begin
      if raw <= Unsigned_32 (Integer'Last) then
         return Integer (raw);
      elsif raw = 16#8000_0000# then
         return Integer'First;
      end if;
      negativeMagnitude := 16#1_0000_0000# - Unsigned_64 (raw);
      return -Integer (negativeMagnitude);
   end Pointer_Wheel_Delta;
end CuBit.UI.Input;
