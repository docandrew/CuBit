pragma Ada_2022;
with System.Machine_Code;

package body USB_MIDI_Ring with
   SPARK_Mode => On
is
   function Load_Acquire_U32 (Target : Unsigned_32) return Unsigned_32 with
      Global => null;

   procedure Store_Release_U32 (Target : in out Unsigned_32; Value : Unsigned_32) with
      Global => null;

   function Load_Acquire_U32 (Target : Unsigned_32) return Unsigned_32 with
      SPARK_Mode => Off
   is
      V : Unsigned_32 with Atomic, Address => Target'Address, Import;
      R : constant Unsigned_32 := V;
   begin
      System.Machine_Code.Asm ("", Volatile => True, Clobber => "memory");
      return R;
   end Load_Acquire_U32;

   procedure Store_Release_U32 (Target : in out Unsigned_32; Value : Unsigned_32) with
      SPARK_Mode => Off
   is
      V : Unsigned_32 with Atomic, Address => Target'Address, Import;
   begin
      System.Machine_Code.Asm ("", Volatile => True, Clobber => "memory");
      V := Value;
   end Store_Release_U32;

   procedure Initialize (Ring : out Ring_Buffer) is
   begin
      Ring.Header :=
        (Produced  => 0,
         Consumed  => 0,
         Active    => 1,
         Dropped   => 0,
         Reserved1 => 0,
         Reserved2 => 0,
         Reserved3 => 0,
         Reserved4 => 0,
         Reserved5 => 0,
         Reserved6 => 0);
      for I in Slot_Index loop
         Ring.Slots (I) := (others => <>);
      end loop;
   end Initialize;

   procedure Mark_Inactive (Ring : in out Ring_Buffer) is
   begin
      Store_Release_U32 (Ring.Header.Active, 0);
   end Mark_Inactive;

   function Is_Active (Ring : Ring_Buffer) return Boolean is
     (Load_Acquire_U32 (Ring.Header.Active) /= 0);

   procedure Push
     (Ring   : in out Ring_Buffer;
      Item   : MIDI_Event;
      Pushed : out Boolean)
   is
      Prod : constant Unsigned_32 := Load_Acquire_U32 (Ring.Header.Produced);
      Cons : constant Unsigned_32 := Load_Acquire_U32 (Ring.Header.Consumed);
      Used : constant Unsigned_32 := Prod - Cons;
      Idx  : constant Slot_Index  := Slot_Index (Prod and Slot_Mask);
   begin
      if Used >= Unsigned_32 (Ring_Slots) then
         Ring.Header.Dropped := Ring.Header.Dropped + 1;
         Pushed := False;
         return;
      end if;
      Ring.Slots (Idx) := Item;
      Store_Release_U32 (Ring.Header.Produced, Prod + 1);
      Pushed := True;
   end Push;

   procedure Pop
     (Ring  : in out Ring_Buffer;
      Item  : out MIDI_Event;
      Taken : out Boolean)
   is
      Prod : constant Unsigned_32 := Load_Acquire_U32 (Ring.Header.Produced);
      Cons : constant Unsigned_32 := Load_Acquire_U32 (Ring.Header.Consumed);
      Idx  : constant Slot_Index  := Slot_Index (Cons and Slot_Mask);
   begin
      if Prod = Cons then
         Item := (others => <>);
         Taken := False;
         return;
      end if;
      Item := Ring.Slots (Idx);
      Store_Release_U32 (Ring.Header.Consumed, Cons + 1);
      Taken := True;
   end Pop;

   procedure Decode_USB_Packet
     (B0, B1, B2, B3 : Unsigned_8;
      TSC            : Unsigned_64;
      Item           : out MIDI_Event;
      Valid          : out Boolean)
   is
      CIN  : constant Unsigned_8 := B0 and 16#0F#;
      Stat : constant Unsigned_8 := B1 and 16#F0#;
      Chan : constant Unsigned_8 := B1 and 16#0F#;
      D1   : constant Unsigned_8 := B2 and 16#7F#;
      D2   : constant Unsigned_8 := B3 and 16#7F#;
   begin
      Item := (others => <>);
      Item.Channel := Chan;
      Item.Timestamp_TSC := TSC;
      Valid := False;

      if CIN = 16#09# and then Stat = 16#90# then
         if D2 = 0 then
            Item.Kind := Kind_Note_Off;
         else
            Item.Kind := Kind_Note_On;
         end if;
         Item.Data1 := D1;
         Item.Data2 := D2;
         Valid := True;
      elsif CIN = 16#08# and then Stat = 16#80# then
         Item.Kind := Kind_Note_Off;
         Item.Data1 := D1;
         Item.Data2 := D2;
         Valid := True;
      elsif CIN = 16#0B# and then Stat = 16#B0# then
         Item.Kind := Kind_CC;
         Item.Data1 := D1;
         Item.Data2 := D2;
         Valid := True;
      elsif CIN = 16#0E# and then Stat = 16#E0# then
         declare
            Raw14 : constant Integer := Integer (D1) + Integer (D2) * 128;
         begin
            Item.Kind := Kind_PitchBend;
            Item.Data1 := D1;
            Item.Data2 := D2;
            Item.Bend := Integer_16 (Raw14 - 8_192);
            Valid := True;
         end;
      end if;
   end Decode_USB_Packet;
end USB_MIDI_Ring;
