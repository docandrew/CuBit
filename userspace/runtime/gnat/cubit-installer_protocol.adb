------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Installer_Protocol with SPARK_Mode is

   Byte_Bits : constant := 8;

   --  Disk_Record.
   Blocks_At     : constant := 0;
   Block_Size_At : constant := 8;
   Identity_At   : constant := 16;
   --  Install_Request.
   Disk_At          : constant := 0;
   Ratio_At         : constant := 4;
   ESP_At           : constant := 8;
   Source_Length_At : constant := 12;
   Next_Boot_At     : constant := 14;
   Mode_At          : constant := 15;
   Confirm_Blocks_At : constant := 16;
   Confirm_Size_At  : constant := 24;
   Profile_At       : constant := 28;
   Confirmation_At  : constant := 32;
   Source_At        : constant := Confirmation_At + DId.Record_Bytes;
   Region_Lengths_At : constant := Source_At + Maximum_Source;
   Locale_At         : constant := Region_Lengths_At + 3;
   Keyboard_At       : constant := Locale_At + Maximum_Region_Text;
   Timezone_At       : constant := Keyboard_At + Maximum_Region_Text;

   pragma Compile_Time_Error (Timezone_At + Maximum_Region_Text > Page_Bytes, "install request too big");

   procedure Put (Data : in out Page; At_Byte : Natural; Value : Unsigned_64; Width : Positive)
     with Pre => Width <= 8 and then At_Byte <= Page_Bytes - Width;
   procedure Put (Data : in out Page; At_Byte : Natural; Value : Unsigned_64; Width : Positive)
   is
   begin
      for I in 0 .. Width - 1 loop
         Data (At_Byte + 1 + I) := Unsigned_8 (Shift_Right (Value, Byte_Bits * I) and 16#FF#);
      end loop;
   end Put;

   function Get (Data : Page; At_Byte : Natural; Width : Positive) return Unsigned_64
     with Pre => Width <= 8 and then At_Byte <= Page_Bytes - Width;
   function Get (Data : Page; At_Byte : Natural; Width : Positive) return Unsigned_64
   is
      Value : Unsigned_64 := 0;
   begin
      for I in reverse 0 .. Width - 1 loop
         Value := Shift_Left (Value, Byte_Bits) or Unsigned_64 (Data (At_Byte + 1 + I));
      end loop;
      return Value;
   end Get;

   function Encode_Disk (Item : Disk_Record) return Page is
      Result : Page := [others => 0];
   begin
      Put (Result, Blocks_At, Item.Blocks, 8);
      Put (Result, Block_Size_At, Unsigned_64 (Item.Block_Size), 4);
      Result (Identity_At + 1 .. Identity_At + DId.Record_Bytes) := Byte_Array (DId.Encode (Item.Identity));
      return Result;
   end Encode_Disk;

   procedure Decode_Disk (Data : Page; Item : out Disk_Record; Valid : out Boolean) is
   begin
      Item.Blocks := Get (Data, Blocks_At, 8);
      Item.Block_Size := Unsigned_32 (Get (Data, Block_Size_At, 4) mod 2 ** 32);
      DId.Decode (DId.Byte_Array (Data (Identity_At + 1 .. Identity_At + DId.Record_Bytes)),
                  Item.Identity, Valid);
   end Decode_Disk;

   function Encode_Install (Item : Install_Request) return Page is
      Result : Page := [others => 0];
   begin
      Put (Result, Disk_At, Unsigned_64 (Item.Disk), 4);
      Put (Result, Ratio_At, Unsigned_64 (Item.Ratio), 4);
      Put (Result, ESP_At, Unsigned_64 (Item.ESP_Size), 4);
      Put (Result, Source_Length_At, Unsigned_64 (Item.Length), 2);
      Put (Result, Next_Boot_At, Unsigned_64 (Next_Boot_Target'Enum_Rep (Item.Next_Boot)), 1);
      Put (Result, Mode_At, Unsigned_64 (Install_Mode'Enum_Rep (Item.Mode)), 1);
      Put (Result, Profile_At, Unsigned_64 (Machine_Profile'Enum_Rep (Item.Profile)), 1);
      Put (Result, Confirm_Blocks_At, Item.Confirm_Blocks, 8);
      Put (Result, Confirm_Size_At, Unsigned_64 (Item.Confirm_Block_Size), 4);
      Result (Confirmation_At + 1 .. Confirmation_At + DId.Record_Bytes) :=
        Byte_Array (DId.Encode (Item.Confirmation));
      for I in 1 .. Item.Length loop
         Result (Source_At + I) := Character'Pos (Item.Source (I));
      end loop;
      Result (Region_Lengths_At + 1) := Unsigned_8 (Item.Locale_Length);
      Result (Region_Lengths_At + 2) := Unsigned_8 (Item.Keyboard_Length);
      Result (Region_Lengths_At + 3) := Unsigned_8 (Item.Timezone_Length);
      for I in 1 .. Item.Locale_Length loop
         Result (Locale_At + I) := Character'Pos (Item.Locale (I));
      end loop;
      for I in 1 .. Item.Keyboard_Length loop
         Result (Keyboard_At + I) := Character'Pos (Item.Keyboard (I));
      end loop;
      for I in 1 .. Item.Timezone_Length loop
         Result (Timezone_At + I) := Character'Pos (Item.Timezone (I));
      end loop;
      return Result;
   end Encode_Install;

   procedure Decode_Install (Data : Page; Item : out Install_Request; Valid : out Boolean) is
      Disk : constant Unsigned_64 := Get (Data, Disk_At, 4);
      Ratio : constant Unsigned_64 := Get (Data, Ratio_At, 4);
      ESP : constant Unsigned_64 := Get (Data, ESP_At, 4);
      Length : constant Unsigned_64 := Get (Data, Source_Length_At, 2);
      Next_Boot_Raw : constant Unsigned_64 := Get (Data, Next_Boot_At, 1);
      Mode_Raw      : constant Unsigned_64 := Get (Data, Mode_At, 1);
      Profile_Raw   : constant Unsigned_64 := Get (Data, Profile_At, 1);
      Loc_Len : constant Unsigned_8 := Data (Region_Lengths_At + 1);
      KB_Len  : constant Unsigned_8 := Data (Region_Lengths_At + 2);
      TZ_Len  : constant Unsigned_8 := Data (Region_Lengths_At + 3);
      function Valid_Region_Byte (B : Unsigned_8) return Boolean is
        (B in Character'Pos ('a') .. Character'Pos ('z')
         or else B in Character'Pos ('A') .. Character'Pos ('Z')
         or else B in Character'Pos ('0') .. Character'Pos ('9')
         or else B in Character'Pos ('-') | Character'Pos ('_') | Character'Pos ('/') | Character'Pos ('+'));
   begin
      Item := (others => <>);
      Valid := Disk <= Unsigned_64 (Disk_Ordinal'Last)
        and then Ratio in Unsigned_64 (Inode_Ratio'First) .. Unsigned_64 (Inode_Ratio'Last)
        and then ESP in Unsigned_64 (ESP_MiB'First) .. Unsigned_64 (ESP_MiB'Last)
        and then Length in 1 .. Maximum_Source
        and then Next_Boot_Raw <= Next_Boot_Target'Enum_Rep (Next_Boot_Target'Last)
        and then Mode_Raw <= Install_Mode'Enum_Rep (Install_Mode'Last)
        and then Profile_Raw <= Machine_Profile'Enum_Rep (Machine_Profile'Last)
        and then Natural (Loc_Len) <= Maximum_Region_Text
        and then Natural (KB_Len) <= Maximum_Region_Text
        and then Natural (TZ_Len) <= Maximum_Region_Text;
      if not Valid then
         return;
      end if;
      Item.Disk := Disk_Ordinal (Disk);
      Item.Ratio := Inode_Ratio (Ratio);
      Item.ESP_Size := ESP_MiB (ESP);
      Item.Next_Boot := Next_Boot_Target'Enum_Val (Next_Boot_Raw);
      Item.Mode := Install_Mode'Enum_Val (Mode_Raw);
      Item.Profile := Machine_Profile'Enum_Val (Profile_Raw);
      Item.Length := Source_Length (Length);
      Item.Locale_Length := Region_Length (Loc_Len);
      Item.Keyboard_Length := Region_Length (KB_Len);
      Item.Timezone_Length := Region_Length (TZ_Len);
      Item.Confirm_Blocks := Get (Data, Confirm_Blocks_At, 8);
      Item.Confirm_Block_Size := Unsigned_32 (Get (Data, Confirm_Size_At, 4) mod 2 ** 32);
      for I in 1 .. Item.Length loop
         if Data (Source_At + I) not in Character'Pos (' ') .. Character'Pos ('~') then
            Valid := False;
            return;
         end if;
         Item.Source (I) := Character'Val (Data (Source_At + I));
      end loop;
      for I in 1 .. Item.Locale_Length loop
         if not Valid_Region_Byte (Data (Locale_At + I)) then
            Valid := False;
            return;
         end if;
         Item.Locale (I) := Character'Val (Data (Locale_At + I));
      end loop;
      for I in 1 .. Item.Keyboard_Length loop
         if not Valid_Region_Byte (Data (Keyboard_At + I)) then
            Valid := False;
            return;
         end if;
         Item.Keyboard (I) := Character'Val (Data (Keyboard_At + I));
      end loop;
      for I in 1 .. Item.Timezone_Length loop
         if not Valid_Region_Byte (Data (Timezone_At + I)) then
            Valid := False;
            return;
         end if;
         Item.Timezone (I) := Character'Val (Data (Timezone_At + I));
      end loop;
      DId.Decode (DId.Byte_Array (Data (Confirmation_At + 1 .. Confirmation_At + DId.Record_Bytes)),
                  Item.Confirmation, Valid);
   end Decode_Install;

   --  Install_Status's words: [state | outcome | proof | step (a byte each),
   --  files done | files (32 bits each), bytes done, bytes].
   State_Shift   : constant := 0;
   Outcome_Shift : constant := 8;
   Proof_Shift   : constant := 16;
   Step_Shift    : constant := 24;
   Field_Bits    : constant := 8;
   Field_Mask    : constant := 2 ** Field_Bits - 1;
   Files_Shift   : constant := 32;
   Files_Mask    : constant := 16#FFFF_FFFF#;

   function Encode_Status (Item : Install_Progress) return Status_Words is
     [0 => Shift_Left (Unsigned_64 (Install_State'Enum_Rep (Item.State)), State_Shift)
           or Shift_Left (Unsigned_64 (Install_Outcome'Enum_Rep (Item.Outcome)), Outcome_Shift)
           or Shift_Left (Unsigned_64 (Identity_Proof'Enum_Rep (Item.Proof)), Proof_Shift)
           or Shift_Left (Unsigned_64 (Install_Step'Enum_Rep (Item.Step)), Step_Shift),
      1 => Item.Files_Done or Shift_Left (Item.Files, Files_Shift),
      2 => Item.Bytes_Done,
      3 => Item.Bytes];

   procedure Decode_Status (Words : Status_Words; Item : out Install_Progress; Valid : out Boolean) is
      State : constant Unsigned_64 := Shift_Right (Words (0), State_Shift) and Field_Mask;
      Outcome : constant Unsigned_64 := Shift_Right (Words (0), Outcome_Shift) and Field_Mask;
      Proof : constant Unsigned_64 := Shift_Right (Words (0), Proof_Shift) and Field_Mask;
      Step : constant Unsigned_64 := Shift_Right (Words (0), Step_Shift) and Field_Mask;
      Files_Done : constant Unsigned_64 := Words (1) and Files_Mask;
      Files : constant Unsigned_64 := Shift_Right (Words (1), Files_Shift);
   begin
      Item := (others => <>);
      Valid := State <= Install_State'Enum_Rep (Install_State'Last)
        and then Outcome <= Install_Outcome'Enum_Rep (Install_Outcome'Last)
        and then Proof <= Identity_Proof'Enum_Rep (Identity_Proof'Last)
        and then Step <= Install_Step'Enum_Rep (Install_Step'Last)
        and then Shift_Right (Words (0), Step_Shift + Field_Bits) = 0
        and then Files_Done <= Files and then Words (2) <= Words (3);
      if Valid then
         Item := (State => Install_State'Enum_Val (State),
                  Step => Install_Step'Enum_Val (Step),
                  Outcome => Install_Outcome'Enum_Val (Outcome),
                  Proof => Identity_Proof'Enum_Val (Proof),
                  Files_Done => Files_Done, Files => Files,
                  Bytes_Done => Words (2), Bytes => Words (3));
      end if;
   end Decode_Status;

end CuBit.Installer_Protocol;
