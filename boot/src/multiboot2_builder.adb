------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body Multiboot2_Builder with SPARK_Mode is

   procedure Write_32 (Data : in out Byte_Array; Pos : Natural; Value : Unsigned_32)
   with Pre => Data'First = 0 and then Data'Length <= Max_Output_Bytes
               and then Pos <= Data'Length and then Data'Length - Pos >= 4 is
   begin
      Data (Pos)     := Byte (Value and 16#FF#);
      Data (Pos + 1) := Byte (Shift_Right (Value, 8) and 16#FF#);
      Data (Pos + 2) := Byte (Shift_Right (Value, 16) and 16#FF#);
      Data (Pos + 3) := Byte (Shift_Right (Value, 24) and 16#FF#);
   end Write_32;

   procedure Write_64 (Data : in out Byte_Array; Pos : Natural; Value : Unsigned_64)
   with Pre => Data'First = 0 and then Data'Length <= Max_Output_Bytes
               and then Pos <= Data'Length and then Data'Length - Pos >= 8 is
   begin
      Write_32 (Data, Pos, Unsigned_32 (Value and 16#FFFF_FFFF#));
      Write_32 (Data, Pos + 4, Unsigned_32 (Shift_Right (Value, 32) and 16#FFFF_FFFF#));
   end Write_64;

   function Align_8 (V : Natural) return Natural
   with Pre  => V <= Max_Output_Bytes,
        Post => Align_8'Result >= V and then Align_8'Result mod 8 = 0
                and then Align_8'Result <= Max_Output_Bytes + 8
   is
      Rem_Val : constant Natural := V mod 8;
   begin
      if Rem_Val = 0 then
         return V;
      else
         return V + (8 - Rem_Val);
      end if;
   end Align_8;

   procedure Add_Region
     (Regions : in out Region_Array;
      Count   : in out Region_Count;
      Base    : Unsigned_64;
      Length  : Unsigned_64;
      Kind    : Unsigned_32;
      OK      : out Boolean)
   is
   begin
      if Length = 0 then
         OK := True;
         return;
      end if;

      --  Coalesce contiguous identical-kind regions so OVMF maps stay compact
      if Count > 0 then
         declare
            Last_Idx : constant Region_Index := Count;
         begin
            if Regions (Last_Idx).Kind = Kind
              and then Regions (Last_Idx).Length <= Unsigned_64'Last - Regions (Last_Idx).Base
              and then Regions (Last_Idx).Base + Regions (Last_Idx).Length = Base
              and then Length <= Unsigned_64'Last - Regions (Last_Idx).Length
            then
               Regions (Last_Idx).Length := Regions (Last_Idx).Length + Length;
               OK := True;
               return;
            end if;
         end;
      end if;

      if Count = Max_Map_Entries then
         OK := False;
         return;
      end if;

      Count := Count + 1;
      Regions (Count) := (Base => Base, Length => Length, Kind => Kind);
      OK := True;
   end Add_Region;

   procedure Build
     (Regions    : Region_Array;
      Count      : Region_Count;
      FB         : Framebuffer_Info;
      RSDP       : RSDP_Info;
      Module     : Module_Info;
      Output     : out Byte_Array;
      Out_Length : out Natural;
      OK         : out Boolean)
   is
      Pos : Natural := 8;
   begin
      Output := [others => 0];
      Out_Length := 0;
      OK := False;

      if Output'Length < 16 or else Count = 0 then
         return;
      end if;
      if FB.Kind /= 2 and then (FB.Base = 0 or else FB.Width = 0
                                or else FB.Height = 0 or else FB.Pitch = 0)
      then
         return;
      end if;

      --  Tag 3: Boot module (optional)
      if Module.Present then
         if Module.Name_Len = 0 or else Module.Limit <= Module.First then
            return;
         end if;
         declare
            Tag_Size : constant Natural := 16 + Module.Name_Len + 1;
            Step     : constant Natural := Align_8 (Tag_Size);
         begin
            if Step > Output'Length - Pos then
               return;
            end if;
            Write_32 (Output, Pos + 0, 3);
            Write_32 (Output, Pos + 4, Unsigned_32 (Tag_Size));
            Write_32 (Output, Pos + 8, Module.First);
            Write_32 (Output, Pos + 12, Module.Limit);
            for I in 0 .. Module.Name_Len - 1 loop
               Output (Pos + 16 + I) := Byte (Character'Pos (Module.Name (1 + I)));
            end loop;
            Output (Pos + 16 + Module.Name_Len) := 0;
            Pos := Pos + Step;
         end;
      end if;

      --  Tag 6: Memory map (entry_size = 24, entry_version = 0)
      declare
         Tag_Size : constant Natural := 16 + Count * 24;
      begin
         if Tag_Size > Output'Length - Pos then
            return;
         end if;
         Write_32 (Output, Pos + 0, 6);
         Write_32 (Output, Pos + 4, Unsigned_32 (Tag_Size));
         Write_32 (Output, Pos + 8, 24);
         Write_32 (Output, Pos + 12, 0);
         for I in 1 .. Count loop
            pragma Loop_Invariant (Pos + 16 + (I - 1) * 24 <= Output'Length - 24);
            declare
               E_Pos : constant Natural := Pos + 16 + (I - 1) * 24;
            begin
               Write_64 (Output, E_Pos + 0, Regions (I).Base);
               Write_64 (Output, E_Pos + 8, Regions (I).Length);
               Write_32 (Output, E_Pos + 16, Regions (I).Kind);
               Write_32 (Output, E_Pos + 20, 0);
            end;
         end loop;
         Pos := Pos + Tag_Size;
      end;

      --  Tag 8: Framebuffer (direct RGB 38->40 bytes, or EGA text_mode 32 bytes for headless)
      if FB.Kind = 2 or else FB.Base = 0 or else FB.Width = 0 or else FB.Height = 0 then
         declare
            Tag_Size : constant Natural := 32;
            Step     : constant Natural := 32;
         begin
            if Step > Output'Length - Pos then
               return;
            end if;
            Write_32 (Output, Pos + 0, 8);
            Write_32 (Output, Pos + 4, Unsigned_32 (Tag_Size));
            Write_64 (Output, Pos + 8, 16#000B_8000#);
            Write_32 (Output, Pos + 16, 160);
            Write_32 (Output, Pos + 20, 80);
            Write_32 (Output, Pos + 24, 25);
            Output (Pos + 28) := 16;
            Output (Pos + 29) := 2;  --  EGA text_mode (accepted by Boot_Framebuffer.Decode)
            Output (Pos + 30) := 0;
            Output (Pos + 31) := 0;
            Pos := Pos + Step;
         end;
      else
         declare
            Tag_Size : constant Natural := 38;
            Step     : constant Natural := 40;
         begin
            if Step > Output'Length - Pos then
               return;
            end if;
            Write_32 (Output, Pos + 0, 8);
            Write_32 (Output, Pos + 4, Unsigned_32 (Tag_Size));
            Write_64 (Output, Pos + 8, FB.Base);
            Write_32 (Output, Pos + 16, FB.Pitch);
            Write_32 (Output, Pos + 20, FB.Width);
            Write_32 (Output, Pos + 24, FB.Height);
            Output (Pos + 28) := FB.Depth;
            Output (Pos + 29) := 1;  --  direct RGB
            Output (Pos + 30) := 0;
            Output (Pos + 31) := 0;
            Output (Pos + 32) := FB.Red_Position;
            Output (Pos + 33) := FB.Red_Size;
            Output (Pos + 34) := FB.Green_Position;
            Output (Pos + 35) := FB.Green_Size;
            Output (Pos + 36) := FB.Blue_Position;
            Output (Pos + 37) := FB.Blue_Size;
            Pos := Pos + Step;
         end;
      end if;

      --  Tag 14 (ACPI v1) or Tag 15 (ACPI v2)
      if RSDP.Present then
         if (not RSDP.Is_V2 and then RSDP.Length /= 20)
           or else (RSDP.Is_V2 and then RSDP.Length < 36)
         then
            return;
         end if;
         declare
            Tag_Kind : constant Unsigned_32 := (if RSDP.Is_V2 then 15 else 14);
            Tag_Size : constant Natural := 8 + RSDP.Length;
            Step     : constant Natural := Align_8 (Tag_Size);
         begin
            if Step > Output'Length - Pos then
               return;
            end if;
            Write_32 (Output, Pos + 0, Tag_Kind);
            Write_32 (Output, Pos + 4, Unsigned_32 (Tag_Size));
            for I in 0 .. RSDP.Length - 1 loop
               Output (Pos + 8 + I) := RSDP.Data (I);
            end loop;
            Pos := Pos + Step;
         end;
      end if;

      --  Tag 0: End tag (8 bytes)
      if 8 > Output'Length - Pos then
         return;
      end if;
      Write_32 (Output, Pos + 0, 0);
      Write_32 (Output, Pos + 4, 8);
      Pos := Pos + 8;

      --  Fill total_size in Multiboot2 header
      Write_32 (Output, 0, Unsigned_32 (Pos));
      Write_32 (Output, 4, 0);

      Out_Length := Pos;
      OK := True;
   end Build;

end Multiboot2_Builder;
