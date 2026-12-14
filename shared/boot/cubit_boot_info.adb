------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit_Boot_Info with SPARK_Mode is

   function Read_32 (Data : Bytes; Offset : Natural) return Unsigned_32 is
      V : Unsigned_32 := 0;
   begin
      for I in 0 .. 3 loop
         V := V or Shift_Left (Unsigned_32 (Data (Data'First + Offset + I)), 8 * I);
      end loop;
      return V;
   end Read_32;

   procedure Initialize (Block : out Raw_Block) is
   begin
      Block.Head := (others => <>);
      Block.Framebuffer := (others => <>);
      for I in RSDP_Index loop
         Block.RSDP (I) := 0;
      end loop;
      Block.Trust_Anchor := (others => <>);
      Block.Next_Trust_Anchor := (others => <>);
      for I in Region_Index loop
         Block.Regions (I) := (others => <>);
      end loop;
      for I in Module_Index loop
         Block.Modules (I) := (others => <>);
      end loop;
   end Initialize;

   procedure Add_Region
     (Block  : in out Raw_Block;
      Base   : Unsigned_64;
      Length : Unsigned_64;
      Kind   : Unsigned_32;
      OK     : out Boolean)
   is
      Count : constant Region_Count_Range := Natural (Block.Head.Region_Count);
   begin
      if Length = 0 then
         OK := True;
         return;
      end if;

      --  Coalesce contiguous identical-kind regions so UEFI maps stay compact
      if Count > 0 then
         declare
            Last_Idx : constant Region_Index := Count;
            Last_Reg : Region_Record := Block.Regions (Last_Idx);
         begin
            if Last_Reg.Kind = Kind
              and then Last_Reg.Length <= Unsigned_64'Last - Last_Reg.Base
              and then Last_Reg.Base + Last_Reg.Length = Base
              and then Length <= Unsigned_64'Last - Last_Reg.Length
            then
               Last_Reg.Length := Last_Reg.Length + Length;
               Block.Regions (Last_Idx) := Last_Reg;
               OK := True;
               return;
            end if;
         end;
      end if;

      if Count = Max_Regions then
         OK := False;
         return;
      end if;

      declare
         Slot : constant Region_Index := Count + 1;
      begin
         Block.Regions (Slot) :=
           (Base => Base, Length => Length, Kind => Kind, Reserved => 0);
         Block.Head.Region_Count := Unsigned_32 (Slot);
      end;
      pragma Assert (Block.Head.Region_Count <= Unsigned_32 (Max_Regions));
      OK := True;
   end Add_Region;

   procedure Add_Module
     (Block : in out Raw_Block;
      First : Unsigned_64;
      Limit : Unsigned_64;
      Name  : String;
      OK    : out Boolean)
   is
      Count : constant Module_Count_Range := Natural (Block.Head.Module_Count);
   begin
      if Name'Length = 0 or else Name'Length > Max_Module_Name
        or else Limit <= First or else Count = Max_Modules
      then
         OK := False;
         return;
      end if;

      declare
         Slot : constant Module_Index := Count + 1;
      begin
         Block.Modules (Slot) :=
           (First       => First,
            Limit       => Limit,
            Name_Length => Unsigned_32 (Name'Length),
            Reserved    => 0,
            Name        => [others => ' ']);
         for I in 0 .. Name'Length - 1 loop
            Block.Modules (Slot).Name (1 + I) := Name (Name'First + I);
         end loop;
         Block.Head.Module_Count := Unsigned_32 (Slot);
      end;
      OK := True;
   end Add_Module;

   procedure Set_Framebuffer
     (Block          : in out Raw_Block;
      Base           : Unsigned_64;
      Pitch          : Unsigned_32;
      Width          : Unsigned_32;
      Height         : Unsigned_32;
      Depth          : Unsigned_8 := 32;
      Red_Position   : Unsigned_8 := 16;
      Red_Size       : Unsigned_8 := 8;
      Green_Position : Unsigned_8 := 8;
      Green_Size     : Unsigned_8 := 8;
      Blue_Position  : Unsigned_8 := 0;
      Blue_Size      : Unsigned_8 := 8)
   is
   begin
      if Base /= 0 and then Width > 0 and then Height > 0 and then Pitch > 0 then
         Block.Framebuffer :=
           (Base           => Base,
            Pitch          => Pitch,
            Width          => Width,
            Height         => Height,
            Depth          => Depth,
            Red_Position   => Red_Position,
            Red_Size       => Red_Size,
            Green_Position => Green_Position,
            Green_Size     => Green_Size,
            Blue_Position  => Blue_Position,
            Blue_Size      => Blue_Size,
            Pad            => 0,
            Reserved       => 0);
         Block.Head.Flags := Block.Head.Flags or Flag_Has_Framebuffer;
      else
         Block.Framebuffer := (others => <>);
         Block.Head.Flags := Block.Head.Flags and (not Flag_Has_Framebuffer);
      end if;
   end Set_Framebuffer;

   procedure Set_ACPI_RSDP
     (Block : in out Raw_Block;
      RSDP  : RSDP_Info;
      OK    : out Boolean)
   is
   begin
      Block.Head.Flags :=
        Block.Head.Flags and (not (Flag_Has_ACPI_RSDP or Flag_ACPI_RSDP_V2));
      Block.Head.RSDP_Length := 0;
      for I in RSDP_Index loop
         Block.RSDP (I) := 0;
      end loop;

      if not RSDP.Present then
         OK := True;
         return;
      end if;

      if (not RSDP.Is_V2 and then RSDP.Length /= 20)
        or else (RSDP.Is_V2 and then RSDP.Length < 36)
      then
         OK := False;
         return;
      end if;

      for I in 0 .. RSDP.Length - 1 loop
         Block.RSDP (I) := RSDP.Data (I);
      end loop;
      Block.Head.RSDP_Length := Unsigned_32 (RSDP.Length);
      Block.Head.Flags := Block.Head.Flags or Flag_Has_ACPI_RSDP;
      if RSDP.Is_V2 then
         Block.Head.Flags := Block.Head.Flags or Flag_ACPI_RSDP_V2;
      end if;
      OK := True;
   end Set_ACPI_RSDP;

   function Valid_Trust_Anchor (Anchor : Trust_Anchor_Record) return Boolean is
     (Anchor.Reserved = 0
      and then Anchor.Key_ID /= 0
      and then Anchor.Key_Bytes >= 1
      and then Anchor.Key_Bytes <= Unsigned_16 (Max_Trust_Key_Bytes)
      and then ((Anchor.Algorithm = Trust_Alg_Ed25519 and then Anchor.Key_Bytes = 32)
                or else (Anchor.Algorithm = Trust_Alg_ECDSA_P384 and then Anchor.Key_Bytes = 48)
                or else (Anchor.Algorithm in Trust_Alg_ML_DSA_65 | Trust_Alg_ML_DSA_87
                         and then Anchor.Key_Bytes = 48)));

   procedure Set_Trust_Anchor
     (Block           : in out Raw_Block;
      Anchor          : Trust_Anchor_Record;
      Embedded        : Boolean;
      Manifest_Signed : Boolean;
      OK              : out Boolean)
   is
      Clear_Mask : constant Unsigned_32 :=
        Flag_Has_Trust_Anchor or Flag_Trust_Anchor_Embedded or Flag_Boot_Manifest_Signed;
   begin
      Block.Head.Flags := Block.Head.Flags and (not Clear_Mask);
      Block.Trust_Anchor := (others => <>);
      Block.Next_Trust_Anchor := (others => <>);

      if not Valid_Trust_Anchor (Anchor)
        or else (Embedded and then not Manifest_Signed)
      then
         OK := False;
         return;
      end if;

      Block.Trust_Anchor := Anchor;
      Block.Head.Flags := Block.Head.Flags or Flag_Has_Trust_Anchor;
      if Embedded then
         Block.Head.Flags := Block.Head.Flags or Flag_Trust_Anchor_Embedded;
      end if;
      if Manifest_Signed then
         Block.Head.Flags := Block.Head.Flags or Flag_Boot_Manifest_Signed;
      end if;
      OK := True;
   end Set_Trust_Anchor;

   procedure Set_Next_Trust_Anchor
     (Block  : in out Raw_Block;
      Anchor : Trust_Anchor_Record;
      OK     : out Boolean)
   is
   begin
      Block.Head.Flags := Block.Head.Flags and (not Flag_Has_Next_Anchor);
      Block.Next_Trust_Anchor := (others => <>);

      if not Valid_Trust_Anchor (Anchor) then
         OK := False;
         return;
      end if;

      Block.Next_Trust_Anchor := Anchor;
      Block.Head.Flags := Block.Head.Flags or Flag_Has_Next_Anchor;
      OK := True;
   end Set_Next_Trust_Anchor;

   procedure Finalize
     (Block                 : in out Raw_Block;
      Boot_Generation       : Unsigned_32 := 0;
      Secure_Boot_On        : Boolean := False;
      Min_Security_Version  : Unsigned_32 := 0;
      PreBoot_DMA_Protected : Boolean := False;
      OK                    : out Boolean)
   is
   begin
      if Block.Head.Region_Count = 0
        or else Block.Head.Region_Count > Unsigned_32 (Max_Regions)
        or else Block.Head.Module_Count > Unsigned_32 (Max_Modules)
      then
         OK := False;
         return;
      end if;

      Block.Head.Magic := Boot_Magic;
      Block.Head.Version := ABI_Version;
      Block.Head.Total_Size := Unsigned_32 (Raw_Block_Bytes);
      Block.Head.Boot_Generation := Boot_Generation;
      Block.Head.Min_Security_Version := Min_Security_Version;
      if Secure_Boot_On then
         Block.Head.Flags := Block.Head.Flags or Flag_Secure_Boot_On;
      else
         Block.Head.Flags := Block.Head.Flags and (not Flag_Secure_Boot_On);
      end if;
      if PreBoot_DMA_Protected then
         Block.Head.Flags := Block.Head.Flags or Flag_PreBoot_DMA_Protected;
      else
         Block.Head.Flags := Block.Head.Flags and (not Flag_PreBoot_DMA_Protected);
      end if;
      OK := True;
   end Finalize;

   procedure Admit_Address
     (Magic  : Unsigned_64;
      Base   : Unsigned_64;
      Limit  : Unsigned_64;
      Result : out Admission_Status)
   is
   begin
      if Magic /= Boot_Magic then
         Result := Wrong_Magic;
      elsif Base = 0 or else Base mod 8 /= 0 or else Base >= Limit
        or else Unsigned_64 (Raw_Block_Bytes) > Limit - Base
      then
         Result := Invalid_Address;
      else
         Result := Success;
      end if;
   end Admit_Address;

   procedure Validate
     (Raw             : Raw_Block;
      Maximum_Address : Unsigned_64;
      Map             : out Entries;
      Count           : out Natural;
      Result          : out Admission_Status)
   is
      Reg_Count : Natural;
      Mod_Count : Natural;
      Has_RSDP  : Boolean;
      RSDP_V2   : Boolean;
   begin
      for I in Map'Range loop
         Map (I) := (others => <>);
      end loop;
      Count := 0;

      if Raw.Head.Magic /= Boot_Magic then
         Result := Wrong_Magic;
         return;
      end if;
      if Raw.Head.Version /= ABI_Version then
         Result := Unsupported_Version;
         return;
      end if;
      if Raw.Head.Total_Size /= Unsigned_32 (Raw_Block_Bytes) then
         Result := Bad_Size;
         return;
      end if;
      if (Raw.Head.Flags and (not Valid_Flags_Mask)) /= 0 then
         Result := Bad_Flags;
         return;
      end if;
      if Raw.Head.Region_Count = 0 then
         Result := Empty_Map;
         return;
      end if;
      if Raw.Head.Region_Count > Unsigned_32 (Max_Regions) then
         Result := Too_Many_Regions;
         return;
      end if;
      if Raw.Head.Module_Count > Unsigned_32 (Max_Modules) then
         Result := Too_Many_Modules;
         return;
      end if;

      Reg_Count := Natural (Raw.Head.Region_Count);
      Mod_Count := Natural (Raw.Head.Module_Count);

      if Reg_Count > Map'Length then
         Result := Capacity_Exceeded;
         return;
      end if;

      --  Validate ACPI RSDP header flags and length bounds
      Has_RSDP := (Raw.Head.Flags and Flag_Has_ACPI_RSDP) /= 0;
      RSDP_V2  := (Raw.Head.Flags and Flag_ACPI_RSDP_V2) /= 0;
      if not Has_RSDP then
         if RSDP_V2 or else Raw.Head.RSDP_Length /= 0 then
            Result := Invalid_RSDP;
            return;
         end if;
      else
         if Raw.Head.RSDP_Length > Unsigned_32 (Max_RSDP_Bytes)
           or else (not RSDP_V2 and then Raw.Head.RSDP_Length /= 20)
           or else (RSDP_V2 and then Raw.Head.RSDP_Length < 36)
         then
            Result := Invalid_RSDP;
            return;
         end if;
      end if;

      --  Validate Trust Anchor consistency with header flags
      declare
         Has_Anchor      : constant Boolean := (Raw.Head.Flags and Flag_Has_Trust_Anchor) /= 0;
         Anchor_Embedded : constant Boolean := (Raw.Head.Flags and Flag_Trust_Anchor_Embedded) /= 0;
         Manifest_Signed : constant Boolean := (Raw.Head.Flags and Flag_Boot_Manifest_Signed) /= 0;
         Has_Next_Anchor : constant Boolean := (Raw.Head.Flags and Flag_Has_Next_Anchor) /= 0;
      begin
         if not Has_Anchor then
            if Anchor_Embedded or else Manifest_Signed or else Has_Next_Anchor
              or else Raw.Trust_Anchor.Algorithm /= Trust_Alg_None
              or else Raw.Trust_Anchor.Key_Bytes /= 0
              or else Raw.Trust_Anchor.Reserved /= 0
              or else Raw.Trust_Anchor.Key_ID /= 0
            then
               Result := Invalid_Trust_Anchor;
               return;
            end if;
         else
            if not Valid_Trust_Anchor (Raw.Trust_Anchor)
              or else (Anchor_Embedded and then not Manifest_Signed)
            then
               Result := Invalid_Trust_Anchor;
               return;
            end if;
         end if;

         if not Has_Next_Anchor then
            if Raw.Next_Trust_Anchor.Algorithm /= Trust_Alg_None
              or else Raw.Next_Trust_Anchor.Key_Bytes /= 0
              or else Raw.Next_Trust_Anchor.Reserved /= 0
              or else Raw.Next_Trust_Anchor.Key_ID /= 0
            then
               Result := Invalid_Trust_Anchor;
               return;
            end if;
         elsif not Valid_Trust_Anchor (Raw.Next_Trust_Anchor) then
            Result := Invalid_Trust_Anchor;
            return;
         end if;
      end;

      --  Validate module descriptor basic bounds (ownership/RAM checked by Boot_Modules)
      for I in 1 .. Mod_Count loop
         declare
            M : Module_Record renames Raw.Modules (I);
         begin
            if M.Name_Length = 0 or else M.Name_Length > Unsigned_32 (Max_Module_Name)
              or else M.Limit <= M.First
            then
               Result := Invalid_Module;
               return;
            end if;
         end;
      end loop;

      --  Decode and validate every memory map region
      for I in 1 .. Reg_Count loop
         if Raw.Regions (I).Length = 0 then
            Map (Map'First + (I - 1)) := (others => <>);
         else
            if Raw.Regions (I).Base > Maximum_Address
              or else Raw.Regions (I).Length - 1 > Maximum_Address - Raw.Regions (I).Base
            then
               for K in Map'Range loop
                  Map (K) := (others => <>);
               end loop;
               Count := 0;
               Result := Invalid_Region;
               return;
            end if;
            Map (Map'First + (I - 1)) :=
              (First => Raw.Regions (I).Base,
               Last  => Raw.Regions (I).Base + (Raw.Regions (I).Length - 1),
               Empty => False,
               Kind  =>
                 (case Raw.Regions (I).Kind is
                    when Wire_Kind_Usable       => Usable,
                    when Wire_Kind_ACPI_Reclaim => ACPI_Reclaim,
                    when Wire_Kind_ACPI_NVS     => ACPI_NVS,
                    when Wire_Kind_Defective    => Defective,
                    when others                 => Reserved));
         end if;
         pragma Loop_Invariant (I <= Map'Length);
         pragma Loop_Invariant
           (for all J in 0 .. I - 1 => Valid (Map (Map'First + J), Maximum_Address));
      end loop;

      Count := Reg_Count;
      Result := Success;
   end Validate;

end CuBit_Boot_Info;
