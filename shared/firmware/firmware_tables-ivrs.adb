------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK ACPI IVRS parser and bounded facts extractor.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Firmware_Tables.IVRS with SPARK_Mode is
   function LE (Data : Bytes; Offset : Natural; Width : Positive) return Unsigned_64
     with Pre => Width <= 8 and then Data'Length >= Width
                 and then Offset <= Data'Length - Width
   is
      V : Unsigned_64 := 0;
   begin
      for I in 0 .. Width - 1 loop
         V := V or Shift_Left (Unsigned_64 (Data (Data'First + Offset + I)), 8 * I);
      end loop;
      return V;
   end LE;

   function Is_IVHD (T : Byte) return Boolean is
     (T = Block_IVHD_Legacy or else T = Block_IVHD_Ext11 or else T = Block_IVHD_Ext40);

   function Is_IVMD (T : Byte) return Boolean is
     (T = Block_IVMD_All or else T = Block_IVMD_Single or else T = Block_IVMD_Range);

   function Parse (Data : Bytes) return IVRS_Facts is
      Table  : constant Table_Result := Read_Table (Data, "IVRS");
      Result : IVRS_Facts;
      Extent : Natural;
      Pos    : Natural;
   begin
      if Table.Status /= Accepted or else Table.Extent < Fixed_Header_Size then
         Result.Status := Invalid_Header;
         return Result;
      end if;

      Extent := Table.Extent;
      Result.IVinfo  := Unsigned_32 (LE (Data, Table_Header_Size, 4) and 16#FFFF_FFFF#);
      Result.VA_Bits := Natural'Min (64, Natural (Shift_Right (Result.IVinfo, 15) and 16#7F#));
      Result.PA_Bits := Natural'Min (64, Natural (Shift_Right (Result.IVinfo, 8) and 16#7F#));
      Result.EFR_Sup := (Result.IVinfo and 1) /= 0;

      Pos := Fixed_Header_Size;
      while Pos < Extent loop
         pragma Loop_Variant (Increases => Pos);
         pragma Loop_Invariant
           (Pos >= Fixed_Header_Size and then Pos < Extent and then Extent <= Data'Length
            and then (for all I in 1 .. Result.Unit_Total =>
                        Result.Units (I).MMIO_Base /= 0
                        and then Result.Units (I).MMIO_Base mod 16#4000# = 0));

         if Extent - Pos < Block_Header_Size then
            Result.Status := Truncated_Block;
            return Result;
         end if;

         declare
            B_Type : constant Byte    := Data (Data'First + Pos);
            B_Flag : constant Byte    := Data (Data'First + Pos + 1);
            B_Len  : constant Natural := Natural (LE (Data, Pos + 2, 2) and 16#FFFF#);
         begin
            if B_Len < Block_Header_Size or else B_Len > Extent - Pos then
               Result.Status := Truncated_Block;
               return Result;
            end if;

            if Is_IVHD (B_Type) then
               declare
                  Min_Sz : constant Natural :=
                    (if B_Type = Block_IVHD_Legacy then IVHD_Legacy_Min else IVHD_Ext_Min);
                  Dev_ID : Unsigned_16;
                  Cap    : Unsigned_16;
                  Base   : Unsigned_64;
                  Seg    : Unsigned_16;
                  Info   : Unsigned_16;
                  Found  : Natural range 0 .. Max_IVHD_Units := 0;
               begin
                  if B_Len < Min_Sz then
                     Result.Status := Malformed_Block;
                     return Result;
                  end if;
                  Dev_ID := Unsigned_16 (LE (Data, Pos + 4, 2) and 16#FFFF#);
                  Cap    := Unsigned_16 (LE (Data, Pos + 6, 2) and 16#FFFF#);
                  Base   := LE (Data, Pos + 8, 8);
                  Seg    := Unsigned_16 (LE (Data, Pos + 16, 2) and 16#FFFF#);
                  Info   := Unsigned_16 (LE (Data, Pos + 18, 2) and 16#FFFF#);

                  if Base = 0 or else Base mod 16#4000# /= 0 then
                     Result.Status := Malformed_Block;
                     return Result;
                  end if;

                  --  Deduplicate by MMIO_Base: extended IVHD (0x11/0x40) supersedes 0x10.
                  for I in 1 .. Result.Unit_Total loop
                     if Result.Units (I).MMIO_Base = Base then
                        Found := I;
                        exit;
                     end if;
                  end loop;

                  declare
                     Entry_Rec : constant IVHD_Unit :=
                       (Block_Type   => B_Type,
                        Flags        => B_Flag,
                        Device_ID    => Dev_ID,
                        Cap_Offset   => Cap,
                        Segment      => Seg,
                        IOMMU_Info   => Info,
                        MMIO_Base    => Base,
                        MMIO_Bytes   => 16#4000#,
                        Extended_EFR => (B_Type /= Block_IVHD_Legacy));
                  begin
                     if Found /= 0 then
                        if B_Type /= Block_IVHD_Legacy then
                           Result.Units (Found) := Entry_Rec;
                        end if;
                     elsif Result.Unit_Total < Max_IVHD_Units then
                        Result.Unit_Total := Result.Unit_Total + 1;
                        Result.Units (Result.Unit_Total) := Entry_Rec;
                     end if;
                  end;
               end;
            elsif Is_IVMD (B_Type) then
               if B_Len < IVMD_Size then
                  Result.Status := Malformed_Block;
                  return Result;
               end if;
               if Result.Region_Total < Max_IVMD_Regions then
                  declare
                     K : constant IVMD_Kind :=
                       (if B_Type = Block_IVMD_Single then IVMD_Single_Device
                        elsif B_Type = Block_IVMD_Range then IVMD_Device_Range
                        else IVMD_All_Devices);
                  begin
                     Result.Region_Total := Result.Region_Total + 1;
                     Result.Regions (Result.Region_Total) :=
                       (Kind         => K,
                        Flags        => B_Flag,
                        Device_ID    => Unsigned_16 (LE (Data, Pos + 4, 2) and 16#FFFF#),
                        End_Device   => Unsigned_16 (LE (Data, Pos + 6, 2) and 16#FFFF#),
                        Start_Addr   => LE (Data, Pos + 16, 8),
                        Length_Bytes => LE (Data, Pos + 24, 8),
                        Unity_Mapped => (B_Flag and 16#01#) /= 0,
                        Readable     => (B_Flag and 16#02#) /= 0,
                        Writable     => (B_Flag and 16#04#) /= 0,
                        Exclusion    => (B_Flag and 16#08#) /= 0);
                  end;
               end if;
            end if;

            Pos := Pos + B_Len;
         end;
      end loop;

      if Result.Unit_Total = 0 then
         Result.Status := No_IVHD_Units;
      else
         Result.Status := Accepted;
      end if;
      return Result;
   end Parse;
end Firmware_Tables.IVRS;
