------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK implementation of AMD GPU IP Discovery TMR binary table parser.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Radeon_GPU_IP_Discovery with SPARK_Mode is
   --  binary_header layout (packed):
   --    0..3   : binary_signature (0x28211407)
   --    4..5   : version_major
   --    6..7   : version_minor
   --    8..9   : binary_checksum (sum of bytes 10 .. binary_size - 1)
   --    10..11 : binary_size
   --    v1 (version_major /= 2): table_list[0] at byte 12 (8 bytes each)
   --    v2 (version_major = 2) : num_tables (12..13), pad (14..15), table_list[0] at byte 16
   Binary_Header_Min_Bytes : constant := 24;
   Checksum_Start_Offset   : constant := 10;
   IP_Header_Min_Bytes     : constant := 80; -- 14 + 16*4 + 2 = 80 bytes
   Die_Header_Bytes        : constant := 4;
   IP_Record_Header_Bytes  : constant := 8;

   function Read_U16 (Data : Blob_Bytes; Offset : Natural) return Unsigned_16 is
     (Unsigned_16 (Data (Offset))
      or Shift_Left (Unsigned_16 (Data (Offset + 1)), 8))
     with Pre => Data'First = 0 and then Data'Length >= 2 and then Offset <= Data'Length - 2;

   function Read_U32 (Data : Blob_Bytes; Offset : Natural) return Unsigned_32 is
     (Unsigned_32 (Data (Offset))
      or Shift_Left (Unsigned_32 (Data (Offset + 1)), 8)
      or Shift_Left (Unsigned_32 (Data (Offset + 2)), 16)
      or Shift_Left (Unsigned_32 (Data (Offset + 3)), 24))
     with Pre => Data'First = 0 and then Data'Length >= 4 and then Offset <= Data'Length - 4;

   function Byte_Checksum (Data : Blob_Bytes; First, Length : Natural) return Unsigned_16 is
      Sum : Unsigned_16 := 0;
   begin
      if Length = 0 then
         return 0;
      end if;
      for I in First .. First + Length - 1 loop
         Sum := Sum + Unsigned_16 (Data (I));
      end loop;
      return Sum;
   end Byte_Checksum;

   function Parse (Data : Blob_Bytes) return Discovery_Table is
      Result : Discovery_Table;
   begin
      if Data'Length < Binary_Header_Min_Bytes then
         Result.Status := Too_Short;
         return Result;
      end if;

      if Read_U32 (Data, 0) /= Binary_Signature then
         Result.Status := Bad_Signature;
         return Result;
      end if;

      Result.Version_Major := Read_U16 (Data, 4);
      Result.Version_Minor := Read_U16 (Data, 6);
      Result.Expected_Csum := Read_U16 (Data, 8);
      Result.Binary_Size   := Read_U16 (Data, 10);

      if Natural (Result.Binary_Size) < Binary_Header_Min_Bytes
        or else Natural (Result.Binary_Size) > Data'Length
      then
         Result.Status := Bad_Binary_Size;
         return Result;
      end if;

      Result.Computed_Csum :=
        Byte_Checksum (Data, Checksum_Start_Offset,
                       Natural (Result.Binary_Size) - Checksum_Start_Offset);
      if Result.Computed_Csum /= Result.Expected_Csum then
         Result.Status := Bad_Binary_Checksum;
         return Result;
      end if;

      declare
         --  table_list[IP_DISCOVERY = 0] starts at byte 12 (v1) or 16 (v2).
         Table_Entry_Off : constant Natural :=
           (if Result.Version_Major = 2 then 16 else 12);
         Table_Off  : constant Natural := Natural (Read_U16 (Data, Table_Entry_Off));
         Table_Csum : constant Unsigned_16 := Read_U16 (Data, Table_Entry_Off + 2);
         Table_Size : constant Natural := Natural (Read_U16 (Data, Table_Entry_Off + 4));
         Bin_End    : constant Natural := Natural (Result.Binary_Size);
      begin
         if Table_Size < IP_Header_Min_Bytes
           or else Table_Off > Bin_End
           or else Table_Size > Bin_End - Table_Off
         then
            Result.Status := Bad_Table_Bounds;
            return Result;
         end if;

         declare
            Table_Computed : constant Unsigned_16 := Byte_Checksum (Data, Table_Off, Table_Size);
         begin
            if Table_Computed /= Table_Csum then
               Result.Expected_Csum := Table_Csum;
               Result.Computed_Csum := Table_Computed;
               Result.Status := Bad_Table_Checksum;
               return Result;
            end if;
         end;

         if Read_U32 (Data, Table_Off) /= Discovery_Table_Signature then
            Result.Status := Bad_IP_Table_Signature;
            return Result;
         end if;

         Result.IP_Table_Ver := Read_U16 (Data, Table_Off + 4);
         Result.Num_Dies     := Read_U16 (Data, Table_Off + 12);
         if Result.Num_Dies = 0 or else Result.Num_Dies > 16 then
            Result.Status := Bad_Die_Bounds;
            return Result;
         end if;

         declare
            Table_End : constant Natural := Table_Off + Table_Size;
            Base_64   : constant Boolean :=
              Result.IP_Table_Ver = 4 and then (Data (Table_Off + 78) and 1) /= 0;
            Addr_Stride : constant Natural := (if Base_64 then 8 else 4);
         begin
            for Die_Idx in 0 .. Natural (Result.Num_Dies) - 1 loop
               declare
                  Die_Info_Off : constant Natural := Table_Off + 14 + Die_Idx * 4;
                  Die_Off      : constant Natural := Natural (Read_U16 (Data, Die_Info_Off + 2));
               begin
                  if Die_Off < Table_Off
                    or else Die_Off > Table_End - Die_Header_Bytes
                  then
                     Result.Status := Bad_Die_Bounds;
                     return Result;
                  end if;

                  declare
                     Num_IPs : constant Natural := Natural (Read_U16 (Data, Die_Off + 2));
                     Pos     : Natural := Die_Off + Die_Header_Bytes;
                  begin
                     for IP_Idx in 1 .. Num_IPs loop
                        pragma Loop_Invariant (Pos <= Table_End);
                        if Pos > Table_End - IP_Record_Header_Bytes then
                           Result.Status := Bad_Die_Bounds;
                           return Result;
                        end if;
                        declare
                           HW_ID     : constant Unsigned_16 := Read_U16 (Data, Pos);
                           Instance  : constant Unsigned_8  := Data (Pos + 2);
                           Num_Bases : constant Natural     := Natural (Data (Pos + 3));
                           Major     : constant Unsigned_8  := Data (Pos + 4);
                           Minor     : constant Unsigned_8  := Data (Pos + 5);
                           Revision  : constant Unsigned_8  := Data (Pos + 6);
                           Addr_Off  : constant Natural     := Pos + IP_Record_Header_Bytes;
                           Need_Bytes : constant Natural    := Num_Bases * Addr_Stride;
                           Rec       : IP_Record;
                        begin
                           if Need_Bytes > Table_End - Addr_Off then
                              Result.Status := Bad_Die_Bounds;
                              return Result;
                           end if;

                           Rec.HW_ID    := HW_ID;
                           Rec.Instance := Instance;
                           Rec.Major    := Major;
                           Rec.Minor    := Minor;
                           Rec.Revision := Revision;
                           Rec.Num_Bases := Natural'Min (Num_Bases, Max_Segments);

                           for S in 0 .. Rec.Num_Bases - 1 loop
                              Rec.Base_Address (S) := Read_U32 (Data, Addr_Off + S * Addr_Stride);
                           end loop;

                           if Result.Count < Max_Entries then
                              Result.Count := Result.Count + 1;
                              Result.Entries (Result.Count) := Rec;
                           elsif Result.Dropped < Natural'Last then
                              Result.Dropped := Result.Dropped + 1;
                           end if;

                           Pos := Addr_Off + Need_Bytes;
                        end;
                     end loop;
                  end;
               end;
            end loop;
         end;
      end;

      Result.Status := Parsed;
      return Result;
   end Parse;

   function Find
     (Table : Discovery_Table; HW_ID : Unsigned_16; Instance : Unsigned_8 := 0)
      return Lookup_Result
   is
   begin
      if Table.Status /= Parsed then
         return (Found => False);
      end if;
      for I in 1 .. Table.Count loop
         if Table.Entries (I).HW_ID = HW_ID
           and then Table.Entries (I).Instance = Instance
         then
            return (Found => True, Item => Table.Entries (I));
         end if;
      end loop;
      return (Found => False);
   end Find;

   function HW_ID_Name (HW_ID : Unsigned_16) return String is
     (case HW_ID is
        when HWID_MP1    => "MP1(SMU)",
        when HWID_MP0    => "MP0(PSP)",
        when HWID_GC     => "GC",
        when HWID_UVD    => "VCN",
        when HWID_MMHUB  => "MMHUB",
        when HWID_ATHUB  => "ATHUB",
        when HWID_OSSSYS => "OSSSYS(IH)",
        when HWID_HDP    => "HDP",
        when HWID_SDMA0  => "SDMA0",
        when HWID_NBIF   => "NBIF(NBIO)",
        when HWID_DMU    => "DMU(DCN)",
        when others      => "IP");

   function Default_Granite_Ridge_Table return Discovery_Table is
      Result : Discovery_Table;
   begin
      Result.Status        := Parsed;
      Result.Version_Major := 1;
      Result.Version_Minor := 0;
      Result.IP_Table_Ver  := 3;
      Result.Num_Dies      := 1;
      Result.Count         := 8;
      Result.Entries (1) :=
        (HW_ID => HWID_DMU, Instance => 0, Major => 3, Minor => 1, Revision => 5,
         Num_Bases => 5,
         Base_Address => [16#0000_0012#, 16#0000_00C0#, 16#0000_34C0#, 16#0000_9000#, 16#0240_3C00#, 0]);
      Result.Entries (2) :=
        (HW_ID => HWID_OSSSYS, Instance => 0, Major => 5, Minor => 2, Revision => 1,
         Num_Bases => 2,
         Base_Address => [16#0000_10A0#, 16#0240_A000#, 0, 0, 0, 0]);
      Result.Entries (3) :=
        (HW_ID => HWID_NBIF, Instance => 0, Major => 7, Minor => 3, Revision => 0,
         Num_Bases => 6,
         Base_Address => [16#0000_0000#, 16#0000_0014#, 16#0000_0D20#, 16#0001_0400#, 16#0241_B000#, 16#0404_0000#]);
      Result.Entries (4) :=
        (HW_ID => HWID_GC, Instance => 0, Major => 10, Minor => 3, Revision => 6,
         Num_Bases => 3,
         Base_Address => [16#0000_1260#, 16#0000_A000#, 16#0240_2C00#, 0, 0, 0]);
      Result.Entries (5) :=
        (HW_ID => HWID_SDMA0, Instance => 0, Major => 5, Minor => 2, Revision => 6,
         Num_Bases => 3,
         Base_Address => [16#0000_1260#, 16#0000_A000#, 16#0240_2C00#, 0, 0, 0]);
      Result.Entries (6) :=
        (HW_ID => HWID_MMHUB, Instance => 0, Major => 2, Minor => 4, Revision => 1,
         Num_Bases => 3,
         Base_Address => [16#0001_3200#, 16#0001_A000#, 16#0240_8800#, 0, 0, 0]);
      Result.Entries (7) :=
        (HW_ID => HWID_MP0, Instance => 0, Major => 13, Minor => 0, Revision => 5,
         Num_Bases => 5,
         Base_Address => [16#0001_6000#, 16#00DC_0000#, 16#00E0_0000#, 16#00E4_0000#, 16#0243_FC00#, 0]);
      Result.Entries (8) :=
        (HW_ID => HWID_MP1, Instance => 0, Major => 13, Minor => 0, Revision => 5,
         Num_Bases => 5,
         Base_Address => [16#0001_6000#, 16#00DC_0000#, 16#00E0_0000#, 16#00E4_0000#, 16#0243_FC00#, 0]);
      return Result;
   end Default_Granite_Ridge_Table;
end Radeon_GPU_IP_Discovery;
