------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Bluetooth_BTRTL with
   SPARK_Mode => On
is
   function Read_LE32 (Buf : Octet_Array; Off : Natural) return Unsigned_32
   with
      Pre => Off <= Buf'Length and then Buf'Length - Off >= 4
   is
      B0 : constant Unsigned_32 := Unsigned_32 (Buf (Buf'First + Off));
      B1 : constant Unsigned_32 := Unsigned_32 (Buf (Buf'First + Off + 1));
      B2 : constant Unsigned_32 := Unsigned_32 (Buf (Buf'First + Off + 2));
      B3 : constant Unsigned_32 := Unsigned_32 (Buf (Buf'First + Off + 3));
   begin
      return B0 or Shift_Left (B1, 8) or Shift_Left (B2, 16) or Shift_Left (B3, 24);
   end Read_LE32;

   function Has_Magic (Buf : Octet_Array; Text : String) return Boolean
   with Pre => Text'Length = 8
   is
   begin
      if Buf'Length < 8 then
         return False;
      end if;
      for I in 0 .. 7 loop
         if Buf (Buf'First + I) /= Octet (Character'Pos (Text (Text'First + I))) then
            return False;
         end if;
      end loop;
      return True;
   end Has_Magic;

   function Is_Valid_Config (Config : Octet_Array) return Boolean is
   begin
      if Config'Length < 6 then
         return False;
      end if;
      declare
         Magic : constant Unsigned_32 := Read_LE32 (Config, 0);
         PLen  : constant Natural :=
           Natural (Read_LE16 (Config (Config'First + 4), Config (Config'First + 5)));
      begin
         return Magic = RTL_Config_Magic and then 6 + PLen <= Config'Length;
      end;
   end Is_Valid_Config;

   procedure Parse_V2
     (FW             : Octet_Array;
      ROM_Version    : Octet;
      Slice          : out Patch_Slice;
      Status         : out Decode_Status;
      Fallback_First : Boolean)
   with
      Pre  => FW'Length >= 20 and then FW'Length <= Max_Firmware_Bytes,
      Post => (if Status = OK then
                 Slice.Format = Format_RTBTCore_V2
                 and then Slice.Length > 0
                 and then Slice.Offset <= FW'Length
                 and then Slice.Length <= FW'Length - Slice.Offset
               else
                 Slice.Length = 0)
   is
      FW_Ver       : constant Unsigned_32 := Read_LE32 (FW, 8);
      Num_Sections : constant Unsigned_32 := Read_LE32 (FW, 16);
      Sec_Limit    : constant Natural := Natural (Unsigned_32'Min (Num_Sections, 16));
      Pos          : Natural := 20;
      Have_Fallback : Boolean := False;
      Fallback_Sl   : Patch_Slice := (others => <>);
   begin
      Slice := (others => <>);
      Status := Malformed;

      if Num_Sections = 0 or else Num_Sections > 16 then
         return;
      end if;

      for S in 1 .. Sec_Limit loop
         pragma Loop_Invariant (Pos <= FW'Length);
         pragma Loop_Invariant
           (if Have_Fallback then
              Fallback_Sl.Format = Format_RTBTCore_V2
              and then Fallback_Sl.Length > 0
              and then Fallback_Sl.Offset <= FW'Length
              and then Fallback_Sl.Length <= FW'Length - Fallback_Sl.Offset);
         exit when FW'Length - Pos < 8;
         declare
            Op      : constant Unsigned_32 := Read_LE32 (FW, Pos);
            Sec_Len : constant Unsigned_32 := Read_LE32 (FW, Pos + 4);
         begin
            if Sec_Len > Unsigned_32 (Max_Firmware_Bytes) then
               Status := Truncated;
               return;
            end if;
            declare
               Sec_Size : constant Natural := Natural (Sec_Len);
            begin
               if Sec_Size > FW'Length - Pos - 8 then
                  Status := Truncated;
                  return;
               end if;
               declare
                  Sec_Start : constant Natural := Pos + 8;
                  Sec_End   : constant Natural := Sec_Start + Sec_Size;
               begin
                  if Op = RTL_V2_Op_Patch_Image and then Sec_Size >= 4 then
                     declare
                        Num_Entries : constant Unsigned_32 := Read_LE32 (FW, Sec_Start);
                        Ent_Limit   : constant Natural :=
                          Natural (Unsigned_32'Min (Num_Entries, 16));
                        EPos        : Natural := Sec_Start + 4;
                     begin
                        for E in 1 .. Ent_Limit loop
                           pragma Loop_Invariant
                             (EPos >= Sec_Start + 4
                              and then EPos <= Sec_End
                              and then Sec_End <= FW'Length);
                           pragma Loop_Invariant
                             (if Have_Fallback then
                                Fallback_Sl.Format = Format_RTBTCore_V2
                                and then Fallback_Sl.Length > 0
                                and then Fallback_Sl.Offset <= FW'Length
                                and then Fallback_Sl.Length <= FW'Length - Fallback_Sl.Offset);
                           exit when Sec_End - EPos < 8;
                           declare
                              Ent_ROM : constant Octet := FW (FW'First + EPos);
                              Img_Len : constant Unsigned_32 := Read_LE32 (FW, EPos + 4);
                           begin
                              if Img_Len = 0 or else Img_Len > Unsigned_32 (Max_Firmware_Bytes) then
                                 Status := Truncated;
                                 return;
                              end if;
                              declare
                                 Img_Size : constant Natural := Natural (Img_Len);
                                 Img_Off  : constant Natural := EPos + 8;
                              begin
                                 if Img_Size > Sec_End - Img_Off then
                                    Status := Truncated;
                                    return;
                                 end if;
                                 if not Have_Fallback then
                                    Have_Fallback := True;
                                    Fallback_Sl :=
                                      (Format      => Format_RTBTCore_V2,
                                       FW_Version  => FW_Ver,
                                       Matched_ROM => Ent_ROM,
                                       Offset      => Img_Off,
                                       Length      => Img_Size);
                                 end if;
                                 if ROM_Version /= 0 and then Ent_ROM = ROM_Version then
                                    Slice :=
                                      (Format      => Format_RTBTCore_V2,
                                       FW_Version  => FW_Ver,
                                       Matched_ROM => Ent_ROM,
                                       Offset      => Img_Off,
                                       Length      => Img_Size);
                                    Status := OK;
                                    return;
                                 end if;
                                 EPos := Img_Off + Img_Size;
                              end;
                           end;
                        end loop;
                     end;
                  end if;
                  Pos := Sec_End;
               end;
            end;
         end;
      end loop;

      if Fallback_First and then Have_Fallback then
         Slice := Fallback_Sl;
         Status := OK;
      else
         Status := Unsupported;
      end if;
   end Parse_V2;

   procedure Parse_V1
     (FW             : Octet_Array;
      ROM_Version    : Octet;
      Slice          : out Patch_Slice;
      Status         : out Decode_Status;
      Fallback_First : Boolean)
   with
      Pre  => FW'Length >= 14 and then FW'Length <= Max_Firmware_Bytes,
      Post => (if Status = OK then
                 Slice.Format = Format_EPatch_V1
                 and then Slice.Length > 0
                 and then Slice.Offset <= FW'Length
                 and then Slice.Length <= FW'Length - Slice.Offset
               else
                 Slice.Length = 0)
   is
      FW_Ver      : constant Unsigned_32 := Read_LE32 (FW, 8);
      Num_Patches : constant Natural :=
        Natural (Read_LE16 (FW (FW'First + 12), FW (FW'First + 13)));
      Have_Fallback : Boolean := False;
      Fallback_Sl   : Patch_Slice := (others => <>);
   begin
      Slice := (others => <>);
      --  V1 table layout: 14-byte header + 2*N (chip_id) + 2*N (length) + 4*N (offset) = 14 + 8*N.
      if Num_Patches = 0 or else Num_Patches > 32
        or else FW'Length < 14 + 8 * Num_Patches
      then
         Status := Truncated;
         return;
      end if;

      for I in 0 .. Num_Patches - 1 loop
         pragma Loop_Invariant
           (if Have_Fallback then
              Fallback_Sl.Format = Format_EPatch_V1
              and then Fallback_Sl.Length > 0
              and then Fallback_Sl.Offset <= FW'Length
              and then Fallback_Sl.Length <= FW'Length - Fallback_Sl.Offset);
         declare
            ID_Off  : constant Natural := 14 + 2 * I;
            Len_Off : constant Natural := 14 + 2 * Num_Patches + 2 * I;
            Pos_Off : constant Natural := 14 + 4 * Num_Patches + 4 * I;
            Chip_ID : constant Unsigned_16 :=
              Read_LE16 (FW (FW'First + ID_Off), FW (FW'First + ID_Off + 1));
            P_Len   : constant Natural :=
              Natural (Read_LE16 (FW (FW'First + Len_Off), FW (FW'First + Len_Off + 1)));
            P_Off   : constant Unsigned_32 := Read_LE32 (FW, Pos_Off);
         begin
            if P_Off <= Unsigned_32 (Max_Firmware_Bytes) then
               declare
                  Off_N : constant Natural := Natural (P_Off);
               begin
                  if P_Len > 0
                    and then Off_N <= FW'Length
                    and then P_Len <= FW'Length - Off_N
                  then
                     declare
                        Cand : constant Patch_Slice :=
                          (Format      => Format_EPatch_V1,
                           FW_Version  => FW_Ver,
                           Matched_ROM => Octet (Chip_ID and 16#FF#),
                           Offset      => Off_N,
                           Length      => P_Len);
                     begin
                        if not Have_Fallback then
                           Have_Fallback := True;
                           Fallback_Sl := Cand;
                        end if;
                        if ROM_Version /= 0 and then Chip_ID = Unsigned_16 (ROM_Version) then
                           Slice := Cand;
                           Status := OK;
                           return;
                        end if;
                     end;
                  end if;
               end;
            end if;
         end;
      end loop;

      if Fallback_First and then Have_Fallback then
         Slice := Fallback_Sl;
         Status := OK;
      else
         Status := Unsupported;
      end if;
   end Parse_V1;

   procedure Find_Patch
     (FW             : Octet_Array;
      ROM_Version    : Octet;
      Slice          : out Patch_Slice;
      Status         : out Decode_Status;
      Fallback_First : Boolean := False)
   is
   begin
      Slice := (others => <>);
      if FW'Length >= 20 and then Has_Magic (FW, "RTBTCore") then
         Parse_V2 (FW, ROM_Version, Slice, Status, Fallback_First);
      elsif FW'Length >= 14 and then Has_Magic (FW, "Realtech") then
         Parse_V1 (FW, ROM_Version, Slice, Status, Fallback_First);
      else
         Status := Malformed;
      end if;
   end Find_Patch;

   procedure Build_Patch_Fragment
     (FW             : Octet_Array;
      Slice          : Patch_Slice;
      Config         : Octet_Array;
      Include_Config : Boolean;
      Seq            : Natural;
      Packet         : out HCI.HCI_Command_Packet;
      Is_Last        : out Boolean;
      Status         : out Decode_Status)
   is
      Cfg_Len : constant Natural := (if Include_Config then Config'Length else 0);
      Total   : constant Positive := Total_Download_Bytes (Slice.Length, Cfg_Len);
      Count   : constant Positive := Download_Fragment_Count (Total);
   begin
      Packet := (Length => 0, Data => [others => 0]);
      Is_Last := False;

      if Seq >= Count then
         Status := Malformed;
         return;
      end if;

      declare
         Start_Off : constant Natural := Seq * HCI.RTL_Max_Fragment_Payload;
         Rem_Bytes : constant Positive := Total - Start_Off;
         Chunk_Len : constant HCI.RTL_Fragment_Payload_Len :=
           (if Rem_Bytes > HCI.RTL_Max_Fragment_Payload
            then HCI.RTL_Max_Fragment_Payload
            else Rem_Bytes);
         Last_Flag : constant Boolean := (Seq = Count - 1);
      begin
         Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_RTL_Download_Fragment));
         Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_RTL_Download_Fragment));
         Packet.Data (3) := Octet (1 + Chunk_Len);
         Packet.Data (4) := Wire_Fragment_Index (Seq, Last_Flag);

         for I in 0 .. Chunk_Len - 1 loop
            pragma Loop_Invariant
              (Packet.Data (1) = LE16_Lo (Unsigned_16 (Op_RTL_Download_Fragment)));
            pragma Loop_Invariant
              (Packet.Data (2) = LE16_Hi (Unsigned_16 (Op_RTL_Download_Fragment)));
            declare
               Stream_Idx : constant Natural := Start_Off + I;
            begin
               if Stream_Idx < Slice.Length then
                  Packet.Data (5 + I) := FW (FW'First + Slice.Offset + Stream_Idx);
               else
                  Packet.Data (5 + I) := Config (Config'First + (Stream_Idx - Slice.Length));
               end if;
            end;
         end loop;

         Packet.Length := 4 + Chunk_Len;
         Is_Last := Last_Flag;
         Status := OK;
      end;
   end Build_Patch_Fragment;

end CuBit.Bluetooth_BTRTL;
