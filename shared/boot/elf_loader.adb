------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body ELF_Loader with SPARK_Mode is

   ET_EXEC : constant Unsigned_16 := 2;
   PT_LOAD : constant Unsigned_32 := 1;

   function Read_16 (Data : Byte_Array; Pos : Natural) return Unsigned_16
   with Pre => Data'First = 0 and then Data'Length <= 65536
               and then Pos <= Data'Length and then Data'Length - Pos >= 2;

   function Read_32 (Data : Byte_Array; Pos : Natural) return Unsigned_32
   with Pre => Data'First = 0 and then Data'Length <= 65536
               and then Pos <= Data'Length and then Data'Length - Pos >= 4;

   function Read_64 (Data : Byte_Array; Pos : Natural) return Unsigned_64
   with Pre => Data'First = 0 and then Data'Length <= 65536
               and then Pos <= Data'Length and then Data'Length - Pos >= 8;

   function Read_16 (Data : Byte_Array; Pos : Natural) return Unsigned_16 is
   begin
      return Unsigned_16 (Data (Pos))
        or Shift_Left (Unsigned_16 (Data (Pos + 1)), 8);
   end Read_16;

   function Read_32 (Data : Byte_Array; Pos : Natural) return Unsigned_32 is
   begin
      return Unsigned_32 (Data (Pos))
        or Shift_Left (Unsigned_32 (Data (Pos + 1)), 8)
        or Shift_Left (Unsigned_32 (Data (Pos + 2)), 16)
        or Shift_Left (Unsigned_32 (Data (Pos + 3)), 24);
   end Read_32;

   function Read_64 (Data : Byte_Array; Pos : Natural) return Unsigned_64 is
      Lo : constant Unsigned_64 := Unsigned_64 (Read_32 (Data, Pos));
      Hi : constant Unsigned_64 := Unsigned_64 (Read_32 (Data, Pos + 4));
   begin
      return Lo or Shift_Left (Hi, 32);
   end Read_64;

   procedure Parse_Plan
     (Header           : Byte_Array;
      Total_File_Bytes : Unsigned_64;
      Plan             : out Load_Plan;
      Result           : out Status;
      Arch             : Target_Arch := Arch_X86_64)
   is
      Expected_Machine : constant Unsigned_16 :=
        (case Arch is
           when Arch_X86_64  => EM_X86_64,
           when Arch_AArch64 => EM_AARCH64);
      Min_Phys : constant Unsigned_64 := Min_Phys_For (Arch);
      Max_Phys : constant Unsigned_64 := Phys_Limit_For (Arch);

      E_Type      : Unsigned_16;
      E_Machine   : Unsigned_16;
      E_Entry     : Unsigned_64;
      E_Phoff     : Unsigned_64;
      E_Phentsize : Unsigned_16;
      E_Phnum     : Unsigned_16;
      Found_Entry : Boolean := False;
   begin
      Plan := (others => <>);

      if Header'Length < 64 or else Total_File_Bytes < 64 then
         Result := Too_Small;
         return;
      end if;

      if Header (0) /= 16#7F# or else Header (1) /= Character'Pos ('E')
        or else Header (2) /= Character'Pos ('L') or else Header (3) /= Character'Pos ('F')
        or else Header (4) /= 2 or else Header (5) /= 1 or else Header (6) /= 1
      then
         Result := Bad_Header;
         return;
      end if;

      E_Type      := Read_16 (Header, 16);
      E_Machine   := Read_16 (Header, 18);
      E_Entry     := Read_64 (Header, 24);
      E_Phoff     := Read_64 (Header, 32);
      E_Phentsize := Read_16 (Header, 54);
      E_Phnum     := Read_16 (Header, 56);

      if E_Type /= ET_EXEC or else E_Machine /= Expected_Machine then
         Result := Unsupported_Machine;
         return;
      end if;

      if E_Phnum = 0 or else E_Phnum > 64 or else E_Phentsize < 56
        or else E_Phoff > 65536 or else E_Phoff > Unsigned_64 (Header'Length)
      then
         Result := Bad_Program_Headers;
         return;
      end if;

      declare
         Ph_Off : constant Natural := Natural (E_Phoff);
         Ph_Ent : constant Positive range 56 .. 65535 := Natural (E_Phentsize);
         Ph_Cnt : constant Positive range 1 .. 64 := Natural (E_Phnum);
      begin
         if Ph_Off > Header'Length or else Ph_Cnt * Ph_Ent > Header'Length - Ph_Off then
            Result := Bad_Program_Headers;
            return;
         end if;

         for I in 0 .. Ph_Cnt - 1 loop
            pragma Loop_Invariant (Plan.Count <= Max_Segments);
            pragma Loop_Invariant
              (if Found_Entry then
                 Plan.Entry_Virt /= 0
                 and then Plan.Entry_Phys >= Min_Phys
                 and then Plan.Entry_Phys < Max_Phys);
            pragma Loop_Invariant
              (for all S in 1 .. Plan.Count =>
                 Plan.Segments (S).Mem_Size > 0
                 and then Plan.Segments (S).File_Size <= Plan.Segments (S).Mem_Size
                 and then Plan.Segments (S).File_Offset <= Total_File_Bytes
                 and then Plan.Segments (S).File_Size <=
                            Total_File_Bytes - Plan.Segments (S).File_Offset
                 and then Plan.Segments (S).Phys_Addr >= Min_Phys
                 and then Plan.Segments (S).Phys_Addr < Max_Phys
                 and then Plan.Segments (S).Mem_Size <=
                            Max_Phys - Plan.Segments (S).Phys_Addr);
            declare
               P_Off   : constant Natural := Ph_Off + I * Ph_Ent;
               P_Type  : constant Unsigned_32 := Read_32 (Header, P_Off);
               Offset  : constant Unsigned_64 := Read_64 (Header, P_Off + 8);
               VAddr   : constant Unsigned_64 := Read_64 (Header, P_Off + 16);
               PAddr   : constant Unsigned_64 := Read_64 (Header, P_Off + 24);
               FileSz  : constant Unsigned_64 := Read_64 (Header, P_Off + 32);
               MemSz   : constant Unsigned_64 := Read_64 (Header, P_Off + 40);
            begin
               if P_Type = PT_LOAD and then MemSz > 0 then
                  if Plan.Count = Max_Segments then
                     Plan := (others => <>);
                     Result := Too_Many_Segments;
                     return;
                  end if;
                  if FileSz > MemSz or else Offset > Total_File_Bytes
                    or else FileSz > Total_File_Bytes - Offset
                  then
                     Plan := (others => <>);
                     Result := Bad_Program_Headers;
                     return;
                  end if;
                  if PAddr < Min_Phys or else PAddr >= Max_Phys or else MemSz > Max_Phys - PAddr then
                     Plan := (others => <>);
                     Result := Segment_Out_Of_Range;
                     return;
                  end if;

                  --  Reject overlapping target physical ranges
                  for Prev in 1 .. Plan.Count loop
                     declare
                        Other : Segment_Plan renames Plan.Segments (Prev);
                     begin
                        if PAddr < Other.Phys_Addr + Other.Mem_Size
                          and then Other.Phys_Addr < PAddr + MemSz
                        then
                           Plan := (others => <>);
                           Result := Segment_Overlap;
                           return;
                        end if;
                     end;
                  end loop;

                  Plan.Count := Plan.Count + 1;
                  Plan.Segments (Plan.Count) :=
                    (File_Offset => Offset,
                     Phys_Addr   => PAddr,
                     File_Size   => FileSz,
                     Mem_Size    => MemSz);

                  if E_Entry /= 0 and then E_Entry >= VAddr and then E_Entry - VAddr < MemSz then
                     Plan.Entry_Virt := E_Entry;
                     Plan.Entry_Phys := PAddr + (E_Entry - VAddr);
                     Found_Entry := True;
                  end if;
               end if;
            end;
         end loop;
      end;

      if Plan.Count = 0 then
         Plan := (others => <>);
         Result := No_Load_Segments;
      elsif not Found_Entry then
         Plan := (others => <>);
         Result := Bad_Entry_Point;
      else
         Result := Valid;
      end if;
   end Parse_Plan;

end ELF_Loader;
