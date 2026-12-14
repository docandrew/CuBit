------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  First-class versioned identity & ELF note codec for com.cubit-os.kernel.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Kernel_Identity_ABI with SPARK_Mode is

   procedure Put_U16 (Buf : in out Byte_Array; Off : Natural; V : Unsigned_16)
     with Pre => Off >= Buf'First and then Off <= Buf'Last and then Buf'Last - Off >= 1
   is
   begin
      Buf (Off)     := Unsigned_8 (V and 16#FF#);
      Buf (Off + 1) := Unsigned_8 (Shift_Right (V, 8) and 16#FF#);
   end Put_U16;

   procedure Put_U32 (Buf : in out Byte_Array; Off : Natural; V : Unsigned_32)
     with Pre => Off >= Buf'First and then Off <= Buf'Last and then Buf'Last - Off >= 3
   is
   begin
      Buf (Off)     := Unsigned_8 (V and 16#FF#);
      Buf (Off + 1) := Unsigned_8 (Shift_Right (V, 8) and 16#FF#);
      Buf (Off + 2) := Unsigned_8 (Shift_Right (V, 16) and 16#FF#);
      Buf (Off + 3) := Unsigned_8 (Shift_Right (V, 24) and 16#FF#);
   end Put_U32;

   procedure Put_U64 (Buf : in out Byte_Array; Off : Natural; V : Unsigned_64)
     with Pre => Off >= Buf'First and then Off <= Buf'Last and then Buf'Last - Off >= 7
   is
   begin
      for I in 0 .. 7 loop
         Buf (Off + I) := Unsigned_8 (Shift_Right (V, I * 8) and 16#FF#);
      end loop;
   end Put_U64;

   function Get_U16 (Buf : Byte_Array; Off : Natural) return Unsigned_16
     with Pre => Off >= Buf'First and then Off <= Buf'Last and then Buf'Last - Off >= 1
   is
   begin
      return Unsigned_16 (Buf (Off))
        or Shift_Left (Unsigned_16 (Buf (Off + 1)), 8);
   end Get_U16;

   function Get_U32 (Buf : Byte_Array; Off : Natural) return Unsigned_32
     with Pre => Off >= Buf'First and then Off <= Buf'Last and then Buf'Last - Off >= 3
   is
   begin
      return Unsigned_32 (Buf (Off))
        or Shift_Left (Unsigned_32 (Buf (Off + 1)), 8)
        or Shift_Left (Unsigned_32 (Buf (Off + 2)), 16)
        or Shift_Left (Unsigned_32 (Buf (Off + 3)), 24);
   end Get_U32;

   function Get_U64 (Buf : Byte_Array; Off : Natural) return Unsigned_64
     with Pre => Off >= Buf'First and then Off <= Buf'Last and then Buf'Last - Off >= 7
   is
      R : Unsigned_64 := 0;
   begin
      for I in 0 .. 7 loop
         R := R or Shift_Left (Unsigned_64 (Buf (Off + I)), I * 8);
      end loop;
      return R;
   end Get_U64;

   function Pack_ASCII_8 (Text : String; First : Positive) return Unsigned_64 is
      R : Unsigned_64 := 0;
   begin
      for I in 0 .. 7 loop
         if First <= Text'Last and then Text'Last - First >= I then
            R := R or Shift_Left (Unsigned_64 (Character'Pos (Text (First + I))), I * 8);
         end if;
      end loop;
      return R;
   end Pack_ASCII_8;

   function Make_Identity
     (Major, Minor, Patch : Unsigned_16;
      ABI_Major, ABI_Minor : Unsigned_16;
      Min_From_ABI_Major   : Unsigned_16;
      Commit_Str           : String;
      Source_Hash_Str      : String;
      Package_ID           : String := Canonical_Package_ID;
      Flags                : Unsigned_16 := 0;
      Security_Version     : Unsigned_32 := 0) return Kernel_Identity
   is
      Id : Kernel_Identity := Empty_Identity;
      Copy_Pkg : constant Natural := Natural'Min (Package_ID'Length, Max_Package_ID_Len);
      Copy_Com : constant Natural := Natural'Min (Commit_Str'Length, Commit_Hex_Len);
      Copy_Hsh : constant Natural := Natural'Min (Source_Hash_Str'Length, Source_Hash_Len);
   begin
      Id.Format_Version     := Format_Version_V1;
      Id.Version            := (Major => Major, Minor => Minor, Patch => Patch);
      Id.Handoff_ABI_Major  := ABI_Major;
      Id.Handoff_ABI_Minor  := ABI_Minor;
      Id.Min_From_ABI_Major := Min_From_ABI_Major;
      Id.Flags              := Flags;
      Id.Security_Version   := Security_Version;
      Id.Package_ID_Len     := Copy_Pkg;
      for I in 1 .. Copy_Pkg loop
         Id.Package_ID_Text (I) := Package_ID (Package_ID'First + (I - 1));
      end loop;
      for I in 1 .. Copy_Com loop
         Id.Commit_Hex (I) := Commit_Str (Commit_Str'First + (I - 1));
      end loop;
      for I in 1 .. Copy_Hsh loop
         Id.Source_Hash_Hex (I) := Source_Hash_Str (Source_Hash_Str'First + (I - 1));
      end loop;
      return Id;
   end Make_Identity;

   procedure Encode_Payload
     (Id  : Kernel_Identity;
      Buf : out Payload_Bytes)
   is
   begin
      Buf := [others => 0];
      Put_U64 (Buf, 0,  Note_Magic);
      Put_U16 (Buf, 8,  Id.Format_Version);
      Put_U16 (Buf, 10, Id.Version.Major);
      Put_U16 (Buf, 12, Id.Version.Minor);
      Put_U16 (Buf, 14, Id.Version.Patch);
      Put_U16 (Buf, 16, Id.Handoff_ABI_Major);
      Put_U16 (Buf, 18, Id.Handoff_ABI_Minor);
      Put_U16 (Buf, 20, Id.Min_From_ABI_Major);
      Put_U16 (Buf, 22, Id.Flags);
      Buf (24) := Unsigned_8 (Id.Package_ID_Len);
      for I in 1 .. Id.Package_ID_Len loop
         Buf (24 + I) := Unsigned_8 (Character'Pos (Id.Package_ID_Text (I)));
      end loop;
      for I in 1 .. Commit_Hex_Len loop
         Buf (55 + I) := Unsigned_8 (Character'Pos (Id.Commit_Hex (I)));
      end loop;
      for I in 1 .. Source_Hash_Len loop
         Buf (71 + I) := Unsigned_8 (Character'Pos (Id.Source_Hash_Hex (I)));
      end loop;
      Put_U32 (Buf, 104, Id.Security_Version);
   end Encode_Payload;

   procedure Decode_Payload
     (Buf : Payload_Bytes;
      Id  : out Kernel_Identity;
      OK  : out Boolean)
   is
      Pkg_Len : Unsigned_8;
   begin
      Id := Empty_Identity;
      OK := False;

      if Get_U64 (Buf, 0) /= Note_Magic then
         return;
      end if;

      Id.Format_Version := Get_U16 (Buf, 8);
      if Id.Format_Version /= Format_Version_V1 then
         return;
      end if;

      Pkg_Len := Buf (24);
      if Natural (Pkg_Len) > Max_Package_ID_Len then
         return;
      end if;

      Id.Version.Major      := Get_U16 (Buf, 10);
      Id.Version.Minor      := Get_U16 (Buf, 12);
      Id.Version.Patch      := Get_U16 (Buf, 14);
      Id.Handoff_ABI_Major  := Get_U16 (Buf, 16);
      Id.Handoff_ABI_Minor  := Get_U16 (Buf, 18);
      Id.Min_From_ABI_Major := Get_U16 (Buf, 20);
      Id.Flags              := Get_U16 (Buf, 22);
      Id.Package_ID_Len     := Natural (Pkg_Len);

      for I in 1 .. Id.Package_ID_Len loop
         Id.Package_ID_Text (I) := Character'Val (Buf (24 + I));
      end loop;
      for I in 1 .. Commit_Hex_Len loop
         Id.Commit_Hex (I) := Character'Val (Buf (55 + I));
      end loop;
      for I in 1 .. Source_Hash_Len loop
         Id.Source_Hash_Hex (I) := Character'Val (Buf (71 + I));
      end loop;
      Id.Security_Version := Get_U32 (Buf, 104);

      OK := True;
   end Decode_Payload;

   procedure Encode_ELF_Note
     (Id   : Kernel_Identity;
      Note : out Note_Bytes)
   is
      Payload : Payload_Bytes;
   begin
      Note := [others => 0];
      --  ELF64 Nhdr: n_namesz = 6 ("CUBIT\0"), n_descsz = 128, n_type = Note_Type
      Put_U32 (Note, 0, Note_Name_Len);
      Put_U32 (Note, 4, Note_Payload_Bytes);
      Put_U32 (Note, 8, Note_Type);
      Note (12) := Character'Pos ('C');
      Note (13) := Character'Pos ('U');
      Note (14) := Character'Pos ('B');
      Note (15) := Character'Pos ('I');
      Note (16) := Character'Pos ('T');
      Note (17) := 0;
      Note (18) := 0;
      Note (19) := 0;
      Encode_Payload (Id, Payload);
      for I in Payload'Range loop
         Note (Note_Header_Bytes + I) := Payload (I);
      end loop;
   end Encode_ELF_Note;

   procedure Find_In_ELF
     (ELF   : Byte_Array;
      Id    : out Kernel_Identity;
      Found : out Boolean)
   is
      Phoff     : Unsigned_64;
      Phentsize : Unsigned_16;
      Phnum     : Unsigned_16;
      PT_LOAD   : constant Unsigned_32 := 1;
      PT_NOTE   : constant Unsigned_32 := 4;
      Max_PH    : constant := 64;
   begin
      Id    := Empty_Identity;
      Found := False;

      --  Check ELF64 header magic & minimum size (64 bytes).
      if ELF'Length < 64 then
         return;
      end if;
      if ELF (0) /= 16#7F#
        or else ELF (1) /= Character'Pos ('E')
        or else ELF (2) /= Character'Pos ('L')
        or else ELF (3) /= Character'Pos ('F')
        or else ELF (4) /= 2   -- ELFCLASS64
        or else ELF (5) /= 1   -- ELFDATA2LSB
      then
         return;
      end if;

      Phoff     := Get_U64 (ELF, 32);
      Phentsize := Get_U16 (ELF, 54);
      Phnum     := Get_U16 (ELF, 56);

      if Phentsize < 56 or else Phnum = 0 or else Phnum > Max_PH
        or else Phoff > Unsigned_64 (ELF'Length)
      then
         return;
      end if;

      declare
         Phoff_Nat : constant Natural := Natural (Phoff);
         Ent_Nat   : constant Natural range 56 .. 65535 := Natural (Phentsize);
         Ph_Count  : constant Natural range 1 .. Max_PH := Natural (Phnum);
      begin
         for P in 0 .. Ph_Count - 1 loop
            declare
               Step_Nat : constant Natural := P * Ent_Nat;
               PH_Idx   : Natural;
            begin
               exit when Step_Nat > ELF'Length - Phoff_Nat;
               PH_Idx := Phoff_Nat + Step_Nat;
               exit when ELF'Length - PH_Idx < 56;

               declare
                  P_Type   : constant Unsigned_32 := Get_U32 (ELF, PH_Idx);
                  P_Offset : constant Unsigned_64 := Get_U64 (ELF, PH_Idx + 8);
                  P_Filesz : constant Unsigned_64 := Get_U64 (ELF, PH_Idx + 32);
               begin
                  if (P_Type = PT_NOTE or else P_Type = PT_LOAD)
                    and then P_Offset <= Unsigned_64 (ELF'Length)
                    and then P_Filesz <= Unsigned_64 (ELF'Length)
                    and then P_Filesz >= Unsigned_64 (Note_Total_Bytes)
                  then
                     declare
                        Seg_First : constant Natural := Natural (P_Offset);
                        Seg_Size  : constant Natural := Natural (P_Filesz);
                     begin
                        if Seg_Size <= ELF'Length - Seg_First then
                           --  Scan 4-byte-aligned positions inside this segment for the
                           --  exact ELF64 note header + "CUBIT\0" + Note_Magic.
                           declare
                              Seg_Span : constant Natural := Seg_Size - Note_Total_Bytes;
                              Seg_Last : constant Natural := Seg_First + Seg_Span;
                              Pos      : Natural := Seg_First;
                           begin
                              while Pos <= Seg_Last loop
                                 pragma Loop_Invariant
                                   (Pos >= Seg_First
                                    and then Pos <= Seg_Last
                                    and then Seg_Last <= ELF'Last - (Note_Total_Bytes - 1));
                                 pragma Loop_Variant (Increases => Pos);
                                 if Get_U32 (ELF, Pos) = Note_Name_Len
                                   and then Get_U32 (ELF, Pos + 4) = Note_Payload_Bytes
                                   and then Get_U32 (ELF, Pos + 8) = Note_Type
                                   and then ELF (Pos + 12) = Character'Pos ('C')
                                   and then ELF (Pos + 13) = Character'Pos ('U')
                                   and then ELF (Pos + 14) = Character'Pos ('B')
                                   and then ELF (Pos + 15) = Character'Pos ('I')
                                   and then ELF (Pos + 16) = Character'Pos ('T')
                                   and then ELF (Pos + 17) = 0
                                   and then Get_U64 (ELF, Pos + Note_Header_Bytes) = Note_Magic
                                 then
                                    declare
                                       Pay : Payload_Bytes;
                                       OK  : Boolean;
                                    begin
                                       for I in Pay'Range loop
                                          Pay (I) := ELF (Pos + Note_Header_Bytes + I);
                                       end loop;
                                       Decode_Payload (Pay, Id, OK);
                                       if OK then
                                          Found := True;
                                          return;
                                       end if;
                                    end;
                                 end if;
                                 exit when Seg_Last - Pos < 4;
                                 Pos := Pos + 4;
                              end loop;
                           end;
                        end if;
                     end;
                  end if;
               end;
            end;
         end loop;
      end;
   end Find_In_ELF;

end Kernel_Identity_ABI;
