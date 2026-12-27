------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
--
--  BOOT-001.1..3: Pure Ada/SPARK UEFI bootloader with declarative BOOT.CCL
--  parsing, atomic generation rollback (STATE.CCL), SHA-256 artifact
--  verification, Secure Boot / Setup Mode inspection, TPM2 PCR 11 measurement,
--  ELF64 kernel + initrd loading, and strict W^X direct 64-bit long-mode handoff.
------------------------------------------------------------------------------
pragma Ada_2022;
pragma Warnings (Off);
with System.Secondary_Stack;
pragma Warnings (On);
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with Boot_Arch;
with Boot_Config;
with Boot_Decompress;
with Boot_Picker;
with Boot_Policy;
with Boot_Signature;
with Boot_Strub;
pragma Unreferenced (Boot_Strub);
with Boot_State;
with CuBit_Boot_Info;
with CuBit_Trust_Chains;
with ELF_Loader;
with Inflate_Streams;
with SPARKNaCl;
with Storehouse;
with Storehouse.Hashing;
with Storehouse.Hex;

package body Boot_Main is

   --  Single-threaded UEFI secondary stack (16 KiB static, zero heap)
   Boot_Sec_Stack : aliased System.Secondary_Stack.SS_Stack (16384);
   Sec_Stack_Ptr  : System.Secondary_Stack.SS_Stack_Ptr := null;

   function Get_Sec_Stack return System.Secondary_Stack.SS_Stack_Ptr
     with Export, Convention => C, External_Name => "__gnat_get_secondary_stack";

   function Get_Sec_Stack return System.Secondary_Stack.SS_Stack_Ptr is
      use type System.Secondary_Stack.SS_Stack_Ptr;
   begin
      if Sec_Stack_Ptr = null then
         Sec_Stack_Ptr := Boot_Sec_Stack'Access;
         System.Secondary_Stack.SS_Init (Sec_Stack_Ptr);
      end if;
      return Sec_Stack_Ptr;
   end Get_Sec_Stack;

   --  Authenticode-covered 64-byte embedded trust anchor slots in efi_crt0.asm (.rodata).
   --  Imported as Volatile so GCC cannot constant-fold their patched bytes.
   Embedded_Anchor_Raw : Boot_Policy.Embedded_Slot_Bytes_Array
     with Import, Volatile, Convention => C,
          External_Name => "cubit_boot_embedded_anchor";
   Next_Anchor_Raw : Boot_Policy.Embedded_Slot_Bytes_Array
     with Import, Volatile, Convention => C,
          External_Name => "cubit_boot_next_anchor";

   --  Trampoline symbols from handoff.asm
   Trampoline_Start : Unsigned_8
     with Import, Convention => C, External_Name => "trampoline_start";
   Trampoline_End   : Unsigned_8
     with Import, Convention => C, External_Name => "trampoline_end";

   procedure Jump_To_Trampoline (Tramp_Code, Tramp_Data : Unsigned_64)
     with Import, Convention => C, External_Name => "jump_to_trampoline", No_Return;

   --  Static workspace (zero dynamic heap allocations)
   G_Config_Raw : String (1 .. Boot_Config.Max_Source_Bytes) := [others => ' '];
   G_State_Raw  : String (1 .. Boot_State.Max_State_Bytes) := [others => ' '];
   G_State_Out  : String (1 .. Boot_State.Max_State_Bytes) := [others => ' '];
   G_RSDP       : CuBit_Boot_Info.RSDP_Info := (others => <>);
   G_Inflate    : Inflate_Streams.Inflater;

   --  Arch-specific staging window (from Boot_Arch)
   function Min_Staging_Addr return Unsigned_64 renames Boot_Arch.Min_Staging_Addr;
   function Max_Staging_Addr return Unsigned_64 renames Boot_Arch.Max_Staging_Addr;
   Max_Initrd_Bytes : constant Unsigned_64 := 512 * 1024 * 1024;
   CuBit_TPM_PCR    : constant Unsigned_32 := 11;

   function Range_Overlaps_Plan
     (Addr  : Unsigned_64;
      Bytes : Unsigned_64;
      Plan  : ELF_Loader.Load_Plan) return Boolean
   is
      Buf_End : Unsigned_64;
   begin
      if Addr = 0 or else Bytes = 0 then
         return False;
      end if;
      Buf_End := (if Bytes <= Unsigned_64'Last - Addr then Addr + Bytes else Unsigned_64'Last);
      for S in 1 .. Plan.Count loop
         declare
            Seg       : ELF_Loader.Segment_Plan renames Plan.Segments (S);
            Seg_First : constant Unsigned_64 := Seg.Phys_Addr;
            Seg_End   : constant Unsigned_64 := Seg_First + Seg.Mem_Size;
         begin
            if Addr < Seg_End and then Seg_First < Buf_End then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Range_Overlaps_Plan;

   procedure Last_Chance_Handler (Msg : System.Address; Line : Integer) is
      pragma Unreferenced (Msg, Line);
   begin
      UEFI.Put_Line ("cubit-boot: FATAL runtime exception");
      loop
         null;
      end loop;
   end Last_Chance_Handler;

   --  Stream-hash a memory buffer at Base_Addr (Total_Bytes) using CuBit's
   --  proved Storehouse.Hashing (SPARKTLSCrypto.Hashing.SHA256).
   procedure Hash_Buffer
     (Base_Addr   : Unsigned_64;
      Total_Bytes : Unsigned_64;
      Result      : out Storehouse.Digest)
   is
      Hash   : Storehouse.Hashing.Context;
      Offset : Unsigned_64 := 0;
   begin
      Storehouse.Hashing.Start (Hash);
      while Offset < Total_Bytes loop
         declare
            Chunk_Len : constant Natural :=
              Natural (Unsigned_64'Min (65_536, Total_Bytes - Offset));
            View : Storehouse.Byte_Array (1 .. Chunk_Len)
              with Import, Address => To_Address (Integer_Address (Base_Addr + Offset));
         begin
            Storehouse.Hashing.Add (Hash, View);
            Offset := Offset + Unsigned_64 (Chunk_Len);
         end;
      end loop;
      Storehouse.Hashing.Finish (Hash, Result);
   end Hash_Buffer;

   --  Defense-in-depth artifact verification & optional SPARK zlib inflation:
   --    1. Verify on-disk bytes against Hash_Hex FIRST (untrusted bytes never
   --       reach Inflate_Streams).
   --    2. If the verified buffer is an RFC 1950 zlib stream, require a raw
   --       SHA-256 pin when Require_Digests is set, inflate strictly via
   --       Boot_Decompress.Inflate_Exact (rejecting trailing polyglot bytes,
   --       Adler-32 errors, and ceiling overflow), and verify the decompressed
   --       canonical bytes against Raw_Hash_Hex.
   procedure Verify_And_Maybe_Inflate
     (Tag              : String;
      Addr             : in out Unsigned_64;
      Size             : in out Unsigned_64;
      Max_Raw_Bytes    : Unsigned_64;
      Require_Digests  : Boolean;
      Has_Hash         : Boolean;
      Hash_Hex         : Boot_Config.SHA256_Hex;
      Has_Raw_Hash     : Boolean;
      Raw_Hash_Hex     : Boot_Config.SHA256_Hex;
      Self_Test_Verify : Boolean;
      OK               : out Boolean)
   is
      Digest    : Storehouse.Digest;
      Is_Zlib   : Boolean := False;
      Out_Addr  : Unsigned_64 := 0;
      Out_Len   : Natural := 0;
      Alloc_OK  : Boolean := False;
      Inf_St    : Boot_Decompress.Decompress_Status;
      use type Boot_Decompress.Decompress_Status;
   begin
      OK := False;

      --  Step 1: Verify on-disk SHA-256 BEFORE inspecting or inflating
      if Has_Hash then
         Hash_Buffer (Addr, Size, Digest);
         if not Boot_Signature.Matches_Digest_Hex (Digest, Hash_Hex) then
            UEFI.Put ("cubit-boot: SECURITY REFUSAL: ");
            UEFI.Put (Tag);
            UEFI.Put (" SHA-256 mismatch (got ");
            UEFI.Put (Storehouse.Hex.Image (Digest));
            UEFI.Put_Line (")");
            if Self_Test_Verify then
               UEFI.Shutdown;
            end if;
            return;
         end if;
         UEFI.Put ("cubit-boot: ");
         UEFI.Put (Tag);
         UEFI.Put_Line (" SHA-256 verified OK");
      end if;

      --  Step 2: Detect RFC 1950 zlib stream
      if Size >= 2 and then Size <= Unsigned_64 (Positive'Last - 1) then
         declare
            Hdr : Inflate_Streams.Byte_Array (1 .. 2)
              with Import, Address => To_Address (Integer_Address (Addr));
         begin
            Is_Zlib := Boot_Decompress.Is_Zlib_Header (Hdr);
         end;
      end if;

      if Is_Zlib then
         if Require_Digests and then not Has_Raw_Hash then
            UEFI.Put ("cubit-boot: SECURITY REFUSAL: compressed ");
            UEFI.Put (Tag);
            UEFI.Put_Line (" requires raw SHA-256 pin when require-digests is set");
            if Self_Test_Verify then
               UEFI.Shutdown;
            end if;
            return;
         end if;

         declare
            In_Addr   : constant Unsigned_64 := Addr;
            In_Pages  : constant Unsigned_64 := (Size + 4095) / 4096;
            Cap_Bytes : Unsigned_64 := Max_Raw_Bytes;
            Step_Down : constant Unsigned_64 := 32 * 1024 * 1024;
            Min_Cap   : constant Unsigned_64 := 16 * 1024 * 1024;
         begin
            Alloc_OK := False;
            loop
               UEFI.Allocate_Range_Pages
                 (Pages    => (Cap_Bytes + 4095) / 4096,
                  Min_Addr => Min_Staging_Addr,
                  Max_Addr => Max_Staging_Addr,
                  Addr     => Out_Addr,
                  OK       => Alloc_OK);
               exit when Alloc_OK;
               exit when Cap_Bytes <= Min_Cap;
               if Cap_Bytes > Step_Down + Min_Cap then
                  Cap_Bytes := Cap_Bytes - Step_Down;
               else
                  Cap_Bytes := Min_Cap;
               end if;
            end loop;

            if not Alloc_OK then
               UEFI.Put ("cubit-boot: ERROR unable to allocate staging pages for inflating ");
               UEFI.Put_Line (Tag);
               return;
            end if;

            declare
               In_View  : Inflate_Streams.Byte_Array (1 .. Natural (Size))
                 with Import, Address => To_Address (Integer_Address (In_Addr));
               Out_View : Inflate_Streams.Byte_Array (1 .. Natural (Cap_Bytes))
                 with Import, Address => To_Address (Integer_Address (Out_Addr));
            begin
               Boot_Decompress.Inflate_Exact (G_Inflate, In_View, Out_View, Out_Len, Inf_St);
            end;

            --  Release compressed input buffer now that inflation is finished
            UEFI.Free_Pages (In_Addr, In_Pages);
         end;

         if Inf_St /= Boot_Decompress.Decompress_OK then
            UEFI.Put ("cubit-boot: SECURITY REFUSAL: ");
            UEFI.Put (Tag);
            UEFI.Put (" zlib inflate failed (");
            UEFI.Put (Boot_Decompress.Status_Image (Inf_St));
            UEFI.Put_Line (")");
            if Self_Test_Verify then
               UEFI.Shutdown;
            end if;
            return;
         end if;

         UEFI.Put ("cubit-boot: inflated ");
         UEFI.Put (Tag);
         UEFI.Put (" ");
         UEFI.Put_U64 (Size);
         UEFI.Put (" -> ");
         UEFI.Put_U64 (Unsigned_64 (Out_Len));
         UEFI.Put_Line (" bytes (SPARK Inflate_Streams)");

         Addr := Out_Addr;
         Size := Unsigned_64 (Out_Len);

         --  Step 3: Verify canonical uncompressed SHA-256 AFTER inflation
         if Has_Raw_Hash then
            Hash_Buffer (Addr, Size, Digest);
            if not Boot_Signature.Matches_Digest_Hex (Digest, Raw_Hash_Hex) then
               UEFI.Put ("cubit-boot: SECURITY REFUSAL: ");
               UEFI.Put (Tag);
               UEFI.Put (" raw SHA-256 mismatch after inflate (got ");
               UEFI.Put (Storehouse.Hex.Image (Digest));
               UEFI.Put_Line (")");
               if Self_Test_Verify then
                  UEFI.Shutdown;
               end if;
               return;
            end if;
            UEFI.Put ("cubit-boot: ");
            UEFI.Put (Tag);
            UEFI.Put_Line (" raw SHA-256 verified OK");
         end if;
      end if;

      OK := True;
   end Verify_And_Maybe_Inflate;

   procedure Measure_Artifact (Addr : Unsigned_64; Size : Unsigned_64; Tag : String) is
      Present, OK : Boolean;
   begin
      UEFI.Measure_TPM2_PCR (CuBit_TPM_PCR, Addr, Size, Tag, Present, OK);
      if Present then
         if OK then
            UEFI.Put ("cubit-boot: TPM2 measured ");
            UEFI.Put (Tag);
            UEFI.Put_Line (" into PCR 11");
         else
            UEFI.Put ("cubit-boot: WARNING TPM2 measurement failed for ");
            UEFI.Put_Line (Tag);
         end if;
      end if;
   end Measure_Artifact;

   procedure Fail_Boot
     (GOP       : UEFI.GOP_Info;
      Self_Test : Boolean;
      Detail    : String)
   is
      Key     : UEFI.Input_Key;
      Got_Key : Boolean := False;
   begin
      UEFI.Put ("cubit-boot: ERROR ");
      UEFI.Put_Line (Detail);
      if GOP.Present and then GOP.Framebuffer_Base /= 0 then
         Boot_Picker.Show_Error
           (GOP    => GOP,
            Title  => "CuBitOS Boot Error",
            Detail => Detail,
            Hint   => "Press R to reboot, or any other key to return to UEFI firmware.");
         if not Self_Test then
            --  Drain any buffered keypress before waiting so the error stays readable.
            for I in 1 .. 16 loop
               pragma Unreferenced (I);
               UEFI.Read_Key (Key, Got_Key);
               exit when not Got_Key;
            end loop;
            loop
               UEFI.Read_Key (Key, Got_Key);
               if Got_Key then
                  if Key.Unicode_Char = Character'Pos ('r')
                    or else Key.Unicode_Char = Character'Pos ('R')
                  then
                     UEFI.Warm_Reboot;
                  end if;
                  exit;
               end if;
               UEFI.Stall_Ms (50);
            end loop;
         end if;
      end if;
   end Fail_Boot;

   procedure Fail_Boot_UEFI
     (GOP       : UEFI.GOP_Info;
      Self_Test : Boolean;
      Prefix    : String)
   is
      Err_Buf : String (1 .. 160);
      Err_Len : Natural := 0;
   begin
      UEFI.Get_Last_Error (Err_Buf, Err_Len);
      if Err_Len > 0 then
         Fail_Boot (GOP, Self_Test, Prefix & " (" & Err_Buf (1 .. Err_Len) & ")");
      else
         Fail_Boot (GOP, Self_Test, Prefix);
      end if;
   end Fail_Boot_UEFI;

   --  (Bootstrap page tables moved to Boot_Arch)

   procedure Launch_Kernel
     (Kernel_Path          : String;
      Initrd_Path          : String;
      Require_Digests      : Boolean;
      Has_Kernel_Hash      : Boolean;
      Kernel_Hash_Hex      : Boot_Config.SHA256_Hex;
      Has_Kernel_Raw_Hash  : Boolean;
      Kernel_Raw_Hash_Hex  : Boot_Config.SHA256_Hex;
      Has_Initrd_Hash      : Boolean;
      Initrd_Hash_Hex      : Boot_Config.SHA256_Hex;
      Has_Initrd_Raw_Hash  : Boolean;
      Initrd_Raw_Hash_Hex  : Boot_Config.SHA256_Hex;
      GOP                  : UEFI.GOP_Info;
      Extra_Mod_Path       : String := "";
      Extra_Mod_Name       : String := "";
      Has_Extra_Hash       : Boolean := False;
      Extra_Hash_Hex       : Boot_Config.SHA256_Hex := [others => '0'];
      Boot_Generation      : Unsigned_32 := 0;
      Secure_Boot_On       : Boolean := False;
      Has_Trust_Anchor     : Boolean := False;
      Trust_Anchor         : CuBit_Boot_Info.Trust_Anchor_Record := (others => <>);
      Has_Next_Anchor      : Boolean := False;
      Next_Trust_Anchor    : CuBit_Boot_Info.Trust_Anchor_Record := (others => <>);
      Trust_Anchor_Emb     : Boolean := False;
      Manifest_Signed      : Boolean := False;
      Min_Security_Version : Unsigned_32 := 0;
      Advance_Min_SVN      : Boolean := False;
      Self_Test_Verify     : Boolean := False)
   is
      Kernel_Addr    : Unsigned_64 := 0;
      Kernel_Size    : Unsigned_64 := 0;
      Extra_Addr     : Unsigned_64 := 0;
      Extra_Size     : Unsigned_64 := 0;
      Initrd_Addr    : Unsigned_64 := 0;
      Initrd_Size    : Unsigned_64 := 0;
      Boot_Info_Addr : Unsigned_64 := 0;
      PT_Addr        : Unsigned_64 := 0;
      Tramp_Code     : Unsigned_64 := 0;
      Tramp_Data     : Unsigned_64 := 0;
      IOMMU_State    : Boot_Arch.PreBoot_IOMMU_State;
      IOMMU_OK       : Boolean := False;
      OK             : Boolean := False;
      Plan           : ELF_Loader.Load_Plan;
      ELF_St         : ELF_Loader.Status;
      use type ELF_Loader.Status;
   begin
      if Require_Digests
        and then (not Has_Kernel_Hash
                  or else (Initrd_Path'Length > 0 and then not Has_Initrd_Hash)
                  or else (Extra_Mod_Path'Length > 0 and then not Has_Extra_Hash))
      then
         UEFI.Put_Line ("cubit-boot: SECURITY REFUSAL: require-digests is set but SHA-256 pin is missing");
         if Self_Test_Verify or else Secure_Boot_On or else Trust_Anchor_Emb then
            UEFI.Shutdown;
         end if;
         return;
      end if;

      Boot_Picker.Show_Status (GOP, "Verifying signature & inflating kernel...");
      UEFI.Put ("cubit-boot: loading kernel ");
      UEFI.Put_Line (Kernel_Path);
      UEFI.Read_ESP_File_Allocated
        (Kernel_Path, Min_Staging_Addr, Max_Staging_Addr,
         Unsigned_64 (ELF_Loader.Max_Kernel_Bytes), Kernel_Addr, Kernel_Size, OK,
         On_Chunk => Boot_Picker.Tick_Progress'Access);
      if not OK then
         Fail_Boot_UEFI (GOP, Self_Test_Verify, "failed to load kernel " & Kernel_Path);
         return;
      end if;

      Boot_Picker.Tick_Progress;
      Verify_And_Maybe_Inflate
        ("kernel", Kernel_Addr, Kernel_Size, Unsigned_64 (ELF_Loader.Max_Kernel_Bytes),
         Require_Digests, Has_Kernel_Hash, Kernel_Hash_Hex,
         Has_Kernel_Raw_Hash, Kernel_Raw_Hash_Hex, Self_Test_Verify, OK);
      if not OK then
         Fail_Boot_UEFI (GOP, Self_Test_Verify, "kernel verification or inflate failed");
         return;
      end if;
      Boot_Picker.Tick_Progress;
      Measure_Artifact (Kernel_Addr, Kernel_Size, "cubit-kernel");

      if Extra_Mod_Path'Length > 0 and then Extra_Mod_Name'Length > 0 then
         UEFI.Put ("cubit-boot: loading extra module ");
         UEFI.Put_Line (Extra_Mod_Path);
         UEFI.Read_ESP_File_Allocated
           (Extra_Mod_Path, Min_Staging_Addr, Max_Staging_Addr,
            Max_Initrd_Bytes, Extra_Addr, Extra_Size, OK,
            On_Chunk => Boot_Picker.Tick_Progress'Access);
         if not OK then
            Fail_Boot_UEFI (GOP, Self_Test_Verify, "failed to load extra module " & Extra_Mod_Path);
            return;
         end if;
         if Has_Extra_Hash or else Require_Digests then
            Verify_And_Maybe_Inflate
              ("extra-module", Extra_Addr, Extra_Size, Max_Initrd_Bytes,
               Require_Digests, Has_Extra_Hash, Extra_Hash_Hex,
               False, [others => '0'],
               Self_Test_Verify or else Secure_Boot_On or else Trust_Anchor_Emb, OK);
            if not OK then
               Fail_Boot_UEFI (GOP, Self_Test_Verify, "extra module verification or inflate failed");
               return;
            end if;
         end if;
         Measure_Artifact (Extra_Addr, Extra_Size, "cubit-extra-module");
         UEFI.Put ("cubit-boot: extra module ");
         UEFI.Put (Extra_Mod_Name);
         UEFI.Put (" ");
         UEFI.Put_U64 (Extra_Size);
         UEFI.Put (" bytes at ");
         UEFI.Put_Hex64 (Extra_Addr);
         UEFI.Put_Line ("");
      end if;

      if Initrd_Path'Length > 0 then
         Boot_Picker.Show_Status (GOP, "Verifying integrity & inflating initrd...");
         UEFI.Put ("cubit-boot: loading initrd ");
         UEFI.Put_Line (Initrd_Path);
         UEFI.Read_ESP_File_Allocated
           (Initrd_Path, Min_Staging_Addr, Max_Staging_Addr,
            Max_Initrd_Bytes, Initrd_Addr, Initrd_Size, OK,
            On_Chunk => Boot_Picker.Tick_Progress'Access);
         if not OK then
            Fail_Boot_UEFI (GOP, Self_Test_Verify, "failed to load initrd " & Initrd_Path);
            return;
         end if;
         Boot_Picker.Tick_Progress;
         Verify_And_Maybe_Inflate
           ("initrd", Initrd_Addr, Initrd_Size, Max_Initrd_Bytes,
            Require_Digests, Has_Initrd_Hash, Initrd_Hash_Hex,
            Has_Initrd_Raw_Hash, Initrd_Raw_Hash_Hex, Self_Test_Verify, OK);
         Boot_Picker.Tick_Progress;
         if not OK then
            Fail_Boot_UEFI (GOP, Self_Test_Verify, "initrd verification or inflate failed");
            return;
         end if;
         Measure_Artifact (Initrd_Addr, Initrd_Size, "cubit-initrd");

         UEFI.Put ("cubit-boot: initrd ");
         UEFI.Put_U64 (Initrd_Size);
         UEFI.Put (" bytes at ");
         UEFI.Put_Hex64 (Initrd_Addr);
         UEFI.Put_Line ("");
      end if;

      --  BOOT-001.9: Advance BS|NV hardware anti-rollback floor ONLY after all
      --  boot artifacts (kernel, extra module, initrd) have passed SHA-256 checks.
      if Advance_Min_SVN and then Min_Security_Version > 0 then
         declare
            SVN_OK : Boolean := False;
         begin
            UEFI.Write_Min_SVN (Min_Security_Version, SVN_OK);
            if SVN_OK then
               UEFI.Put ("cubit-boot: advanced hardware anti-rollback floor CuBitMinSVN=");
               UEFI.Put_U64 (Unsigned_64 (Min_Security_Version));
               UEFI.Put_Line (" (BS|NV)");
            else
               UEFI.Put_Line ("cubit-boot: WARNING failed to persist CuBitMinSVN");
            end if;
         end;
      end if;

      if Self_Test_Verify then
         UEFI.Put_Line ("CUBIT-BOOT: VERIFY PASS");
         UEFI.Shutdown;
         return;
      end if;

      UEFI.Find_ACPI_RSDP (G_RSDP);
      if G_RSDP.Present then
         UEFI.Put ("cubit-boot: ACPI RSDP ");
         UEFI.Put (if G_RSDP.Is_V2 then "v2" else "v1");
         UEFI.Put (" (");
         UEFI.Put_U64 (Unsigned_64 (G_RSDP.Length));
         UEFI.Put_Line (" bytes)");
      else
         UEFI.Put_Line ("cubit-boot: WARNING no ACPI RSDP found in UEFI ConfigurationTable");
      end if;

      declare
         Hdr_Len : constant Natural := Natural (Unsigned_64'Min (Kernel_Size, 65536));
         Hdr_View : ELF_Loader.Byte_Array (0 .. Hdr_Len - 1)
           with Import, Address => To_Address (Integer_Address (Kernel_Addr));
      begin
         ELF_Loader.Parse_Plan
           (Hdr_View, Kernel_Size, Plan, ELF_St, Arch => Boot_Arch.ELF_Target);
      end;
      if ELF_St /= ELF_Loader.Valid then
         Fail_Boot
           (GOP, Self_Test_Verify,
            "invalid kernel ELF: " & ELF_Loader.Status_Image (ELF_St));
         return;
      end if;

      UEFI.Put ("cubit-boot: kernel ");
      UEFI.Put_U64 (Kernel_Size);
      UEFI.Put (" bytes staged at ");
      UEFI.Put_Hex64 (Kernel_Addr);
      UEFI.Put (" (");
      UEFI.Put_U64 (Unsigned_64 (Plan.Count));
      UEFI.Put (" PT_LOAD, entry=");
      UEFI.Put_Hex64 (Plan.Entry_Virt);
      UEFI.Put_Line (")");

      --  Allocate CuBit_Boot_Info block, bootstrap page tables,
      --  RX trampoline code, and RW trampoline data in the arch staging window.
      UEFI.Allocate_Range_Pages
        (Unsigned_64 (CuBit_Boot_Info.Raw_Block_Pages),
         Min_Staging_Addr, Max_Staging_Addr, Boot_Info_Addr, OK);
      if not OK then
         Fail_Boot_UEFI (GOP, Self_Test_Verify, "allocating CuBit_Boot_Info buffer failed");
         return;
      end if;

      UEFI.Allocate_Range_Pages
        (Boot_Arch.Bootstrap_Page_Table_Pages,
         Min_Staging_Addr, Max_Staging_Addr, PT_Addr, OK);
      if not OK then
         Fail_Boot_UEFI (GOP, Self_Test_Verify, "allocating bootstrap page tables failed");
         return;
      end if;

      UEFI.Allocate_Range_Code_Pages (1, Min_Staging_Addr, Max_Staging_Addr, Tramp_Code, OK);
      if not OK then
         Fail_Boot_UEFI (GOP, Self_Test_Verify, "allocating executable trampoline page failed");
         return;
      end if;

      UEFI.Allocate_Range_Pages (1, Min_Staging_Addr, Max_Staging_Addr, Tramp_Data, OK);
      if not OK then
         Fail_Boot_UEFI (GOP, Self_Test_Verify, "allocating trampoline data page failed");
         return;
      end if;

      if Range_Overlaps_Plan (Kernel_Addr, Kernel_Size, Plan)
        or else Range_Overlaps_Plan (Extra_Addr, Extra_Size, Plan)
        or else Range_Overlaps_Plan (Initrd_Addr, Initrd_Size, Plan)
        or else Range_Overlaps_Plan
          (Boot_Info_Addr, Unsigned_64 (CuBit_Boot_Info.Raw_Block_Pages) * 4096, Plan)
        or else Range_Overlaps_Plan
          (PT_Addr, Boot_Arch.Bootstrap_Page_Table_Pages * 4096, Plan)
        or else Range_Overlaps_Plan (Tramp_Code, 4096, Plan)
        or else Range_Overlaps_Plan (Tramp_Data, 4096, Plan)
      then
         Fail_Boot (GOP, Self_Test_Verify, "staging allocation overlaps kernel PT_LOAD target");
         return;
      end if;

      --  Copy trampoline machine code into the EfiLoaderCode page
      declare
         Code_Len : constant Storage_Count :=
           Storage_Count (To_Integer (Trampoline_End'Address) - To_Integer (Trampoline_Start'Address));
         Src : array (0 .. Code_Len - 1) of Unsigned_8
           with Import, Address => Trampoline_Start'Address;
         Dst : array (0 .. Code_Len - 1) of Unsigned_8
           with Import, Address => To_Address (Integer_Address (Tramp_Code));
      begin
         if Code_Len = 0 or else Code_Len > 4096 then
            Fail_Boot (GOP, Self_Test_Verify, "trampoline code exceeds 4096 bytes");
            return;
         end if;
         for I in Src'Range loop
            Dst (I) := Src (I);
         end loop;

         Boot_Arch.Prepare_Trampoline
           (Tramp_Code      => Tramp_Code,
            Tramp_Code_Size => Unsigned_64 (Code_Len),
            Tramp_Data      => Tramp_Data,
            Entry_Virt      => Plan.Entry_Virt,
            Boot_Magic      => CuBit_Boot_Info.Boot_Magic,
            Boot_Info_Phys  => Boot_Info_Addr,
            PT_Phys         => PT_Addr,
            Plan            => Plan,
            Kernel_Addr     => Kernel_Addr);
      end;

      declare
         Boot_Info : CuBit_Boot_Info.Raw_Block
           with Import, Address => To_Address (Integer_Address (Boot_Info_Addr));
      begin
         CuBit_Boot_Info.Initialize (Boot_Info);

         if Extra_Addr /= 0 and then Extra_Size > 0 then
            CuBit_Boot_Info.Add_Module
              (Boot_Info, Extra_Addr, Extra_Addr + Extra_Size, Extra_Mod_Name, OK);
            if not OK then
               Fail_Boot (GOP, Self_Test_Verify, "recording extra module failed");
               return;
            end if;
         end if;

         if Initrd_Addr /= 0 and then Initrd_Size > 0 then
            CuBit_Boot_Info.Add_Module
              (Boot_Info, Initrd_Addr, Initrd_Addr + Initrd_Size, "init.img", OK);
            if not OK then
               Fail_Boot (GOP, Self_Test_Verify, "recording initrd module failed");
               return;
            end if;
         end if;

         if GOP.Present and then GOP.Framebuffer_Base /= 0
           and then GOP.Width > 0 and then GOP.Height > 0
         then
            declare
               Is_RGBX : constant Boolean := GOP.Pixel_Format = 0;
            begin
               CuBit_Boot_Info.Set_Framebuffer
                 (Block          => Boot_Info,
                  Base           => GOP.Framebuffer_Base,
                  Pitch          => GOP.Pixels_Per_Scan * 4,
                  Width          => GOP.Width,
                  Height         => GOP.Height,
                  Depth          => 32,
                  Red_Position   => (if Is_RGBX then 0 else 16),
                  Red_Size       => 8,
                  Green_Position => 8,
                  Green_Size     => 8,
                  Blue_Position  => (if Is_RGBX then 16 else 0),
                  Blue_Size      => 8);
            end;
         else
            UEFI.Put_Line ("cubit-boot: headless mode (no GOP); no framebuffer passed");
         end if;

         CuBit_Boot_Info.Set_ACPI_RSDP (Boot_Info, G_RSDP, OK);
         if not OK then
            Fail_Boot (GOP, Self_Test_Verify, "recording ACPI RSDP failed");
            return;
         end if;

         if Has_Trust_Anchor then
            CuBit_Boot_Info.Set_Trust_Anchor
              (Block           => Boot_Info,
               Anchor          => Trust_Anchor,
               Embedded        => Trust_Anchor_Emb,
               Manifest_Signed => Manifest_Signed,
               OK              => OK);
            if not OK then
               Fail_Boot (GOP, Self_Test_Verify, "recording boot trust anchor failed");
               return;
            end if;
            if Has_Next_Anchor then
               CuBit_Boot_Info.Set_Next_Trust_Anchor
                 (Block  => Boot_Info,
                  Anchor => Next_Trust_Anchor,
                  OK     => OK);
               if not OK then
                  Fail_Boot (GOP, Self_Test_Verify, "recording next trust anchor failed");
                  return;
               end if;
            end if;
         end if;

         Boot_Arch.Prepare_PreBoot_IOMMU
           (RSDP     => G_RSDP,
            Min_Addr => Min_Staging_Addr,
            Max_Addr => Max_Staging_Addr,
            State    => IOMMU_State);

         Boot_Picker.Show_Status
           (GOP, "Handing off to CuBitOS kernel (" & Boot_Arch.Arch_Label & ")...");
         UEFI.Put ("cubit-boot: exiting UEFI Boot Services and handing off to CuBit (boot_info=");
         UEFI.Put_Hex64 (Boot_Info_Addr);
         UEFI.Put (", pt=");
         UEFI.Put_Hex64 (PT_Addr);
         UEFI.Put (", tramp=");
         UEFI.Put_Hex64 (Tramp_Code);
         UEFI.Put_Line (")...");

         UEFI.Exit_Boot_Services_And_Capture (Boot_Info, OK);
         if not OK then
            Boot_Picker.Show_Error
              (GOP    => GOP,
               Title  => "CuBitOS Boot Error",
               Detail => "ExitBootServices or memory map capture failed",
               Hint   => "Power cycle the machine.");
            loop
               null;
            end loop;
         end if;

         Boot_Arch.Engage_PreBoot_IOMMU (IOMMU_State, IOMMU_OK);

         CuBit_Boot_Info.Finalize
           (Boot_Info,
            Boot_Generation       => Boot_Generation,
            Secure_Boot_On        => Secure_Boot_On,
            Min_Security_Version  => Min_Security_Version,
            PreBoot_DMA_Protected => IOMMU_OK,
            OK                    => OK);

         Boot_Arch.Build_Bootstrap_Page_Tables (PT_Addr, Boot_Info);
         if not OK then
            Boot_Picker.Show_Error
              (GOP    => GOP,
               Title  => "CuBitOS Boot Error",
               Detail => "CuBit_Boot_Info.Finalize failed",
               Hint   => "Power cycle the machine.");
            loop
               null;
            end loop;
         end if;
      end;

      Jump_To_Trampoline (Tramp_Code, Tramp_Data);
   end Launch_Kernel;

   procedure Try_One_Shot_Firmware_Setup (GOP : UEFI.GOP_Info) is
      Deleted   : Boolean := False;
      Supported : Boolean := False;
      Armed     : Boolean := False;
   begin
      if not UEFI.ESP_File_Exists ("\EFI\CUBIT\FWSETUP.REQ") then
         return;
      end if;
      --  Always delete the one-shot marker BEFORE rebooting so we can never
      --  loop into UEFI Setup if the user exits BIOS without changes.
      UEFI.Delete_ESP_File ("\EFI\CUBIT\FWSETUP.REQ", Deleted);
      UEFI.Put ("cubit-boot: one-shot FWSETUP.REQ marker found (deleted=");
      UEFI.Put (if Deleted then "true" else "false");
      UEFI.Put_Line ("); requesting UEFI Firmware Setup...");
      UEFI.Request_Boot_To_FW_UI (Supported, Armed);
      if Supported and then Armed then
         Boot_Picker.Show_Status (GOP, "Restarting into UEFI Setup (BIOS)...");
         UEFI.Put_Line ("cubit-boot: OsIndications BootToFwUI armed; warm-rebooting into UEFI Setup");
         UEFI.Stall_Ms (400);
         UEFI.Warm_Reboot;
      elsif not Supported then
         UEFI.Put_Line ("cubit-boot: firmware does not advertise OsIndications BootToFwUI; continuing boot");
      else
         UEFI.Put_Line ("cubit-boot: SetVariable(OsIndications) failed; continuing boot");
      end if;
   end Try_One_Shot_Firmware_Setup;

   procedure Try_Enroll_Secure_Boot_Keys
     (SB  : in out UEFI.Secure_Boot_Info;
      GOP : UEFI.GOP_Info)
   is
      package TC renames CuBit_Trust_Chains;
      use type Boot_Policy.Embedded_Decode_Status;
      DB_Addr, DB_Size   : Unsigned_64 := 0;
      KEK_Addr, KEK_Size : Unsigned_64 := 0;
      PK_Addr, PK_Size   : Unsigned_64 := 0;
      OK                 : Boolean := False;
      Accepted           : Boolean := False;
      Fpr_Buf            : String (1 .. 128) := [others => ' '];
      Fpr_Len            : Natural := 0;
      Fpr_OK             : Boolean := False;
      Trim_Len           : Natural := 0;
      Computed_Hex       : Storehouse.Hex.Text := [others => '0'];
      PK_Hex             : Storehouse.Hex.Text := [others => '0'];
      Cert_CN            : String (1 .. 64) := [others => ' '];
      Cert_CN_Len        : Natural := 0;
      Cert_OK            : Boolean := False;
      PK_Cert_OK         : Boolean := False;
      KEK_Cert_OK        : Boolean := False;
      Slot_Copy          : Boot_Policy.Embedded_Slot_Bytes_Array;
      Emb                : Boot_Policy.Decoded_Embedded_Anchor;
      Chain              : TC.Trust_Chain := TC.Empty_Chain;
      Add_OK             : Boolean := False;
      Max_Auth_Bytes     : constant Unsigned_64 := 65536;

      procedure Cleanup_Auth_Buffers is
      begin
         if DB_Addr /= 0 then
            UEFI.Free_Pages (DB_Addr, (DB_Size + 4095) / 4096);
         end if;
         if KEK_Addr /= 0 then
            UEFI.Free_Pages (KEK_Addr, (KEK_Size + 4095) / 4096);
         end if;
         if PK_Addr /= 0 then
            UEFI.Free_Pages (PK_Addr, (PK_Size + 4095) / 4096);
         end if;
      end Cleanup_Auth_Buffers;
   begin
      if not (SB.Setup_Mode_Known and then SB.Setup_Mode_On) then
         return;
      end if;
      if not (UEFI.ESP_File_Exists ("\EFI\CUBIT\KEYS\DB.AUT")
              and then UEFI.ESP_File_Exists ("\EFI\CUBIT\KEYS\KEK.AUT")
              and then UEFI.ESP_File_Exists ("\EFI\CUBIT\KEYS\PK.AUT"))
      then
         return;
      end if;

      --  Load staged authenticated variable bundles BEFORE prompting so we
      --  compute the X.509 CA SHA-256 and Subject CN directly from DB.AUT
      --  (never trusting plain-text CA.FPR on the writable ESP).
      UEFI.Read_ESP_File_Allocated
        ("\EFI\CUBIT\KEYS\DB.AUT", Min_Staging_Addr, Max_Staging_Addr, Max_Auth_Bytes, DB_Addr, DB_Size, OK);
      if not OK or else DB_Size = 0 then
         UEFI.Put_Line ("cubit-boot: ERROR reading \EFI\CUBIT\KEYS\DB.AUT; aborting enrollment");
         Boot_Picker.Show_Error (GOP, "Enrollment Failed", "Could not read EFI/CUBIT/KEYS/DB.AUT.");
         UEFI.Stall_Ms (3000);
         return;
      end if;
      UEFI.Read_ESP_File_Allocated
        ("\EFI\CUBIT\KEYS\KEK.AUT", Min_Staging_Addr, Max_Staging_Addr, Max_Auth_Bytes, KEK_Addr, KEK_Size, OK);
      if not OK or else KEK_Size = 0 then
         Cleanup_Auth_Buffers;
         UEFI.Put_Line ("cubit-boot: ERROR reading \EFI\CUBIT\KEYS\KEK.AUT; aborting enrollment");
         Boot_Picker.Show_Error (GOP, "Enrollment Failed", "Could not read EFI/CUBIT/KEYS/KEK.AUT.");
         UEFI.Stall_Ms (3000);
         return;
      end if;
      UEFI.Read_ESP_File_Allocated
        ("\EFI\CUBIT\KEYS\PK.AUT", Min_Staging_Addr, Max_Staging_Addr, Max_Auth_Bytes, PK_Addr, PK_Size, OK);
      if not OK or else PK_Size = 0 then
         Cleanup_Auth_Buffers;
         UEFI.Put_Line ("cubit-boot: ERROR reading \EFI\CUBIT\KEYS\PK.AUT; aborting enrollment");
         Boot_Picker.Show_Error (GOP, "Enrollment Failed", "Could not read EFI/CUBIT/KEYS/PK.AUT.");
         UEFI.Stall_Ms (3000);
         return;
      end if;

      --  Extract X.509 DER cert directly from DB.AUT and hash it with SHA-256
      declare
         DB_Bytes   : constant Boot_Policy.Byte_Array (0 .. Natural (DB_Size) - 1)
           with Import, Address => To_Address (Integer_Address (DB_Addr));
         Cert_First : Natural := 0;
         Cert_Len   : Natural := 0;
      begin
         Boot_Policy.Extract_Auth_X509 (DB_Bytes, Cert_First, Cert_Len, Cert_OK);
         if Cert_OK then
            declare
               Cert_Slice : constant Boot_Policy.Byte_Array (0 .. Cert_Len - 1) :=
                 DB_Bytes (Cert_First .. Cert_First + Cert_Len - 1);
               Hash_Bytes : constant Storehouse.Byte_Array (1 .. Cert_Len)
                 with Import, Address => To_Address (Integer_Address (DB_Addr + Unsigned_64 (Cert_First)));
               Ctx : Storehouse.Hashing.Context;
               Dig : Storehouse.Digest;
            begin
               Storehouse.Hashing.Start (Ctx);
               Storehouse.Hashing.Add (Ctx, Hash_Bytes);
               Storehouse.Hashing.Finish (Ctx, Dig);
               Computed_Hex := Storehouse.Hex.Image (Dig);
               Boot_Policy.Extract_X509_CN (Cert_Slice, Cert_CN, Cert_CN_Len);
            end;
         end if;
      end;

      if not Cert_OK then
         Cleanup_Auth_Buffers;
         UEFI.Put_Line ("cubit-boot: SECURITY REFUSAL: malformed DB.AUT X.509 certificate bundle");
         Boot_Picker.Show_Error (GOP, "Security Refusal", "DB.AUT does not contain a valid X.509 CA certificate.");
         UEFI.Stall_Ms (3000);
         return;
      end if;

      --  BOOT-001.12: Validate KEK.AUT and PK.AUT directly in memory and hash
      --  PK.AUT's actual X.509 DER certificate (never trusting ESP metadata).
      declare
         KEK_Bytes  : constant Boot_Policy.Byte_Array (0 .. Natural (KEK_Size) - 1)
           with Import, Address => To_Address (Integer_Address (KEK_Addr));
         PK_Bytes   : constant Boot_Policy.Byte_Array (0 .. Natural (PK_Size) - 1)
           with Import, Address => To_Address (Integer_Address (PK_Addr));
         KEK_First, KEK_Len : Natural := 0;
         PK_First, PK_Len   : Natural := 0;
      begin
         Boot_Policy.Extract_Auth_X509 (KEK_Bytes, KEK_First, KEK_Len, KEK_Cert_OK);
         Boot_Policy.Extract_Auth_X509 (PK_Bytes, PK_First, PK_Len, PK_Cert_OK);
         if PK_Cert_OK then
            declare
               Hash_Bytes : constant Storehouse.Byte_Array (1 .. PK_Len)
                 with Import, Address => To_Address (Integer_Address (PK_Addr + Unsigned_64 (PK_First)));
               Ctx : Storehouse.Hashing.Context;
               Dig : Storehouse.Digest;
            begin
               Storehouse.Hashing.Start (Ctx);
               Storehouse.Hashing.Add (Ctx, Hash_Bytes);
               Storehouse.Hashing.Finish (Ctx, Dig);
               PK_Hex := Storehouse.Hex.Image (Dig);
            end;
         end if;
      end;

      if not KEK_Cert_OK or else not PK_Cert_OK then
         Cleanup_Auth_Buffers;
         UEFI.Put_Line ("cubit-boot: SECURITY REFUSAL: malformed KEK.AUT or PK.AUT X.509 certificate bundle");
         Boot_Picker.Show_Error
           (GOP, "Security Refusal",
            "KEK.AUT or PK.AUT does not contain a valid X.509 certificate.");
         UEFI.Stall_Ms (3000);
         return;
      end if;

      UEFI.Put ("cubit-boot: verified DB.AUT X.509 SHA-256=");
      UEFI.Put_Line (Computed_Hex);
      UEFI.Put ("cubit-boot: verified PK.AUT X.509 SHA-256=");
      UEFI.Put_Line (PK_Hex);

      --  Cross-check optional CA.FPR against the computed DB.AUT X.509 SHA-256
      if UEFI.ESP_File_Exists ("\EFI\CUBIT\KEYS\CA.FPR") then
         UEFI.Read_ESP_File ("\EFI\CUBIT\KEYS\CA.FPR", Fpr_Buf, Fpr_Len, Fpr_OK);
         if Fpr_OK then
            Trim_Len := Fpr_Len;
            while Trim_Len > 0
              and then (Fpr_Buf (Trim_Len) = ' '
                        or else Fpr_Buf (Trim_Len) = ASCII.LF
                        or else Fpr_Buf (Trim_Len) = ASCII.CR
                        or else Fpr_Buf (Trim_Len) = ASCII.HT)
            loop
               Trim_Len := Trim_Len - 1;
            end loop;
            if Trim_Len = 64 and then Fpr_Buf (1 .. 64) /= Computed_Hex then
               Cleanup_Auth_Buffers;
               UEFI.Put_Line ("cubit-boot: SECURITY REFUSAL: CA.FPR does not match DB.AUT X.509 SHA-256!");
               Boot_Picker.Show_Error
                 (GOP, "Security Refusal",
                  "CA.FPR disagrees with the actual X.509 certificate inside DB.AUT.");
               UEFI.Stall_Ms (3000);
               return;
            end if;
         end if;
      end if;

      --  Inspect embedded Ed25519 anchor inside BOOTX64.EFI to display full chain
      for I in Boot_Policy.Slot_Index loop
         Slot_Copy (I) := Embedded_Anchor_Raw (I);
      end loop;
      Boot_Policy.Decode_Embedded_Anchor (Slot_Copy, Emb);

      --  Build plain-English 3-card Provenance & Trust Chain (TRUST-001.1)
      --  Technical crypto metadata lives in Technical_Line (revealed via 'D').
      Chain.Title := TC.Make_Text ("CuBitOS Startup Trust Chain");
      TC.Append_Link
        (Chain,
         (Role            => TC.Role_Loader,
          Relation        => TC.Rel_None,
          Relation_Detail => TC.Empty_Text,
          Subject         => TC.Make_Text ("CuBitOS Startup Software"),
          Detail_Line     => TC.Make_Text ("Checks your operating system and kernel before starting your computer"),
          Origin_Line     => TC.Empty_Text,
          Technical_Line  =>
            (if Emb.Status = Boot_Policy.Anchor_Present
             then TC.Make_Text (Boot_Arch.EFI_Binary_Name & " v0.4  |  Embedded Ed25519 Kernel Anchor: "
                                & TC.Text_Slice (TC.Format_Key_ID (Emb.Key_ID)))
             else TC.Make_Text (Boot_Arch.EFI_Binary_Name & " v0.4  |  No embedded kernel trust anchor")),
          Verdict         => (if Emb.Status = Boot_Policy.Anchor_Present
                              then TC.Verdict_Trusted
                              else TC.Verdict_Dev_Build)),
         Add_OK);
      TC.Append_Link
        (Chain,
         (Role            => TC.Role_Authority,
          Relation        => TC.Rel_Signed_By,
          Relation_Detail => TC.Make_Text ("RSA-2048 Authenticode"),
          Subject         => TC.Make_Text ("CuBitOS Boot Signing Authority"),
          Detail_Line     => TC.Make_Text ("Certificate fingerprint verified directly from installer (cannot be faked)"),
          Origin_Line     => TC.Make_Text ("Fingerprint: " & TC.Text_Slice (TC.Format_Grouped_Hex (Computed_Hex, 16))),
          Technical_Line  => TC.Make_Text
            ("X.509 CN: "
             & (if Cert_CN_Len > 0 then Cert_CN (1 .. Cert_CN_Len) else "CuBitOS Boot Signing CA")
             & "  |  PK: " & TC.Text_Slice (TC.Format_Grouped_Hex (PK_Hex, 8))),
          Verdict         => TC.Verdict_Trusted),
         Add_OK);
      TC.Append_Link
        (Chain,
         (Role            => TC.Role_Trust_Root,
          Relation        => TC.Rel_Enroll_Into,
          Relation_Detail => TC.Make_Text ("UEFI NVRAM db -> KEK -> PK"),
          Subject         => TC.Make_Text ("Your Computer's Secure Boot"),
          Detail_Line     => TC.Make_Text ("Once you approve and restart, your computer will block untrusted startup software"),
          Origin_Line     => TC.Empty_Text,
          Technical_Line  => TC.Make_Text ("Transitions UEFI SetupMode=on -> User Mode (SecureBoot=on) & reboots"),
          Verdict         => TC.Verdict_Needs_Approval),
         Add_OK);
      pragma Unreferenced (Add_OK);

      UEFI.Put_Line ("cubit-boot: UEFI SetupMode=on with staged key bundle; prompting user for CA enrollment");
      Boot_Picker.Prompt_Secure_Boot_Enroll
        (GOP            => GOP,
         Chain          => Chain,
         CA_Fingerprint => Computed_Hex,
         Accepted       => Accepted);

      if not Accepted then
         Cleanup_Auth_Buffers;
         UEFI.Put_Line ("cubit-boot: user declined Secure Boot CA enrollment; continuing boot");
         return;
      end if;

      Boot_Picker.Show_Status (GOP, "Enrolling CuBit Secure Boot keys (db, KEK, PK) into firmware...");
      UEFI.Put_Line ("cubit-boot: user approved CA enrollment; writing db -> KEK -> PK");

      UEFI.Enroll_Secure_Boot_Variable ("db", Is_Image_DB => True, Data_Addr => DB_Addr, Data_Len => DB_Size, OK => OK);
      if not OK then
         Cleanup_Auth_Buffers;
         UEFI.Put_Line ("cubit-boot: ERROR enrolling db; refusing to write PK");
         Boot_Picker.Show_Error (GOP, "Enrollment Failed", "UEFI firmware rejected db key database update.");
         UEFI.Stall_Ms (3000);
         return;
      end if;
      UEFI.Put_Line ("cubit-boot: enrolled Secure Boot db");

      UEFI.Enroll_Secure_Boot_Variable ("KEK", Is_Image_DB => False, Data_Addr => KEK_Addr, Data_Len => KEK_Size, OK => OK);
      if not OK then
         Cleanup_Auth_Buffers;
         UEFI.Put_Line ("cubit-boot: ERROR enrolling KEK; refusing to write PK");
         Boot_Picker.Show_Error (GOP, "Enrollment Failed", "UEFI firmware rejected KEK update.");
         UEFI.Stall_Ms (3000);
         return;
      end if;
      UEFI.Put_Line ("cubit-boot: enrolled Secure Boot KEK");

      UEFI.Enroll_Secure_Boot_Variable ("PK", Is_Image_DB => False, Data_Addr => PK_Addr, Data_Len => PK_Size, OK => OK);
      if not OK then
         Cleanup_Auth_Buffers;
         UEFI.Put_Line ("cubit-boot: ERROR enrolling PK");
         Boot_Picker.Show_Error (GOP, "Enrollment Failed", "UEFI firmware rejected Platform Key (PK) update.");
         UEFI.Stall_Ms (3000);
         return;
      end if;
      Cleanup_Auth_Buffers;
      UEFI.Put_Line ("cubit-boot: enrolled Secure Boot PK (transitioned to User Mode)");
      UEFI.Query_Secure_Boot (SB);
      UEFI.Put_Line ("CUBIT-BOOT: SECUREBOOT ENROLLED; REBOOTING");
      Boot_Picker.Show_Success
        (GOP,
         "CuBit Secure Boot CA Installed",
         "db, KEK, and PK enrolled successfully. Rebooting into Secure Boot...");
      UEFI.Stall_Ms (1200);
      UEFI.Warm_Reboot;
   end Try_Enroll_Secure_Boot_Keys;

   --  BOOT-001.9: Apply staged KEK-signed UEFI dbx revocation update
   --  (\EFI\CUBIT\KEYS\DBX.AUT) using APPEND_WRITE (works in User Mode under
   --  SecureBoot=on; firmware SMM verifies the KEK signature before applying).
   procedure Try_Apply_DBX_Update (SB : UEFI.Secure_Boot_Info) is
      DBX_Path : constant String := "\EFI\CUBIT\KEYS\DBX.AUT";
      DBX_Addr : Unsigned_64 := 0;
      DBX_Size : Unsigned_64 := 0;
      OK       : Boolean := False;
      Del_OK   : Boolean := False;
   begin
      if not (SB.Secure_Boot_Known and then SB.Secure_Boot_On) then
         return;
      end if;
      if not UEFI.ESP_File_Exists (DBX_Path) then
         return;
      end if;
      UEFI.Read_ESP_File_Allocated
        (DBX_Path, Min_Staging_Addr, Max_Staging_Addr, 65536, DBX_Addr, DBX_Size, OK);
      if not OK or else DBX_Size = 0 then
         UEFI.Put_Line ("cubit-boot: WARNING failed to read \EFI\CUBIT\KEYS\DBX.AUT");
         return;
      end if;
      UEFI.Enroll_Secure_Boot_Variable
        (Name        => "dbx",
         Is_Image_DB => True,
         Data_Addr   => DBX_Addr,
         Data_Len    => DBX_Size,
         OK          => OK,
         Append      => True);
      UEFI.Free_Pages (DBX_Addr, (DBX_Size + 4095) / 4096);
      if OK then
         UEFI.Put_Line ("cubit-boot: applied KEK-signed UEFI dbx revocation update");
         UEFI.Delete_ESP_File (DBX_Path, Del_OK);
      else
         UEFI.Put_Line ("cubit-boot: WARNING UEFI firmware rejected DBX.AUT update");
      end if;
   end Try_Apply_DBX_Update;

   function Entry_Point
     (Image_Handle : UEFI.EFI_Handle;
      System_Table : System.Address) return UEFI.EFI_Status
   is
      GOP         : UEFI.GOP_Info;
      BGRT        : UEFI.BGRT_Info;
      Mem         : UEFI.Memory_Summary;
      SB          : UEFI.Secure_Boot_Info;
      Raw_Len     : Natural := 0;
      Read_OK     : Boolean := False;
      Config      : Boot_Config.Manifest;
      Status      : Boot_Config.Parse_Status;
      State_Len   : Natural := 0;
      State_OK    : Boolean := False;
      State_In    : Boot_State.State_Record;
      State_Out   : Boot_State.State_Record;
      Selected_Gen : Unsigned_32 := 0;
      Decision    : Boot_State.Boot_Decision := Boot_State.Normal_Current;
      Needs_Write : Boolean := False;
      Sel_Idx     : Natural := 0;
      Zero_Hex    : constant Boot_Config.SHA256_Hex := [others => '0'];
      Slot_Copy      : Boot_Policy.Embedded_Slot_Bytes_Array := [others => 0];
      Next_Slot_Copy : Boot_Policy.Embedded_Slot_Bytes_Array := [others => 0];
      Embedded       : Boot_Policy.Decoded_Embedded_Anchor;
      Next_Embedded  : Boot_Policy.Decoded_Embedded_Anchor;
      Emb_KID_OK     : Boolean := False;
      Next_KID_OK    : Boolean := False;
      SB_On          : Boolean := False;
      Policy         : Boot_Policy.Policy_Decision;
      Handoff_TA     : CuBit_Boot_Info.Trust_Anchor_Record := (others => <>);
      Next_Handoff   : CuBit_Boot_Info.Trust_Anchor_Record := (others => <>);
      Has_TA         : Boolean := False;
      Has_Next_TA    : Boolean := False;
      use type Boot_Config.Parse_Status;
      use type Boot_Config.Boot_Mode;
      use type Boot_Policy.Anchor_Source;
      use type Boot_Policy.Embedded_Decode_Status;
      use type Boot_Policy.Policy_Verdict;
      use type Boot_State.Boot_Decision;
   begin
      UEFI.Initialize (Image_Handle, System_Table);
      UEFI.Disable_Watchdog;

      UEFI.Select_GOP_Mode (GOP);
      if GOP.Present and then GOP.Framebuffer_Base /= 0 then
         --  Mute EFI ConOut immediately so firmware text never overwrites the
         --  OEM BGRT logo or our GOP UI; all technical logs continue on COM1.
         UEFI.Set_Console_Muted (True);
      end if;

      UEFI.Find_ACPI_RSDP (G_RSDP);
      Boot_Arch.Configure_Serial (G_RSDP);
      UEFI.Query_BGRT (G_RSDP, BGRT);

      UEFI.Put_Line ("============================================================");
      UEFI.Put_Line ("  cubit-boot v0.4 - Pure Ada/SPARK UEFI Bootloader");
      UEFI.Put_Line ("============================================================");

      if BGRT.Present then
         UEFI.Put ("cubit-boot: ACPI BGRT present (displayed=");
         UEFI.Put (if BGRT.Displayed then "true" else "false");
         UEFI.Put (" pos=");
         UEFI.Put_U64 (Unsigned_64 (BGRT.Offset_X));
         UEFI.Put (",");
         UEFI.Put_U64 (Unsigned_64 (BGRT.Offset_Y));
         UEFI.Put_Line (")");
      end if;

      Try_One_Shot_Firmware_Setup (GOP);
      UEFI.Query_Secure_Boot (SB);
      Try_Enroll_Secure_Boot_Keys (SB, GOP);
      Try_Apply_DBX_Update (SB);
      UEFI.Put ("cubit-boot: SecureBoot=");
      if SB.Secure_Boot_Known then
         UEFI.Put (if SB.Secure_Boot_On then "on" else "off");
      else
         UEFI.Put ("unknown");
      end if;
      UEFI.Put (" SetupMode=");
      if SB.Setup_Mode_Known then
         UEFI.Put_Line (if SB.Setup_Mode_On then "on" else "off");
      else
         UEFI.Put_Line ("unknown");
      end if;

      SB_On := SB.Secure_Boot_Known and then SB.Secure_Boot_On;

      --  Read and validate primary (CBANCH01) and optional next rotation (CBANCH02)
      --  Authenticode-covered embedded Trust Anchor slots.
      for I in Boot_Policy.Slot_Index loop
         Slot_Copy (I)      := Embedded_Anchor_Raw (I);
         Next_Slot_Copy (I) := Next_Anchor_Raw (I);
      end loop;
      Boot_Policy.Decode_Embedded_Anchor (Slot_Copy, Embedded);
      Boot_Policy.Decode_Next_Embedded_Anchor (Next_Slot_Copy, Next_Embedded);
      if Embedded.Status = Boot_Policy.Anchor_Present then
         Emb_KID_OK := Boot_Signature.Compute_Key_ID (Embedded.Ed25519) = Embedded.Key_ID;
         UEFI.Put ("cubit-boot: TrustAnchor=embedded (Ed25519 key_id=");
         UEFI.Put_Hex64 (Embedded.Key_ID);
         UEFI.Put (if Emb_KID_OK then ")" else ", KEY_ID MISMATCH!)");
         UEFI.Put_Line ("");
      elsif Embedded.Status = Boot_Policy.Anchor_Malformed then
         UEFI.Put_Line ("cubit-boot: TrustAnchor=MALFORMED");
      else
         UEFI.Put_Line ("cubit-boot: TrustAnchor=none (unanchored dev build)");
      end if;

      if Next_Embedded.Status = Boot_Policy.Anchor_Present then
         Next_KID_OK := Boot_Signature.Compute_Key_ID (Next_Embedded.Ed25519) = Next_Embedded.Key_ID;
         UEFI.Put ("cubit-boot: NextTrustAnchor=embedded (Ed25519 key_id=");
         UEFI.Put_Hex64 (Next_Embedded.Key_ID);
         UEFI.Put (if Next_KID_OK then ")" else ", KEY_ID MISMATCH!)");
         UEFI.Put_Line ("");
         if not Next_KID_OK then
            Embedded.Status := Boot_Policy.Anchor_Malformed;
         end if;
      elsif Next_Embedded.Status = Boot_Policy.Anchor_Malformed then
         UEFI.Put_Line ("cubit-boot: NextTrustAnchor=MALFORMED");
         Embedded.Status := Boot_Policy.Anchor_Malformed;
      end if;

      if GOP.Present then
         UEFI.Put ("cubit-boot: GOP mode ");
         UEFI.Put_U64 (Unsigned_64 (GOP.Mode_Index));
         UEFI.Put ("/");
         UEFI.Put_U64 (Unsigned_64 (GOP.Max_Mode));
         UEFI.Put (" ");
         UEFI.Put_U64 (Unsigned_64 (GOP.Width));
         UEFI.Put ("x");
         UEFI.Put_U64 (Unsigned_64 (GOP.Height));
         UEFI.Put (" pitch=");
         UEFI.Put_U64 (Unsigned_64 (GOP.Pixels_Per_Scan));
         UEFI.Put (" fmt=");
         UEFI.Put_U64 (Unsigned_64 (GOP.Pixel_Format));
         UEFI.Put (" fb=");
         UEFI.Put_Hex64 (GOP.Framebuffer_Base);
         UEFI.Put_Line ("");
      else
         UEFI.Put_Line ("cubit-boot: GOP absent (headless serial mode)");
      end if;

      UEFI.Query_Memory_Map (Mem);
      if Mem.OK then
         UEFI.Put ("cubit-boot: memory map ");
         UEFI.Put_U64 (Mem.Descriptor_Count);
         UEFI.Put (" descriptors (stride=");
         UEFI.Put_U64 (Mem.Descriptor_Size);
         UEFI.Put ("), usable=");
         UEFI.Put_U64 (Mem.Usable_MiB);
         UEFI.Put_Line (" MiB");
      else
         UEFI.Put_Line ("cubit-boot: ERROR querying UEFI memory map");
         return 16#8000_0000_0000_0001#;
      end if;

      UEFI.Read_ESP_File ("\EFI\CUBIT\BOOT.CCL", G_Config_Raw, Raw_Len, Read_OK);
      declare
         Manifest_Present : constant Boolean := Read_OK and then Raw_Len > 0;
         ESP_Pub_Exists   : constant Boolean := UEFI.ESP_File_Exists ("\EFI\CUBIT\BOOT.PUB");
         ESP_Sig_Exists   : constant Boolean := UEFI.ESP_File_Exists ("\EFI\CUBIT\BOOT.SIG");
         Pub_Raw          : String (1 .. 256) := [others => ' '];
         Sig_Raw          : String (1 .. 256) := [others => ' '];
         Pub_Len          : Natural := 0;
         Sig_Len          : Natural := 0;
         Pub_Read_OK      : Boolean := False;
         Sig_Read_OK      : Boolean := False;
         Pub_Parsed_OK    : Boolean := False;
         Sig_Parsed_OK    : Boolean := False;
         Pub_Key          : Boot_Signature.Public_Key := [others => 0];
         Sig_Val          : Boot_Signature.Signature  := [others => 0];
         Pub_Matches_Emb  : Boolean := False;
         Sig_Valid        : Boolean := False;
         Active_Key       : Boot_Signature.Public_Key := [others => 0];
         Active_Key_ID    : Unsigned_64 := 0;
      begin
         if Manifest_Present then
            UEFI.Put ("cubit-boot: read \EFI\CUBIT\BOOT.CCL (");
            UEFI.Put_U64 (Unsigned_64 (Raw_Len));
            UEFI.Put_Line (" bytes)");
            Measure_Artifact
              (Unsigned_64 (To_Integer (G_Config_Raw'Address)), Unsigned_64 (Raw_Len), "boot.ccl");
         end if;

         if ESP_Pub_Exists then
            UEFI.Read_ESP_File ("\EFI\CUBIT\BOOT.PUB", Pub_Raw, Pub_Len, Pub_Read_OK);
            if Pub_Read_OK and then Pub_Len > 0 then
               Boot_Signature.Decode_Hex_Key (Pub_Raw (1 .. Pub_Len), Pub_Key, Pub_Parsed_OK);
            end if;
         end if;

         if ESP_Sig_Exists then
            UEFI.Read_ESP_File ("\EFI\CUBIT\BOOT.SIG", Sig_Raw, Sig_Len, Sig_Read_OK);
            if Sig_Read_OK and then Sig_Len > 0 then
               Boot_Signature.Decode_Hex_Signature (Sig_Raw (1 .. Sig_Len), Sig_Val, Sig_Parsed_OK);
            end if;
         end if;

         if Embedded.Status = Boot_Policy.Anchor_Present and then Emb_KID_OK then
            if Pub_Parsed_OK then
               Pub_Matches_Emb := Boot_Policy.Keys_Equal (Pub_Key, Embedded.Ed25519)
                 or else (Next_Embedded.Status = Boot_Policy.Anchor_Present
                          and then Next_KID_OK
                          and then Boot_Policy.Keys_Equal (Pub_Key, Next_Embedded.Ed25519));
            end if;
            if Manifest_Present and then Sig_Parsed_OK then
               Sig_Valid := Boot_Signature.Verify_Manifest
                 (G_Config_Raw (1 .. Raw_Len), Sig_Val, Embedded.Ed25519);
               if not Sig_Valid
                 and then Next_Embedded.Status = Boot_Policy.Anchor_Present
                 and then Next_KID_OK
               then
                  Sig_Valid := Boot_Signature.Verify_Manifest
                    (G_Config_Raw (1 .. Raw_Len), Sig_Val, Next_Embedded.Ed25519);
               end if;
            end if;
         elsif Manifest_Present and then Pub_Parsed_OK and then Sig_Parsed_OK then
            Sig_Valid := Boot_Signature.Verify_Manifest
              (G_Config_Raw (1 .. Raw_Len), Sig_Val, Pub_Key);
         end if;

         Policy := Boot_Policy.Evaluate
           (Secure_Boot_On      => SB_On,
            Embedded_Status     => Embedded.Status,
            Embedded_Key_ID_OK  => Emb_KID_OK,
            Manifest_Present    => Manifest_Present,
            ESP_Pub_Exists      => ESP_Pub_Exists,
            ESP_Sig_Exists      => ESP_Sig_Exists,
            ESP_Pub_Parsed_OK   => Pub_Parsed_OK,
            ESP_Sig_Parsed_OK   => Sig_Parsed_OK,
            ESP_Pub_Matches_Emb => Pub_Matches_Emb,
            Signature_Valid     => Sig_Valid);

         if not Boot_Policy.Is_Allowed (Policy.Verdict) then
            UEFI.Put ("cubit-boot: SECURITY REFUSAL: ");
            UEFI.Put_Line (Boot_Policy.Verdict_Message (Policy.Verdict));
            Boot_Picker.Show_Error
              (GOP, "Security Refusal", Boot_Policy.Verdict_Message (Policy.Verdict));
            UEFI.Shutdown;
            return 16#8000_0000_0000_001A#;
         end if;

         if Policy.Verdict = Boot_Policy.Allow_Signed_Boot then
            if Policy.Source = Boot_Policy.Embedded_Anchor then
               Active_Key    := Embedded.Ed25519;
               Active_Key_ID := Embedded.Key_ID;
               UEFI.Put_Line
                 ("cubit-boot: BOOT.CCL Ed25519 signature verified OK against embedded Secure Boot anchor (SPARKTLSCrypto.Ed25519)");
            else
               Active_Key    := Pub_Key;
               Active_Key_ID := Boot_Signature.Compute_Key_ID (Pub_Key);
               UEFI.Put_Line
                 ("cubit-boot: BOOT.CCL Ed25519 signature verified OK (SPARKTLSCrypto.Ed25519)");
            end if;

            Has_TA := True;
            Handoff_TA :=
              (Algorithm => CuBit_Boot_Info.Trust_Alg_Ed25519,
               Key_Bytes => 32,
               Reserved  => 0,
               Key_ID    => Active_Key_ID,
               Key_Data  => [others => 0]);
            for I in 0 .. 31 loop
               Handoff_TA.Key_Data (I) := Active_Key (SPARKNaCl.Index_32 (I));
            end loop;

            if Policy.Source = Boot_Policy.Embedded_Anchor
              and then Next_Embedded.Status = Boot_Policy.Anchor_Present
              and then Next_KID_OK
            then
               Has_Next_TA := True;
               Next_Handoff :=
                 (Algorithm => CuBit_Boot_Info.Trust_Alg_Ed25519,
                  Key_Bytes => 32,
                  Reserved  => 0,
                  Key_ID    => Next_Embedded.Key_ID,
                  Key_Data  => [others => 0]);
               for I in 0 .. 31 loop
                  Next_Handoff.Key_Data (I) := Next_Embedded.Ed25519 (SPARKNaCl.Index_32 (I));
               end loop;
            end if;
         end if;

         if not Manifest_Present then
            UEFI.Put_Line ("cubit-boot: \EFI\CUBIT\BOOT.CCL absent; using default \BOOT\KERNEL + \BOOT\INITRD.IMG");
            Launch_Kernel ("\BOOT\KERNEL", "\BOOT\INITRD.IMG", False,
                           False, Zero_Hex, False, Zero_Hex,
                           False, Zero_Hex, False, Zero_Hex, GOP);
            return 16#8000_0000_0000_000E#;
         end if;
      end;

      Boot_Config.Parse (G_Config_Raw (1 .. Raw_Len), Config, Status);
      if Status /= Boot_Config.Valid then
         UEFI.Put ("cubit-boot: ERROR parsing boot.ccl: ");
         UEFI.Put_Line (Boot_Config.Status_Image (Status));
         if SB_On or else Policy.Embedded_Origin then
            UEFI.Shutdown;
         end if;
         return 16#8000_0000_0000_0002#;
      end if;

      if Config.Video_Width > 0 and then Config.Video_Height > 0 then
         UEFI.Set_GOP_Mode (Config.Video_Width, Config.Video_Height, GOP);
      end if;

      --  Consult atomic generation/rollback state (/EFI/CUBIT/STATE.CCL) if present
      Selected_Gen := Config.Default_Generation;
      UEFI.Read_ESP_File ("\EFI\CUBIT\STATE.CCL", G_State_Raw, State_Len, State_OK);
      if State_OK and then State_Len > 0 then
         Boot_State.Parse (G_State_Raw (1 .. State_Len), State_In, State_OK);
         if State_OK then
            Boot_State.Advance_On_Boot (State_In, State_Out, Selected_Gen, Decision, Needs_Write);
            UEFI.Put ("cubit-boot: rollback state decision=");
            UEFI.Put (Boot_State.Decision_Image (Decision));
            UEFI.Put (" selected=gen-");
            UEFI.Put_U64 (Unsigned_64 (Selected_Gen));
            if Decision = Boot_State.Trying_Pending then
               UEFI.Put (" tries-left=");
               UEFI.Put_U64 (Unsigned_64 (State_Out.Tries));
            elsif Decision = Boot_State.Rolled_Back then
               UEFI.Put (" rolled-back-from=gen-");
               UEFI.Put_U64 (Unsigned_64 (State_Out.Rolled_Back_From));
            end if;
            UEFI.Put_Line ("");

            if Needs_Write then
               declare
                  Out_Len  : Natural := 0;
                  Write_OK : Boolean := False;
               begin
                  Boot_State.Format (State_Out, G_State_Out, Out_Len);
                  UEFI.Write_ESP_File ("\EFI\CUBIT\STATE.CCL", G_State_Out (1 .. Out_Len), Write_OK);
                  if Write_OK then
                     UEFI.Put_Line ("cubit-boot: persisted updated \EFI\CUBIT\STATE.CCL");
                  else
                     UEFI.Put_Line ("cubit-boot: WARNING failed to persist \EFI\CUBIT\STATE.CCL");
                  end if;
               end;
            end if;
         else
            UEFI.Put_Line ("cubit-boot: WARNING invalid \EFI\CUBIT\STATE.CCL; using manifest default");
            Selected_Gen := Config.Default_Generation;
         end if;
      end if;

      if not Boot_Policy.State_Selection_Allowed
          (Enforced     => SB_On or else Policy.Embedded_Origin,
           Selected_Gen => Selected_Gen,
           Min_Gen      => Config.Min_Generation)
      then
         UEFI.Put ("cubit-boot: SECURITY REFUSAL: unsigned STATE.CCL generation gen-");
         UEFI.Put_U64 (Unsigned_64 (Selected_Gen));
         UEFI.Put (" is below signed min-generation gen-");
         UEFI.Put_U64 (Unsigned_64 (Config.Min_Generation));
         UEFI.Put_Line ("; using signed default");
         Selected_Gen := Config.Default_Generation;
         Decision := Boot_State.Normal_Current;
      end if;

      Sel_Idx := Boot_Config.Find_Generation (Config, Selected_Gen);
      if Sel_Idx = 0 then
         UEFI.Put_Line ("cubit-boot: WARNING state generation absent in boot.ccl; falling back to default");
         Selected_Gen := Config.Default_Generation;
         Sel_Idx := Boot_Config.Find_Generation (Config, Selected_Gen);
      end if;

      UEFI.Put ("cubit-boot: manifest mode=");
      UEFI.Put (Boot_Config.Mode_Image (Config.Mode));
      UEFI.Put (" default=gen-");
      UEFI.Put_U64 (Unsigned_64 (Config.Default_Generation));
      UEFI.Put (" timeout=");
      UEFI.Put_U64 (Unsigned_64 (Config.Timeout_Seconds));
      UEFI.Put ("s generations=");
      UEFI.Put_U64 (Unsigned_64 (Config.Count));
      UEFI.Put_Line ("");

      if Sel_Idx in 1 .. Config.Count then
         declare
            Chosen_Idx  : Boot_Config.Generation_Index := Sel_Idx;
            Chosen_Mode : Boot_Config.Boot_Mode := Config.Mode;
         begin
            if UEFI.ESP_File_Exists ("\EFI\CUBIT\PROVISION.CCL") then
               if Boot_Policy.Provision_Override_Allowed (SB_On or else Policy.Embedded_Origin) then
                  UEFI.Put_Line ("cubit-boot: provisioning seed detected (\EFI\CUBIT\PROVISION.CCL)");
                  if Chosen_Mode = Boot_Config.Normal then
                     Chosen_Mode := Boot_Config.Converge;
                  end if;
               else
                  UEFI.Put_Line
                    ("cubit-boot: SECURITY WARNING ignoring unsigned \EFI\CUBIT\PROVISION.CCL under enforced boot");
               end if;
            end if;

            if Config.Timeout_Seconds > 0 then
               Boot_Picker.Run
                 (Config       => Config,
                  Default_Idx  => Sel_Idx,
                  SB           => SB,
                  GOP          => GOP,
                  Rolled_Back  => Decision = Boot_State.Rolled_Back,
                  Selected_Idx => Chosen_Idx,
                  Chosen_Mode  => Chosen_Mode);
               UEFI.Put ("cubit-boot: picker chose gen-");
               UEFI.Put_U64 (Unsigned_64 (Config.Generations (Chosen_Idx).Number));
               UEFI.Put (" mode=");
               UEFI.Put_Line (Boot_Config.Mode_Image (Chosen_Mode));
            elsif GOP.Present and then GOP.Framebuffer_Base /= 0 then
               declare
                  Interrupted : Boolean := False;
               begin
                  Boot_Picker.Begin_Splash
                    (GOP     => GOP,
                     BGRT    => BGRT,
                     Caption => (if Chosen_Mode = Boot_Config.Normal
                                 then "Press Esc for Snapshot Menu"
                                 else "Verifying & loading CuBitOS..."));
                  if Chosen_Mode = Boot_Config.Normal and then not Config.Fast_Boot then
                     Boot_Picker.Poll_Splash_Interrupt (1500, Interrupted);
                     if Interrupted then
                        Config.Timeout_Seconds := 10;
                        Boot_Picker.Run
                          (Config       => Config,
                           Default_Idx  => Sel_Idx,
                           SB           => SB,
                           GOP          => GOP,
                           Rolled_Back  => Decision = Boot_State.Rolled_Back,
                           Selected_Idx => Chosen_Idx,
                           Chosen_Mode  => Chosen_Mode);
                        UEFI.Put ("cubit-boot: picker chose gen-");
                        UEFI.Put_U64 (Unsigned_64 (Config.Generations (Chosen_Idx).Number));
                        UEFI.Put (" mode=");
                        UEFI.Put_Line (Boot_Config.Mode_Image (Chosen_Mode));
                     end if;
                  end if;
               end;
            end if;

            declare
               G                 : Boot_Config.Generation_Entry renames Config.Generations (Chosen_Idx);
               Effective_Digests : constant Boolean :=
                 Config.Require_Digests or else Policy.Force_Require_Digests;
               Enforce_SVN       : constant Boolean :=
                 SB_On or else Policy.Embedded_Origin;
               Cur_Min_SVN       : Unsigned_32 := 0;
               SVN_Found         : Boolean := False;
               Eff_Min_SVN       : Unsigned_32 := 0;
            begin
               UEFI.Read_Min_SVN (Cur_Min_SVN, SVN_Found);
               if SVN_Found then
                  UEFI.Put ("cubit-boot: hardware anti-rollback floor CuBitMinSVN=");
                  UEFI.Put_U64 (Unsigned_64 (Cur_Min_SVN));
                  UEFI.Put_Line (" (BS|NV)");
               end if;
               if not Boot_Policy.SVN_Allowed (Enforce_SVN, G.Security_Version, Cur_Min_SVN) then
                  UEFI.Put ("cubit-boot: SECURITY REFUSAL: ");
                  UEFI.Put (Boot_Policy.Verdict_Message (Boot_Policy.Refuse_Rollback_Violation));
                  UEFI.Put (" (candidate=");
                  UEFI.Put_U64 (Unsigned_64 (G.Security_Version));
                  UEFI.Put (" < floor=");
                  UEFI.Put_U64 (Unsigned_64 (Cur_Min_SVN));
                  UEFI.Put_Line (")");
                  Boot_Picker.Show_Error
                    (GOP, "Security Refusal",
                     Boot_Policy.Verdict_Message (Boot_Policy.Refuse_Rollback_Violation));
                  UEFI.Shutdown;
                  return 16#8000_0000_0000_001A#;
               end if;
               Eff_Min_SVN := Boot_Policy.Next_Min_SVN
                 (Enforced         => Enforce_SVN,
                  Is_Pending_Trial => (Decision = Boot_State.Trying_Pending),
                  Current_Min_SVN  => Cur_Min_SVN,
                  Booted_SVN       => G.Security_Version);

               UEFI.Put ("cubit-boot: selected kernel=");
               UEFI.Put (G.Kernel.Data (1 .. G.Kernel.Length));
               UEFI.Put (" initrd=");
               UEFI.Put (G.Initrd.Data (1 .. G.Initrd.Length));
               if G.Security_Version > 0 then
                  UEFI.Put (" svn=");
                  UEFI.Put_U64 (Unsigned_64 (G.Security_Version));
               end if;
               if G.Label.Length > 0 then
                  UEFI.Put (" label=""");
                  UEFI.Put (G.Label.Data (1 .. G.Label.Length));
                  UEFI.Put ("""");
               end if;
               UEFI.Put_Line ("");

               if Chosen_Mode = Boot_Config.Self_Test then
                  if G.Has_Kernel_SHA256 or else Effective_Digests then
                     Launch_Kernel
                       (G.Kernel.Data (1 .. G.Kernel.Length),
                        G.Initrd.Data (1 .. G.Initrd.Length),
                        Effective_Digests,
                        G.Has_Kernel_SHA256, G.Kernel_SHA256,
                        G.Has_Kernel_Raw_SHA256, G.Kernel_Raw_SHA256,
                        G.Has_Initrd_SHA256, G.Initrd_SHA256,
                        G.Has_Initrd_Raw_SHA256, G.Initrd_Raw_SHA256,
                        GOP,
                        Extra_Mod_Path       => G.Extra_Module_Path.Data (1 .. G.Extra_Module_Path.Length),
                        Extra_Mod_Name       => G.Extra_Module_Name.Data (1 .. G.Extra_Module_Name.Length),
                        Has_Extra_Hash       => G.Has_Extra_SHA256,
                        Extra_Hash_Hex       => G.Extra_SHA256,
                        Boot_Generation      => G.Number,
                        Secure_Boot_On       => SB_On,
                        Has_Trust_Anchor     => Has_TA,
                        Trust_Anchor         => Handoff_TA,
                        Has_Next_Anchor      => Has_Next_TA,
                        Next_Trust_Anchor    => Next_Handoff,
                        Trust_Anchor_Emb     => Policy.Embedded_Origin,
                        Manifest_Signed      => Policy.Manifest_Signed,
                        Min_Security_Version => Eff_Min_SVN,
                        Advance_Min_SVN      => (Eff_Min_SVN > Cur_Min_SVN),
                        Self_Test_Verify     => True);
                     return UEFI.EFI_Success;
                  end if;
                  UEFI.Put_Line ("CUBIT-BOOT: PASS");
                  UEFI.Put_Line ("cubit-boot: self-test complete; shutting down via UEFI ResetSystem");
                  UEFI.Shutdown;
                  return UEFI.EFI_Success;
               end if;

               Launch_Kernel
                 (G.Kernel.Data (1 .. G.Kernel.Length),
                  G.Initrd.Data (1 .. G.Initrd.Length),
                  Effective_Digests,
                  G.Has_Kernel_SHA256, G.Kernel_SHA256,
                  G.Has_Kernel_Raw_SHA256, G.Kernel_Raw_SHA256,
                  G.Has_Initrd_SHA256, G.Initrd_SHA256,
                  G.Has_Initrd_Raw_SHA256, G.Initrd_Raw_SHA256,
                  GOP,
                  Extra_Mod_Path       => G.Extra_Module_Path.Data (1 .. G.Extra_Module_Path.Length),
                  Extra_Mod_Name       => G.Extra_Module_Name.Data (1 .. G.Extra_Module_Name.Length),
                  Has_Extra_Hash       => G.Has_Extra_SHA256,
                  Extra_Hash_Hex       => G.Extra_SHA256,
                  Boot_Generation      => G.Number,
                  Secure_Boot_On       => SB_On,
                  Has_Trust_Anchor     => Has_TA,
                  Trust_Anchor         => Handoff_TA,
                  Has_Next_Anchor      => Has_Next_TA,
                  Next_Trust_Anchor    => Next_Handoff,
                  Trust_Anchor_Emb     => Policy.Embedded_Origin,
                  Manifest_Signed      => Policy.Manifest_Signed,
                  Min_Security_Version => Eff_Min_SVN,
                  Advance_Min_SVN      => (Eff_Min_SVN > Cur_Min_SVN));
            end;
         end;
      end if;

      return 16#8000_0000_0000_0001#;
   end Entry_Point;

end Boot_Main;
