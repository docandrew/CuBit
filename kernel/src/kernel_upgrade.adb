-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- Kernel_Upgrade body (docs/hot-swap-kernel.md).
-------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with Boot_Info;
with Boot_Modules;
with BuddyAllocator;
with Build;
with CuBit_Boot_Info;
with CuBit_Kernel_State_ABI;
with ELF_Loader;
with Kernel_Upgrade_State;
with Mem_mgr;
with Spinlocks;
with TextIO; use TextIO;
with Util;
with VM_Objects;
with x86;

package body Kernel_Upgrade with SPARK_Mode => Off is

    package ABI renames Kernel_Upgrade_ABI;
    package KSA renames CuBit_Kernel_State_ABI;
    package KUS renames Kernel_Upgrade_State;
    use type ABI.Outcome;
    use type ELF_Loader.Status;
    use type KSA.Admission_Verdict;
    use type KUS.Transition_Outcome;
    use type System.Address;
    use type Virtmem.PFN;

    Link_Phys_Base : constant Unsigned_64 := KUS.Link_Phys_Base; -- 16#0010_0000#
    Header_Flag_Dry_Run_Abort : constant Unsigned_32 := 16#0000_0001#;

    -- Trampoline symbols from hotswap_trampoline.asm
    type Asm_Symbol is null record;
    Tramp_Start : Asm_Symbol
      with Import, Convention => C, External_Name => "hotswap_trampoline_start";
    Tramp_Abort : Asm_Symbol
      with Import, Convention => C, External_Name => "hotswap_trampoline_abort";
    Tramp_End   : Asm_Symbol
      with Import, Convention => C, External_Name => "hotswap_trampoline_end";

    procedure Invoke_And_Catch
      (Tramp_Code_Virt : System.Address;
       Tramp_Data_Virt : System.Address)
      with Import, Convention => C, External_Name => "hotswap_invoke_and_catch";

    procedure Call_Abort
      (Tramp_Abort_Virt : System.Address;
       Tramp_Data_Virt  : System.Address)
      with Import, Convention => C, External_Name => "hotswap_call_abort";

    Upgrade_Lock   : Spinlocks.Spinlock;
    Upgrade_State  : KUS.Machine := KUS.Initial_Machine;
    Staged_Order   : BuddyAllocator.Order := 0;

    -- Scratch buffer for ELF_Loader header parsing (bounded <= 64 KiB, static
    -- so we never overflow a kernel stack).
    ELF_Header_Window : constant := 8192;
    ELF_Header_Scratch : ELF_Loader.Byte_Array (0 .. ELF_Header_Window - 1) := [others => 0];
    Resume_Header : KSA.Capsule_Header;
    Resume_Dir    : KSA.Section_Directory (1 .. KSA.Max_Sections);

    -- Capsule scratch size for Slice 2A (32 KiB = Order 3 buddy block).
    Capsule_Order : constant BuddyAllocator.Order := 3;
    Capsule_Bytes : constant := 32768;

    -- Track page-table frames allocated exclusively for Transition PML4 P4[511]
    -- so Layer-1 abort-back frees 100% of them with zero leaks.
    Max_Trans_PT_Frames : constant := 64;
    Trans_PT_Frames : array (1 .. Max_Trans_PT_Frames) of Virtmem.PhysAddress := [others => 0];
    Trans_PT_Count  : Natural := 0;

    procedure Alloc_Trans_PT_Frame (New_Frame : out Virtmem.PhysAddress) is
    begin
        New_Frame := 0;
        if Trans_PT_Count >= Max_Trans_PT_Frames then
            return;
        end if;
        BuddyAllocator.allocFrame (New_Frame);
        if New_Frame /= 0 then
            Trans_PT_Count := Trans_PT_Count + 1;
            Trans_PT_Frames (Trans_PT_Count) := New_Frame;
        end if;
    end Alloc_Trans_PT_Frame;

    procedure Free_All_Trans_PT_Frames is
    begin
        for I in 1 .. Trans_PT_Count loop
            if Trans_PT_Frames (I) /= 0 then
                BuddyAllocator.freeFrame (Trans_PT_Frames (I));
                Trans_PT_Frames (I) := 0;
            end if;
        end loop;
        Trans_PT_Count := 0;
    end Free_All_Trans_PT_Frames;

    procedure Put_U64_At (Base : System.Address; Offset : Storage_Offset; Val : Unsigned_64) is
        Slot : Unsigned_64 with Import, Volatile, Address => Base + Offset;
    begin
        Slot := Val;
    end Put_U64_At;

    procedure Put_U16_At (Base : System.Address; Offset : Storage_Offset; Val : Unsigned_16) is
        Slot : Unsigned_16 with Import, Volatile, Address => Base + Offset;
    begin
        Slot := Val;
    end Put_U16_At;

    function Round_Up_Page (Bytes : Unsigned_64) return Unsigned_64 is
    begin
        if Bytes = 0 then
            return 0;
        end if;
        return ((Bytes - 1) / 4096 + 1) * 4096;
    end Round_Up_Page;

    procedure Stage_Raw_ELF
      (ELF_Virt  : System.Address;
       ELF_Bytes : Unsigned_64;
       Result    : out ABI.Outcome)
    is
        Plan        : ELF_Loader.Load_Plan;
        ELF_Status  : ELF_Loader.Status;
        Copy_Hdr    : Natural;
        Max_End     : Unsigned_64 := Link_Phys_Base;
        Has_Hi_Seg  : Boolean := False;
        Image_Bytes : Unsigned_64;
        Alloc_Ord   : BuddyAllocator.Order;
        New_Virt    : System.Address := System.Null_Address;
        New_Phys    : Virtmem.PhysAddress;
        Trans_Res   : KUS.Transition_Outcome;
        Ignore      : System.Address;
        pragma Unreferenced (Ignore);
    begin
        Result := ABI.Bad_ELF;
        if ELF_Virt = System.Null_Address
          or else ELF_Bytes < 64
          or else ELF_Bytes > Unsigned_64 (ELF_Loader.Max_Kernel_Bytes)
        then
            return;
        end if;

        Copy_Hdr := Natural (Unsigned_64'Min (ELF_Bytes, Unsigned_64 (ELF_Header_Window)));
        for I in 0 .. Copy_Hdr - 1 loop
            declare
                Src_Byte : Unsigned_8 with Import, Address => ELF_Virt + Storage_Offset (I);
            begin
                ELF_Header_Scratch (I) := Src_Byte;
            end;
        end loop;

        ELF_Loader.Parse_Plan
          (Header           => ELF_Header_Scratch (0 .. Copy_Hdr - 1),
           Total_File_Bytes => ELF_Bytes,
           Plan             => Plan,
           Result           => ELF_Status);
        if ELF_Status /= ELF_Loader.Valid then
            println ("hot-swap: ELF_Loader rejected image: " &
                     ELF_Loader.Status_Image (ELF_Status));
            return;
        end if;

        -- Compute physical span of higher-half kernel segments (>= 1 MiB,
        -- ignoring .text_ap at 0x7000 since APs stay in 64-bit long mode).
        for S in 1 .. Plan.Count loop
            declare
                Seg : constant ELF_Loader.Segment_Plan := Plan.Segments (S);
                Seg_End : Unsigned_64;
            begin
                if Seg.Phys_Addr >= Link_Phys_Base then
                    Has_Hi_Seg := True;
                    Seg_End := Seg.Phys_Addr + Seg.Mem_Size;
                    if Seg_End > Max_End then
                        Max_End := Seg_End;
                    end if;
                end if;
            end;
        end loop;

        if not Has_Hi_Seg or else Max_End <= Link_Phys_Base then
            return;
        end if;

        Image_Bytes := Round_Up_Page (Max_End - Link_Phys_Base);
        if Image_Bytes > Unsigned_64 (BuddyAllocator.blockSize (BuddyAllocator.Order'Last)) then
            Result := ABI.Out_Of_Memory;
            return;
        end if;

        Alloc_Ord := BuddyAllocator.getOrder (Storage_Count (Image_Bytes));
        BuddyAllocator.alloc (Alloc_Ord, New_Virt);
        if New_Virt = BuddyAllocator.NO_BLOCK_AVAILABLE then
            Result := ABI.Out_Of_Memory;
            return;
        end if;
        New_Phys := Virtmem.V2P (New_Virt);

        -- Zero entire staged image (covers .bss and page-alignment padding).
        Ignore := Util.memset (New_Virt, 0, Storage_Count (Image_Bytes));

        -- Copy each higher-half PT_LOAD segment into its relocated physical offset.
        for S in 1 .. Plan.Count loop
            declare
                Seg : constant ELF_Loader.Segment_Plan := Plan.Segments (S);
            begin
                if Seg.Phys_Addr >= Link_Phys_Base and then Seg.File_Size > 0 then
                    declare
                        Dst_Off : constant Storage_Offset :=
                          Storage_Offset (Seg.Phys_Addr - Link_Phys_Base);
                        Src_Off : constant Storage_Offset := Storage_Offset (Seg.File_Offset);
                    begin
                        Util.memCopy
                          (dest => New_Virt + Dst_Off,
                           src  => ELF_Virt + Src_Off,
                           len  => Storage_Count (Seg.File_Size));
                    end;
                end if;
            end;
        end loop;

        KUS.Stage
          (M          => Upgrade_State,
           Phys_Base  => Unsigned_64 (New_Phys),
           Size_Bytes => Image_Bytes,
           Entry_Virt => Plan.Entry_Virt,
           Outcome    => Trans_Res);
        if Trans_Res /= KUS.OK then
            BuddyAllocator.free (Alloc_Ord, New_Virt);
            Result := ABI.Invalid_Phase;
            return;
        end if;

        Staged_Order := Alloc_Ord;
        print ("hot-swap: staged candidate ELF at phys ");
        print (New_Phys);
        print (" size ");
        print (Image_Bytes);
        print (" delta ");
        print (Upgrade_State.Staged_Phys_Delta);
        print (" entry ");
        println (Plan.Entry_Virt);
        Result := ABI.OK;
    end Stage_Raw_ELF;

    procedure Abort_Staged (Result : out ABI.Outcome) is
        Rel_Base, Rel_Size : Unsigned_64;
        Trans_Res : KUS.Transition_Outcome;
    begin
        KUS.Abort_Stage (Upgrade_State, Rel_Base, Rel_Size, Trans_Res);
        if Trans_Res /= KUS.OK then
            Result := ABI.Invalid_Phase;
            return;
        end if;
        if Rel_Base /= 0 then
            BuddyAllocator.free (Staged_Order, Virtmem.P2Va (Virtmem.PhysAddress (Rel_Base)));
            Staged_Order := 0;
        end if;
        Result := ABI.OK;
    end Abort_Staged;

    procedure Commit_Staged
      (Dry_Run_Abort : Boolean;
       Result        : out ABI.Outcome)
    is
        procedure mapPageTrans is new Virtmem.mapPage (Alloc_Trans_PT_Frame);

        Trans_Res       : KUS.Transition_Outcome;
        Tramp_Code_Phys : Virtmem.PhysAddress := 0;
        Tramp_Data_Phys : Virtmem.PhysAddress := 0;
        Trans_P4_Phys   : Virtmem.PhysAddress := 0;
        Capsule_Virt    : System.Address := System.Null_Address;
        Capsule_Phys    : Virtmem.PhysAddress := 0;
        Tramp_Bytes     : constant Natural :=
          Natural (To_Integer (Tramp_End'Address) - To_Integer (Tramp_Start'Address));
        Abort_Offset    : constant Unsigned_64 :=
          Unsigned_64 (To_Integer (Tramp_Abort'Address) - To_Integer (Tramp_Start'Address));
        Map_OK          : Boolean := False;
        Ignore          : System.Address;
        pragma Unreferenced (Ignore);

        procedure Cleanup_Cutover_Resources is
        begin
            Mem_mgr.unmapHotswapTrampoline;
            Free_All_Trans_PT_Frames;
            if Trans_P4_Phys /= 0 then
                BuddyAllocator.freeFrame (Trans_P4_Phys);
                Trans_P4_Phys := 0;
            end if;
            if Capsule_Virt /= System.Null_Address then
                BuddyAllocator.free (Capsule_Order, Capsule_Virt);
                Capsule_Virt := System.Null_Address;
            end if;
            if Tramp_Code_Phys /= 0 then
                BuddyAllocator.freeFrame (Tramp_Code_Phys);
                Tramp_Code_Phys := 0;
            end if;
            if Tramp_Data_Phys /= 0 then
                BuddyAllocator.freeFrame (Tramp_Data_Phys);
                Tramp_Data_Phys := 0;
            end if;
        end Cleanup_Cutover_Resources;
    begin
        if VM_Objects.Has_Live_VMs then
            Result := ABI.VM_Active;
            return;
        end if;

        KUS.Begin_Quiesce (Upgrade_State, Trans_Res);
        if Trans_Res /= KUS.OK then
            Result := ABI.Invalid_Phase;
            return;
        end if;

        if Tramp_Bytes = 0 or else Tramp_Bytes > Virtmem.PAGE_SIZE then
            KUS.Abort_Pre_Resume (Upgrade_State, Trans_Res);
            Result := ABI.Malformed;
            return;
        end if;

        -- Allocate W^X trampoline pages, Transition PML4, and Capsule buffer.
        BuddyAllocator.allocFrame (Tramp_Code_Phys);
        BuddyAllocator.allocFrame (Tramp_Data_Phys);
        BuddyAllocator.allocFrame (Trans_P4_Phys);
        BuddyAllocator.alloc (Capsule_Order, Capsule_Virt);
        if Tramp_Code_Phys = 0 or else Tramp_Data_Phys = 0
          or else Trans_P4_Phys = 0 or else Capsule_Virt = BuddyAllocator.NO_BLOCK_AVAILABLE
        then
            Cleanup_Cutover_Resources;
            KUS.Abort_Pre_Resume (Upgrade_State, Trans_Res);
            Result := ABI.Out_Of_Memory;
            return;
        end if;

        Capsule_Phys := Virtmem.V2P (Capsule_Virt);
        Ignore := Util.memset (Virtmem.P2Va (Tramp_Code_Phys), 0, Virtmem.PAGE_SIZE);
        Ignore := Util.memset (Virtmem.P2Va (Tramp_Data_Phys), 0, Virtmem.PAGE_SIZE);
        Ignore := Util.memset (Virtmem.P2Va (Trans_P4_Phys), 0, Virtmem.PAGE_SIZE);
        Ignore := Util.memset (Capsule_Virt, 0, Capsule_Bytes);

        -- Copy position-independent W^X trampoline code into Tramp_Code_Phys.
        Util.memCopy
          (dest => Virtmem.P2Va (Tramp_Code_Phys),
           src  => Tramp_Start'Address,
           len  => Storage_Count (Tramp_Bytes));

        -- Map W^X trampoline at P4[508] in active kernelP4 first.
        Mem_mgr.mapHotswapTrampoline (Tramp_Code_Phys, Tramp_Data_Phys, Map_OK);
        if not Map_OK then
            Cleanup_Cutover_Resources;
            KUS.Abort_Pre_Resume (Upgrade_State, Trans_Res);
            Result := ABI.Out_Of_Memory;
            return;
        end if;

        -- Build Transition PML4:
        --   1. Copy full linear map P4[256..507] from active kernelP4.
        --   2. Share P4[508] (W^X trampoline at 0xFFFF_FE00_0000_0000..1FFF).
        --   3. Map new kernel image at KERNEL_START_VIRT -> Staged_Phys_Base
        --      (RWX during short transition before new Mem_mgr builds W^X).
        Trans_PT_Count := 0;
        declare
            Trans_P4 : Virtmem.P4 with Import, Address => Virtmem.P2Va (Trans_P4_Phys);
            Old_P4   : Virtmem.P4 with Import, Address => Virtmem.P2Va (Mem_mgr.kernelRoot);
            Pages    : constant Unsigned_64 := Upgrade_State.Staged_Bytes / Virtmem.PAGE_SIZE;
            -- Present | Writable (NX=0) for early boot.asm + adainit before new Mem_mgr.
            Trans_Kernel_Flags : constant Unsigned_64 := Virtmem.PG_PRESENT + Virtmem.PG_WRITABLE;
            Page_OK  : Boolean := True;
        begin
            Mem_mgr.copyLinearEntriesInto (Trans_P4);
            Trans_P4 (Mem_mgr.HOTSWAP_TRAMP_P4_INDEX) := Old_P4 (Mem_mgr.HOTSWAP_TRAMP_P4_INDEX);

            for P in Unsigned_64 range 0 .. Pages - 1 loop
                declare
                    Phys : constant Virtmem.PhysAddress :=
                      Virtmem.PhysAddress (Upgrade_State.Staged_Phys_Base + P * Virtmem.PAGE_SIZE);
                    Virt : constant Virtmem.VirtAddress :=
                      Virtmem.KERNEL_BASE + Virtmem.VirtAddress (Link_Phys_Base + P * Virtmem.PAGE_SIZE);
                begin
                    mapPageTrans (Phys, Virt, Trans_Kernel_Flags, Trans_P4, Page_OK);
                    exit when not Page_OK;
                end;
            end loop;

            if not Page_OK then
                Cleanup_Cutover_Resources;
                KUS.Abort_Pre_Resume (Upgrade_State, Trans_Res);
                Result := ABI.Out_Of_Memory;
                return;
            end if;
        end;

        -- Serialize CuBit_Kernel_State_ABI capsule header + Slice 2A section directory.
        declare
            Buf    : KSA.Byte_Buffer (0 .. Capsule_Bytes - 1)
              with Import, Address => Capsule_Virt;
            Header : KSA.Capsule_Header;
            Sec_Boot : KSA.Section_Entry;
            Dir_End  : constant Unsigned_64 := KSA.Header_Bytes + KSA.Section_Entry_Bytes;
        begin
            Header.Magic                 := KSA.Capsule_Magic;
            Header.ABI_Major_Ver         := KSA.ABI_Major;
            Header.ABI_Minor_Ver         := KSA.ABI_Minor;
            Header.Header_Flags          := (if Dry_Run_Abort then Header_Flag_Dry_Run_Abort else 0);
            Header.Mode                  := KSA.Mode_Hot_Swap;
            Header.Digest_Alg            := KSA.Digest_Alg_SHA384;
            Header.Section_Count         := 1;
            Header.Dir_Offset            := KSA.Header_Bytes;
            Header.Total_Bytes           := Dir_End + 64;
            Header.Swap_Generation       := Upgrade_State.Swap_Generation;
            Header.Old_Kernel_Phys_Base  :=
              Unsigned_64 (Virtmem.K2P (To_Integer (Virtmem.KERNEL_START_VIRT'Address)));
            Header.Old_Kernel_Bytes      :=
              Unsigned_64 (To_Integer (Virtmem.KERNEL_END_VIRT'Address)
                           - To_Integer (Virtmem.KERNEL_START_VIRT'Address));
            Header.New_Kernel_Phys_Base  := Upgrade_State.Staged_Phys_Base;
            Header.New_Kernel_Bytes      := Upgrade_State.Staged_Bytes;
            Header.New_Kernel_Phys_Delta := Upgrade_State.Staged_Phys_Delta;
            Header.Trampoline_Code_Phys  := Unsigned_64 (Tramp_Code_Phys);
            Header.Trampoline_Data_Phys  := Unsigned_64 (Tramp_Data_Phys);
            Header.Abort_Back_Entry_Virt :=
              Unsigned_64 (Mem_mgr.HOTSWAP_TRAMP_CODE_VIRT) + Abort_Offset;
            Header.Abort_Back_CR3        := Unsigned_64 (Mem_mgr.kernelRoot);

            Sec_Boot :=
              (Kind         => KSA.Sec_Platform_Boot,
               Version      => KSA.Section_Version_V1,
               Flags        => KSA.Section_Flag_Mandatory,
               Byte_Offset  => Dir_End,
               Byte_Length  => 64,
               Record_Count => 1);

            KSA.Encode_Header (Header, Buf);
            KSA.Encode_Section_Entry (Sec_Boot, Buf, KSA.Header_Bytes);
            -- Payload: old kernel swap generation + old phys base marker
            KSA.Put_U64 (Buf, Natural (Dir_End),     Upgrade_State.Swap_Generation);
            KSA.Put_U64 (Buf, Natural (Dir_End) + 8, Header.Old_Kernel_Phys_Base);
        end;

        -- Populate Tramp_Data page (matches hotswap_trampoline.asm offsets).
        declare
            TD : constant System.Address := Virtmem.P2Va (Tramp_Data_Phys);
            Tramp_GDT_Virt : constant Unsigned_64 :=
              Unsigned_64 (Mem_mgr.HOTSWAP_TRAMP_DATA_VIRT) + 16#080#;
        begin
            Put_U64_At (TD, 16#000#, Unsigned_64 (Trans_P4_Phys));
            Put_U64_At (TD, 16#008#, Upgrade_State.Staged_Entry_Virt);
            Put_U64_At (TD, 16#010#, CuBit_Boot_Info.Hot_Swap_Magic);
            Put_U64_At (TD, 16#018#, Unsigned_64 (Capsule_Phys));
            Put_U64_At (TD, 16#020#, Upgrade_State.Staged_Phys_Delta);
            Put_U64_At (TD, 16#028#, Unsigned_64 (Mem_mgr.kernelRoot));
            -- Clean 64-bit GDT at +0x080: null(0x00), code64(0x08), data64(0x10)
            Put_U64_At (TD, 16#080#, 0);
            Put_U64_At (TD, 16#088#, 16#0020_9A00_0000_0000#);
            Put_U64_At (TD, 16#090#, 16#0000_9200_0000_0000#);
            -- GDTR at +0x0A0: dw 23; dq Tramp_GDT_Virt
            Put_U16_At (TD, 16#0A0#, 23);
            Put_U64_At (TD, 16#0A2#, Tramp_GDT_Virt);
        end;

        KUS.Begin_Cutover (Upgrade_State, Trans_Res);
        if Trans_Res /= KUS.OK then
            Cleanup_Cutover_Resources;
            KUS.Abort_Pre_Resume (Upgrade_State, Trans_Res);
            Result := ABI.Invalid_Phase;
            return;
        end if;

        println ("hot-swap: jumping through W^X trampoline into relocated kernel...");
        Invoke_And_Catch
          (Tramp_Code_Virt => To_Address (Mem_mgr.HOTSWAP_TRAMP_CODE_VIRT),
           Tramp_Data_Virt => To_Address (Mem_mgr.HOTSWAP_TRAMP_DATA_VIRT));

        -- If execution returns here, the new kernel executed Layer-1 Phase-A
        -- abort-back and restored Old_CR3 / GDTR / IDTR / GS_BASE cleanly!
        Cleanup_Cutover_Resources;
        KUS.Abort_Pre_Resume (Upgrade_State, Trans_Res);
        println ("hot-swap: Layer-1 abort-back landed cleanly in old kernel!");
        Result := (if Dry_Run_Abort then ABI.OK else ABI.Rehydration_Aborted);
    end Commit_Staged;

    ---------------------------------------------------------------------------
    -- Resume_From_Capsule (executed inside NEW kernel on CUBITH01 entry!)
    -- NOTE: Runs BEFORE PerCPUData.setup / SS_Init, so NEVER use '&' string
    -- concatenation (secondary stack) or spinlocks during Phase A!
    ---------------------------------------------------------------------------
    procedure Resume_From_Capsule (Capsule_Phys : Virtmem.PhysAddress) is
        Buf       : KSA.Byte_Buffer (0 .. Capsule_Bytes - 1)
          with Import, Address => Virtmem.P2Va (Capsule_Phys);
        Sec_Total : Natural := 0;
        Verdict   : KSA.Admission_Verdict;
        Expected_Text_Start : constant Virtmem.PhysAddress :=
          Virtmem.K2P (To_Integer (Virtmem.stext'Address));
        Round_Trip_Virt     : constant Virtmem.VirtAddress :=
          Virtmem.P2K (Expected_Text_Start);
    begin
        println;
        println ("HOT-SWAP: entered relocated kernel (CUBITH01)!");
        print ("HOT-SWAP: Build Source Hash: ");
        println (Build.HASH);
        print ("HOT-SWAP: Kernel_Log_Records=");
        printdln (Unsigned_32 (Build.Kernel_Log_Records));
        print ("HOT-SWAP: Kernel_Phys_Delta: ");
        println (Virtmem.Kernel_Phys_Delta);
        print ("HOT-SWAP: stext phys (K2P):  ");
        println (Expected_Text_Start);
        print ("HOT-SWAP: P2K round-trip:    ");
        println (Round_Trip_Virt);

        -- Phase A: pure structural capsule admission via SPARK-proved codec
        -- (zero mutation of shared physical structures; abort-back safe).
        KSA.Admit_Capsule_Structure (Buf, Resume_Header, Resume_Dir, Sec_Total, Verdict);

        if Verdict /= KSA.Admitted then
            println ("HOT-SWAP: Phase-A capsule admission FAILED; aborting back");
            if Resume_Header.Abort_Back_Entry_Virt /= 0 then
                Call_Abort
                  (Tramp_Abort_Virt => To_Address (Integer_Address (Resume_Header.Abort_Back_Entry_Virt)),
                   Tramp_Data_Virt  => To_Address (Mem_mgr.HOTSWAP_TRAMP_DATA_VIRT));
            end if;
            loop
                x86.cli;
                x86.halt;
            end loop;
        end if;

        print ("HOT-SWAP: Phase-A capsule ADMITTED! sections=");
        printd (Unsigned_32 (Sec_Total));
        print (" new_phys=");
        print (Resume_Header.New_Kernel_Phys_Base);
        print (" old_phys=");
        println (Resume_Header.Old_Kernel_Phys_Base);

        -- Verify K2P/P2K relocation math matches Resume_Header.New_Kernel_Phys_Base!
        if Unsigned_64 (Expected_Text_Start) /= Resume_Header.New_Kernel_Phys_Base
          or else Round_Trip_Virt /= To_Integer (Virtmem.stext'Address)
          or else Mem_mgr.kernelTextPages'First /= Virtmem.addrToPFN (Expected_Text_Start)
        then
            println ("HOT-SWAP: relocation self-check MISMATCH; aborting back");
            Call_Abort
              (Tramp_Abort_Virt => To_Address (Integer_Address (Resume_Header.Abort_Back_Entry_Virt)),
               Tramp_Data_Virt  => To_Address (Mem_mgr.HOTSWAP_TRAMP_DATA_VIRT));
        end if;

        println ("HOT-SWAP: relocation & Mem_mgr elaboration K2P self-check PASS!");

        if (Resume_Header.Header_Flags and Header_Flag_Dry_Run_Abort) /= 0 then
            println ("HOT-SWAP: dry-run flag set -> triggering Layer-1 abort-back to old kernel");
            Call_Abort
              (Tramp_Abort_Virt => To_Address (Integer_Address (Resume_Header.Abort_Back_Entry_Virt)),
               Tramp_Data_Virt  => To_Address (Mem_mgr.HOTSWAP_TRAMP_DATA_VIRT));
        end if;

        -- Slice 2B forward rehydration continues here; for now abort back safely.
        println ("HOT-SWAP: Phase-B rehydration not yet wired -> aborting back safely");
        Call_Abort
          (Tramp_Abort_Virt => To_Address (Integer_Address (Resume_Header.Abort_Back_Entry_Virt)),
           Tramp_Data_Virt  => To_Address (Mem_mgr.HOTSWAP_TRAMP_DATA_VIRT));
    end Resume_From_Capsule;

    ---------------------------------------------------------------------------
    -- Boot-module self-test probe ("hotswap-next-kernel")
    ---------------------------------------------------------------------------
    procedure Run_Boot_Probe_If_Present is
        Target_Name : constant String := "hotswap-next-kernel";
        Found_Idx   : Natural := 0;
    begin
        for I in 1 .. Boot_Info.Boot_Module_Count loop
            declare
                Item : constant Boot_Modules.Image := Boot_Info.Boot_Module (I);
            begin
                if Item.Name.Length = Target_Name'Length
                  and then Item.Name.Text (1 .. Item.Name.Length) = Target_Name
                then
                    Found_Idx := I;
                    exit;
                end if;
            end;
        end loop;

        if Found_Idx = 0 then
            return;
        end if;

        declare
            Item : constant Boot_Modules.Image := Boot_Info.Boot_Module (Found_Idx);
            Len  : constant Unsigned_64 := Unsigned_64 (Item.Limit - Item.First);
            Res  : ABI.Outcome;
        begin
            println ("HOT-SWAP PROBE: found boot module 'hotswap-next-kernel'");
            Stage_Raw_ELF (Virtmem.P2Va (Virtmem.PhysAddress (Item.First)), Len, Res);
            if Res /= ABI.OK then
                println ("HOT-SWAP PROBE: Stage FAILED");
                return;
            end if;
            Commit_Staged (Dry_Run_Abort => True, Result => Res);
            if Res /= ABI.OK then
                println ("HOT-SWAP PROBE: Commit dry-run FAILED");
            else
                println ("HOT-SWAP PROBE: Stage -> W^X Cutover -> Relocated Kernel B -> Layer-1 Abort-Back PASS!");
            end if;
            Abort_Staged (Res);
        end;
    end Run_Boot_Probe_If_Present;

    ---------------------------------------------------------------------------
    -- CAP_KERNEL_UPGRADE Kernel_Object_Calls handler
    ---------------------------------------------------------------------------
    procedure Call
      (Caller   : Process.ProcessID;
       Readable : Boolean;
       Writable : Boolean;
       Request  : Process.Message;
       Reply    : out Process.Message)
    is
        pragma Unreferenced (Caller);

        procedure Answer (O : ABI.Outcome; W1, W2, W3 : Unsigned_64 := 0) is
        begin
            Reply := Process.NULL_MESSAGE;
            Reply.tag.label := Request.tag.label;
            Reply.tag.length := 4;
            Reply.words := [ABI.Outcome_Word (O), W1, W2, W3];
        end Answer;
    begin
        if Request.tag.label = ABI.Label_Of (ABI.Query_Status) then
            if not Readable then
                Answer (ABI.Not_Permitted);
                return;
            end if;
            Spinlocks.enterCriticalSection (Upgrade_Lock);
            declare
                Gen : constant Unsigned_64 := Upgrade_State.Swap_Generation;
                Ph  : constant Unsigned_64 :=
                  Unsigned_64 (KUS.Upgrade_Phase'Pos (Upgrade_State.Phase));
                ABI_Pack : constant Unsigned_64 :=
                  Shift_Left (Unsigned_64 (KSA.ABI_Major), 16)
                  or Unsigned_64 (KSA.ABI_Minor);
            begin
                Spinlocks.exitCriticalSection (Upgrade_Lock);
                Answer (ABI.OK, Gen, Ph, ABI_Pack);
            end;

        elsif Request.tag.label = ABI.Label_Of (ABI.Abort_Stage) then
            if not Writable then
                Answer (ABI.Not_Permitted);
                return;
            end if;
            declare
                Res : ABI.Outcome;
            begin
                Spinlocks.enterCriticalSection (Upgrade_Lock);
                Abort_Staged (Res);
                Spinlocks.exitCriticalSection (Upgrade_Lock);
                Answer (Res);
            end;

        elsif Request.tag.label = ABI.Label_Of (ABI.Confirm_Healthy) then
            if not Writable then
                Answer (ABI.Not_Permitted);
                return;
            end if;
            declare
                Reclaim_Old   : Boolean;
                Reclaim_Base  : Unsigned_64;
                Reclaim_Bytes : Unsigned_64;
                Trans_Res     : KUS.Transition_Outcome;
            begin
                Spinlocks.enterCriticalSection (Upgrade_Lock);
                KUS.Confirm_Healthy
                  (M             => Upgrade_State,
                   Generation    => Request.words (ABI.Confirm_Gen_Word),
                   Reclaim_Old   => Reclaim_Old,
                   Reclaim_Base  => Reclaim_Base,
                   Reclaim_Bytes => Reclaim_Bytes,
                   Outcome       => Trans_Res);
                Spinlocks.exitCriticalSection (Upgrade_Lock);
                if Trans_Res = KUS.OK then
                    Answer (ABI.OK, (if Reclaim_Old then 1 else 0), Reclaim_Base, Reclaim_Bytes);
                elsif Trans_Res = KUS.Generation_Mismatch then
                    Answer (ABI.Generation_Mismatch);
                else
                    Answer (ABI.Invalid_Phase);
                end if;
            end;

        elsif Request.tag.label = ABI.Label_Of (ABI.Stage)
          or else Request.tag.label = ABI.Label_Of (ABI.Commit)
        then
            if not Writable then
                Answer (ABI.Not_Permitted);
                return;
            end if;
            -- CAP_MEMORY userspace Stage/Commit wired in Slice 2B/5.
            Answer (ABI.Not_Yet);

        else
            Answer (ABI.Unknown_Operation);
        end if;
    end Call;

end Kernel_Upgrade;
