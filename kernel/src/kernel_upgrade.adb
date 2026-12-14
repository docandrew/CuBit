-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- Kernel_Upgrade body (docs/hot-swap-kernel.md).
-------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;
with acpi;
with Boot_Info;
with Boot_Modules;
with Boot_Timeline;
with BuddyAllocator;
with Build;
with Clock_Page;
with CPU_Parking;
with Cpu_Times_Page;
with CuBit_Boot_Info;
with CuBit_Kernel_State_ABI;
with Debug_Sessions;
with Device_Interrupts;
with Device_Memory_Diagnostics;
with DMA_Remapping;
with TPM2_Driver;
with ELF_Loader;
with Hotswap_Continuations;
with Hotswap_Quiesce;
with Hotswap_Watchdog;
with Image_Shares;
with Interrupt_Lines;
with Interrupts;
with IPI;
with Kernel_Crypto;
with Kernel_Identity_ABI;
with Kernel_Log_Mapping;
with Kernel_Log_Publication;
with Kernel_Note;
with Kernel_Signature_ABI;
with Kernel_Upgrade_State;
with SPARKNaCl;
with Kernel_Window;
with Mem_mgr;
with Memory_Accounting;
with Modules;
with PerCPUData;
with Physical_Range_Map;
with Platform_Pool;
with Process.Created_Endpoints;
with Process.DMA;
with Process.Domains;
with Process.Memory_Objects;
with Process.Notifications;
with Process.Owned_Memory;
with Process.Queues;
with Process.Reports;
with Process.Wait_Timers;
with Process_Pool;
with Publication_Pages;
with Spinlocks;
with StoragePools;
with System_Publications;
with TextIO; use TextIO;
with Time;
with TLB_Context;
with TLB_Shootdown;
with Util;
with VM_Objects;
with x86;

package body Kernel_Upgrade with SPARK_Mode => Off is

    package ABI renames Kernel_Upgrade_ABI;
    package KIA renames Kernel_Identity_ABI;
    package KSA renames CuBit_Kernel_State_ABI;
    package KUS renames Kernel_Upgrade_State;
    use type ABI.Outcome;
    use type ELF_Loader.Status;
    use type KSA.Admission_Verdict;
    use type KUS.Transition_Outcome;
    use type KUS.Upgrade_Phase;
    use type System.Address;
    use type Virtmem.PFN;

    Link_Phys_Base : constant Unsigned_64 := KUS.Link_Phys_Base; -- 16#0010_0000#
    Header_Flag_Dry_Run_Abort       : constant Unsigned_32 := 16#0000_0001#;
    Header_Flag_Early_Boot_Takeover : constant Unsigned_32 := 16#0000_0002#;
    Header_Flag_Live_Takeover       : constant Unsigned_32 := 16#0000_0004#;

    -- Early-boot SEC_PUBLICATIONS wire payload (64 bytes, 8 x U64)
    Early_Publications_Bytes : constant Unsigned_64 := 64;

    -- Trampoline symbols from hotswap_trampoline.asm
    type Asm_Symbol is null record;
    Tramp_Start   : Asm_Symbol
      with Import, Convention => C, External_Name => "hotswap_trampoline_start";
    Tramp_Abort   : Asm_Symbol
      with Import, Convention => C, External_Name => "hotswap_trampoline_abort";
    Tramp_AP_Park : Asm_Symbol
      with Import, Convention => C, External_Name => "hotswap_trampoline_ap_park";
    Tramp_End     : Asm_Symbol
      with Import, Convention => C, External_Name => "hotswap_trampoline_end";
    AP_Resume_Stub : Asm_Symbol
      with Import, Convention => C, External_Name => "hotswap_ap_resume_stub";

    procedure Invoke_And_Catch
      (Tramp_Code_Virt : System.Address;
       Tramp_Data_Virt : System.Address)
      with Import, Convention => C, External_Name => "hotswap_invoke_and_catch";

    procedure Call_Abort
      (Tramp_Abort_Virt : System.Address;
       Tramp_Data_Virt  : System.Address)
      with Import, Convention => C, External_Name => "hotswap_call_abort";

    Upgrade_Lock          : Spinlocks.Spinlock;
    Upgrade_State         : KUS.Machine := KUS.Initial_Machine;
    Staged_Order          : BuddyAllocator.Order := 0;
    Running_Kernel_Bytes  : Unsigned_64 := 0;
    Live_Probe_Armed      : Boolean := False;
    Live_Commit_Armed       : Boolean     := False;
    Live_Commit_Watchdog_Ms : Unsigned_32 := 15_000;
    AP_Schedule_Gate_Open : Boolean := False with Atomic;

    -- Scratch buffer for ELF_Loader header parsing (static; avoids large stack).
    ELF_Header_Window : constant := 8192;
    ELF_Header_Scratch : ELF_Loader.Byte_Array (0 .. ELF_Header_Window - 1) := [others => 0];
    Resume_Header : KSA.Capsule_Header;
    Resume_Dir    : KSA.Section_Directory (1 .. KSA.Max_Sections);
    Resume_Sec_Total    : Natural := 0;
    Resume_Capsule_Phys : Virtmem.PhysAddress := 0;

    -- Early-boot probe capsule size (64 KiB = Order 4).
    Early_Capsule_Order : constant BuddyAllocator.Order := 4;
    Early_Capsule_Bytes : constant := 65536;

    -- Adopted persistent publication frames captured during early-boot resume.
    Adopted_Log_Header_Phys  : Virtmem.PhysAddress := 0;
    Adopted_Log_Records_Phys : Virtmem.PhysAddress := 0;

    -- Track page-table frames allocated exclusively for Transition PML4 P4[511].
    Max_Trans_PT_Frames : constant := 64;
    type Trans_PT_Array is array (1 .. Max_Trans_PT_Frames) of Virtmem.PhysAddress;
    Trans_PT_Frames : Trans_PT_Array := [others => 0];
    Trans_PT_Count  : Natural := 0;

    -- Live cutover metadata carried in Sec_Cutover_Meta so Kernel B frees 100%
    -- of cutover scratch frames and restores APIC software state.
    type Cutover_Meta_Record is record
        Capsule_Phys    : Virtmem.PhysAddress := 0;
        Capsule_Order   : BuddyAllocator.Order := 0;
        Trans_P4_Phys   : Virtmem.PhysAddress := 0;
        Tramp_Code_Phys : Virtmem.PhysAddress := 0;
        Tramp_Data_Phys : Virtmem.PhysAddress := 0;
        Trans_PT_Count  : Natural := 0;
        Trans_PT_Frames : Trans_PT_Array := [others => 0];
        Online_AP_Mask     : Unsigned_64 := 0;
        APIC_State         : Interrupts.APIC_Hot_Swap_State;
        Rollback_Buf_Phys  : Virtmem.PhysAddress := 0;
        Rollback_Buf_Order : BuddyAllocator.Order := 0;
        Rollback_Buf_Bytes : Unsigned_64 := 0;
        Active_Min_SVN       : Unsigned_32 := 0;
        Candidate_ELF_SHA384 : Kernel_Signature_ABI.SHA384_Digest := [others => 0];
    end record;

    Staged_ELF_SHA384 : Kernel_Signature_ABI.SHA384_Digest := [others => 0];

    Adopted_Cutover_Meta : Cutover_Meta_Record;

    -- Buddy-retained copy of rollback probe payload (immune to Process_Pool detach).
    Saved_Rollback_Phys  : Virtmem.PhysAddress := 0;
    Saved_Rollback_Order : BuddyAllocator.Order := 0;
    Saved_Rollback_Bytes : Unsigned_64 := 0;

    -- Live publications wire payload (Sec_Publications when Live_Takeover).
    type Publications_Live_Payload is record
        Log_Header_Phys  : Unsigned_64 := 0;
        Log_Records_Phys : Unsigned_64 := 0;
        Log_Record_Pages : Unsigned_64 := 0;
        Timeline_Phys    : Unsigned_64 := 0;
        Timeline_Pages   : Unsigned_64 := 0;
        Clock_Snap       : Clock_Page.Hot_Swap_Snapshot;
        Pub_Pages_Snap   : Publication_Pages.Hot_Swap_Snapshot;
        Cpu_Times_Snap   : Cpu_Times_Page.Hot_Swap_Snapshot;
        Dev_Diag_Snap    : Device_Memory_Diagnostics.Hot_Swap_Snapshot;
    end record;

    -- Static working header/directory for Commit_Live_Staged (never on stack).
    Live_Export_Header : KSA.Capsule_Header;
    Live_Export_Dir    : KSA.Section_Directory (1 .. KSA.Max_Sections);
    Live_Buddy_Snap    : BuddyAllocator.Hot_Swap_Snapshot;
    Live_Time_Snap     : Time.Hot_Swap_Snapshot;
    Live_Pub_Snap      : Publications_Live_Payload;

    function Align8 (N : Unsigned_64) return Unsigned_64 is
      (((N + 7) / 8) * 8);

    function Cutover_Meta_Bytes return Unsigned_64 is
      (Align8 (Unsigned_64 (Cutover_Meta_Record'Size / 8)));

    function Publications_Live_Bytes return Unsigned_64 is
      (Align8 (Unsigned_64 (Publications_Live_Payload'Size / 8)));

    function Time_And_Timers_Bytes return Unsigned_64 is
      (Align8 (Unsigned_64 (Time.Hot_Swap_Snapshot'Size / 8))
       + Align8 (Process.Wait_Timers.Hot_Swap_State_Bytes));

    function Buddy_Snap_Bytes return Unsigned_64 is
      (Align8 (Unsigned_64 (BuddyAllocator.Hot_Swap_Snapshot'Size / 8)));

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

    function Get_U64_At (Base : System.Address; Offset : Storage_Offset) return Unsigned_64 is
        Slot : Unsigned_64 with Import, Volatile, Address => Base + Offset;
    begin
        return Slot;
    end Get_U64_At;

    procedure Memory_Fence is
    begin
        System.Machine_Code.Asm ("mfence", Clobber => "memory", Volatile => True);
    end Memory_Fence;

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
       Result    : out ABI.Outcome;
       Sig_Virt  : System.Address := System.Null_Address;
       Sig_Bytes : Unsigned_64    := 0)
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

        -- Validate first-class com.cubit-os.kernel identity & ABI compatibility
        -- from the candidate ELF's .note.cubit.hotswap note before allocating RAM.
        declare
            ELF_Overlay : KIA.Byte_Array (0 .. Natural (ELF_Bytes) - 1)
              with Import, Address => ELF_Virt;
            Cand_Id     : KIA.Kernel_Identity;
            Found_Note  : Boolean := False;
        begin
            KIA.Find_In_ELF (ELF_Overlay, Cand_Id, Found_Note);
            if not Found_Note then
                println ("hot-swap: candidate ELF missing .note.cubit.hotswap identity note");
                Result := ABI.ABI_Incompatible;
                return;
            end if;
            if not KIA.Compatible_For_Upgrade (Kernel_Note.Running_Identity, Cand_Id) then
                println ("hot-swap: candidate kernel package/ABI incompatible");
                Result := ABI.ABI_Incompatible;
                return;
            end if;
            if Kernel_Crypto.Signing_Required
              and then not KIA.SVN_Satisfied (Cand_Id, Kernel_Crypto.Min_Security_Version)
            then
                print ("hot-swap: candidate kernel security-version downgrade REFUSED (svn=");
                printd (Cand_Id.Security_Version);
                print (" < floor=");
                printd (Kernel_Crypto.Min_Security_Version);
                println (")");
                Result := ABI.Rollback_Refused;
                return;
            end if;
            print ("hot-swap: verified ");
            print (Cand_Id.Package_ID_Text (1 .. Cand_Id.Package_ID_Len));
            print (" ");
            printd (Unsigned_32 (Cand_Id.Version.Major));
            print (".");
            printd (Unsigned_32 (Cand_Id.Version.Minor));
            print (".");
            printd (Unsigned_32 (Cand_Id.Version.Patch));
            print (" (abi ");
            printd (Unsigned_32 (Cand_Id.Handoff_ABI_Major));
            print (".");
            printd (Unsigned_32 (Cand_Id.Handoff_ABI_Minor));
            if Cand_Id.Security_Version > 0 then
                print (", svn ");
                printd (Cand_Id.Security_Version);
            end if;
            print (", commit ");
            print (Cand_Id.Commit_Hex);
            println (")");
        end;

        -- Enforce fail-closed FIPS 140-3 crypto-agile signature verification
        -- whenever signing is required (trust anchor enrolled or SecureBoot=on)
        -- or a signature envelope is supplied.
        if Kernel_Crypto.Signing_Required or else Sig_Bytes > 0 then
            declare
                Verified_Alg : Unsigned_16 := Kernel_Signature_ABI.Alg_None;
            begin
                declare
                    Verified_OK : Boolean := False;
                begin
                    if Sig_Virt /= System.Null_Address and then Sig_Bytes > 0 then
                        Verified_OK := Kernel_Crypto.Verify_ELF_Signature
                          (ELF_Addr     => ELF_Virt,
                           ELF_Bytes    => ELF_Bytes,
                           Env_Addr     => Sig_Virt,
                           Env_Bytes    => Sig_Bytes,
                           Anchor       => Kernel_Crypto.Current_Anchor,
                           Verified_Alg => Verified_Alg);
                        if not Verified_OK and then Kernel_Crypto.Has_Next_Anchor then
                            Verified_OK := Kernel_Crypto.Verify_ELF_Signature
                              (ELF_Addr     => ELF_Virt,
                               ELF_Bytes    => ELF_Bytes,
                               Env_Addr     => Sig_Virt,
                               Env_Bytes    => Sig_Bytes,
                               Anchor       => Kernel_Crypto.Next_Rotation_Anchor,
                               Verified_Alg => Verified_Alg);
                            if Verified_OK then
                                println ("hot-swap: verified candidate via CBANCH02 rotation anchor!");
                            end if;
                        end if;
                    end if;
                    if not Verified_OK then
                        println ("hot-swap: candidate kernel FIPS signature verification FAILED");
                        Result := ABI.Bad_Signature;
                        return;
                    end if;
                end;
                print ("hot-swap: candidate kernel signature VERIFIED (alg=");
                printd (Unsigned_32 (Verified_Alg));
                println (")");
            end;
        end if;
        Staged_ELF_SHA384 := Kernel_Crypto.Compute_ELF_SHA384 (ELF_Virt, ELF_Bytes);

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

        Ignore := Util.memset (New_Virt, 0, Storage_Count (Image_Bytes));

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

    ---------------------------------------------------------------------------
    -- Shared helper: build Transition PML4 + populate Tramp_Data page
    ---------------------------------------------------------------------------
    procedure Build_Transition_And_Trampoline
      (Tramp_Code_Phys : Virtmem.PhysAddress;
       Tramp_Data_Phys : Virtmem.PhysAddress;
       Trans_P4_Phys   : Virtmem.PhysAddress;
       Capsule_Phys    : Virtmem.PhysAddress;
       Success         : out Boolean)
    is
        procedure mapPageTrans is new Virtmem.mapPage (Alloc_Trans_PT_Frame);
        Tramp_Bytes : constant Natural :=
          Natural (To_Integer (Tramp_End'Address) - To_Integer (Tramp_Start'Address));
        Map_OK  : Boolean := False;
        Page_OK : Boolean := True;
    begin
        Success := False;
        if Tramp_Bytes = 0 or else Tramp_Bytes > Virtmem.PAGE_SIZE then
            return;
        end if;

        Util.memCopy
          (dest => Virtmem.P2Va (Tramp_Code_Phys),
           src  => Tramp_Start'Address,
           len  => Storage_Count (Tramp_Bytes));

        Mem_mgr.mapHotswapTrampoline (Tramp_Code_Phys, Tramp_Data_Phys, Map_OK);
        if not Map_OK then
            return;
        end if;

        Trans_PT_Count := 0;
        declare
            Trans_P4 : Virtmem.P4 with Import, Address => Virtmem.P2Va (Trans_P4_Phys);
            Old_P4   : Virtmem.P4 with Import, Address => Virtmem.P2Va (Mem_mgr.kernelRoot);
            Pages    : constant Unsigned_64 := Upgrade_State.Staged_Bytes / Virtmem.PAGE_SIZE;
            Trans_Kernel_Flags : constant Unsigned_64 := Virtmem.PG_PRESENT + Virtmem.PG_WRITABLE;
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
                return;
            end if;
        end;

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
            Put_U64_At (TD, 16#080#, 0);
            Put_U64_At (TD, 16#088#, 16#0020_9A00_0000_0000#);
            Put_U64_At (TD, 16#090#, 16#0000_9200_0000_0000#);
            Put_U16_At (TD, 16#0A0#, 23);
            Put_U64_At (TD, 16#0A2#, Tramp_GDT_Virt);
        end;

        Success := True;
    end Build_Transition_And_Trampoline;

    ---------------------------------------------------------------------------
    -- Early-boot Commit_Staged (Probes 1 & 2)
    ---------------------------------------------------------------------------
    procedure Commit_Staged
      (Dry_Run_Abort       : Boolean;
       Early_Boot_Takeover : Boolean := False;
       Result              : out ABI.Outcome)
    is
        Trans_Res       : KUS.Transition_Outcome;
        Tramp_Code_Phys : Virtmem.PhysAddress := 0;
        Tramp_Data_Phys : Virtmem.PhysAddress := 0;
        Trans_P4_Phys   : Virtmem.PhysAddress := 0;
        Capsule_Virt    : System.Address := System.Null_Address;
        Capsule_Phys    : Virtmem.PhysAddress := 0;
        Abort_Offset    : constant Unsigned_64 :=
          Unsigned_64 (To_Integer (Tramp_Abort'Address) - To_Integer (Tramp_Start'Address));
        Build_OK        : Boolean := False;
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
                BuddyAllocator.free (Early_Capsule_Order, Capsule_Virt);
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
        -- Slice 7: kick any running/halted guest vCPUs cleanly back to their
        -- VMM monitors (VM_ABI.Kicked) before raising the quiesce barrier.
        if VM_Objects.Has_Live_VMs then
            VM_Objects.Kick_All_VCPUs;
        end if;

        KUS.Begin_Quiesce (Upgrade_State, Trans_Res);
        if Trans_Res /= KUS.OK then
            Result := ABI.Invalid_Phase;
            return;
        end if;

        BuddyAllocator.allocFrame (Tramp_Code_Phys);
        BuddyAllocator.allocFrame (Tramp_Data_Phys);
        BuddyAllocator.allocFrame (Trans_P4_Phys);
        BuddyAllocator.alloc (Early_Capsule_Order, Capsule_Virt);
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
        Ignore := Util.memset (Capsule_Virt, 0, Early_Capsule_Bytes);

        Build_Transition_And_Trampoline
          (Tramp_Code_Phys => Tramp_Code_Phys,
           Tramp_Data_Phys => Tramp_Data_Phys,
           Trans_P4_Phys   => Trans_P4_Phys,
           Capsule_Phys    => Capsule_Phys,
           Success         => Build_OK);
        if not Build_OK then
            Cleanup_Cutover_Resources;
            KUS.Abort_Pre_Resume (Upgrade_State, Trans_Res);
            Result := ABI.Out_Of_Memory;
            return;
        end if;

        declare
            Buf       : KSA.Byte_Buffer (0 .. Early_Capsule_Bytes - 1)
              with Import, Address => Capsule_Virt;
            Sec_Boot  : KSA.Section_Entry;
            Sec_Pub   : KSA.Section_Entry;
            Boot_Off  : constant Unsigned_64 :=
              KSA.Header_Bytes + 2 * KSA.Section_Entry_Bytes;
            Boot_Len  : constant Unsigned_64 :=
              Unsigned_64 (CuBit_Boot_Info.Raw_Block_Bytes);
            Pub_Off   : constant Unsigned_64 := Boot_Off + Boot_Len;
            Pub_Len   : constant Unsigned_64 := Early_Publications_Bytes;
            Boot_Dest : CuBit_Boot_Info.Raw_Block
              with Import, Address => Capsule_Virt + Storage_Offset (Boot_Off);
            Boot_OK   : Boolean := False;
            Flags     : Unsigned_32 := 0;
        begin
            Boot_Info.Copy_Raw_Block (Boot_Dest, Boot_OK);
            if not Boot_OK then
                Cleanup_Cutover_Resources;
                KUS.Abort_Pre_Resume (Upgrade_State, Trans_Res);
                Result := ABI.Malformed;
                return;
            end if;

            if Dry_Run_Abort then
                Flags := Flags or Header_Flag_Dry_Run_Abort;
            end if;
            if Early_Boot_Takeover then
                Flags := Flags or Header_Flag_Early_Boot_Takeover;
            end if;

            Live_Export_Header := (others => <>);
            Live_Export_Header.Magic                 := KSA.Capsule_Magic;
            Live_Export_Header.ABI_Major_Ver         := KSA.ABI_Major;
            Live_Export_Header.ABI_Minor_Ver         := KSA.ABI_Minor;
            Live_Export_Header.Header_Flags          := Flags;
            Live_Export_Header.Mode                  := KSA.Mode_Hot_Swap;
            Live_Export_Header.Digest_Alg            := KSA.Digest_Alg_SHA384;
            Live_Export_Header.Section_Count         := 2;
            Live_Export_Header.Dir_Offset            := KSA.Header_Bytes;
            Live_Export_Header.Total_Bytes           := Pub_Off + Pub_Len;
            Live_Export_Header.Swap_Generation       := Upgrade_State.Swap_Generation;
            Live_Export_Header.Old_Kernel_Phys_Base  :=
              Unsigned_64 (Virtmem.K2P (To_Integer (Virtmem.KERNEL_START_VIRT'Address)));
            Live_Export_Header.Old_Kernel_Bytes      :=
              Unsigned_64 (To_Integer (Virtmem.KERNEL_END_VIRT'Address)
                           - To_Integer (Virtmem.KERNEL_START_VIRT'Address));
            Live_Export_Header.New_Kernel_Phys_Base  := Upgrade_State.Staged_Phys_Base;
            Live_Export_Header.New_Kernel_Bytes      := Upgrade_State.Staged_Bytes;
            Live_Export_Header.New_Kernel_Phys_Delta := Upgrade_State.Staged_Phys_Delta;
            Live_Export_Header.Trampoline_Code_Phys  := Unsigned_64 (Tramp_Code_Phys);
            Live_Export_Header.Trampoline_Data_Phys  := Unsigned_64 (Tramp_Data_Phys);
            Live_Export_Header.Abort_Back_Entry_Virt :=
              Unsigned_64 (Mem_mgr.HOTSWAP_TRAMP_CODE_VIRT) + Abort_Offset;
            Live_Export_Header.Abort_Back_CR3        := Unsigned_64 (Mem_mgr.kernelRoot);

            Sec_Boot :=
              (Kind         => KSA.Sec_Platform_Boot,
               Version      => KSA.Section_Version_V1,
               Flags        => KSA.Section_Flag_Mandatory,
               Byte_Offset  => Boot_Off,
               Byte_Length  => Boot_Len,
               Record_Count => 1);

            Sec_Pub :=
              (Kind         => KSA.Sec_Publications,
               Version      => KSA.Section_Version_V1,
               Flags        => KSA.Section_Flag_Mandatory,
               Byte_Offset  => Pub_Off,
               Byte_Length  => Pub_Len,
               Record_Count => 1);

            KSA.Encode_Header (Live_Export_Header, Buf);
            KSA.Encode_Section_Entry (Sec_Boot, Buf, KSA.Header_Bytes);
            KSA.Encode_Section_Entry
              (Sec_Pub, Buf, KSA.Header_Bytes + KSA.Section_Entry_Bytes);

            KSA.Put_U64 (Buf, Natural (Pub_Off),      Unsigned_64 (Kernel_Log_Mapping.Header_Physical));
            KSA.Put_U64 (Buf, Natural (Pub_Off) + 8,  Unsigned_64 (Kernel_Log_Mapping.Records_Physical));
            KSA.Put_U64 (Buf, Natural (Pub_Off) + 16, Unsigned_64 (Kernel_Log_Publication.Record_Pages));
            KSA.Put_U64 (Buf, Natural (Pub_Off) + 24, Unsigned_64 (Boot_Timeline.Publication_Physical));
            KSA.Put_U64 (Buf, Natural (Pub_Off) + 32, Unsigned_64 (System_Publications.Boot_Timeline_Pages));

            Live_Export_Header.Digest :=
              Kernel_Crypto.Compute_Capsule_SHA384
                (Capsule_Virt, Live_Export_Header.Total_Bytes);
            KSA.Encode_Header (Live_Export_Header, Buf);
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

        Cleanup_Cutover_Resources;
        KUS.Abort_Pre_Resume (Upgrade_State, Trans_Res);
        println ("hot-swap: Layer-1 abort-back landed cleanly in old kernel!");
        Result := (if Dry_Run_Abort then ABI.OK else ABI.Rehydration_Aborted);
    end Commit_Staged;

    ---------------------------------------------------------------------------
    -- Live userspace-preserving Commit_Live_Staged (24-section full capsule!)
    ---------------------------------------------------------------------------
    Live_Section_Count : constant := 24;

    function Compute_Live_Capsule_Bytes return Unsigned_64 is
        Dir_End : constant Unsigned_64 :=
          Align8 (Unsigned_64 (KSA.Header_Bytes + Live_Section_Count * KSA.Section_Entry_Bytes));
    begin
        return Dir_End
          + Align8 (Unsigned_64 (CuBit_Boot_Info.Raw_Block_Bytes))
          + Cutover_Meta_Bytes
          + Publications_Live_Bytes
          + Time_And_Timers_Bytes
          + Align8 (acpi.Hot_Swap_State_Bytes)
          + Align8 (Interrupt_Lines.Hot_Swap_State_Bytes)
          + Align8 (Device_Interrupts.Hot_Swap_State_Bytes)
          + Align8 (Platform_Pool.Hot_Swap_State_Bytes)
          + Align8 (DMA_Remapping.Hot_Swap_State_Bytes)
          + Align8 (StoragePools.Hot_Swap_State_Bytes)
          + Align8 (Memory_Accounting.Hot_Swap_State_Bytes)
          + Align8 (Modules.Hot_Swap_State_Bytes)
          + Align8 (Image_Shares.Hot_Swap_State_Bytes)
          + Align8 (Process.Domains.Hot_Swap_State_Bytes)
          + Align8 (Process.Owned_Memory.Hot_Swap_State_Bytes)
          + Align8 (Process.DMA.Hot_Swap_State_Bytes)
          + Align8 (Process.Memory_Objects.Hot_Swap_State_Bytes)
          + Align8 (Process.Created_Endpoints.Hot_Swap_State_Bytes)
          + Align8 (Process.Notifications.Hot_Swap_State_Bytes)
          + Align8 (Process.Reports.Hot_Swap_State_Bytes)
          + Align8 (Process.Hot_Swap_State_Bytes)
          + Align8 (Debug_Sessions.Hot_Swap_State_Bytes)
          + Align8 (VM_Objects.Hot_Swap_State_Bytes)
          + Buddy_Snap_Bytes
          + 4096;
    end Compute_Live_Capsule_Bytes;

    procedure Commit_Live_Staged
      (Commit_Caller : Process.ThreadID;
       Result        : out ABI.Outcome;
       Watchdog_Ms   : Unsigned_32 := 15_000)
    is
        use type Process.ThreadID;
        use type Process.ProcessMode;
        Trans_Res       : KUS.Transition_Outcome;
        Tramp_Code_Phys : Virtmem.PhysAddress := 0;
        Tramp_Data_Phys : Virtmem.PhysAddress := 0;
        Trans_P4_Phys   : Virtmem.PhysAddress := 0;
        Capsule_Virt    : System.Address := System.Null_Address;
        Capsule_Phys    : Virtmem.PhysAddress := 0;
        Capsule_Need    : constant Unsigned_64 := Compute_Live_Capsule_Bytes;
        Capsule_Ord     : BuddyAllocator.Order := 0;
        Capsule_Cap     : Unsigned_64 := 0;
        Abort_Offset    : constant Unsigned_64 :=
          Unsigned_64 (To_Integer (Tramp_Abort'Address) - To_Integer (Tramp_Start'Address));
        AP_Park_Offset  : constant Unsigned_64 :=
          Unsigned_64 (To_Integer (Tramp_AP_Park'Address) - To_Integer (Tramp_Start'Address));
        Build_OK        : Boolean := False;
        Drained         : Boolean := False;
        Quiesce_Locked  : Boolean := False;
        Online_AP_Mask  : Unsigned_64 := 0;
        APs_Parked      : Boolean := False;
        Saved_State     : Process.ProcessState := Process.RUNNING;
        Saved_AP_TIDs   : array (CPU_Parking.CPU_Index) of Process.ThreadID :=
          [others => Process.NO_THREAD];
        Ignore          : System.Address;
        pragma Unreferenced (Ignore);
        use type CPU_Parking.Outcome;
        use type Process.ProcessState;

        procedure Cleanup_Live_Cutover is
        begin
            Mem_mgr.unmapHotswapTrampoline;
            Free_All_Trans_PT_Frames;
            if Trans_P4_Phys /= 0 then
                BuddyAllocator.freeFrame (Trans_P4_Phys);
                Trans_P4_Phys := 0;
            end if;
            if Capsule_Virt /= System.Null_Address then
                BuddyAllocator.free (Capsule_Ord, Capsule_Virt);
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
        end Cleanup_Live_Cutover;
    begin
        -- Slice 7: kick any running/halted guest vCPUs cleanly back to their
        -- VMM monitors (VM_ABI.Kicked) before raising the quiesce barrier.
        if VM_Objects.Has_Live_VMs then
            VM_Objects.Kick_All_VCPUs;
        end if;

        if Capsule_Need > Unsigned_64 (KSA.Max_Capsule_Bytes)
          or else Capsule_Need > Unsigned_64 (BuddyAllocator.blockSize (BuddyAllocator.Order'Last))
        then
            Result := ABI.Out_Of_Memory;
            return;
        end if;

        KUS.Begin_Quiesce (Upgrade_State, Trans_Res);
        if Trans_Res /= KUS.OK then
            Result := ABI.Invalid_Phase;
            return;
        end if;

        -- Allocate cutover resources BEFORE raising the quiesce barrier / CLI
        -- so BuddyAllocator runs with normal locking and blackout is minimal.
        Capsule_Ord := BuddyAllocator.getOrder (Storage_Count (Capsule_Need));
        Capsule_Cap := Unsigned_64 (BuddyAllocator.blockSize (Capsule_Ord));

        BuddyAllocator.allocFrame (Tramp_Code_Phys);
        BuddyAllocator.allocFrame (Tramp_Data_Phys);
        BuddyAllocator.allocFrame (Trans_P4_Phys);
        BuddyAllocator.alloc (Capsule_Ord, Capsule_Virt);
        if Tramp_Code_Phys = 0 or else Tramp_Data_Phys = 0
          or else Trans_P4_Phys = 0 or else Capsule_Virt = BuddyAllocator.NO_BLOCK_AVAILABLE
        then
            Cleanup_Live_Cutover;
            KUS.Abort_Pre_Resume (Upgrade_State, Trans_Res);
            Result := ABI.Out_Of_Memory;
            return;
        end if;

        Capsule_Phys := Virtmem.V2P (Capsule_Virt);
        Ignore := Util.memset (Virtmem.P2Va (Tramp_Code_Phys), 0, Virtmem.PAGE_SIZE);
        Ignore := Util.memset (Virtmem.P2Va (Tramp_Data_Phys), 0, Virtmem.PAGE_SIZE);
        Ignore := Util.memset (Virtmem.P2Va (Trans_P4_Phys), 0, Virtmem.PAGE_SIZE);
        Ignore := Util.memset (Capsule_Virt, 0, Storage_Count (Capsule_Cap));

        Build_Transition_And_Trampoline
          (Tramp_Code_Phys => Tramp_Code_Phys,
           Tramp_Data_Phys => Tramp_Data_Phys,
           Trans_P4_Phys   => Trans_P4_Phys,
           Capsule_Phys    => Capsule_Phys,
           Success         => Build_OK);
        if not Build_OK then
            Cleanup_Live_Cutover;
            KUS.Abort_Pre_Resume (Upgrade_State, Trans_Res);
            Result := ABI.Out_Of_Memory;
            return;
        end if;

        -- Ensure every online AP's TLB sees P4[508] before parking in it.
        TLB_Shootdown.Invalidate_All;

        declare
            TD           : constant System.Address := Virtmem.P2Va (Tramp_Data_Phys);
            AP_Park_Virt : constant System.Address :=
              To_Address (Mem_mgr.HOTSWAP_TRAMP_CODE_VIRT + Integer_Address (AP_Park_Offset));
            Park_Res     : CPU_Parking.Outcome;

            procedure Release_Parked_APs_To_Kernel_A is
            begin
                if not APs_Parked then
                    return;
                end if;
                for C in CPU_Parking.CPU_Index loop
                    if Saved_AP_TIDs (C) /= Process.NO_THREAD then
                        Process.Queues.detach (Process.cpuReadyLists (C), Saved_AP_TIDs (C));
                        Process.threadtab (Saved_AP_TIDs (C)).state := Process.RUNNING;
                        Process.noteContextStarted (Saved_AP_TIDs (C));
                        Saved_AP_TIDs (C) := Process.NO_THREAD;
                    end if;
                end loop;
                Put_U64_At (TD, 16#078#, 2); -- AP_Release_Epoch = 2 (abort back to Kernel A)
                Memory_Fence;
                while Get_U64_At (TD, 16#0B0#) /= 0 loop
                    System.Machine_Code.Asm ("pause", Volatile => True);
                end loop;
                CPU_Parking.Release;
                CPU_Parking.Clear_Hotswap_Rendezvous;
                APs_Parked := False;
            end Release_Parked_APs_To_Kernel_A;
        begin
            -- Arm Layer-3 hardware watchdog (Intel 6300ESB) if present, before
            -- BuddyAllocator snapshot so any MMIO page-table frame is captured.
            if Hotswap_Watchdog.Arm (Unsigned_64 (Watchdog_Ms)) then
                print ("hot-swap: armed Layer-3 i6300esb hardware watchdog (");
                printd (Watchdog_Ms);
                println (" ms)");
            end if;

            -- Quiesce syscalls + park all online APs in 64-bit long-mode W^X
            -- trampoline, re-verifying zero active syscalls once all APs stop.
            for Attempt in 1 .. 4 loop
                Hotswap_Quiesce.Begin_Quiesce
                  (Commit_Caller => Commit_Caller,
                   Timeout_Ms    => 500,
                   Drained       => Drained);
                if not Drained then
                    println ("hot-swap: live quiesce timed out waiting for syscalls to drain");
                    Cleanup_Live_Cutover;
                    if Hotswap_Watchdog.Disarm then
                        null;
                    end if;
                    KUS.Abort_Pre_Resume (Upgrade_State, Trans_Res);
                    Result := ABI.Quiesce_Timeout;
                    return;
                end if;

                x86.cli;

                Online_AP_Mask := 0;
                for C in CPU_Parking.CPU_Index range 1 .. CPU_Parking.CPU_Index'Last loop
                    if Process.cpuOnline (C) then
                        Online_AP_Mask := Online_AP_Mask or Shift_Left (Unsigned_64 (1), C);
                    end if;
                end loop;

                if Online_AP_Mask /= 0 then
                    Put_U64_At (TD, 16#068#, 0);
                    Put_U64_At (TD, 16#070#, 0);
                    Put_U64_At (TD, 16#078#, 0);
                    Put_U64_At (TD, 16#0B0#, 0);
                    Put_U64_At (TD, 16#0B8#, 0);
                    Memory_Fence;

                    CPU_Parking.Set_Hotswap_Rendezvous
                      (AP_Park_Virt    => AP_Park_Virt,
                       Tramp_Data_Virt => To_Address (Mem_mgr.HOTSWAP_TRAMP_DATA_VIRT));
                    CPU_Parking.Park_Others (0, Process.cpuOnline, Park_Res);
                    if Park_Res /= CPU_Parking.All_Parked then
                        Put_U64_At (TD, 16#078#, 2);
                        Memory_Fence;
                        while Get_U64_At (TD, 16#0B0#) /= 0 loop
                            System.Machine_Code.Asm ("pause", Volatile => True);
                        end loop;
                        CPU_Parking.Release;
                        CPU_Parking.Clear_Hotswap_Rendezvous;
                        x86.sti;
                        Hotswap_Quiesce.End_Quiesce;
                        Cleanup_Live_Cutover;
                        KUS.Abort_Pre_Resume (Upgrade_State, Trans_Res);
                        println ("hot-swap: SMP AP park failed");
                        Result := ABI.Quiesce_Timeout;
                        return;
                    end if;
                    APs_Parked := True;
                    while Get_U64_At (TD, 16#0B0#) /= Online_AP_Mask loop
                        System.Machine_Code.Asm ("pause", Volatile => True);
                    end loop;
                end if;

                if not Hotswap_Quiesce.Any_Other_Active_Syscall (Commit_Caller) then
                    Quiesce_Locked := True;
                    exit;
                end if;

                -- A timer woke a syscall thread between Begin_Quiesce and Park_Others;
                -- release APs and retry drain.
                Release_Parked_APs_To_Kernel_A;
                x86.sti;
            end loop;

            if not Quiesce_Locked then
                Release_Parked_APs_To_Kernel_A;
                x86.sti;
                Hotswap_Quiesce.End_Quiesce;
                Cleanup_Live_Cutover;
                KUS.Abort_Pre_Resume (Upgrade_State, Trans_Res);
                println ("hot-swap: quiesce verification did not converge");
                Result := ABI.Quiesce_Timeout;
                return;
            end if;

            -- === ALL CPUs QUIESCED (IF = 0 on BSP, APs parked in W^X trampoline) ===
            -- Requeue every parked AP's interrupted RUNNING thread onto its ready
            -- list so Process snapshot has zero RUNNING threads on any CPU.
            for C in CPU_Parking.CPU_Index range 1 .. CPU_Parking.CPU_Index'Last loop
                if (Online_AP_Mask and Shift_Left (Unsigned_64 (1), C)) /= 0 then
                    declare
                        Raw_T    : constant Unsigned_64 := CPU_Parking.Parked_Thread (C);
                        T        : Process.ThreadID;
                        Ignore_T : Process.ThreadID;
                    begin
                        if Raw_T > 0 and then Raw_T <= Unsigned_64 (Process.ThreadID'Last) then
                            T := Process.ThreadID (Raw_T);
                            if Process.Thread_Table.Present (Natural (T))
                              and then Process.threadtab (T).state = Process.RUNNING
                            then
                                Saved_AP_TIDs (C) := T;
                                Process.noteContextStopped (T);
                                Process.threadtab (T).state := Process.READY;
                                Process.Queues.insertByKey
                                  (Process.cpuReadyLists (C),
                                   T,
                                   Process.runKeyOf (T),
                                   Ignore_T);
                                pragma Unreferenced (Ignore_T);
                            end if;
                        end if;
                    end;
                end if;
            end loop;

            -- Park Commit_Caller cleanly so Process snapshot contains no RUNNING thread.
            if Commit_Caller /= Process.NO_THREAD then
                Saved_State := Process.threadtab (Commit_Caller).state;
                if Process.threadtab (Commit_Caller).mode = Process.KERNEL then
                    Process.threadtab (Commit_Caller).state := Process.SUSPENDED;
                else
                    Process.threadtab (Commit_Caller).state := Process.READY;
                end if;
            end if;

            declare
                Buf       : KSA.Byte_Buffer (0 .. Natural (Capsule_Cap) - 1)
                  with Import, Address => Capsule_Virt;
                Sec_Idx   : Natural := 0;
                Cursor    : Unsigned_64 :=
                  Align8 (Unsigned_64 (KSA.Header_Bytes + Live_Section_Count * KSA.Section_Entry_Bytes));
                Export_OK : Boolean := True;

                procedure Add_Section
                  (Kind : KSA.Section_Kind_Code;
                   Off  : Unsigned_64;
                   Len  : Unsigned_64)
                is
                begin
                    Sec_Idx := Sec_Idx + 1;
                    Live_Export_Dir (Sec_Idx) :=
                      (Kind         => Kind,
                       Version      => KSA.Section_Version_V1,
                       Flags        => KSA.Section_Flag_Mandatory,
                       Byte_Offset  => Off,
                       Byte_Length  => Len,
                       Record_Count => 1);
                end Add_Section;

                procedure Emit_Dynamic
                  (Kind   : KSA.Section_Kind_Code;
                   Need   : Unsigned_64;
                   Export : not null access procedure
                     (Dest : System.Address; Max_Bytes : Unsigned_64; Written : out Unsigned_64))
                is
                    W : Unsigned_64 := 0;
                begin
                    if not Export_OK or else Cursor + Align8 (Need) > Capsule_Cap then
                        Export_OK := False;
                        return;
                    end if;
                    Export (Capsule_Virt + Storage_Offset (Cursor), Need, W);
                    if W /= Need then
                        Export_OK := False;
                        return;
                    end if;
                    Add_Section (Kind, Cursor, Need);
                    Cursor := Cursor + Align8 (Need);
                end Emit_Dynamic;
            begin
                -- 1. Sec_Platform_Boot
                declare
                    Boot_Len  : constant Unsigned_64 := Unsigned_64 (CuBit_Boot_Info.Raw_Block_Bytes);
                    Boot_Dest : CuBit_Boot_Info.Raw_Block
                      with Import, Address => Capsule_Virt + Storage_Offset (Cursor);
                    Boot_OK   : Boolean := False;
                begin
                    Boot_Info.Copy_Raw_Block (Boot_Dest, Boot_OK);
                    if not Boot_OK then
                        Export_OK := False;
                    else
                        Add_Section (KSA.Sec_Platform_Boot, Cursor, Boot_Len);
                        Cursor := Cursor + Align8 (Boot_Len);
                    end if;
                end;

                -- 2. Sec_Cutover_Meta
                if Export_OK then
                    declare
                        Meta_Len : constant Unsigned_64 := Cutover_Meta_Bytes;
                        Meta_Out : Cutover_Meta_Record
                          with Import, Address => Capsule_Virt + Storage_Offset (Cursor);
                    begin
                        Meta_Out.Capsule_Phys    := Capsule_Phys;
                        Meta_Out.Capsule_Order   := Capsule_Ord;
                        Meta_Out.Trans_P4_Phys   := Trans_P4_Phys;
                        Meta_Out.Tramp_Code_Phys := Tramp_Code_Phys;
                        Meta_Out.Tramp_Data_Phys := Tramp_Data_Phys;
                        Meta_Out.Trans_PT_Count  := Trans_PT_Count;
                        Meta_Out.Trans_PT_Frames := Trans_PT_Frames;
                        Meta_Out.Online_AP_Mask     := Online_AP_Mask;
                        Interrupts.Export_APIC_State (Meta_Out.APIC_State);
                        Meta_Out.Rollback_Buf_Phys  := Saved_Rollback_Phys;
                        Meta_Out.Rollback_Buf_Order := Saved_Rollback_Order;
                        Meta_Out.Rollback_Buf_Bytes := Saved_Rollback_Bytes;
                        Meta_Out.Active_Min_SVN       := Kernel_Crypto.Min_Security_Version;
                        Meta_Out.Candidate_ELF_SHA384 := Staged_ELF_SHA384;
                        Add_Section (KSA.Sec_Cutover_Meta, Cursor, Meta_Len);
                        Cursor := Cursor + Meta_Len;
                    end;
                end if;

                -- 3. Sec_Publications (all 6 persistent publication surfaces)
                if Export_OK then
                    declare
                        Pub_Len : constant Unsigned_64 := Publications_Live_Bytes;
                        Pub_Out : Publications_Live_Payload
                          with Import, Address => Capsule_Virt + Storage_Offset (Cursor);
                    begin
                        Live_Pub_Snap.Log_Header_Phys  := Unsigned_64 (Kernel_Log_Mapping.Header_Physical);
                        Live_Pub_Snap.Log_Records_Phys := Unsigned_64 (Kernel_Log_Mapping.Records_Physical);
                        Live_Pub_Snap.Log_Record_Pages := Unsigned_64 (Kernel_Log_Publication.Record_Pages);
                        Live_Pub_Snap.Timeline_Phys    := Unsigned_64 (Boot_Timeline.Publication_Physical);
                        Live_Pub_Snap.Timeline_Pages   := Unsigned_64 (System_Publications.Boot_Timeline_Pages);
                        Clock_Page.Export_Snapshot (Live_Pub_Snap.Clock_Snap);
                        Publication_Pages.Export_Snapshot (Live_Pub_Snap.Pub_Pages_Snap);
                        Cpu_Times_Page.Export_Snapshot (Live_Pub_Snap.Cpu_Times_Snap);
                        Device_Memory_Diagnostics.Export_Snapshot (Live_Pub_Snap.Dev_Diag_Snap);
                        Pub_Out := Live_Pub_Snap;
                        Add_Section (KSA.Sec_Publications, Cursor, Pub_Len);
                        Cursor := Cursor + Pub_Len;
                    end;
                end if;

                -- 4. Sec_Time_And_Timers (Time snapshot + Process.Wait_Timers)
                if Export_OK then
                    declare
                        Time_Sz : constant Unsigned_64 := Align8 (Unsigned_64 (Time.Hot_Swap_Snapshot'Size / 8));
                        WT_Sz   : constant Unsigned_64 := Process.Wait_Timers.Hot_Swap_State_Bytes;
                        Tot_Sz  : constant Unsigned_64 := Time_Sz + Align8 (WT_Sz);
                        T_Out   : Time.Hot_Swap_Snapshot
                          with Import, Address => Capsule_Virt + Storage_Offset (Cursor);
                        W       : Unsigned_64 := 0;
                    begin
                        Time.Export_Snapshot (Live_Time_Snap);
                        T_Out := Live_Time_Snap;
                        Process.Wait_Timers.Export_Hot_Swap_State
                          (Capsule_Virt + Storage_Offset (Cursor + Time_Sz), WT_Sz, W);
                        if W /= WT_Sz then
                            Export_OK := False;
                        else
                            Add_Section (KSA.Sec_Time_And_Timers, Cursor, Tot_Sz);
                            Cursor := Cursor + Tot_Sz;
                        end if;
                    end;
                end if;

                -- 5..22. All dynamic kernel subsystems
                Emit_Dynamic (KSA.Sec_ACPI_Snapshot,   acpi.Hot_Swap_State_Bytes,                      acpi.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_Interrupt_Lines, Interrupt_Lines.Hot_Swap_State_Bytes,           Interrupt_Lines.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_Device_Vectors,  Device_Interrupts.Hot_Swap_State_Bytes,         Device_Interrupts.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_Platform_Pool,   Platform_Pool.Hot_Swap_State_Bytes,             Platform_Pool.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_IOMMU,           DMA_Remapping.Hot_Swap_State_Bytes,             DMA_Remapping.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_Storage_Pools,   StoragePools.Hot_Swap_State_Bytes,              StoragePools.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_Memory_Accounts, Memory_Accounting.Hot_Swap_State_Bytes,         Memory_Accounting.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_Boot_Modules,    Modules.Hot_Swap_State_Bytes,                   Modules.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_Image_Shares,    Image_Shares.Hot_Swap_State_Bytes,              Image_Shares.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_Trust_Domains,   Process.Domains.Hot_Swap_State_Bytes,           Process.Domains.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_Owned_Memory,    Process.Owned_Memory.Hot_Swap_State_Bytes,      Process.Owned_Memory.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_DMA_Records,     Process.DMA.Hot_Swap_State_Bytes,               Process.DMA.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_Memory_Objects,  Process.Memory_Objects.Hot_Swap_State_Bytes,    Process.Memory_Objects.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_Endpoints,       Process.Created_Endpoints.Hot_Swap_State_Bytes, Process.Created_Endpoints.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_Notifications,   Process.Notifications.Hot_Swap_State_Bytes,     Process.Notifications.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_Process_Reports, Process.Reports.Hot_Swap_State_Bytes,           Process.Reports.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_Processes,       Process.Hot_Swap_State_Bytes,                   Process.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_Debug_Sessions,  Debug_Sessions.Hot_Swap_State_Bytes,            Debug_Sessions.Export_Hot_Swap_State'Access);
                Emit_Dynamic (KSA.Sec_VM_Objects,      VM_Objects.Hot_Swap_State_Bytes,                VM_Objects.Export_Hot_Swap_State'Access);

                -- 24. Sec_Phys_Buddy (LAST: captures all cutover allocations as Allocated!)
                if Export_OK then
                    declare
                        B_Len : constant Unsigned_64 := Buddy_Snap_Bytes;
                        B_Out : BuddyAllocator.Hot_Swap_Snapshot
                          with Import, Address => Capsule_Virt + Storage_Offset (Cursor);
                    begin
                        BuddyAllocator.Export_Snapshot (Live_Buddy_Snap);
                        B_Out := Live_Buddy_Snap;
                        Add_Section (KSA.Sec_Phys_Buddy, Cursor, B_Len);
                        Cursor := Cursor + B_Len;
                    end;
                end if;

                if not Export_OK or else Sec_Idx /= Live_Section_Count then
                    if Commit_Caller /= Process.NO_THREAD then
                        Process.threadtab (Commit_Caller).state := Saved_State;
                    end if;
                    Release_Parked_APs_To_Kernel_A;
                    x86.sti;
                    Hotswap_Quiesce.End_Quiesce;
                    Cleanup_Live_Cutover;
                    KUS.Abort_Pre_Resume (Upgrade_State, Trans_Res);
                    Result := ABI.Malformed;
                    return;
                end if;

                Live_Export_Header := (others => <>);
                Live_Export_Header.Magic                 := KSA.Capsule_Magic;
                Live_Export_Header.ABI_Major_Ver         := KSA.ABI_Major;
                Live_Export_Header.ABI_Minor_Ver         := KSA.ABI_Minor;
                Live_Export_Header.Header_Flags          := Header_Flag_Live_Takeover;
                Live_Export_Header.Mode                  := KSA.Mode_Hot_Swap;
                Live_Export_Header.Digest_Alg            := KSA.Digest_Alg_SHA384;
                Live_Export_Header.Section_Count         := Unsigned_32 (Sec_Idx);
                Live_Export_Header.Dir_Offset            := KSA.Header_Bytes;
                Live_Export_Header.Total_Bytes           := Cursor;
                Live_Export_Header.Swap_Generation       := Upgrade_State.Swap_Generation;
                Live_Export_Header.Old_Kernel_Phys_Base  :=
                  Unsigned_64 (Virtmem.K2P (To_Integer (Virtmem.KERNEL_START_VIRT'Address)));
                Live_Export_Header.Old_Kernel_Bytes      :=
                  (if Running_Kernel_Bytes > 0 then Running_Kernel_Bytes
                   else Unsigned_64 (To_Integer (Virtmem.KERNEL_END_VIRT'Address)
                                     - To_Integer (Virtmem.KERNEL_START_VIRT'Address)));
                Live_Export_Header.New_Kernel_Phys_Base  := Upgrade_State.Staged_Phys_Base;
                Live_Export_Header.New_Kernel_Bytes      := Upgrade_State.Staged_Bytes;
                Live_Export_Header.New_Kernel_Phys_Delta := Upgrade_State.Staged_Phys_Delta;
                Live_Export_Header.Trampoline_Code_Phys  := Unsigned_64 (Tramp_Code_Phys);
                Live_Export_Header.Trampoline_Data_Phys  := Unsigned_64 (Tramp_Data_Phys);
                Live_Export_Header.Abort_Back_Entry_Virt :=
                  Unsigned_64 (Mem_mgr.HOTSWAP_TRAMP_CODE_VIRT) + Abort_Offset;
                Live_Export_Header.Abort_Back_CR3        := Unsigned_64 (Mem_mgr.kernelRoot);
                Live_Export_Header.Capsule_Page_Count    := Unsigned_32 (Capsule_Cap / 4096);

                KSA.Encode_Header (Live_Export_Header, Buf);
                for I in 1 .. Sec_Idx loop
                    KSA.Encode_Section_Entry
                      (Live_Export_Dir (I), Buf,
                       KSA.Header_Bytes + (I - 1) * KSA.Section_Entry_Bytes);
                end loop;
                Live_Export_Header.Digest :=
                  Kernel_Crypto.Compute_Capsule_SHA384
                    (Capsule_Virt, Live_Export_Header.Total_Bytes);
                KSA.Encode_Header (Live_Export_Header, Buf);
            end;

            KUS.Begin_Cutover (Upgrade_State, Trans_Res);
            if Trans_Res /= KUS.OK then
                if Commit_Caller /= Process.NO_THREAD then
                    Process.threadtab (Commit_Caller).state := Saved_State;
                end if;
                Release_Parked_APs_To_Kernel_A;
                x86.sti;
                Hotswap_Quiesce.End_Quiesce;
                Cleanup_Live_Cutover;
                KUS.Abort_Pre_Resume (Upgrade_State, Trans_Res);
                Result := ABI.Invalid_Phase;
                return;
            end if;

            TextIO.stopAsynchronous;
            VM_Objects.Teardown_This_CPU;
            println ("hot-swap: live capsule sealed (24 sections) -> jumping to relocated Kernel B...");
            Invoke_And_Catch
              (Tramp_Code_Virt => To_Address (Mem_mgr.HOTSWAP_TRAMP_CODE_VIRT),
               Tramp_Data_Virt => To_Address (Mem_mgr.HOTSWAP_TRAMP_DATA_VIRT));

            -- Only reached if Kernel B triggered Layer-1 Phase-A abort-back!
            VM_Objects.Setup_This_CPU;
            if Commit_Caller /= Process.NO_THREAD then
                Process.threadtab (Commit_Caller).state := Saved_State;
            end if;
            Release_Parked_APs_To_Kernel_A;
            x86.sti;
            Hotswap_Quiesce.End_Quiesce;
            Cleanup_Live_Cutover;
            if Hotswap_Watchdog.Disarm then
                println ("hot-swap: disarmed Layer-3 i6300esb hardware watchdog (abort-back)");
            end if;
            KUS.Abort_Pre_Resume (Upgrade_State, Trans_Res);
            println ("hot-swap: Layer-1 abort-back landed cleanly in live Kernel A!");
            Result := ABI.Rehydration_Aborted;
        end;
    end Commit_Live_Staged;

    ---------------------------------------------------------------------------
    -- Helper: find section index in Resume_Dir
    ---------------------------------------------------------------------------
    function Find_Section (Kind : KSA.Section_Kind_Code) return Natural is
    begin
        for I in 1 .. Resume_Sec_Total loop
            if Resume_Dir (I).Kind = Kind then
                return I;
            end if;
        end loop;
        return 0;
    end Find_Section;

    ---------------------------------------------------------------------------
    -- Resume_From_Capsule (executed inside NEW kernel on CUBITH01 entry!)
    -- NOTE: Runs BEFORE PerCPUData.setup / SS_Init, so NEVER use '&' string
    -- concatenation (secondary stack) or spinlocks during Phase A!
    ---------------------------------------------------------------------------
    procedure Resume_From_Capsule
      (Capsule_Phys : Virtmem.PhysAddress;
       Mode         : out Resume_Mode)
    is
        Hdr_Buf : KSA.Byte_Buffer (0 .. KSA.Header_Bytes - 1)
          with Import, Address => Virtmem.P2Va (Capsule_Phys);
        Total_Bytes : Unsigned_64;
        Verdict     : KSA.Admission_Verdict;
        Expected_Text_Start : constant Virtmem.PhysAddress :=
          Virtmem.K2P (To_Integer (Virtmem.stext'Address));
        Round_Trip_Virt     : constant Virtmem.VirtAddress :=
          Virtmem.P2K (Expected_Text_Start);

        procedure Abort_Back is
        begin
            if Resume_Header.Abort_Back_Entry_Virt /= 0 then
                Call_Abort
                  (Tramp_Abort_Virt => To_Address (Integer_Address (Resume_Header.Abort_Back_Entry_Virt)),
                   Tramp_Data_Virt  => To_Address (Mem_mgr.HOTSWAP_TRAMP_DATA_VIRT));
            end if;
            loop
                x86.cli;
                x86.halt;
            end loop;
        end Abort_Back;

        function Check_Exact
          (Kind : KSA.Section_Kind_Code;
           Need : Unsigned_64) return Boolean
        is
            Idx : constant Natural := Find_Section (Kind);
        begin
            return Idx /= 0 and then Resume_Dir (Idx).Byte_Length = Need;
        end Check_Exact;
    begin
        Mode := Resume_None;
        Resume_Capsule_Phys := Capsule_Phys;
        Resume_Sec_Total := 0;

        println;
        println ("HOT-SWAP: entered relocated kernel (CUBITH01)!");
        print ("HOT-SWAP: Package: ");
        print (Build.PACKAGE_ID);
        print (" ");
        println (Build.VERSION);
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

        -- Peek Magic, Total_Bytes, and Abort_Back_Entry_Virt from the 256-byte
        -- header before sizing Buf to Total_Bytes for full SPARK admission.
        declare
            Peek_Magic : constant Unsigned_64 := KSA.Get_U64 (Hdr_Buf, 0);
        begin
            Total_Bytes := KSA.Get_U64 (Hdr_Buf, 24);
            Resume_Header.Abort_Back_Entry_Virt := KSA.Get_U64 (Hdr_Buf, 104);
            if Peek_Magic /= KSA.Capsule_Magic
              or else Total_Bytes < KSA.Header_Bytes
              or else Total_Bytes > Unsigned_64 (KSA.Max_Capsule_Bytes)
            then
                println ("HOT-SWAP: Phase-A header magic/size invalid; aborting back");
                Abort_Back;
            end if;
        end;

        declare
            Buf : KSA.Byte_Buffer (0 .. Natural (Total_Bytes) - 1)
              with Import, Address => Virtmem.P2Va (Capsule_Phys);
        begin
            KSA.Admit_Capsule_Structure (Buf, Resume_Header, Resume_Dir, Resume_Sec_Total, Verdict);
            if Verdict /= KSA.Admitted then
                println ("HOT-SWAP: Phase-A capsule admission FAILED; aborting back");
                Abort_Back;
            end if;

            if Resume_Header.Digest_Alg /= KSA.Digest_Alg_SHA384 then
                println ("HOT-SWAP: Phase-A unsupported capsule digest alg; aborting back");
                Abort_Back;
            end if;

            declare
                Computed_Digest : constant KSA.Digest_Bytes :=
                  Kernel_Crypto.Compute_Capsule_SHA384
                    (Virtmem.P2Va (Capsule_Phys), Total_Bytes);
            begin
                if not KSA.Digests_Equal (Computed_Digest, Resume_Header.Digest) then
                    println ("HOT-SWAP: Phase-A SHA-384 capsule digest MISMATCH; aborting back");
                    Abort_Back;
                end if;
            end;
            println ("HOT-SWAP: Phase-A SHA-384 capsule integrity VERIFIED!");

            print ("HOT-SWAP: Phase-A capsule ADMITTED! sections=");
            printd (Unsigned_32 (Resume_Sec_Total));
            print (" total_bytes=");
            printd (Unsigned_32 (Total_Bytes));
            print (" new_phys=");
            print (Resume_Header.New_Kernel_Phys_Base);
            print (" old_phys=");
            println (Resume_Header.Old_Kernel_Phys_Base);

            if Unsigned_64 (Expected_Text_Start) /= Resume_Header.New_Kernel_Phys_Base
              or else Round_Trip_Virt /= To_Integer (Virtmem.stext'Address)
              or else Mem_mgr.kernelTextPages'First /= Virtmem.addrToPFN (Expected_Text_Start)
            then
                println ("HOT-SWAP: relocation self-check MISMATCH; aborting back");
                Abort_Back;
            end if;

            println ("HOT-SWAP: relocation & Mem_mgr elaboration K2P self-check PASS!");

            if (Resume_Header.Header_Flags and Header_Flag_Dry_Run_Abort) /= 0 then
                println ("HOT-SWAP: dry-run flag set -> triggering Layer-1 abort-back to old kernel");
                Abort_Back;
            end if;

            -- Validate & adopt SEC_PLATFORM_BOOT (only writes Kernel B .bss; abort-safe).
            declare
                Boot_Idx : constant Natural := Find_Section (KSA.Sec_Platform_Boot);
            begin
                if Boot_Idx = 0
                  or else Resume_Dir (Boot_Idx).Byte_Length /= Unsigned_64 (CuBit_Boot_Info.Raw_Block_Bytes)
                then
                    println ("HOT-SWAP: SEC_PLATFORM_BOOT missing/bad size -> aborting back");
                    Abort_Back;
                end if;
                declare
                    Raw_Addr : constant System.Address :=
                      Virtmem.P2Va (Capsule_Phys) + Storage_Offset (Resume_Dir (Boot_Idx).Byte_Offset);
                    Raw_Boot : CuBit_Boot_Info.Raw_Block with Import, Address => Raw_Addr;
                    Boot_OK  : Boolean := False;
                begin
                    Boot_Info.Adopt_Raw_Block (Raw_Boot, Boot_OK);
                    if not Boot_OK then
                        println ("HOT-SWAP: SEC_PLATFORM_BOOT validation FAILED -> aborting back");
                        Abort_Back;
                    end if;
                end;
            end;

            -- Path A: Early-Boot Forward Takeover (Probe 2)
            if (Resume_Header.Header_Flags and Header_Flag_Early_Boot_Takeover) /= 0 then
                declare
                    Pub_Idx : constant Natural := Find_Section (KSA.Sec_Publications);
                begin
                    if Pub_Idx = 0 or else Resume_Dir (Pub_Idx).Byte_Length < Early_Publications_Bytes then
                        println ("HOT-SWAP: early-boot SEC_PUBLICATIONS missing -> aborting back");
                        Abort_Back;
                    end if;
                    declare
                        Pub_Off   : constant Natural := Natural (Resume_Dir (Pub_Idx).Byte_Offset);
                        Log_Hdr   : constant Unsigned_64 := KSA.Get_U64 (Buf, Pub_Off);
                        Log_Rec   : constant Unsigned_64 := KSA.Get_U64 (Buf, Pub_Off + 8);
                        Log_Pages : constant Unsigned_64 := KSA.Get_U64 (Buf, Pub_Off + 16);
                        Trans_Res : KUS.Transition_Outcome;
                    begin
                        Boot_Info.Reserve_Hot_Swap_Range
                          (First => Resume_Header.New_Kernel_Phys_Base,
                           Limit => Resume_Header.New_Kernel_Phys_Base + Resume_Header.New_Kernel_Bytes);

                        if Resume_Header.Old_Kernel_Phys_Base >= 16#0100_0000#
                          and then Resume_Header.Old_Kernel_Bytes > 0
                        then
                            Boot_Info.Reserve_Hot_Swap_Range
                              (First => Resume_Header.Old_Kernel_Phys_Base,
                               Limit => Resume_Header.Old_Kernel_Phys_Base +
                                        Round_Up_Page (Resume_Header.Old_Kernel_Bytes));
                        end if;

                        if Log_Hdr /= 0 and then Log_Rec /= 0 and then Log_Pages > 0 then
                            Adopted_Log_Header_Phys  := Virtmem.PhysAddress (Log_Hdr);
                            Adopted_Log_Records_Phys := Virtmem.PhysAddress (Log_Rec);
                            Boot_Info.Reserve_Hot_Swap_Range
                              (First => Log_Hdr,
                               Limit => Log_Hdr + Unsigned_64 (Virtmem.PAGE_SIZE));
                            Boot_Info.Reserve_Hot_Swap_Range
                              (First => Log_Rec,
                               Limit => Log_Rec + Log_Pages * Unsigned_64 (Virtmem.PAGE_SIZE));
                        end if;

                        KUS.Enter_New_Kernel
                          (M             => Upgrade_State,
                           Prev_Gen      => Resume_Header.Swap_Generation,
                           Old_Phys_Base => Resume_Header.Old_Kernel_Phys_Base,
                           Old_Bytes     => Resume_Header.Old_Kernel_Bytes,
                           Outcome       => Trans_Res);

                        print ("HOT-SWAP: Phase-B early-boot takeover COMMITTED! swap_gen=");
                        printd (Unsigned_32 (Upgrade_State.Swap_Generation));
                        print (" log_hdr=");
                        print (Log_Hdr);
                        print (" log_rec=");
                        println (Log_Rec);
                    end;
                end;
                Mode := Resume_Early_Boot;
                return;
            end if;

            -- Path B: Live Userspace-Preserving Takeover
            if (Resume_Header.Header_Flags and Header_Flag_Live_Takeover) = 0 then
                println ("HOT-SWAP: unknown takeover mode flags -> aborting back");
                Abort_Back;
            end if;

            -- Phase-A strict size check on ALL 22 remaining mandatory sections!
            if not Check_Exact (KSA.Sec_Cutover_Meta,    Cutover_Meta_Bytes)
              or else not Check_Exact (KSA.Sec_Publications,    Publications_Live_Bytes)
              or else not Check_Exact (KSA.Sec_Time_And_Timers, Time_And_Timers_Bytes)
              or else not Check_Exact (KSA.Sec_ACPI_Snapshot,   acpi.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_Interrupt_Lines, Interrupt_Lines.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_Device_Vectors,  Device_Interrupts.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_Platform_Pool,   Platform_Pool.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_IOMMU,           DMA_Remapping.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_Storage_Pools,   StoragePools.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_Memory_Accounts, Memory_Accounting.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_Boot_Modules,    Modules.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_Image_Shares,    Image_Shares.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_Trust_Domains,   Process.Domains.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_Owned_Memory,    Process.Owned_Memory.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_DMA_Records,     Process.DMA.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_Memory_Objects,  Process.Memory_Objects.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_Endpoints,       Process.Created_Endpoints.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_Notifications,   Process.Notifications.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_Process_Reports, Process.Reports.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_Processes,       Process.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_Debug_Sessions,  Debug_Sessions.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_VM_Objects,      VM_Objects.Hot_Swap_State_Bytes)
              or else not Check_Exact (KSA.Sec_Phys_Buddy,      Buddy_Snap_Bytes)
            then
                println ("HOT-SWAP: Phase-A live section ABI size mismatch -> aborting back cleanly!");
                Abort_Back;
            end if;

            println ("HOT-SWAP: Phase-A ALL 24 live sections validated! Entering Phase-B live takeover...");
            Mode := Resume_Live_System;
        end;
    end Resume_From_Capsule;

    ---------------------------------------------------------------------------
    -- Phase-B Live System Rehydration (point of no return, called from kmain)
    ---------------------------------------------------------------------------
    procedure Find_Bundle_Item
      (Want_Kind : Unsigned_64;
       Addr      : out System.Address;
       Len       : out Unsigned_64;
       Found     : out Boolean)
    is
        Bundle_Name  : constant String := "hotswap-bundle";
        Bundle_Magic : constant Unsigned_64 := 16#4342_424E_444C_3031#; -- "CBBNDL01"
    begin
        Addr  := System.Null_Address;
        Len   := 0;
        Found := False;
        for I in 1 .. Boot_Info.Boot_Module_Count loop
            declare
                M    : constant Boot_Modules.Image := Boot_Info.Boot_Module (I);
                MLen : constant Unsigned_64 := Unsigned_64 (M.Limit - M.First);
            begin
                if M.Name.Length = Bundle_Name'Length
                  and then M.Name.Text (1 .. M.Name.Length) = Bundle_Name
                  and then MLen >= 16
                then
                    declare
                        Base  : constant System.Address := Virtmem.P2Va (Virtmem.PhysAddress (M.First));
                        Magic : constant Unsigned_64 := Get_U64_At (Base, 0);
                        Count : constant Unsigned_64 := Get_U64_At (Base, 8);
                    begin
                        if Magic = Bundle_Magic and then Count <= 16
                          and then 16 + Count * 24 <= MLen
                        then
                            for E in Unsigned_64 range 0 .. Count - 1 loop
                                declare
                                    Ent_Off  : constant Storage_Offset := Storage_Offset (16 + E * 24);
                                    E_Kind   : constant Unsigned_64 := Get_U64_At (Base, Ent_Off);
                                    E_Offset : constant Unsigned_64 := Get_U64_At (Base, Ent_Off + 8);
                                    E_Len    : constant Unsigned_64 := Get_U64_At (Base, Ent_Off + 16);
                                begin
                                    if E_Kind = Want_Kind
                                      and then E_Offset <= MLen
                                      and then E_Len <= MLen - E_Offset
                                    then
                                        Addr  := Base + Storage_Offset (E_Offset);
                                        Len   := E_Len;
                                        Found := True;
                                        return;
                                    end if;
                                end;
                            end loop;
                        end if;
                    end;
                    return;
                end if;
            end;
        end loop;
    end Find_Bundle_Item;

    procedure Chained_Rollback_Probe_Worker with No_Return;
    procedure Confirm_Probe_Worker with No_Return;

    procedure Complete_Live_Takeover
      (Areas      : in MemoryAreas.MemoryAreaArray;
       Idle_Entry : System.Address)
    is
        function mapIOFrame is new Mem_mgr.mapIOFrame (BuddyAllocator.allocFrame);
        Base : constant System.Address := Virtmem.P2Va (Resume_Capsule_Phys);
        OK   : Boolean := False;
        Trans_Res : KUS.Transition_Outcome;

        function Sec_Addr (Kind : KSA.Section_Kind_Code) return System.Address is
            Idx : constant Natural := Find_Section (Kind);
        begin
            return Base + Storage_Offset (Resume_Dir (Idx).Byte_Offset);
        end Sec_Addr;

        function Sec_Len (Kind : KSA.Section_Kind_Code) return Unsigned_64 is
            Idx : constant Natural := Find_Section (Kind);
        begin
            return Resume_Dir (Idx).Byte_Length;
        end Sec_Len;

        procedure Must_Adopt
          (Name  : String;
           Kind  : KSA.Section_Kind_Code;
           Adopt : not null access procedure
             (Src : System.Address; Bytes : Unsigned_64; OK : out Boolean))
        is
            Sub_OK : Boolean := False;
        begin
            Adopt (Sec_Addr (Kind), Sec_Len (Kind), Sub_OK);
            if not Sub_OK then
                println ("HOT-SWAP FATAL: live adopt failed for " & Name);
                x86.cli;
                x86.halt;
            end if;
        end Must_Adopt;
    begin
        -- Copy Cutover_Meta out of the capsule before we later free Capsule_Phys.
        declare
            Meta_In : Cutover_Meta_Record
              with Import, Address => Sec_Addr (KSA.Sec_Cutover_Meta);
        begin
            Adopted_Cutover_Meta := Meta_In;
        end;

        -- 1. Adopt BuddyAllocator (unlocks allocFrame / free for Kernel B).
        declare
            Buddy_In : BuddyAllocator.Hot_Swap_Snapshot
              with Import, Address => Sec_Addr (KSA.Sec_Phys_Buddy);
        begin
            Live_Buddy_Snap := Buddy_In;
            BuddyAllocator.Adopt_Snapshot (Live_Buddy_Snap);
        end;

        -- 2. Build Kernel B's strict W^X kernelP4 via adopted BuddyAllocator,
        --    replay all Process_Pool 2 MiB linear detaches, and switch CR3!
        Mem_mgr.setupWithBuddy (Areas);
        TLB_Context.Setup_This_CPU (Boot_CPU => True);
        x86.clearTaskSwitched;

        -- 3. Kernel_Window (P4[510]) + Process_Pool reclaim callback.
        Kernel_Window.Setup;
        Process_Pool.Setup;

        -- 4. StoragePools + Memory_Accounting (re-binds Buddy refund handler).
        Must_Adopt ("StoragePools",      KSA.Sec_Storage_Pools,   StoragePools.Adopt_Hot_Swap_State'Access);
        Must_Adopt ("Memory_Accounting", KSA.Sec_Memory_Accounts, Memory_Accounting.Adopt_Hot_Swap_State'Access);

        -- 5. Persistent publications (zero user PTE remapping needed!).
        declare
            Pub_In : Publications_Live_Payload
              with Import, Address => Sec_Addr (KSA.Sec_Publications);
        begin
            Live_Pub_Snap := Pub_In;
            if Live_Pub_Snap.Log_Header_Phys /= 0 and then Live_Pub_Snap.Log_Records_Phys /= 0 then
                Kernel_Log_Mapping.Adopt
                  (Header_Phys  => Virtmem.PhysAddress (Live_Pub_Snap.Log_Header_Phys),
                   Records_Phys => Virtmem.PhysAddress (Live_Pub_Snap.Log_Records_Phys));
            end if;
            if Live_Pub_Snap.Timeline_Phys /= 0 then
                Boot_Timeline.Adopt_Publication (Virtmem.PhysAddress (Live_Pub_Snap.Timeline_Phys));
            end if;
            Clock_Page.Adopt_Snapshot (Live_Pub_Snap.Clock_Snap);
            Publication_Pages.Adopt_Snapshot (Live_Pub_Snap.Pub_Pages_Snap);
            Cpu_Times_Page.Adopt_Snapshot (Live_Pub_Snap.Cpu_Times_Snap);
            Device_Memory_Diagnostics.Adopt_Snapshot (Live_Pub_Snap.Dev_Diag_Snap);
        end;

        -- 6. Time + Process.Wait_Timers
        declare
            T_Addr  : constant System.Address := Sec_Addr (KSA.Sec_Time_And_Timers);
            Time_Sz : constant Unsigned_64 := Align8 (Unsigned_64 (Time.Hot_Swap_Snapshot'Size / 8));
            T_In    : Time.Hot_Swap_Snapshot with Import, Address => T_Addr;
            WT_OK   : Boolean := False;
        begin
            Live_Time_Snap := T_In;
            Time.Adopt_Snapshot (Live_Time_Snap);
            Process.Wait_Timers.Adopt_Hot_Swap_State
              (T_Addr + Storage_Offset (Time_Sz),
               Process.Wait_Timers.Hot_Swap_State_Bytes,
               WT_OK);
            if not WT_OK then
                println ("HOT-SWAP FATAL: live adopt failed for Process.Wait_Timers");
                x86.cli;
                x86.halt;
            end if;
        end;

        -- 7. ACPI + Physical_Range_Map
        Must_Adopt ("ACPI", KSA.Sec_ACPI_Snapshot, acpi.Adopt_Hot_Swap_State'Access);
        Physical_Range_Map.Seal_From_Boot;

        -- 8. Live hardware MMIO mappings + controller software state (BEFORE
        --    Process.Adopt copies kernelP4[256..511] into every user P4!).
        if Adopted_Cutover_Meta.APIC_State.LAPIC_Phys /= 0 then
            if not mapIOFrame (Adopted_Cutover_Meta.APIC_State.LAPIC_Phys) then
                println ("HOT-SWAP FATAL: failed to map LAPIC MMIO");
                x86.cli;
                x86.halt;
            end if;
        end if;
        if acpi.ioapicAddr /= 0 then
            if not mapIOFrame (acpi.ioapicAddr) then
                println ("HOT-SWAP FATAL: failed to map IOAPIC MMIO");
                x86.cli;
                x86.halt;
            end if;
        end if;
        Interrupts.Adopt_APIC_State (Adopted_Cutover_Meta.APIC_State);
        if Interrupts.lapicAddr /= System.Null_Address then
            IPI.init (Interrupts.lapicAddr);
        end if;

        Must_Adopt ("Interrupt_Lines",   KSA.Sec_Interrupt_Lines, Interrupt_Lines.Adopt_Hot_Swap_State'Access);
        Must_Adopt ("Device_Interrupts", KSA.Sec_Device_Vectors,  Device_Interrupts.Adopt_Hot_Swap_State'Access);
        Must_Adopt ("Platform_Pool",     KSA.Sec_Platform_Pool,   Platform_Pool.Adopt_Hot_Swap_State'Access);
        Must_Adopt ("DMA_Remapping",     KSA.Sec_IOMMU,           DMA_Remapping.Adopt_Hot_Swap_State'Access);

        -- 9. Modules, Image_Shares, Process children, Process, Debug_Sessions
        Must_Adopt ("Modules",           KSA.Sec_Boot_Modules,    Modules.Adopt_Hot_Swap_State'Access);
        Must_Adopt ("Image_Shares",      KSA.Sec_Image_Shares,    Image_Shares.Adopt_Hot_Swap_State'Access);
        Must_Adopt ("Process.Domains",   KSA.Sec_Trust_Domains,   Process.Domains.Adopt_Hot_Swap_State'Access);
        Must_Adopt ("Process.Owned_Mem", KSA.Sec_Owned_Memory,    Process.Owned_Memory.Adopt_Hot_Swap_State'Access);
        Must_Adopt ("Process.DMA",       KSA.Sec_DMA_Records,     Process.DMA.Adopt_Hot_Swap_State'Access);
        Must_Adopt ("Process.Mem_Obj",   KSA.Sec_Memory_Objects,  Process.Memory_Objects.Adopt_Hot_Swap_State'Access);
        Must_Adopt ("Process.Endpoints", KSA.Sec_Endpoints,       Process.Created_Endpoints.Adopt_Hot_Swap_State'Access);
        Must_Adopt ("Process.Notif",     KSA.Sec_Notifications,   Process.Notifications.Adopt_Hot_Swap_State'Access);
        Must_Adopt ("Process.Reports",   KSA.Sec_Process_Reports, Process.Reports.Adopt_Hot_Swap_State'Access);

        Process.Adopt_Hot_Swap_State
          (Src        => Sec_Addr (KSA.Sec_Processes),
           Bytes      => Sec_Len (KSA.Sec_Processes),
           Idle_Entry => Idle_Entry,
           Wire_User  => Hotswap_Continuations.Wire_User_Thread'Access,
           OK         => OK);
        if not OK then
            println ("HOT-SWAP FATAL: live adopt failed for Process");
            x86.cli;
            x86.halt;
        end if;

        Must_Adopt ("Debug_Sessions", KSA.Sec_Debug_Sessions, Debug_Sessions.Adopt_Hot_Swap_State'Access);
        Must_Adopt ("VM_Objects",     KSA.Sec_VM_Objects,     VM_Objects.Adopt_Hot_Swap_State'Access);
        VM_Objects.Setup_This_CPU;

        -- 9.5. Transition parked SMP APs directly into Kernel B in 64-bit long mode!
        if Adopted_Cutover_Meta.Online_AP_Mask /= 0 then
            declare
                Map_OK : Boolean := False;
                TD     : constant System.Address :=
                  Virtmem.P2Va (Adopted_Cutover_Meta.Tramp_Data_Phys);
            begin
                AP_Schedule_Gate_Open := False;
                Mem_mgr.mapHotswapTrampoline
                  (Adopted_Cutover_Meta.Tramp_Code_Phys,
                   Adopted_Cutover_Meta.Tramp_Data_Phys,
                   Map_OK);
                if not Map_OK then
                    println ("HOT-SWAP FATAL: failed to map P4[508] for AP resume");
                    x86.cli;
                    x86.halt;
                end if;
                Put_U64_At (TD, 16#068#, Unsigned_64 (Mem_mgr.kernelRoot));
                Put_U64_At (TD, 16#070#, Unsigned_64 (To_Integer (AP_Resume_Stub'Address)));
                Memory_Fence;
                Put_U64_At (TD, 16#078#, 1); -- AP_Release_Epoch = 1 -> enter Kernel B!
                Memory_Fence;
                while Get_U64_At (TD, 16#0B8#) /= Adopted_Cutover_Meta.Online_AP_Mask loop
                    System.Machine_Code.Asm ("pause", Volatile => True);
                end loop;
                Mem_mgr.unmapHotswapTrampoline;
                print ("HOT-SWAP: all SMP APs transitioned in 64-bit long mode! mask=");
                println (Adopted_Cutover_Meta.Online_AP_Mask);
            end;
        end if;

        -- 10. Free 100% of cutover scratch frames back to BuddyAllocator!
        for I in 1 .. Adopted_Cutover_Meta.Trans_PT_Count loop
            if Adopted_Cutover_Meta.Trans_PT_Frames (I) /= 0 then
                BuddyAllocator.freeFrame (Adopted_Cutover_Meta.Trans_PT_Frames (I));
            end if;
        end loop;
        if Adopted_Cutover_Meta.Trans_P4_Phys /= 0 then
            BuddyAllocator.freeFrame (Adopted_Cutover_Meta.Trans_P4_Phys);
        end if;
        if Adopted_Cutover_Meta.Tramp_Code_Phys /= 0 then
            BuddyAllocator.freeFrame (Adopted_Cutover_Meta.Tramp_Code_Phys);
        end if;
        if Adopted_Cutover_Meta.Tramp_Data_Phys /= 0 then
            BuddyAllocator.freeFrame (Adopted_Cutover_Meta.Tramp_Data_Phys);
        end if;
        if Adopted_Cutover_Meta.Capsule_Phys /= 0 then
            BuddyAllocator.free
              (Adopted_Cutover_Meta.Capsule_Order,
               Virtmem.P2Va (Adopted_Cutover_Meta.Capsule_Phys));
        end if;
        Resume_Capsule_Phys := 0;

        -- 11. Re-enroll the boot-authenticated trust anchor from the adopted
        --     CuBit_Boot_Info.Raw_Block (chain of trust never weakens across
        --     N consecutive swaps!), advance SPARK upgrade state machine,
        --     refresh live Facts_Page kernel identity, and initialize lock.
        Kernel_Crypto.Enroll_From_Boot_Info
          (Secure_Boot_On   => Boot_Info.Secure_Boot_Enabled,
           Has_Anchor       => Boot_Info.Has_Trust_Anchor,
           Embedded         => Boot_Info.Trust_Anchor_Embedded,
           Manifest_Signed  => Boot_Info.Boot_Manifest_Signed,
           Anchor           => Boot_Info.Boot_Trust_Anchor,
           Min_SVN          => Boot_Info.Min_Security_Version,
           PreBoot_DMA_Prot => Boot_Info.PreBoot_DMA_Protected,
           Has_Next_Anchor  => Boot_Info.Has_Next_Trust_Anchor,
           Next_Anchor_Rec  => Boot_Info.Next_Trust_Anchor);
        Kernel_Crypto.Advance_Min_SVN (Adopted_Cutover_Meta.Active_Min_SVN);
        if Kernel_Crypto.Has_Trust_Anchor then
            print ("HOT-SWAP: inherited boot trust anchor (Ed25519 key_id=");
            print (Kernel_Crypto.Current_Anchor.Key_ID);
            print (if Kernel_Crypto.Is_Boot_Locked then ", locked)" else ")");
            println ("");
        end if;

        -- 11b. BOOT-001.10: Re-attach native TPM2 CRB/TIS driver (without
        --      resetting TPM) and extend PCR 11 with the successor kernel's
        --      identity and verified SHA-384 digest so attestation never drifts.
        TPM2_Driver.Setup (Is_Hot_Swap => True);
        if TPM2_Driver.Is_Present then
            declare
                TPM_Ext_OK : Boolean;
            begin
                TPM2_Driver.Extend_Hot_Swap_Kernel
                  (Package_ID => Build.PACKAGE_ID,
                   Version    => Build.VERSION,
                   SVN        => Build.SECURITY_VERSION,
                   ELF_SHA384 => Adopted_Cutover_Meta.Candidate_ELF_SHA384,
                   OK         => TPM_Ext_OK);
            end;
        end if;

        Running_Kernel_Bytes := Resume_Header.New_Kernel_Bytes;
        Spinlocks.Initialize (Upgrade_Lock);
        KUS.Enter_New_Kernel
          (M             => Upgrade_State,
           Prev_Gen      => Resume_Header.Swap_Generation,
           Old_Phys_Base => Resume_Header.Old_Kernel_Phys_Base,
           Old_Bytes     => Resume_Header.Old_Kernel_Bytes,
           Outcome       => Trans_Res);

        Publication_Pages.Publish_Kernel_Identity
          (Swap_Generation => Upgrade_State.Swap_Generation,
           Phys_Base       => Unsigned_64
             (Virtmem.K2P (To_Integer (Virtmem.KERNEL_START_VIRT'Address))));

        print ("HOT-SWAP: Phase-B LIVE TAKEOVER COMPLETE! ");
        print (Build.PACKAGE_ID);
        print (" ");
        print (Build.VERSION);
        print (" swap_gen=");
        printd (Unsigned_32 (Upgrade_State.Swap_Generation));
        print (" Kernel_Log_Records=");
        printd (Unsigned_32 (Build.Kernel_Log_Records));
        print (" phys_delta=");
        println (Virtmem.Kernel_Phys_Delta);

        -- Optional chained A -> B -> A Layer-2 rollback & reclaim probe:
        -- preserve buddy-backed rollback payload from Cutover_Meta (never detached
        -- by Process_Pool). gen=1 triggers Layer-2 rollback; gen=2 confirms & frees.
        Saved_Rollback_Phys  := Adopted_Cutover_Meta.Rollback_Buf_Phys;
        Saved_Rollback_Order := Adopted_Cutover_Meta.Rollback_Buf_Order;
        Saved_Rollback_Bytes := Adopted_Cutover_Meta.Rollback_Buf_Bytes;
        if Saved_Rollback_Phys /= 0 and then Saved_Rollback_Bytes > 48 then
            if Upgrade_State.Swap_Generation = 1 then
                Process.startWorker (Chained_Rollback_Probe_Worker'Address, "HotSwapRollb    ");
            elsif Upgrade_State.Swap_Generation = 2 then
                Process.startWorker (Confirm_Probe_Worker'Address, "HotSwapConf     ");
            end if;
        end if;
    end Complete_Live_Takeover;

    procedure Release_AP_Schedulers is
    begin
        Memory_Fence;
        AP_Schedule_Gate_Open := True;
    end Release_AP_Schedulers;

    procedure Wait_For_AP_Scheduler_Gate is
    begin
        while not AP_Schedule_Gate_Open loop
            System.Machine_Code.Asm ("pause", Volatile => True);
        end loop;
    end Wait_For_AP_Scheduler_Gate;

    function Has_Adopted_Log return Boolean is
      (Adopted_Log_Header_Phys /= 0 and then Adopted_Log_Records_Phys /= 0);

    procedure Adopt_Kernel_Log is
    begin
        if Has_Adopted_Log then
            Kernel_Log_Mapping.Adopt
              (Header_Phys  => Adopted_Log_Header_Phys,
               Records_Phys => Adopted_Log_Records_Phys);
            println ("HOT-SWAP: adopted persistent Kernel_Log ring (Kernel A + B lines unified)");
        end if;
    end Adopt_Kernel_Log;

    ---------------------------------------------------------------------------
    -- Boot-module self-test probes:
    --   "hotswap-next-kernel"     -> Slice 2A dry-run + Layer-1 abort-back
    --   "hotswap-takeover-kernel" -> Slice 2B-1 forward early-boot takeover
    --   "hotswap-live-kernel"     -> Slice 2B-2 live userspace-preserving swap
    ---------------------------------------------------------------------------
    procedure Run_Boot_Probe_If_Present is
        Dry_Name      : constant String := "hotswap-next-kernel";
        Takeover_Name : constant String := "hotswap-takeover-kernel";
        Live_Name     : constant String := "hotswap-live-kernel";
        Bundle_Name   : constant String := "hotswap-bundle";
        type Probe_Kind is (Probe_None, Probe_Dry, Probe_Early_Takeover, Probe_Live, Probe_Bundle);
        Found_Idx : Natural := 0;
        Kind      : Probe_Kind := Probe_None;
    begin
        if Upgrade_State.Swap_Generation > 0 or else Virtmem.Kernel_Phys_Delta /= 0 then
            return;
        end if;

        for I in 1 .. Boot_Info.Boot_Module_Count loop
            declare
                Item : constant Boot_Modules.Image := Boot_Info.Boot_Module (I);
            begin
                if Item.Name.Length = Bundle_Name'Length
                  and then Item.Name.Text (1 .. Item.Name.Length) = Bundle_Name
                then
                    Found_Idx := I;
                    Kind := Probe_Bundle;
                    exit;
                elsif Item.Name.Length = Live_Name'Length
                  and then Item.Name.Text (1 .. Item.Name.Length) = Live_Name
                then
                    Found_Idx := I;
                    Kind := Probe_Live;
                    exit;
                elsif Item.Name.Length = Takeover_Name'Length
                  and then Item.Name.Text (1 .. Item.Name.Length) = Takeover_Name
                then
                    Found_Idx := I;
                    Kind := Probe_Early_Takeover;
                    exit;
                elsif Item.Name.Length = Dry_Name'Length
                  and then Item.Name.Text (1 .. Item.Name.Length) = Dry_Name
                then
                    Found_Idx := I;
                    Kind := Probe_Dry;
                    exit;
                end if;
            end;
        end loop;

        if Found_Idx = 0 or else Kind = Probe_None then
            return;
        end if;

        if Kind = Probe_Bundle then
            declare
                PK_Addr, ELF_Addr, Sig_Addr : System.Address;
                PK_Len, ELF_Len, Sig_Len    : Unsigned_64;
                Has_PK, Has_ELF, Has_Sig    : Boolean;
                Res                         : ABI.Outcome;
            begin
                Find_Bundle_Item (1, PK_Addr, PK_Len, Has_PK);
                Find_Bundle_Item (2, ELF_Addr, ELF_Len, Has_ELF);
                Find_Bundle_Item (3, Sig_Addr, Sig_Len, Has_Sig);
                if Has_PK and then PK_Len = 32 then
                    if Kernel_Crypto.Is_Boot_Locked then
                        println ("HOT-SWAP PROBE: boot trust anchor already locked from cubit-boot (immutable)");
                    else
                        declare
                            PK : SPARKNaCl.Bytes_32 with Import, Address => PK_Addr;
                        begin
                            Kernel_Crypto.Enroll_Ed25519_Anchor (PK);
                            println ("HOT-SWAP PROBE: enrolled FIPS 186-5 Ed25519 trust anchor (fail-closed)");
                        end;
                    end if;
                end if;
                if not Has_ELF or else ELF_Len = 0 then
                    println ("HOT-SWAP PROBE: bundle missing Kernel B ELF");
                    return;
                end if;
                println ("HOT-SWAP PROBE: found 'hotswap-live-kernel' -> pre-staging for post-boot live swap");
                Stage_Raw_ELF
                  (ELF_Virt  => ELF_Addr,
                   ELF_Bytes => ELF_Len,
                   Result    => Res,
                   Sig_Virt  => (if Has_Sig then Sig_Addr else System.Null_Address),
                   Sig_Bytes => (if Has_Sig then Sig_Len else 0));
                if Res = ABI.OK then
                    Live_Probe_Armed := True;
                    -- If bundle also carries a rollback kernel (kind=4), copy
                    -- (PK[32] || Sig_Len[8] || ELF_Len[8] || Sig || ELF) into a
                    -- buddy-owned block so Process_Pool never detaches it!
                    declare
                        R_ELF_Addr, R_Sig_Addr : System.Address;
                        R_ELF_Len, R_Sig_Len   : Unsigned_64;
                        Has_R_ELF, Has_R_Sig   : Boolean;
                    begin
                        Find_Bundle_Item (4, R_ELF_Addr, R_ELF_Len, Has_R_ELF);
                        Find_Bundle_Item (5, R_Sig_Addr, R_Sig_Len, Has_R_Sig);
                        if Has_R_ELF and then R_ELF_Len > 0 then
                            declare
                                S_Len  : constant Unsigned_64 := (if Has_R_Sig then R_Sig_Len else 0);
                                Total  : constant Unsigned_64 := 48 + S_Len + R_ELF_Len;
                                Ord    : constant BuddyAllocator.Order :=
                                  BuddyAllocator.getOrder (Storage_Count (Total));
                                Dst    : System.Address := System.Null_Address;
                            begin
                                BuddyAllocator.alloc (Ord, Dst);
                                if Dst /= System.Null_Address then
                                    if Has_PK and then PK_Len = 32 then
                                        Util.memCopy (Dst, PK_Addr, 32);
                                    else
                                        declare
                                            Ignore_Z : constant System.Address := Util.memSet (Dst, 0, 32);
                                            pragma Unreferenced (Ignore_Z);
                                        begin
                                            null;
                                        end;
                                    end if;
                                    Put_U64_At (Dst, 32, S_Len);
                                    Put_U64_At (Dst, 40, R_ELF_Len);
                                    if S_Len > 0 then
                                        Util.memCopy (Dst + Storage_Offset (48), R_Sig_Addr, Storage_Count (S_Len));
                                    end if;
                                    Util.memCopy
                                      (Dst + Storage_Offset (48 + S_Len),
                                       R_ELF_Addr,
                                       Storage_Count (R_ELF_Len));
                                    Saved_Rollback_Phys  := Virtmem.V2P (To_Integer (Dst));
                                    Saved_Rollback_Order := Ord;
                                    Saved_Rollback_Bytes := Total;
                                end if;
                            end;
                        end if;
                    end;
                else
                    println ("HOT-SWAP PROBE: live pre-stage FAILED");
                end if;
            end;
            return;
        end if;

        declare
            Item     : constant Boot_Modules.Image := Boot_Info.Boot_Module (Found_Idx);
            Len      : constant Unsigned_64 := Unsigned_64 (Item.Limit - Item.First);
            Res      : ABI.Outcome;
        begin
            case Kind is
                when Probe_Live =>
                    println ("HOT-SWAP PROBE: found 'hotswap-live-kernel' -> pre-staging for post-boot live swap");
                    Stage_Raw_ELF (Virtmem.P2Va (Virtmem.PhysAddress (Item.First)), Len, Res);
                    if Res = ABI.OK then
                        Live_Probe_Armed := True;
                    else
                        println ("HOT-SWAP PROBE: live pre-stage FAILED");
                    end if;

                when Probe_Early_Takeover =>
                    println ("HOT-SWAP PROBE: found boot module 'hotswap-takeover-kernel' (forward Phase-B takeover)");
                    Stage_Raw_ELF (Virtmem.P2Va (Virtmem.PhysAddress (Item.First)), Len, Res);
                    if Res /= ABI.OK then
                        println ("HOT-SWAP PROBE: Stage FAILED");
                        return;
                    end if;
                    Commit_Staged
                      (Dry_Run_Abort       => False,
                       Early_Boot_Takeover => True,
                       Result              => Res);
                    println ("HOT-SWAP PROBE: forward takeover aborted back to Kernel A!");
                    Abort_Staged (Res);

                when Probe_Dry =>
                    println ("HOT-SWAP PROBE: found boot module 'hotswap-next-kernel'");
                    Stage_Raw_ELF (Virtmem.P2Va (Virtmem.PhysAddress (Item.First)), Len, Res);
                    if Res /= ABI.OK then
                        println ("HOT-SWAP PROBE: Stage FAILED");
                        return;
                    end if;
                    Commit_Staged
                      (Dry_Run_Abort       => True,
                       Early_Boot_Takeover => False,
                       Result              => Res);
                    if Res /= ABI.OK then
                        println ("HOT-SWAP PROBE: Commit dry-run FAILED");
                    else
                        println ("HOT-SWAP PROBE: Stage -> W^X Cutover -> Relocated Kernel B -> Layer-1 Abort-Back PASS!");
                    end if;
                    Abort_Staged (Res);

                when Probe_None | Probe_Bundle =>
                    null;
            end case;
        end;
    end Run_Boot_Probe_If_Present;

    procedure Live_Swap_Probe_Worker with No_Return is
        Res : ABI.Outcome;
        Waited_Ms : Unsigned_64 := 0;
    begin
        -- Wait until userspace boot timeline closes (or 8s max), then give
        -- shell/drivers an extra 2.5s to settle before triggering live hot-swap.
        while Boot_Timeline.Recording and then Waited_Ms < 8_000 loop
            Process.sleep (250_000);
            Waited_Ms := Waited_Ms + 250;
        end loop;
        Process.sleep (2_500_000);

        println ("HOT-SWAP LIVE PROBE: userspace is up! Triggering live userspace-preserving hot-swap...");
        Commit_Live_Staged
          (Commit_Caller => PerCPUData.getCurrentThread,
           Result        => Res);

        print ("HOT-SWAP LIVE PROBE: Commit_Live_Staged returned (abort/error): ");
        printdln (Unsigned_32 (ABI.Outcome_Word (Res)));
        loop
            Process.suspend;
        end loop;
    end Live_Swap_Probe_Worker;

    procedure Start_Live_Swap_Probe_If_Present is
    begin
        if Live_Probe_Armed then
            Process.startWorker (Live_Swap_Probe_Worker'Address, "HotSwapProbe    ");
        end if;
    end Start_Live_Swap_Probe_If_Present;

    procedure Confirm_Healthy_Internal
      (Generation    : Unsigned_64;
       Reclaim_Old   : out Boolean;
       Reclaim_Base  : out Unsigned_64;
       Reclaim_Bytes : out Unsigned_64;
       Result        : out ABI.Outcome)
    is
        Trans_Res : KUS.Transition_Outcome;
    begin
        Reclaim_Old   := False;
        Reclaim_Base  := 0;
        Reclaim_Bytes := 0;

        Spinlocks.enterCriticalSection (Upgrade_Lock);
        KUS.Confirm_Healthy
          (M             => Upgrade_State,
           Generation    => Generation,
           Reclaim_Old   => Reclaim_Old,
           Reclaim_Base  => Reclaim_Base,
           Reclaim_Bytes => Reclaim_Bytes,
           Outcome       => Trans_Res);
        Spinlocks.exitCriticalSection (Upgrade_Lock);

        if Trans_Res = KUS.OK then
            if Kernel_Crypto.Signing_Required then
                Kernel_Crypto.Advance_Min_SVN (Build.SECURITY_VERSION);
            end if;
            if Hotswap_Watchdog.Disarm then
                println ("hot-swap: disarmed Layer-3 i6300esb hardware watchdog");
            end if;
            if Reclaim_Old
              and then Reclaim_Base >= 16#0100_0000#
              and then Reclaim_Bytes > 0
            then
                BuddyAllocator.free
                  (BuddyAllocator.getOrder (Storage_Count (Reclaim_Bytes)),
                   Virtmem.P2Va (Virtmem.PhysAddress (Reclaim_Base)));
                print ("hot-swap: Confirm_Healthy reclaimed old kernel at phys ");
                print (Reclaim_Base);
                print (" bytes ");
                println (Reclaim_Bytes);
            end if;
            Result := ABI.OK;
        elsif Trans_Res = KUS.Generation_Mismatch then
            Result := ABI.Generation_Mismatch;
        else
            Result := ABI.Invalid_Phase;
        end if;
    end Confirm_Healthy_Internal;

    procedure Chained_Rollback_Probe_Worker is
        Res : ABI.Outcome;
    begin
        -- Let resumed userspace run cleanly under Kernel B (0.2.0) first.
        Process.sleep (2_500_000);
        if Saved_Rollback_Phys = 0 or else Saved_Rollback_Bytes <= 48 then
            println ("HOT-SWAP ROLLBACK PROBE: rollback buffer not present");
        else
            declare
                Base    : constant System.Address := Virtmem.P2Va (Saved_Rollback_Phys);
                PK      : SPARKNaCl.Bytes_32 with Import, Address => Base;
                Sig_Len : constant Unsigned_64 := Get_U64_At (Base, 32);
                ELF_Len : constant Unsigned_64 := Get_U64_At (Base, 40);
                Sig_Ptr : constant System.Address :=
                  (if Sig_Len > 0 then Base + Storage_Offset (48) else System.Null_Address);
                ELF_Ptr : constant System.Address := Base + Storage_Offset (48 + Sig_Len);
            begin
                if Sig_Len > 0 and then not Kernel_Crypto.Is_Boot_Locked then
                    Kernel_Crypto.Enroll_Ed25519_Anchor (PK);
                end if;
                println ("HOT-SWAP ROLLBACK PROBE: staging 'hotswap-rollback-kernel' from Awaiting_Confirm (Layer-2 rollback)...");
                Stage_Raw_ELF
                  (ELF_Virt  => ELF_Ptr,
                   ELF_Bytes => ELF_Len,
                   Result    => Res,
                   Sig_Virt  => Sig_Ptr,
                   Sig_Bytes => Sig_Len);
                if Res = ABI.OK then
                    println ("HOT-SWAP ROLLBACK PROBE: committing Layer-2 forward rollback swap...");
                    Commit_Live_Staged
                      (Commit_Caller => PerCPUData.getCurrentThread,
                       Result        => Res);
                end if;
                print ("HOT-SWAP ROLLBACK PROBE: finished with outcome ");
                printdln (Unsigned_32 (ABI.Outcome_Word (Res)));
            end;
        end if;
        loop
            Process.suspend;
        end loop;
    end Chained_Rollback_Probe_Worker;

    procedure Confirm_Probe_Worker is
        Reclaimed     : Boolean;
        Reclaim_Base  : Unsigned_64;
        Reclaim_Bytes : Unsigned_64;
        Res           : ABI.Outcome;
    begin
        Process.sleep (1_000_000);
        Confirm_Healthy_Internal (2, Reclaimed, Reclaim_Base, Reclaim_Bytes, Res);
        if Saved_Rollback_Phys /= 0 then
            BuddyAllocator.free (Saved_Rollback_Order, Virtmem.P2Va (Saved_Rollback_Phys));
            Saved_Rollback_Phys  := 0;
            Saved_Rollback_Order := 0;
            Saved_Rollback_Bytes := 0;
        end if;
        if Res = ABI.OK then
            println ("HOT-SWAP CONFIRM PROBE: Confirm_Healthy(gen=2) PASS!");
        else
            print ("HOT-SWAP CONFIRM PROBE: Confirm_Healthy(gen=2) FAILED outcome=");
            printdln (Unsigned_32 (ABI.Outcome_Word (Res)));
        end if;
        loop
            Process.suspend;
        end loop;
    end Confirm_Probe_Worker;

    procedure Live_Commit_Worker with No_Return is
        Res : ABI.Outcome;
    begin
        -- Allow the CAP_KERNEL_UPGRADE Commit caller to finish receiving its
        -- SYSCALL_CALL reply before CPU 0 raises the syscall-entry barrier.
        Process.sleep (15_000);
        println ("hot-swap: userspace Commit worker executing live cutover on CPU 0...");
        Commit_Live_Staged
          (Commit_Caller => PerCPUData.getCurrentThread,
           Result        => Res,
           Watchdog_Ms   => Live_Commit_Watchdog_Ms);
        Spinlocks.enterCriticalSection (Upgrade_Lock);
        Live_Commit_Armed := False;
        Spinlocks.exitCriticalSection (Upgrade_Lock);
        print ("hot-swap: userspace Commit returned (abort/error): ");
        printdln (Unsigned_32 (ABI.Outcome_Word (Res)));
        loop
            Process.suspend;
        end loop;
    end Live_Commit_Worker;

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

        elsif Request.tag.label = ABI.Label_Of (ABI.Query_Identity) then
            if not Readable then
                Answer (ABI.Not_Permitted);
                return;
            end if;
            declare
                Id : constant KIA.Kernel_Identity := Kernel_Note.Running_Identity;
                Phys_Base : constant Unsigned_64 :=
                  Unsigned_64 (Virtmem.K2P (To_Integer (Virtmem.KERNEL_START_VIRT'Address)));
            begin
                Answer
                  (ABI.OK,
                   KIA.Pack_Version (Id.Version),
                   Phys_Base,
                   KIA.Pack_ASCII_8 (Id.Commit_Hex, 1));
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
                Res           : ABI.Outcome;
            begin
                Confirm_Healthy_Internal
                  (Generation    => Request.words (ABI.Confirm_Gen_Word),
                   Reclaim_Old   => Reclaim_Old,
                   Reclaim_Base  => Reclaim_Base,
                   Reclaim_Bytes => Reclaim_Bytes,
                   Result        => Res);
                if Res = ABI.OK then
                    Answer (ABI.OK, (if Reclaim_Old then 1 else 0), Reclaim_Base, Reclaim_Bytes);
                else
                    Answer (Res);
                end if;
            end;

        elsif Request.tag.label = ABI.Label_Of (ABI.Stage) then
            if not Writable then
                Answer (ABI.Not_Permitted);
                return;
            end if;
            declare
                ELF_Handle : constant Unsigned_64 := Request.words (ABI.Stage_ELF_Handle_Word);
                ELF_Bytes  : constant Unsigned_64 := Request.words (ABI.Stage_ELF_Bytes_Word);
                Sig_Handle : constant Unsigned_64 := Request.words (ABI.Stage_Sig_Handle_Word);
                Sig_Bytes  : constant Unsigned_64 := Request.words (ABI.Stage_Sig_Bytes_Word);
                ELF_Ord    : BuddyAllocator.Order;
                ELF_Virt   : System.Address := System.Null_Address;
                Sig_Ord    : BuddyAllocator.Order := 0;
                Sig_Virt   : System.Address := System.Null_Address;
                Copy_OK    : Boolean := False;
                Res        : ABI.Outcome := ABI.Bad_ELF;
                St_Phys    : Unsigned_64 := 0;
                St_Bytes   : Unsigned_64 := 0;
                Next_Gen   : Unsigned_64 := 0;
            begin
                if ELF_Handle = 0
                  or else ELF_Bytes < 64
                  or else ELF_Bytes > Unsigned_64 (ELF_Loader.Max_Kernel_Bytes)
                  or else Sig_Bytes > Unsigned_64 (Kernel_Signature_ABI.Max_Envelope_Bytes)
                  or else (Sig_Handle = 0 and then Sig_Bytes > 0)
                  or else (Sig_Handle /= 0 and then Sig_Bytes = 0)
                then
                    Answer (ABI.Malformed);
                    return;
                end if;

                ELF_Ord := BuddyAllocator.getOrder (Storage_Count (ELF_Bytes));
                BuddyAllocator.alloc (ELF_Ord, ELF_Virt);
                if ELF_Virt = System.Null_Address then
                    Answer (ABI.Out_Of_Memory);
                    return;
                end if;

                Process.Memory_Objects.Copy_Out
                  (Caller => Caller,
                   Handle => ELF_Handle,
                   Dest   => ELF_Virt,
                   Bytes  => ELF_Bytes,
                   OK     => Copy_OK);
                if not Copy_OK then
                    BuddyAllocator.free (ELF_Ord, ELF_Virt);
                    Answer (ABI.Malformed);
                    return;
                end if;

                if Sig_Handle /= 0 then
                    Sig_Ord := BuddyAllocator.getOrder (Storage_Count (Sig_Bytes));
                    BuddyAllocator.alloc (Sig_Ord, Sig_Virt);
                    if Sig_Virt = System.Null_Address then
                        BuddyAllocator.free (ELF_Ord, ELF_Virt);
                        Answer (ABI.Out_Of_Memory);
                        return;
                    end if;
                    Process.Memory_Objects.Copy_Out
                      (Caller => Caller,
                       Handle => Sig_Handle,
                       Dest   => Sig_Virt,
                       Bytes  => Sig_Bytes,
                       OK     => Copy_OK);
                    if not Copy_OK then
                        BuddyAllocator.free (Sig_Ord, Sig_Virt);
                        BuddyAllocator.free (ELF_Ord, ELF_Virt);
                        Answer (ABI.Malformed);
                        return;
                    end if;
                end if;

                Spinlocks.enterCriticalSection (Upgrade_Lock);
                Stage_Raw_ELF (ELF_Virt, ELF_Bytes, Res, Sig_Virt, Sig_Bytes);
                if Res = ABI.OK then
                    St_Phys  := Upgrade_State.Staged_Phys_Base;
                    St_Bytes := Upgrade_State.Staged_Bytes;
                    Next_Gen := Upgrade_State.Swap_Generation + 1;
                end if;
                Spinlocks.exitCriticalSection (Upgrade_Lock);

                if Sig_Virt /= System.Null_Address then
                    BuddyAllocator.free (Sig_Ord, Sig_Virt);
                end if;
                BuddyAllocator.free (ELF_Ord, ELF_Virt);
                Answer (Res, St_Phys, St_Bytes, Next_Gen);
            end;

        elsif Request.tag.label = ABI.Label_Of (ABI.Commit) then
            if not Writable then
                Answer (ABI.Not_Permitted);
                return;
            end if;
            declare
                Watchdog_Ms : constant Unsigned_64 := Request.words (ABI.Commit_Watchdog_Ms_Word);
                Flags       : constant Unsigned_64 := Request.words (ABI.Commit_Flags_Word);
                Res         : ABI.Outcome;
                Target_Gen  : Unsigned_64 := 0;
                Can_Start   : Boolean := False;
            begin
                if (Flags and ABI.Commit_Flag_Dry_Run_Abort) /= 0 then
                    Commit_Staged
                      (Dry_Run_Abort       => True,
                       Early_Boot_Takeover => False,
                       Result              => Res);
                    Answer (Res);
                    return;
                end if;

                Spinlocks.enterCriticalSection (Upgrade_Lock);
                if Upgrade_State.Phase = KUS.Staged and then not Live_Commit_Armed then
                    Live_Commit_Armed := True;
                    if Watchdog_Ms = 0 then
                        Live_Commit_Watchdog_Ms := 15_000;
                    elsif Watchdog_Ms < 5_000 then
                        Live_Commit_Watchdog_Ms := 5_000;
                    elsif Watchdog_Ms > 60_000 then
                        Live_Commit_Watchdog_Ms := 60_000;
                    else
                        Live_Commit_Watchdog_Ms := Unsigned_32 (Watchdog_Ms);
                    end if;
                    Target_Gen        := Upgrade_State.Swap_Generation + 1;
                    Can_Start         := True;
                end if;
                Spinlocks.exitCriticalSection (Upgrade_Lock);

                if not Can_Start then
                    Answer (ABI.Invalid_Phase);
                    return;
                end if;

                Process.startWorker (Live_Commit_Worker'Address, "HotSwapCommit   ");
                Answer (ABI.OK, Target_Gen, Watchdog_Ms, 0);
            end;

        else
            Answer (ABI.Unknown_Operation);
        end if;
    end Call;

end Kernel_Upgrade;
