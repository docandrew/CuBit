-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- AArch64 Live Kernel Hot-Swap Engine (`Kernel_Upgrade`).
--
-- @description
-- Implements complete AArch64 kernel hot-swap lifecycle:
--   * Stage_Raw_ELF with ELF_Loader.Parse_Plan (Arch_AArch64), FIPS 180-4
--     SHA-384 + FIPS 186-5 Ed25519 / ECDSA P-384 signature enforcement via
--     Kernel_Crypto and monotonic SVN anti-rollback.
--   * Strict W^X higher-half transition TTBR1_EL1 (Trans_P4_Phys) and W^X
--     identity-mapped TTBR0_EL1 cutover trampoline (Tramp_TTBR0_Phys),
--     with PoC D-cache cleaning and IS I-cache invalidation.
--   * Layer-1 pre-resume abort-back cleanly returning to intact Kernel A.
--   * Early-boot forward takeover (`Resume_Early_Boot`) and full 24-section
--     live userspace-preserving hot-swap (`Resume_Live_System`) with SMP AP
--     rendezvous (`CPU_Parking` + `hotswap_trampoline_ap_park` +
--     `apHotSwapResume`), GICv3/Timer/IPI re-bind, `DMA_Remapping` adoption,
--     and ARM SBSA Generic Watchdog safety (`Hotswap_Watchdog`).
--   * Layer-2 forward rollback staging from `Awaiting_Confirm` and
--     `Confirm_Healthy` buddy reclamation (protecting cold-booted 0x40200000).
-------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Machine_Code; use System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;

with acpi;
with Acpi_Gtdt;
with Acpi_Its;
with Boot_Info;
with Boot_Modules;
with Boot_Timeline;
with BuddyAllocator;
with Build;
with Clock_Page;
with Config;
with CPU_Parking;
with Cpu_Times_Page;
with CuBit_Boot_Info;
with CuBit_Kernel_State_ABI;
with Debug_Sessions;
with Device_Interrupts;
with Device_Memory_Diagnostics;
with DMA_Remapping;
with ELF;
with ELF_Loader;
with GICv3;
with Hotswap_Continuations;
with Hotswap_Quiesce;
with Hotswap_Watchdog;
with Image_Shares;
with Interrupt_Lines;
with Interrupts;
with IPI;
with Kernel_Crypto;
with Kernel_Identity_ABI;
with Kernel_Log;
with Kernel_Log_Mapping;
with Kernel_Log_Publication;
with Kernel_Note;
with Kernel_Signature_ABI;
with Kernel_Upgrade_State;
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
with Publication_Pages;
with SPARKNaCl;
with Spinlocks;
with StoragePools;
with TextIO; use TextIO;
with Time;
with Timer;
with TLB_Context;
with VM_Objects;
with x86;

package body Kernel_Upgrade with SPARK_Mode => Off is

   use type System.Address;
   use type BuddyAllocator.Order;

   package KUS renames Kernel_Upgrade_State;
   package ABI renames Kernel_Upgrade_ABI;
   package KSA renames CuBit_Kernel_State_ABI;
   package KIA renames Kernel_Identity_ABI;
   package KSG renames Kernel_Signature_ABI;

   Link_Phys_Base : constant Unsigned_64 := Unsigned_64 (Virtmem.KERNEL_PHYS);
   Kernel_Link_Virt_Base : constant Unsigned_64 :=
     Unsigned_64 (Virtmem.KERNEL_BASE) +
     (Link_Phys_Base - Unsigned_64 (Virtmem.RAM_BASE));

   Header_Flag_Dry_Run_Abort       : constant Unsigned_32 := 16#0000_0001#;
   Header_Flag_Early_Boot_Takeover : constant Unsigned_32 := 16#0000_0002#;
   Header_Flag_Live_Takeover       : constant Unsigned_32 := 16#0000_0004#;

   Page_Bytes : constant Unsigned_64 := Unsigned_64 (Virtmem.PAGE_SIZE);

   --  Max staged kernel ELF span: 16 MiB (4096 pages)
   Max_Kernel_Pages : constant := 4096;
   type Page_Perm_Kind is (Perm_RO, Perm_RX, Perm_RW);
   type Page_Perm_Array is array (Unsigned_64 range 0 .. Max_Kernel_Pages - 1) of Page_Perm_Kind;

   Max_Trans_PT_Frames : constant := 48;
   Max_Tramp_PT_Frames : constant := 16;

   Upgrade_Lock            : Spinlocks.Spinlock;
   Upgrade_State           : KUS.Machine := KUS.Initial_Machine;
   Staged_ELF_SHA          : KSG.SHA384_Digest := [others => 0];
   pragma Unreferenced (Staged_ELF_SHA);
   Staged_Pages            : Unsigned_64 := 0;
   Staged_Perms            : Page_Perm_Array := [others => Perm_RO];
   Staged_Identity         : KIA.Kernel_Identity := (others => <>);
   pragma Unreferenced (Staged_Identity);
   Live_Commit_Armed       : Boolean := False;
   Live_Commit_Watchdog_Ms : Unsigned_32 := 15_000;
   AP_Schedule_Gate_Open   : Boolean := False with Atomic;
   Live_Probe_Armed        : Boolean := False;
   Has_Probe_PK            : Boolean := False;
   Probe_PK                : SPARKNaCl.Bytes_32 := [others => 0];
   Saved_Rollback_Phys     : Virtmem.PhysAddress := 0;
   Saved_Rollback_Order    : BuddyAllocator.Order := 0;
   Saved_Rollback_Bytes    : Unsigned_64 := 0;

   --  Symbols exported by hotswap_trampoline.S
   Tramp_Start   : Unsigned_8
     with Import, Convention => C, External_Name => "hotswap_trampoline_start";
   Tramp_Abort   : Unsigned_8
     with Import, Convention => C, External_Name => "hotswap_trampoline_abort";
   Tramp_AP_Park : Unsigned_8
     with Import, Convention => C, External_Name => "hotswap_trampoline_ap_park";
   Tramp_End     : Unsigned_8
     with Import, Convention => C, External_Name => "hotswap_trampoline_end";
   AP_Resume_Stub : Unsigned_8
     with Import, Convention => C, External_Name => "hotswap_ap_resume_stub";

   procedure Invoke_And_Catch
     (Tramp_Code_Phys  : System.Address;
      Tramp_Data_Phys  : System.Address;
      Tramp_TTBR0_Phys : System.Address;
      Tramp_Data_Lin   : System.Address)
     with Import, Convention => C, External_Name => "hotswap_invoke_and_catch";

   procedure Call_Abort
     (Tramp_Abort_Phys : System.Address;
      Tramp_Data_Phys  : System.Address;
      Tramp_TTBR0_Phys : System.Address)
     with Import, Convention => C, External_Name => "hotswap_call_abort", No_Return;

   --  Tramp_Data offsets matching hotswap_trampoline.S
   TD_New_TTBR1          : constant Storage_Offset := 16#000#;
   TD_New_Entry_Virt     : constant Storage_Offset := 16#008#;
   TD_Handoff_Magic      : constant Storage_Offset := 16#010#;
   TD_Capsule_Phys       : constant Storage_Offset := 16#018#;
   TD_Kernel_Phys_Delta  : constant Storage_Offset := 16#020#;
   TD_Old_TTBR1          : constant Storage_Offset := 16#028#;
   TD_New_Kernel_P4_Phys : constant Storage_Offset := 16#068#;
   TD_AP_Resume_Entry    : constant Storage_Offset := 16#070#;
   TD_AP_Release_Epoch   : constant Storage_Offset := 16#078#;
   TD_AP_Arrived_Mask    : constant Storage_Offset := 16#0B0#;
   TD_AP_Resumed_Mask    : constant Storage_Offset := 16#0B8#;
   TD_Tramp_TTBR0_Phys   : constant Storage_Offset := 16#0C0#;

   --  Active capsule & resume state
   Current_Resume_Mode      : Resume_Mode := Resume_None;
   Resume_Capsule_Phys      : Virtmem.PhysAddress := 0;
   Resume_Capsule_Bytes     : Unsigned_64 := 0;
   Resume_Header            : KSA.Capsule_Header;
   Resume_Dir               : KSA.Section_Directory (1 .. KSA.Max_Sections);
   Resume_Sec_Total         : Natural := 0;
   Resume_Boot_Info         : CuBit_Boot_Info.Raw_Block;
   Has_Adopted_Boot_Info    : Boolean := False;
   Adopted_Log_Header_Phys  : Virtmem.PhysAddress := 0;
   Adopted_Log_Records_Phys : Virtmem.PhysAddress := 0;
   Has_Log_Adoption         : Boolean := False;

   --  Pending SMP release state kept alive across Complete_Live_Takeover until
   --  Release_AP_Schedulers sees every parked AP switch onto Kernel B's kernelP4.
   type Trans_PT_Array is array (Natural range 1 .. Max_Trans_PT_Frames) of Virtmem.PhysAddress;
   type Tramp_PT_Array is array (Natural range 1 .. Max_Tramp_PT_Frames) of Virtmem.PhysAddress;

   Pending_AP_Mask          : Unsigned_64 := 0;
   Pending_Tramp_Code_Phys  : Virtmem.PhysAddress := 0;
   Pending_Tramp_Data_Phys  : Virtmem.PhysAddress := 0;
   Pending_Tramp_TTBR0_Phys : Virtmem.PhysAddress := 0;
   Pending_Tramp_PT_Count   : Natural := 0;
   Pending_Tramp_PT_Frames  : Tramp_PT_Array := [others => 0];

   --  Wire format for Sec_Cutover_Meta (AArch64)
   type Cutover_Meta_Record is record
      Old_Kernel_Phys_Base : Unsigned_64 := 0;
      Old_Kernel_Bytes     : Unsigned_64 := 0;
      Tramp_Code_Phys      : Unsigned_64 := 0;
      Tramp_Data_Phys      : Unsigned_64 := 0;
      Capsule_Phys         : Unsigned_64 := 0;
      Capsule_Bytes        : Unsigned_64 := 0;
      Trans_P4_Phys        : Unsigned_64 := 0;
      Tramp_TTBR0_Phys     : Unsigned_64 := 0;
      Trans_PT_Count       : Unsigned_32 := 0;
      Tramp_PT_Count       : Unsigned_32 := 0;
      Trans_PT_Frames      : Trans_PT_Array := [others => 0];
      Tramp_PT_Frames      : Tramp_PT_Array := [others => 0];
      APIC_State           : Interrupts.APIC_Hot_Swap_State;
      Boot_Timeline_Phys   : Virtmem.PhysAddress := 0;
      Log_Header_Phys      : Virtmem.PhysAddress := 0;
      Log_Records_Phys     : Virtmem.PhysAddress := 0;
      Active_Min_SVN       : Unsigned_32 := 0;
      Parked_AP_Mask       : Unsigned_64 := 0;
      Live_Probe_Active    : Boolean     := False;
      Has_Probe_PK         : Boolean     := False;
      Probe_PK             : SPARKNaCl.Bytes_32 := [others => 0];
      Rollback_Buf_Phys    : Virtmem.PhysAddress := 0;
      Rollback_Buf_Order   : BuddyAllocator.Order := 0;
      Rollback_Buf_Bytes   : Unsigned_64 := 0;
   end record;

   Adopted_Cutover_Meta : Cutover_Meta_Record;

   --  Wire format for Sec_Publications
   type Live_Publications_Record is record
      Clock_Snap     : Clock_Page.Hot_Swap_Snapshot;
      Pub_Pages_Snap : Publication_Pages.Hot_Swap_Snapshot;
      Cpu_Times_Snap : Cpu_Times_Page.Hot_Swap_Snapshot;
      Dev_Diag_Snap  : Device_Memory_Diagnostics.Hot_Swap_Snapshot;
   end record;

   --  Static export buffers (guarded by Upgrade_Lock; exported while APs parked)
   Live_Section_Count : constant := 24;
   Live_Meta_Rec      : aliased Cutover_Meta_Record;
   Live_Pub_Rec       : aliased Live_Publications_Record;
   Live_Time_Snap     : aliased Time.Hot_Swap_Snapshot;
   Live_Buddy_Snap    : aliased BuddyAllocator.Hot_Swap_Snapshot;
   Live_Boot_Block    : aliased CuBit_Boot_Info.Raw_Block;
   Live_Export_Header : KSA.Capsule_Header;
   Live_Export_Dir    : KSA.Section_Directory (1 .. KSA.Max_Sections);
   Live_Total_Bytes   : Unsigned_64 := 0;

   --  Scratch buffer for ELF_Loader.Parse_Plan (static; avoids large stack)
   ELF_Header_Window  : constant := 8192;
   ELF_Header_Scratch : ELF_Loader.Byte_Array (0 .. ELF_Header_Window - 1) := [others => 0];

   ----------------------------------------------------------------------------
   --  Low-level physical / linear-map helpers
   ----------------------------------------------------------------------------
   function Align8 (X : Unsigned_64) return Unsigned_64 is
     (((X + 7) / 8) * 8);

   function Get_U64_At (Base : System.Address; Off : Storage_Offset) return Unsigned_64 is
      V : Unsigned_64 with Import, Volatile, Address => Base + Off;
   begin
      return V;
   end Get_U64_At;

   procedure Set_U64_At (Base : System.Address; Off : Storage_Offset; Val : Unsigned_64) is
      V : Unsigned_64 with Import, Volatile, Address => Base + Off;
   begin
      V := Val;
   end Set_U64_At;

   procedure Mem_Zero (Addr : System.Address; Bytes : Unsigned_64) is
      type Byte_Buf is array (Unsigned_64 range 0 .. Bytes - 1) of Unsigned_8;
      Buf : Byte_Buf with Import, Address => Addr;
   begin
      if Bytes = 0 then
         return;
      end if;
      Buf := [others => 0];
   end Mem_Zero;

   procedure Mem_Copy (Dst, Src : System.Address; Bytes : Unsigned_64) is
      type Byte_Buf is array (Unsigned_64 range 0 .. Bytes - 1) of Unsigned_8;
      D : Byte_Buf with Import, Address => Dst;
      S : Byte_Buf with Import, Address => Src;
   begin
      if Bytes = 0 then
         return;
      end if;
      D := S;
   end Mem_Copy;

   procedure Own_Kernel_Span (Base_Phys : out Unsigned_64; Span_Bytes : out Unsigned_64) is
      Start_Virt : constant Integer_Address := To_Integer (Virtmem.KERNEL_START_VIRT'Address);
      End_Virt   : constant Integer_Address := To_Integer (Virtmem.KERNEL_END_VIRT'Address);
      Raw_Span   : constant Unsigned_64 := Unsigned_64 (End_Virt - Start_Virt);
   begin
      Base_Phys := Unsigned_64 (Virtmem.K2P (Start_Virt));
      Span_Bytes := ((Raw_Span + Page_Bytes - 1) / Page_Bytes) * Page_Bytes;
   end Own_Kernel_Span;

   function Next_Power_Of_Two_Order (Bytes : Unsigned_64) return BuddyAllocator.Order is
      Need_Frames : constant Unsigned_64 := (Bytes + Page_Bytes - 1) / Page_Bytes;
      Ord         : BuddyAllocator.Order := 0;
      Span_Frames : Unsigned_64 := 1;
   begin
      while Span_Frames < Need_Frames and then Ord < BuddyAllocator.Order'Last loop
         Ord := Ord + 1;
         Span_Frames := Span_Frames * 2;
      end loop;
      return Ord;
   end Next_Power_Of_Two_Order;

   procedure Alloc_Kernel_Span
     (Bytes      : Unsigned_64;
      Phys_Base  : out Unsigned_64;
      Alloc_OK   : out Boolean)
   is
      Ord       : constant BuddyAllocator.Order := Next_Power_Of_Two_Order (Bytes);
      Block_Lin : System.Address := BuddyAllocator.NO_BLOCK_AVAILABLE;
      Block_Len : constant Unsigned_64 := Page_Bytes * (2 ** Natural (Ord));
   begin
      Phys_Base := 0;
      Alloc_OK  := False;
      if Block_Len < Bytes then
         return;
      end if;

      BuddyAllocator.alloc (Ord, Block_Lin);
      if Block_Lin = BuddyAllocator.NO_BLOCK_AVAILABLE then
         return;
      end if;

      Phys_Base := Unsigned_64 (Virtmem.V2P (Block_Lin));
      Alloc_OK  := (Phys_Base >= Link_Phys_Base) and then ((Phys_Base mod Page_Bytes) = 0);
      if not Alloc_OK then
         BuddyAllocator.free (Ord, Block_Lin);
         Phys_Base := 0;
         return;
      end if;
      Mem_Zero (Block_Lin, Block_Len);
   end Alloc_Kernel_Span;

   procedure Free_Kernel_Span (Phys_Base, Span_Bytes : Unsigned_64) is
      Ord : constant BuddyAllocator.Order := Next_Power_Of_Two_Order (Span_Bytes);
   begin
      if Phys_Base = 0 or else Span_Bytes = 0 then
         return;
      end if;
      if Phys_Base = Link_Phys_Base or else Phys_Base <= Unsigned_64 (Virtmem.RAM_BASE) then
         --  Cold-booted Kernel A at KERNEL_PHYS (0x40200000) belongs to RESERVED
         --  boot memory, NOT a BuddyAllocator block.
         return;
      end if;
      BuddyAllocator.free (Ord, Virtmem.P2Va (Virtmem.PhysAddress (Phys_Base)));
   end Free_Kernel_Span;

   procedure Alloc_Zeroed_Frame
     (Phys : out Virtmem.PhysAddress;
      OK   : out Boolean)
   is
   begin
      BuddyAllocator.allocFrame (Phys);
      if Phys = 0 then
         OK := False;
         return;
      end if;
      Mem_Zero (Virtmem.P2Va (Phys), Page_Bytes);
      OK := True;
   end Alloc_Zeroed_Frame;

   ----------------------------------------------------------------------------
   --  Identity & signature helpers for Stage_Raw_ELF
   ----------------------------------------------------------------------------
   function Inspect_Candidate_ELF
     (ELF_Virt  : System.Address;
      ELF_Bytes : Unsigned_64;
      Plan      : out ELF_Loader.Load_Plan;
      Identity  : out KIA.Kernel_Identity;
      Has_Note  : out Boolean) return Boolean
   is
      Inspect_Len : constant Natural :=
        Natural (Unsigned_64'Min (ELF_Bytes, Unsigned_64 (ELF_Header_Window)));
      type Src_Buf is array (Natural range 0 .. Inspect_Len - 1) of Unsigned_8;
      Src : Src_Buf with Import, Address => ELF_Virt;
      Parse_Res : ELF_Loader.Status;
      use type ELF_Loader.Status;
   begin
      Plan := (others => <>);
      Has_Note := False;
      Identity := (others => <>);
      if Inspect_Len < 64 then
         return False;
      end if;

      for I in 0 .. Inspect_Len - 1 loop
         ELF_Header_Scratch (I) := Src (I);
      end loop;

      ELF_Loader.Parse_Plan
        (Header           => ELF_Header_Scratch (0 .. Inspect_Len - 1),
         Total_File_Bytes => ELF_Bytes,
         Plan             => Plan,
         Result           => Parse_Res,
         Arch             => ELF_Loader.Arch_AArch64);
      if Parse_Res /= ELF_Loader.Valid then
         return False;
      end if;

      declare
         ELF_Overlay : KIA.Byte_Array (0 .. Natural (ELF_Bytes) - 1)
           with Import, Address => ELF_Virt;
      begin
         KIA.Find_In_ELF (ELF_Overlay, Identity, Has_Note);
      end;
      return True;
   end Inspect_Candidate_ELF;

   procedure Stage_Raw_ELF_Locked
     (ELF_Virt  : System.Address;
      ELF_Bytes : Unsigned_64;
      Result    : out ABI.Outcome;
      Sig_Virt  : System.Address;
      Sig_Bytes : Unsigned_64)
   is
      Plan       : ELF_Loader.Load_Plan;
      Cand_Id    : KIA.Kernel_Identity;
      Has_Note   : Boolean := False;
      Min_Phys   : Unsigned_64 := Unsigned_64'Last;
      Max_End    : Unsigned_64 := 0;
      Span_Bytes : Unsigned_64;
      Span_Pages : Unsigned_64;
      Phys_Base  : Unsigned_64 := 0;
      Alloc_OK   : Boolean := False;
      State_Res  : KUS.Transition_Outcome;
      use type KUS.Upgrade_Phase;
      use type KUS.Transition_Outcome;
      use type ELF.SegmentType;
   begin
      Result := ABI.Bad_ELF;

      if ELF_Virt = System.Null_Address
        or else ELF_Bytes < 64
        or else ELF_Bytes > Unsigned_64 (ELF_Loader.Max_Kernel_Bytes)
      then
         Result := ABI.Malformed;
         return;
      end if;

      if not (Upgrade_State.Phase in KUS.Idle | KUS.Awaiting_Confirm) then
         Result := ABI.Invalid_Phase;
         return;
      end if;

      if not Inspect_Candidate_ELF (ELF_Virt, ELF_Bytes, Plan, Cand_Id, Has_Note) then
         println ("HOT-SWAP: candidate ELF failed ELF_Loader.Parse_Plan (Arch_AArch64)");
         Result := ABI.Bad_ELF;
         return;
      end if;

      if not Has_Note then
         println ("HOT-SWAP: candidate ELF missing .note.cubit.hotswap identity note");
         Result := ABI.ABI_Incompatible;
         return;
      end if;
      if not KIA.Compatible_For_Upgrade (Kernel_Note.Running_Identity, Cand_Id) then
         println ("HOT-SWAP: rejected candidate ELF with mismatched package/ABI identity");
         Result := ABI.ABI_Incompatible;
         return;
      end if;
      if Kernel_Crypto.Signing_Required
        and then not KIA.SVN_Satisfied (Cand_Id, Kernel_Crypto.Min_Security_Version)
      then
         print ("HOT-SWAP: anti-rollback rejected SVN ");
         printd (Cand_Id.Security_Version);
         print (" < min_svn ");
         printd (Kernel_Crypto.Min_Security_Version);
         println ("");
         Result := ABI.Rollback_Refused;
         return;
      end if;

      --  Enforce FIPS 140-3 signature verification when trust anchor enrolled
      --  or caller provided a signature envelope.
      if Kernel_Crypto.Signing_Required or else Sig_Bytes > 0 then
         if Sig_Virt = System.Null_Address or else Sig_Bytes = 0 then
            println ("HOT-SWAP: fail-closed rejected unsigned ELF (trust anchor enrolled)");
            Result := ABI.Bad_Signature;
            return;
         end if;
         if not Kernel_Crypto.Has_Trust_Anchor then
            println ("HOT-SWAP: signature provided without enrolled trust anchor");
            Result := ABI.Bad_Signature;
            return;
         end if;

         declare
            Verified_Alg : Unsigned_16 := KSG.Alg_None;
            Verified_OK  : Boolean := False;
         begin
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
            end if;
            if not Verified_OK then
               println ("HOT-SWAP: signature verification FAILED (fail-closed)");
               Result := ABI.Bad_Signature;
               return;
            end if;
            print ("HOT-SWAP: verified candidate ELF signature (alg=");
            printd (Unsigned_32 (Verified_Alg));
            println (")");
         end;
      end if;

      for S in 1 .. Plan.Count loop
         declare
            Seg : ELF_Loader.Segment_Plan renames Plan.Segments (S);
         begin
            if Seg.Phys_Addr < Min_Phys then
               Min_Phys := Seg.Phys_Addr;
            end if;
            if Seg.Phys_Addr + Seg.Mem_Size > Max_End then
               Max_End := Seg.Phys_Addr + Seg.Mem_Size;
            end if;
         end;
      end loop;

      if Min_Phys /= Link_Phys_Base or else Max_End <= Link_Phys_Base then
         print ("HOT-SWAP: candidate Phys_Start mismatch: ");
         print (Min_Phys);
         print (" /= ");
         println (Link_Phys_Base);
         Result := ABI.Malformed;
         return;
      end if;

      Span_Bytes := ((Max_End - Link_Phys_Base + Page_Bytes - 1) / Page_Bytes) * Page_Bytes;
      Span_Pages := Span_Bytes / Page_Bytes;
      if Span_Pages = 0 or else Span_Pages > Max_Kernel_Pages then
         Result := ABI.Out_Of_Memory;
         return;
      end if;

      Alloc_Kernel_Span (Span_Bytes, Phys_Base, Alloc_OK);
      if not Alloc_OK then
         Result := ABI.Out_Of_Memory;
         return;
      end if;

      --  Load PT_LOAD segments into relocated Phys_Base + Delta and record strict
      --  W^X permissions per page for Trans_P4.
      declare
         Hdr        : ELF.ELFFileHeader with Import, Address => ELF_Virt;
         Delta_Phys : constant Unsigned_64 := Phys_Base - Link_Phys_Base;
         Load_OK    : Boolean := True;
      begin
         Staged_Pages := Span_Pages;
         Staged_Perms := [others => Perm_RO];

         for P in 0 .. Natural (Hdr.e_phnum) - 1 loop
            declare
               Off  : constant Storage_Offset :=
                 Storage_Offset (Unsigned_64 (Hdr.e_phoff) + Unsigned_64 (P) * Unsigned_64 (Hdr.e_phentsize));
               Phdr : ELF.ProgramHeader with Import, Address => ELF_Virt + Off;
               Seg_Phys : Unsigned_64;
               Seg_Mem  : Unsigned_64;
               Seg_File : Unsigned_64;
               Seg_Off  : Unsigned_64;
               Start_Pg : Unsigned_64;
               End_Pg   : Unsigned_64;
               Perm     : Page_Perm_Kind;
               Is_Exec  : constant Boolean := (Unsigned_32 (Phdr.p_flags) and Unsigned_32 (ELF.PF_X)) /= 0;
               Is_Write : constant Boolean := (Unsigned_32 (Phdr.p_flags) and Unsigned_32 (ELF.PF_W)) /= 0;
            begin
               if Phdr.p_type = ELF.PT_LOAD then
                  Seg_Phys := Unsigned_64 (To_Integer (Phdr.p_paddr));
                  Seg_Mem  := Unsigned_64 (Phdr.p_memsz);
                  Seg_File := Unsigned_64 (Phdr.p_filesz);
                  Seg_Off  := Unsigned_64 (Phdr.p_offset);

                  if Seg_Phys < Link_Phys_Base
                    or else Seg_Mem = 0
                    or else Seg_File > Seg_Mem
                    or else Seg_Off + Seg_File > ELF_Bytes
                    or else (Seg_Phys - Link_Phys_Base) + Seg_Mem > Span_Bytes
                  then
                     Load_OK := False;
                     exit;
                  end if;

                  if Is_Exec and then Is_Write then
                     Load_OK := False;
                     exit;
                  elsif Is_Exec then
                     Perm := Perm_RX;
                  elsif Is_Write then
                     Perm := Perm_RW;
                  else
                     Perm := Perm_RO;
                  end if;

                  Start_Pg := (Seg_Phys - Link_Phys_Base) / Page_Bytes;
                  End_Pg   := ((Seg_Phys - Link_Phys_Base) + Seg_Mem - 1) / Page_Bytes;
                  for Pg in Start_Pg .. End_Pg loop
                     Staged_Perms (Pg) := Perm;
                  end loop;

                  if Seg_File > 0 then
                     Mem_Copy
                       (Dst   => Virtmem.P2Va (Virtmem.PhysAddress (Seg_Phys + Delta_Phys)),
                        Src   => ELF_Virt + Storage_Offset (Seg_Off),
                        Bytes => Seg_File);
                  end if;
               end if;
            end;
         end loop;

         if not Load_OK then
            Free_Kernel_Span (Phys_Base, Span_Bytes);
            Staged_Pages := 0;
            Result := ABI.Bad_ELF;
            return;
         end if;
      end;

      x86.cleanDCachePoC (Virtmem.P2Va (Virtmem.PhysAddress (Phys_Base)), Span_Bytes);

      declare
         D : constant KSG.SHA384_Digest := Kernel_Crypto.Compute_ELF_SHA384 (ELF_Virt, ELF_Bytes);
      begin
         Staged_ELF_SHA := D;
      end;
      Staged_Identity := Cand_Id;

      KUS.Stage
        (M          => Upgrade_State,
         Phys_Base  => Phys_Base,
         Size_Bytes => Span_Bytes,
         Entry_Virt => Plan.Entry_Virt,
         Outcome    => State_Res,
         Link_Phys  => Link_Phys_Base);

      if State_Res /= KUS.OK then
         Free_Kernel_Span (Phys_Base, Span_Bytes);
         Staged_Pages := 0;
         Result := ABI.Invalid_Phase;
         return;
      end if;

      print ("HOT-SWAP: staged AArch64 ELF at phys ");
      print (Phys_Base);
      print (" span=");
      print (Span_Bytes);
      print (" delta=");
      print (Upgrade_State.Staged_Phys_Delta);
      println ("");
      Result := ABI.OK;
   end Stage_Raw_ELF_Locked;

   ----------------------------------------------------------------------------
   --  Stage_Raw_ELF (public entry; note internal Call holds Upgrade_Lock)
   ----------------------------------------------------------------------------
   procedure Stage_Raw_ELF
     (ELF_Virt  : System.Address;
      ELF_Bytes : Unsigned_64;
      Result    : out ABI.Outcome;
      Sig_Virt  : System.Address := System.Null_Address;
      Sig_Bytes : Unsigned_64    := 0)
   is
   begin
      Spinlocks.enterCriticalSection (Upgrade_Lock);
      Stage_Raw_ELF_Locked (ELF_Virt, ELF_Bytes, Result, Sig_Virt, Sig_Bytes);
      Spinlocks.exitCriticalSection (Upgrade_Lock);
   end Stage_Raw_ELF;

   ----------------------------------------------------------------------------
   --  Abort_Staged
   ----------------------------------------------------------------------------
   procedure Abort_Staged_Locked (Result : out ABI.Outcome) is
      Rel_Base  : Unsigned_64;
      Rel_Size  : Unsigned_64;
      State_Res : KUS.Transition_Outcome;
      use type KUS.Transition_Outcome;
   begin
      KUS.Abort_Stage (Upgrade_State, Rel_Base, Rel_Size, State_Res);
      if State_Res /= KUS.OK then
         Result := ABI.Invalid_Phase;
         return;
      end if;
      Staged_ELF_SHA  := [others => 0];
      Staged_Pages    := 0;
      Staged_Perms    := [others => Perm_RO];
      Staged_Identity := (others => <>);
      Free_Kernel_Span (Rel_Base, Rel_Size);
      Result := ABI.OK;
   end Abort_Staged_Locked;

   procedure Abort_Staged (Result : out ABI.Outcome) is
   begin
      Spinlocks.enterCriticalSection (Upgrade_Lock);
      Abort_Staged_Locked (Result);
      Spinlocks.exitCriticalSection (Upgrade_Lock);
   end Abort_Staged;

   ----------------------------------------------------------------------------
   --  Transition TTBR1_EL1 (Trans_P4) and Identity W^X TTBR0_EL1 builders
   ----------------------------------------------------------------------------
   procedure Map_4K_Into_Table
     (Root_Phys   : Virtmem.PhysAddress;
      Virt_Addr   : Unsigned_64;
      Phys_Addr   : Unsigned_64;
      Flags       : Unsigned_64;
      Track_Trans : Boolean;
      Trans_List  : in out Trans_PT_Array;
      Trans_Cnt   : in out Natural;
      Tramp_List  : in out Tramp_PT_Array;
      Tramp_Cnt   : in out Natural;
      OK          : out Boolean)
   is
      use Virtmem;
      V    : constant VirtAddress := VirtAddress (Virt_Addr);
      I4   : constant PageTableIndex := getP4Index (V);
      I3   : constant PageTableIndex := getP3Index (V);
      I2   : constant PageTableIndex := getP2Index (V);
      I1   : constant PageTableIndex := getP1Index (V);
      MyP4 : P4 with Import, Address => P2Va (Root_Phys);
      P3_Phys, P2_Phys, P1_Phys : PhysAddress;

      procedure Record_Frame (F : PhysAddress; Track_OK : out Boolean) is
      begin
         if Track_Trans then
            if Trans_Cnt >= Max_Trans_PT_Frames then
               Track_OK := False;
               return;
            end if;
            Trans_Cnt := Trans_Cnt + 1;
            Trans_List (Trans_Cnt) := F;
         else
            if Tramp_Cnt >= Max_Tramp_PT_Frames then
               Track_OK := False;
               return;
            end if;
            Tramp_Cnt := Tramp_Cnt + 1;
            Tramp_List (Tramp_Cnt) := F;
         end if;
         Track_OK := True;
      end Record_Frame;

      Tok : Boolean;
   begin
      OK := False;
      if not isPresent (MyP4 (I4)) then
         Alloc_Zeroed_Frame (P3_Phys, Tok);
         if not Tok then return; end if;
         Record_Frame (P3_Phys, Tok);
         if not Tok then BuddyAllocator.freeFrame (P3_Phys); return; end if;
         MyP4 (I4) := makeTablePTE (addrToPFN (P3_Phys));
      else
         P3_Phys := PFNToAddr (MyP4 (I4).pgNum);
      end if;

      declare
         MyP3 : P3 with Import, Address => P2Va (P3_Phys);
      begin
         if not isPresent (MyP3 (I3)) then
            Alloc_Zeroed_Frame (P2_Phys, Tok);
            if not Tok then return; end if;
            Record_Frame (P2_Phys, Tok);
            if not Tok then BuddyAllocator.freeFrame (P2_Phys); return; end if;
            MyP3 (I3) := makeTablePTE (addrToPFN (P2_Phys));
         else
            P2_Phys := PFNToAddr (MyP3 (I3).pgNum);
         end if;

         declare
            MyP2 : P2 with Import, Address => P2Va (P2_Phys);
         begin
            if not isPresent (MyP2 (I2)) then
               Alloc_Zeroed_Frame (P1_Phys, Tok);
               if not Tok then return; end if;
               Record_Frame (P1_Phys, Tok);
               if not Tok then BuddyAllocator.freeFrame (P1_Phys); return; end if;
               MyP2 (I2) := makeTablePTE (addrToPFN (P1_Phys));
            else
               P1_Phys := PFNToAddr (MyP2 (I2).pgNum);
            end if;

            declare
               MyP1 : P1 with Import, Address => P2Va (P1_Phys);
            begin
               MyP1 (I1) := makePTE (addrToPFN (PhysAddress (Phys_Addr)), Flags);
            end;
         end;
      end;
      OK := True;
   end Map_4K_Into_Table;

   procedure Build_Transition_And_Trampoline
     (Capsule_Phys     : Virtmem.PhysAddress;
      Tramp_Code_Phys  : out Virtmem.PhysAddress;
      Tramp_Data_Phys  : out Virtmem.PhysAddress;
      Trans_P4_Phys    : out Virtmem.PhysAddress;
      Tramp_TTBR0_Phys : out Virtmem.PhysAddress;
      Trans_PT_Frames  : out Trans_PT_Array;
      Trans_PT_Count   : out Natural;
      Tramp_PT_Frames  : out Tramp_PT_Array;
      Tramp_PT_Count   : out Natural;
      OK               : out Boolean;
      Fresh_Linear_L1  : Boolean := False)
   is
      T_Start : constant Integer_Address := To_Integer (Tramp_Start'Address);
      T_End   : constant Integer_Address := To_Integer (Tramp_End'Address);
      T_Abort : constant Integer_Address := To_Integer (Tramp_Abort'Address);
      T_Len   : constant Unsigned_64 := Unsigned_64 (T_End - T_Start);
      Cur_P4  : Virtmem.P4 with Import, Address => Virtmem.P2Va (Mem_mgr.kernelRoot);
      Tok     : Boolean;
   begin
      Tramp_Code_Phys  := 0;
      Tramp_Data_Phys  := 0;
      Trans_P4_Phys    := 0;
      Tramp_TTBR0_Phys := 0;
      Trans_PT_Frames  := [others => 0];
      Trans_PT_Count   := 0;
      Tramp_PT_Frames  := [others => 0];
      Tramp_PT_Count   := 0;
      OK := False;

      if T_Len = 0 or else T_Len > Page_Bytes or else T_Abort < T_Start then
         return;
      end if;

      Alloc_Zeroed_Frame (Tramp_Code_Phys, Tok);
      if not Tok then goto Cleanup; end if;

      Alloc_Zeroed_Frame (Tramp_Data_Phys, Tok);
      if not Tok then goto Cleanup; end if;

      Alloc_Zeroed_Frame (Trans_P4_Phys, Tok);
      if not Tok then goto Cleanup; end if;

      Alloc_Zeroed_Frame (Tramp_TTBR0_Phys, Tok);
      if not Tok then goto Cleanup; end if;

      --  Copy W^X trampoline code into Tramp_Code_Phys
      Mem_Copy
        (Dst   => Virtmem.P2Va (Tramp_Code_Phys),
         Src   => Tramp_Start'Address,
         Bytes => T_Len);

      --  Identity-map Tramp_Code_Phys (RX) and Tramp_Data_Phys (RW NX) in Tramp_TTBR0_Phys
      Map_4K_Into_Table
        (Root_Phys   => Tramp_TTBR0_Phys,
         Virt_Addr   => Unsigned_64 (Tramp_Code_Phys),
         Phys_Addr   => Unsigned_64 (Tramp_Code_Phys),
         Flags       => Virtmem.PG_KERNELCODE,
         Track_Trans => False,
         Trans_List  => Trans_PT_Frames,
         Trans_Cnt   => Trans_PT_Count,
         Tramp_List  => Tramp_PT_Frames,
         Tramp_Cnt   => Tramp_PT_Count,
         OK          => Tok);
      if not Tok then goto Cleanup; end if;

      Map_4K_Into_Table
        (Root_Phys   => Tramp_TTBR0_Phys,
         Virt_Addr   => Unsigned_64 (Tramp_Data_Phys),
         Phys_Addr   => Unsigned_64 (Tramp_Data_Phys),
         Flags       => Virtmem.PG_KERNELDATA,
         Track_Trans => False,
         Trans_List  => Trans_PT_Frames,
         Trans_Cnt   => Trans_PT_Count,
         Tramp_List  => Tramp_PT_Frames,
         Tramp_Cnt   => Tramp_PT_Count,
         OK          => Tok);
      if not Tok then goto Cleanup; end if;

      --  Copy higher-half linear map entries (256..509) into Trans_P4 so Kernel B
      --  can reach all physical memory via LINEAR_BASE before building its own P4.
      --  When Fresh_Linear_L1 is set (early-boot takeover), build an independent
      --  L1 block table in BuddyAllocator RAM rather than aliasing Kernel A's
      --  BootAllocator P3 at RAM_BASE (0x4000_0000), which Kernel B's own
      --  BootAllocator immediately reuses and zeroes.
      --  Entry 511 (KERNEL_BASE) is mapped strictly W^X to Kernel B ONLY.
      if Fresh_Linear_L1 then
         declare
            Lin_P3_Phys : Virtmem.PhysAddress := 0;
            T_P4 : Virtmem.P4 with Import, Address => Virtmem.P2Va (Trans_P4_Phys);
            GiB : constant Unsigned_64 := 16#4000_0000#;
            Block_Device_Bits : constant Unsigned_64 := 16#0060_0000_0000_0401#;
            Block_Normal_NX   : constant Unsigned_64 := 16#0060_0000_0000_0705#;
         begin
            Alloc_Zeroed_Frame (Lin_P3_Phys, Tok);
            if not Tok or else Trans_PT_Count >= Max_Trans_PT_Frames then
               goto Cleanup;
            end if;
            Trans_PT_Count := Trans_PT_Count + 1;
            Trans_PT_Frames (Trans_PT_Count) := Lin_P3_Phys;
            declare
               L1_Base : constant System.Address := Virtmem.P2Va (Lin_P3_Phys);
            begin
               Set_U64_At (L1_Base, 0, Block_Device_Bits);
               for G in Unsigned_64 range 1 .. 15 loop
                  Set_U64_At (L1_Base, Storage_Offset (G * 8), (G * GiB) or Block_Normal_NX);
               end loop;
            end;
            T_P4 (256) := Virtmem.makeTablePTE (Virtmem.addrToPFN (Lin_P3_Phys));
         end;
      else
         declare
            T_P4 : Virtmem.P4 with Import, Address => Virtmem.P2Va (Trans_P4_Phys);
         begin
            for I in Virtmem.PageTableIndex (256) .. Virtmem.PageTableIndex (509) loop
               T_P4 (I) := Cur_P4 (I);
            end loop;
         end;
      end if;

      for Pg in 0 .. Staged_Pages - 1 loop
         declare
            PTE_Flags : constant Unsigned_64 :=
              (case Staged_Perms (Pg) is
                 when Perm_RX => Virtmem.PG_KERNELCODE,
                 when Perm_RW => Virtmem.PG_KERNELDATA,
                 when Perm_RO => Virtmem.PG_KERNELDATARO);
            VA : constant Unsigned_64 := Kernel_Link_Virt_Base + Pg * Page_Bytes;
            PA : constant Unsigned_64 := Upgrade_State.Staged_Phys_Base + Pg * Page_Bytes;
         begin
            Map_4K_Into_Table
              (Root_Phys   => Trans_P4_Phys,
               Virt_Addr   => VA,
               Phys_Addr   => PA,
               Flags       => PTE_Flags,
               Track_Trans => True,
               Trans_List  => Trans_PT_Frames,
               Trans_Cnt   => Trans_PT_Count,
               Tramp_List  => Tramp_PT_Frames,
               Tramp_Cnt   => Tramp_PT_Count,
               OK          => Tok);
            if not Tok then goto Cleanup; end if;
         end;
      end loop;

      --  Populate Tramp_Data via linear map
      declare
         TD : constant System.Address := Virtmem.P2Va (Tramp_Data_Phys);
      begin
         Set_U64_At (TD, TD_New_TTBR1,         Unsigned_64 (Trans_P4_Phys));
         Set_U64_At (TD, TD_New_Entry_Virt,    Upgrade_State.Staged_Entry_Virt);
         Set_U64_At (TD, TD_Handoff_Magic,     CuBit_Boot_Info.Hot_Swap_Magic);
         Set_U64_At (TD, TD_Capsule_Phys,      Unsigned_64 (Capsule_Phys));
         Set_U64_At (TD, TD_Kernel_Phys_Delta, Upgrade_State.Staged_Phys_Delta);
         Set_U64_At (TD, TD_Old_TTBR1,         Unsigned_64 (Mem_mgr.kernelRoot));
         Set_U64_At (TD, TD_New_Kernel_P4_Phys, 0);
         Set_U64_At (TD, TD_AP_Resume_Entry,   0);
         Set_U64_At (TD, TD_AP_Release_Epoch,  0);
         Set_U64_At (TD, TD_AP_Arrived_Mask,   0);
         Set_U64_At (TD, TD_AP_Resumed_Mask,   0);
         Set_U64_At (TD, TD_Tramp_TTBR0_Phys,  Unsigned_64 (Tramp_TTBR0_Phys));
      end;

      --  Clean D-cache to PoC and invalidate I-cache for all transition frames
      x86.cleanDCachePoC (Virtmem.P2Va (Tramp_Code_Phys),  Page_Bytes);
      x86.cleanDCachePoC (Virtmem.P2Va (Tramp_Data_Phys),  Page_Bytes);
      x86.cleanDCachePoC (Virtmem.P2Va (Trans_P4_Phys),    Page_Bytes);
      x86.cleanDCachePoC (Virtmem.P2Va (Tramp_TTBR0_Phys), Page_Bytes);
      for I in 1 .. Trans_PT_Count loop
         x86.cleanDCachePoC (Virtmem.P2Va (Trans_PT_Frames (I)), Page_Bytes);
      end loop;
      for I in 1 .. Tramp_PT_Count loop
         x86.cleanDCachePoC (Virtmem.P2Va (Tramp_PT_Frames (I)), Page_Bytes);
      end loop;
      x86.invalidateICacheAllIS;

      OK := True;
      return;

   <<Cleanup>>
      for I in 1 .. Trans_PT_Count loop
         if Trans_PT_Frames (I) /= 0 then
            BuddyAllocator.freeFrame (Trans_PT_Frames (I));
         end if;
      end loop;
      for I in 1 .. Tramp_PT_Count loop
         if Tramp_PT_Frames (I) /= 0 then
            BuddyAllocator.freeFrame (Tramp_PT_Frames (I));
         end if;
      end loop;
      if Tramp_TTBR0_Phys /= 0 then BuddyAllocator.freeFrame (Tramp_TTBR0_Phys); end if;
      if Trans_P4_Phys /= 0    then BuddyAllocator.freeFrame (Trans_P4_Phys); end if;
      if Tramp_Data_Phys /= 0  then BuddyAllocator.freeFrame (Tramp_Data_Phys); end if;
      if Tramp_Code_Phys /= 0  then BuddyAllocator.freeFrame (Tramp_Code_Phys); end if;
      Trans_PT_Count   := 0;
      Tramp_PT_Count   := 0;
      Tramp_TTBR0_Phys := 0;
      Trans_P4_Phys    := 0;
      Tramp_Data_Phys  := 0;
      Tramp_Code_Phys  := 0;
   end Build_Transition_And_Trampoline;

   procedure Cleanup_Transition_Resources
     (Tramp_Code_Phys  : Virtmem.PhysAddress;
      Tramp_Data_Phys  : Virtmem.PhysAddress;
      Trans_P4_Phys    : Virtmem.PhysAddress;
      Tramp_TTBR0_Phys : Virtmem.PhysAddress;
      Trans_PT_Frames  : Trans_PT_Array;
      Trans_PT_Count   : Natural;
      Tramp_PT_Frames  : Tramp_PT_Array;
      Tramp_PT_Count   : Natural;
      Capsule_Phys     : Unsigned_64;
      Capsule_Bytes    : Unsigned_64)
   is
   begin
      for I in 1 .. Trans_PT_Count loop
         if Trans_PT_Frames (I) /= 0 then
            BuddyAllocator.freeFrame (Trans_PT_Frames (I));
         end if;
      end loop;
      for I in 1 .. Tramp_PT_Count loop
         if Tramp_PT_Frames (I) /= 0 then
            BuddyAllocator.freeFrame (Tramp_PT_Frames (I));
         end if;
      end loop;
      if Tramp_TTBR0_Phys /= 0 then BuddyAllocator.freeFrame (Tramp_TTBR0_Phys); end if;
      if Trans_P4_Phys /= 0    then BuddyAllocator.freeFrame (Trans_P4_Phys); end if;
      if Tramp_Data_Phys /= 0  then BuddyAllocator.freeFrame (Tramp_Data_Phys); end if;
      if Tramp_Code_Phys /= 0  then BuddyAllocator.freeFrame (Tramp_Code_Phys); end if;
      if Capsule_Phys /= 0 and then Capsule_Bytes > 0 then
         Free_Kernel_Span (Capsule_Phys, Capsule_Bytes);
      end if;
   end Cleanup_Transition_Resources;

   ----------------------------------------------------------------------------
   --  Commit_Staged (Slice 2A dry-run abort-back & 2B-1 early-boot takeover)
   ----------------------------------------------------------------------------
   procedure Commit_Staged
     (Dry_Run_Abort       : Boolean;
      Early_Boot_Takeover : Boolean := False;
      Result              : out ABI.Outcome)
   is
      State_Res        : KUS.Transition_Outcome;
      Raw_Boot         : CuBit_Boot_Info.Raw_Block;
      Boot_Ready       : Boolean := False;
      Cap_Phys_U64     : Unsigned_64 := 0;
      Cap_Alloc_OK     : Boolean := False;
      Cap_Bytes        : Unsigned_64;
      Tramp_Code_Phys  : Virtmem.PhysAddress := 0;
      Tramp_Data_Phys  : Virtmem.PhysAddress := 0;
      Trans_P4_Phys    : Virtmem.PhysAddress := 0;
      Tramp_TTBR0_Phys : Virtmem.PhysAddress := 0;
      Trans_PT_Frames  : Trans_PT_Array;
      Trans_PT_Count   : Natural := 0;
      Tramp_PT_Frames  : Tramp_PT_Array;
      Tramp_PT_Count   : Natural := 0;
      Tramp_OK         : Boolean := False;
      Hdr              : KSA.Capsule_Header;
      Sec_Boot         : KSA.Section_Entry;
      Sec_Pub          : KSA.Section_Entry;
      Boot_Off         : constant Unsigned_64 := Unsigned_64 (KSA.Header_Bytes + 2 * KSA.Section_Entry_Bytes);
      Boot_Len         : constant Unsigned_64 := Unsigned_64 (CuBit_Boot_Info.Raw_Block'Size / 8);
      Pub_Off          : constant Unsigned_64 := Align8 (Boot_Off + Boot_Len);
      Log_Hdr_Phys     : constant Virtmem.PhysAddress := Kernel_Log_Mapping.Header_Physical;
      Log_Rec_Phys     : constant Virtmem.PhysAddress := Kernel_Log_Mapping.Records_Physical;
      Pub_Rec_Bytes    : constant Unsigned_64 := 16;
      Dir_Base_Off     : constant Unsigned_64 := Unsigned_64 (KSA.Header_Bytes);
      T_Start          : constant Integer_Address := To_Integer (Tramp_Start'Address);
      T_Abort          : constant Integer_Address := To_Integer (Tramp_Abort'Address);
      Abort_Off        : constant Unsigned_64 := Unsigned_64 (T_Abort - T_Start);
      Was_IRQ_Enabled  : constant Boolean := x86.getFlags.interrupt;
      Own_Base, Own_Bytes : Unsigned_64;
      use type KUS.Transition_Outcome;
   begin
      Spinlocks.enterCriticalSection (Upgrade_Lock);

      KUS.Begin_Quiesce (Upgrade_State, State_Res);
      if State_Res /= KUS.OK then
         Spinlocks.exitCriticalSection (Upgrade_Lock);
         Result := ABI.Invalid_Phase;
         return;
      end if;

      KUS.Begin_Cutover (Upgrade_State, State_Res);
      if State_Res /= KUS.OK then
         KUS.Abort_Pre_Resume (Upgrade_State, State_Res);
         Spinlocks.exitCriticalSection (Upgrade_Lock);
         Result := ABI.Invalid_Phase;
         return;
      end if;

      Boot_Info.Copy_Raw_Block (Raw_Boot, Boot_Ready);
      if not Boot_Ready then
         KUS.Abort_Pre_Resume (Upgrade_State, State_Res);
         Spinlocks.exitCriticalSection (Upgrade_Lock);
         Result := ABI.Invalid_Phase;
         return;
      end if;

      Cap_Bytes := Align8 (Pub_Off + Pub_Rec_Bytes);
      Alloc_Kernel_Span (Cap_Bytes, Cap_Phys_U64, Cap_Alloc_OK);
      if not Cap_Alloc_OK then
         KUS.Abort_Pre_Resume (Upgrade_State, State_Res);
         Spinlocks.exitCriticalSection (Upgrade_Lock);
         Result := ABI.Out_Of_Memory;
         return;
      end if;

      Build_Transition_And_Trampoline
        (Capsule_Phys     => Virtmem.PhysAddress (Cap_Phys_U64),
         Tramp_Code_Phys  => Tramp_Code_Phys,
         Tramp_Data_Phys  => Tramp_Data_Phys,
         Trans_P4_Phys    => Trans_P4_Phys,
         Tramp_TTBR0_Phys => Tramp_TTBR0_Phys,
         Trans_PT_Frames  => Trans_PT_Frames,
         Trans_PT_Count   => Trans_PT_Count,
         Tramp_PT_Frames  => Tramp_PT_Frames,
         Tramp_PT_Count   => Tramp_PT_Count,
         OK               => Tramp_OK,
         Fresh_Linear_L1  => Early_Boot_Takeover);

      if not Tramp_OK then
         Free_Kernel_Span (Cap_Phys_U64, Cap_Bytes);
         KUS.Abort_Pre_Resume (Upgrade_State, State_Res);
         Spinlocks.exitCriticalSection (Upgrade_Lock);
         Result := ABI.Out_Of_Memory;
         return;
      end if;

      Own_Kernel_Span (Own_Base, Own_Bytes);

      declare
         Cap_VA : constant System.Address := Virtmem.P2Va (Virtmem.PhysAddress (Cap_Phys_U64));
         Boot_View : CuBit_Boot_Info.Raw_Block
           with Import, Address => Cap_VA + Storage_Offset (Boot_Off);
         Buf : KSA.Byte_Buffer (0 .. Natural (Cap_Bytes) - 1)
           with Import, Address => Cap_VA;
         Flags : Unsigned_32 := 0;
      begin
         if Dry_Run_Abort then
            Flags := Flags or Header_Flag_Dry_Run_Abort;
         end if;
         if Early_Boot_Takeover then
            Flags := Flags or Header_Flag_Early_Boot_Takeover;
         end if;

         Boot_View := Raw_Boot;
         Set_U64_At (Cap_VA, Storage_Offset (Pub_Off),     Unsigned_64 (Log_Hdr_Phys));
         Set_U64_At (Cap_VA, Storage_Offset (Pub_Off + 8), Unsigned_64 (Log_Rec_Phys));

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
            Flags        => 0,
            Byte_Offset  => Pub_Off,
            Byte_Length  => Pub_Rec_Bytes,
            Record_Count => 2);

         KSA.Encode_Section_Entry (Sec_Boot, Buf, Natural (Dir_Base_Off));
         KSA.Encode_Section_Entry (Sec_Pub,  Buf, Natural (Dir_Base_Off) + KSA.Section_Entry_Bytes);

         Hdr := (others => <>);
         Hdr.Magic                 := KSA.Capsule_Magic;
         Hdr.ABI_Major_Ver         := KSA.ABI_Major;
         Hdr.ABI_Minor_Ver         := KSA.ABI_Minor;
         Hdr.Header_Flags          := Flags;
         Hdr.Mode                  := KSA.Mode_Hot_Swap;
         Hdr.Digest_Alg            := KSA.Digest_Alg_SHA384;
         Hdr.Section_Count         := 2;
         Hdr.Dir_Offset            := KSA.Header_Bytes;
         Hdr.Total_Bytes           := Cap_Bytes;
         Hdr.Swap_Generation       := Upgrade_State.Swap_Generation;
         Hdr.Old_Kernel_Phys_Base  := Own_Base;
         Hdr.Old_Kernel_Bytes      := Own_Bytes;
         Hdr.New_Kernel_Phys_Base  := Upgrade_State.Staged_Phys_Base;
         Hdr.New_Kernel_Bytes      := Upgrade_State.Staged_Bytes;
         Hdr.New_Kernel_Phys_Delta := Upgrade_State.Staged_Phys_Delta;
         Hdr.Trampoline_Code_Phys  := Unsigned_64 (Tramp_Code_Phys);
         Hdr.Trampoline_Data_Phys  := Unsigned_64 (Tramp_Data_Phys);
         Hdr.Abort_Back_Entry_Virt := Unsigned_64 (Tramp_Code_Phys) + Abort_Off;
         Hdr.Abort_Back_CR3        := Unsigned_64 (Tramp_TTBR0_Phys);
         Hdr.Capsule_Page_Count    := Unsigned_32 ((Cap_Bytes + Page_Bytes - 1) / Page_Bytes);

         KSA.Encode_Header (Hdr, Buf);
         declare
            D : constant KSA.Digest_Bytes := Kernel_Crypto.Compute_Capsule_SHA384 (Cap_VA, Cap_Bytes);
         begin
            Hdr.Digest := D;
         end;
         KSA.Encode_Header (Hdr, Buf);
      end;

      x86.cleanDCachePoC (Virtmem.P2Va (Virtmem.PhysAddress (Cap_Phys_U64)), Cap_Bytes);

      x86.cli;
      Invoke_And_Catch
        (Tramp_Code_Phys  => To_Address (Integer_Address (Tramp_Code_Phys)),
         Tramp_Data_Phys  => To_Address (Integer_Address (Tramp_Data_Phys)),
         Tramp_TTBR0_Phys => To_Address (Integer_Address (Tramp_TTBR0_Phys)),
         Tramp_Data_Lin   => Virtmem.P2Va (Tramp_Data_Phys));

      --  Only reached on Layer-1 abort-back from Kernel B!
      Cleanup_Transition_Resources
        (Tramp_Code_Phys, Tramp_Data_Phys, Trans_P4_Phys, Tramp_TTBR0_Phys,
         Trans_PT_Frames, Trans_PT_Count, Tramp_PT_Frames, Tramp_PT_Count,
         Cap_Phys_U64, Cap_Bytes);
      KUS.Abort_Pre_Resume (Upgrade_State, State_Res);
      if Was_IRQ_Enabled then
         x86.sti;
      end if;
      Spinlocks.exitCriticalSection (Upgrade_Lock);

      println ("HOT-SWAP: Layer-1 abort-back returned cleanly to intact Kernel A");
      Result := (if Dry_Run_Abort then ABI.Rehydration_Aborted else ABI.OK);
   end Commit_Staged;

   ----------------------------------------------------------------------------
   --  Commit_Live_Staged (Slice 2B-2 full 24-section live takeover + SMP)
   ----------------------------------------------------------------------------
   procedure Commit_Live_Staged
     (Commit_Caller : Process.ThreadID;
      Result        : out ABI.Outcome;
      Watchdog_Ms   : Unsigned_32 := 15_000)
   is
      use type Process.ThreadID;
      use type Process.ProcessMode;
      use type Process.ProcessState;
      use type CPU_Parking.Outcome;
      use type KUS.Transition_Outcome;

      State_Res        : KUS.Transition_Outcome;
      Boot_Ready       : Boolean := False;
      Cap_Phys_U64     : Unsigned_64 := 0;
      Cap_Alloc_OK     : Boolean := False;
      Tramp_Code_Phys  : Virtmem.PhysAddress := 0;
      Tramp_Data_Phys  : Virtmem.PhysAddress := 0;
      Trans_P4_Phys    : Virtmem.PhysAddress := 0;
      Tramp_TTBR0_Phys : Virtmem.PhysAddress := 0;
      Trans_PT_Frames  : Trans_PT_Array;
      Trans_PT_Count   : Natural := 0;
      Tramp_PT_Frames  : Tramp_PT_Array;
      Tramp_PT_Count   : Natural := 0;
      Tramp_OK         : Boolean := False;
      Online_CPUs      : CPU_Parking.CPU_Set := [others => False];
      Self_CPU         : constant CPU_Parking.CPU_Index :=
        CPU_Parking.CPU_Index (PerCPUData.getCPUNumber);
      Expected_AP_Mask : Unsigned_64 := 0;
      APs_Parked       : Boolean := False;
      Drained          : Boolean := False;
      Quiesce_Locked   : Boolean := False;
      Saved_State      : Process.ProcessState := Process.RUNNING;
      Saved_AP_TIDs    : array (CPU_Parking.CPU_Index) of Process.ThreadID :=
        [others => Process.NO_THREAD];
      Export_OK        : Boolean := True;
      Cursor           : Unsigned_64 := 0;
      Sec_Idx          : Natural := 0;
      Own_Base         : Unsigned_64 := 0;
      Own_Bytes        : Unsigned_64 := 0;
      WDT_Armed        : Boolean := False;
      Max_Cap_Bytes    : Unsigned_64 := 0;
      T_Start          : constant Integer_Address := To_Integer (Tramp_Start'Address);
      T_Abort          : constant Integer_Address := To_Integer (Tramp_Abort'Address);
      T_AP_Park        : constant Integer_Address := To_Integer (Tramp_AP_Park'Address);
      Abort_Off        : constant Unsigned_64 := Unsigned_64 (T_Abort - T_Start);
      AP_Park_Off      : constant Unsigned_64 := Unsigned_64 (T_AP_Park - T_Start);

      procedure Cleanup_Cutover is
      begin
         Cleanup_Transition_Resources
           (Tramp_Code_Phys, Tramp_Data_Phys, Trans_P4_Phys, Tramp_TTBR0_Phys,
            Trans_PT_Frames, Trans_PT_Count, Tramp_PT_Frames, Tramp_PT_Count,
            Cap_Phys_U64, Max_Cap_Bytes);
      end Cleanup_Cutover;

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
         Set_U64_At (Virtmem.P2Va (Tramp_Data_Phys), TD_AP_Release_Epoch, 2);
         x86.cleanDCachePoC (Virtmem.P2Va (Tramp_Data_Phys), Page_Bytes);
         while Get_U64_At (Virtmem.P2Va (Tramp_Data_Phys), TD_AP_Arrived_Mask) /= 0 loop
            x86.pause;
         end loop;
         CPU_Parking.Release;
         CPU_Parking.Clear_Hotswap_Rendezvous;
         APs_Parked := False;
      end Release_Parked_APs_To_Kernel_A;
   begin
      Result := ABI.Invalid_Phase;
      Spinlocks.enterCriticalSection (Upgrade_Lock);

      KUS.Begin_Quiesce (Upgrade_State, State_Res);
      if State_Res /= KUS.OK then
         Spinlocks.exitCriticalSection (Upgrade_Lock);
         Result := ABI.Invalid_Phase;
         return;
      end if;

      Boot_Info.Copy_Raw_Block (Live_Boot_Block, Boot_Ready);
      if not Boot_Ready then
         KUS.Abort_Pre_Resume (Upgrade_State, State_Res);
         Spinlocks.exitCriticalSection (Upgrade_Lock);
         Result := ABI.Invalid_Phase;
         return;
      end if;

      Own_Kernel_Span (Own_Base, Own_Bytes);

      --  Upper bound for the live 24-section capsule BEFORE quiescing/parking APs
      Max_Cap_Bytes :=
        Unsigned_64 (KSA.Header_Bytes + Live_Section_Count * KSA.Section_Entry_Bytes)
        + Align8 (Unsigned_64 (CuBit_Boot_Info.Raw_Block'Size / 8))
        + Align8 (Unsigned_64 (Cutover_Meta_Record'Size / 8))
        + Align8 (Unsigned_64 (Live_Publications_Record'Size / 8))
        + Align8 (Unsigned_64 (Time.Hot_Swap_Snapshot'Size / 8))
        + Align8 (Process.Wait_Timers.Hot_Swap_State_Bytes)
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
        + Align8 (Unsigned_64 (BuddyAllocator.Hot_Swap_Snapshot'Size / 8))
        + 4096;

      --  Arm Layer-3 SBSA Generic Watchdog (no-op if absent from GTDT) BEFORE
      --  BuddyAllocator snapshot so any MMIO page-table frame is captured.
      if Hotswap_Watchdog.Arm (Unsigned_64 (Watchdog_Ms)) then
         WDT_Armed := True;
         print ("hot-swap: armed Layer-3 SBSA-GWDT hardware watchdog (");
         printd (Watchdog_Ms);
         println (" ms)");
      end if;

      Alloc_Kernel_Span (Max_Cap_Bytes, Cap_Phys_U64, Cap_Alloc_OK);
      if not Cap_Alloc_OK then
         if WDT_Armed then
            declare Ign : constant Boolean := Hotswap_Watchdog.Disarm; pragma Unreferenced (Ign); begin null; end;
         end if;
         KUS.Abort_Pre_Resume (Upgrade_State, State_Res);
         Spinlocks.exitCriticalSection (Upgrade_Lock);
         Result := ABI.Out_Of_Memory;
         return;
      end if;

      Build_Transition_And_Trampoline
        (Capsule_Phys     => Virtmem.PhysAddress (Cap_Phys_U64),
         Tramp_Code_Phys  => Tramp_Code_Phys,
         Tramp_Data_Phys  => Tramp_Data_Phys,
         Trans_P4_Phys    => Trans_P4_Phys,
         Tramp_TTBR0_Phys => Tramp_TTBR0_Phys,
         Trans_PT_Frames  => Trans_PT_Frames,
         Trans_PT_Count   => Trans_PT_Count,
         Tramp_PT_Frames  => Tramp_PT_Frames,
         Tramp_PT_Count   => Tramp_PT_Count,
         OK               => Tramp_OK,
         Fresh_Linear_L1  => False);

      if not Tramp_OK then
         Free_Kernel_Span (Cap_Phys_U64, Max_Cap_Bytes);
         if WDT_Armed then
            declare Ign : constant Boolean := Hotswap_Watchdog.Disarm; pragma Unreferenced (Ign); begin null; end;
         end if;
         KUS.Abort_Pre_Resume (Upgrade_State, State_Res);
         Spinlocks.exitCriticalSection (Upgrade_Lock);
         Result := ABI.Out_Of_Memory;
         return;
      end if;

      for C in 0 .. Natural'Min (acpi.numCPUs, Config.MAX_SMP_CPUS) - 1 loop
         Online_CPUs (CPU_Parking.CPU_Index (C)) := True;
         if CPU_Parking.CPU_Index (C) /= Self_CPU then
            Expected_AP_Mask := Expected_AP_Mask or Shift_Left (Unsigned_64'(1), C);
         end if;
      end loop;

      --  Quiesce syscalls and park all secondary CPUs inside W^X AP trampoline
      for Attempt in 1 .. 4 loop
         Hotswap_Quiesce.Begin_Quiesce
           (Commit_Caller => Commit_Caller,
            Timeout_Ms    => 500,
            Drained       => Drained);
         if not Drained then
            println ("hot-swap: live quiesce timed out waiting for syscalls to drain");
            Cleanup_Cutover;
            if WDT_Armed then
               declare Ign : constant Boolean := Hotswap_Watchdog.Disarm; pragma Unreferenced (Ign); begin null; end;
            end if;
            KUS.Abort_Pre_Resume (Upgrade_State, State_Res);
            Spinlocks.exitCriticalSection (Upgrade_Lock);
            Result := ABI.Quiesce_Timeout;
            return;
         end if;

         x86.cli;
         if Expected_AP_Mask /= 0 then
            declare
               Park_Res : CPU_Parking.Outcome;
            begin
               CPU_Parking.Set_Hotswap_Rendezvous
                 (AP_Park_Virt    => To_Address (Integer_Address (Unsigned_64 (Tramp_Code_Phys) + AP_Park_Off)),
                  Tramp_Data_Virt => To_Address (Integer_Address (Unsigned_64 (Tramp_Data_Phys))));
               CPU_Parking.Park_Others (Self_CPU, Online_CPUs, Park_Res);
               if Park_Res /= CPU_Parking.All_Parked then
                  Set_U64_At (Virtmem.P2Va (Tramp_Data_Phys), TD_AP_Release_Epoch, 2);
                  x86.cleanDCachePoC (Virtmem.P2Va (Tramp_Data_Phys), Page_Bytes);
                  CPU_Parking.Release;
                  CPU_Parking.Clear_Hotswap_Rendezvous;
                  x86.sti;
                  Hotswap_Quiesce.End_Quiesce;
                  Cleanup_Cutover;
                  if WDT_Armed then
                     declare Ign : constant Boolean := Hotswap_Watchdog.Disarm; pragma Unreferenced (Ign); begin null; end;
                  end if;
                  KUS.Abort_Pre_Resume (Upgrade_State, State_Res);
                  Spinlocks.exitCriticalSection (Upgrade_Lock);
                  Result := ABI.Quiesce_Timeout;
                  return;
               end if;
            end;

            APs_Parked := True;
            declare
               Wait_Ticks : constant Unsigned_64 := Timer.Get_Frequency * 2;
               Deadline   : constant Unsigned_64 := Timer.Read_Counter + Wait_Ticks;
            begin
               while (Get_U64_At (Virtmem.P2Va (Tramp_Data_Phys), TD_AP_Arrived_Mask)
                      and Expected_AP_Mask) /= Expected_AP_Mask
               loop
                  if Timer.Read_Counter >= Deadline then
                     Release_Parked_APs_To_Kernel_A;
                     x86.sti;
                     Hotswap_Quiesce.End_Quiesce;
                     Cleanup_Cutover;
                     if WDT_Armed then
                        declare Ign : constant Boolean := Hotswap_Watchdog.Disarm; pragma Unreferenced (Ign); begin null; end;
                     end if;
                     KUS.Abort_Pre_Resume (Upgrade_State, State_Res);
                     Spinlocks.exitCriticalSection (Upgrade_Lock);
                     Result := ABI.Quiesce_Timeout;
                     return;
                  end if;
                  x86.pause;
               end loop;
            end;
         end if;

         if not Hotswap_Quiesce.Any_Other_Active_Syscall (Commit_Caller) then
            Quiesce_Locked := True;
            exit;
         end if;

         Release_Parked_APs_To_Kernel_A;
         x86.sti;
         Hotswap_Quiesce.End_Quiesce;
         Process.sleep (10_000);
      end loop;

      if not Quiesce_Locked then
         Cleanup_Cutover;
         if WDT_Armed then
            declare Ign : constant Boolean := Hotswap_Watchdog.Disarm; pragma Unreferenced (Ign); begin null; end;
         end if;
         KUS.Abort_Pre_Resume (Upgrade_State, State_Res);
         Spinlocks.exitCriticalSection (Upgrade_Lock);
         Result := ABI.Quiesce_Timeout;
         return;
      end if;

      --  === ALL CPUs QUIESCED (DAIF masked on BSP, APs parked in W^X trampoline) ===
      --  Requeue every parked AP's interrupted RUNNING thread onto its ready list
      --  so Process snapshot contains zero RUNNING threads on any CPU.
      for C in CPU_Parking.CPU_Index range 1 .. CPU_Parking.CPU_Index'Last loop
         if (Expected_AP_Mask and Shift_Left (Unsigned_64'(1), C)) /= 0 then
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

      --  Park Commit_Caller cleanly so Process snapshot contains no RUNNING thread
      if Commit_Caller /= Process.NO_THREAD then
         Saved_State := Process.threadtab (Commit_Caller).state;
         if Process.threadtab (Commit_Caller).mode = Process.KERNEL then
            Process.threadtab (Commit_Caller).state := Process.SUSPENDED;
         else
            Process.threadtab (Commit_Caller).state := Process.READY;
         end if;
      end if;

      --  Serialize all 24 live kernel sections into Cap_Phys_U64
      declare
         Cap_VA  : constant System.Address := Virtmem.P2Va (Virtmem.PhysAddress (Cap_Phys_U64));
         Cap_Buf : KSA.Byte_Buffer (0 .. Natural (Max_Cap_Bytes) - 1)
           with Import, Address => Cap_VA;
         Dir_Base : constant Unsigned_64 := Unsigned_64 (KSA.Header_Bytes);

         procedure Add_Section
           (Kind   : KSA.Section_Kind_Code;
            Offset : Unsigned_64;
            Len    : Unsigned_64)
         is
         begin
            if Sec_Idx >= Live_Section_Count then
               Export_OK := False;
               return;
            end if;
            Sec_Idx := Sec_Idx + 1;
            Live_Export_Dir (Sec_Idx) :=
              (Kind         => Kind,
               Version      => KSA.Section_Version_V1,
               Flags        => KSA.Section_Flag_Mandatory,
               Byte_Offset  => Offset,
               Byte_Length  => Len,
               Record_Count => 1);
         end Add_Section;

         procedure Emit_Dynamic
           (Kind     : KSA.Section_Kind_Code;
            Est_Fn   : not null access function return Unsigned_64;
            Export_P : not null access procedure
                         (Dest      : System.Address;
                          Max_Bytes : Unsigned_64;
                          Written   : out Unsigned_64))
         is
            Avail : constant Unsigned_64 := Max_Cap_Bytes - Cursor;
            Wrote : Unsigned_64 := 0;
            Need  : constant Unsigned_64 := Est_Fn.all;
         begin
            if not Export_OK or else Need > Avail then
               Export_OK := False;
               return;
            end if;
            Export_P (Cap_VA + Storage_Offset (Cursor), Avail, Wrote);
            if Wrote > Avail then
               Export_OK := False;
               return;
            end if;
            Add_Section (Kind, Cursor, Wrote);
            Cursor := Align8 (Cursor + Wrote);
         end Emit_Dynamic;
      begin
         Cursor := Align8 (Unsigned_64 (KSA.Header_Bytes + Live_Section_Count * KSA.Section_Entry_Bytes));

         --  1. Sec_Platform_Boot
         declare
            Boot_Bytes : constant Unsigned_64 := Unsigned_64 (CuBit_Boot_Info.Raw_Block'Size / 8);
         begin
            if Cursor + Boot_Bytes > Max_Cap_Bytes then
               Export_OK := False;
            else
               Mem_Copy (Cap_VA + Storage_Offset (Cursor), Live_Boot_Block'Address, Boot_Bytes);
               Add_Section (KSA.Sec_Platform_Boot, Cursor, Boot_Bytes);
               Cursor := Align8 (Cursor + Boot_Bytes);
            end if;
         end;

         --  2. Sec_Cutover_Meta
         declare
            Meta_Bytes : constant Unsigned_64 := Unsigned_64 (Cutover_Meta_Record'Size / 8);
         begin
            if not Export_OK or else Cursor + Meta_Bytes > Max_Cap_Bytes then
               Export_OK := False;
            else
               Live_Meta_Rec :=
                 (Old_Kernel_Phys_Base => Own_Base,
                  Old_Kernel_Bytes     => Own_Bytes,
                  Tramp_Code_Phys      => Unsigned_64 (Tramp_Code_Phys),
                  Tramp_Data_Phys      => Unsigned_64 (Tramp_Data_Phys),
                  Capsule_Phys         => Cap_Phys_U64,
                  Capsule_Bytes        => Max_Cap_Bytes,
                  Trans_P4_Phys        => Unsigned_64 (Trans_P4_Phys),
                  Tramp_TTBR0_Phys     => Unsigned_64 (Tramp_TTBR0_Phys),
                  Trans_PT_Count       => Unsigned_32 (Trans_PT_Count),
                  Tramp_PT_Count       => Unsigned_32 (Tramp_PT_Count),
                  Trans_PT_Frames      => Trans_PT_Frames,
                  Tramp_PT_Frames      => Tramp_PT_Frames,
                  APIC_State           => <>,
                  Boot_Timeline_Phys   => Boot_Timeline.Publication_Physical,
                  Log_Header_Phys      => Kernel_Log_Mapping.Header_Physical,
                  Log_Records_Phys     => Kernel_Log_Mapping.Records_Physical,
                  Active_Min_SVN       => Kernel_Crypto.Min_Security_Version,
                  Parked_AP_Mask       => Expected_AP_Mask,
                  Live_Probe_Active    => Live_Probe_Armed,
                  Has_Probe_PK         => Has_Probe_PK,
                  Probe_PK             => Probe_PK,
                  Rollback_Buf_Phys    => Saved_Rollback_Phys,
                  Rollback_Buf_Order   => Saved_Rollback_Order,
                  Rollback_Buf_Bytes   => Saved_Rollback_Bytes);
               Interrupts.Export_APIC_State (Live_Meta_Rec.APIC_State);
               Mem_Copy (Cap_VA + Storage_Offset (Cursor), Live_Meta_Rec'Address, Meta_Bytes);
               Add_Section (KSA.Sec_Cutover_Meta, Cursor, Meta_Bytes);
               Cursor := Align8 (Cursor + Meta_Bytes);
            end if;
         end;

         --  3. Sec_Publications
         declare
            Pub_Bytes : constant Unsigned_64 := Unsigned_64 (Live_Publications_Record'Size / 8);
         begin
            if not Export_OK or else Cursor + Pub_Bytes > Max_Cap_Bytes then
               Export_OK := False;
            else
               Clock_Page.Export_Snapshot (Live_Pub_Rec.Clock_Snap);
               Publication_Pages.Export_Snapshot (Live_Pub_Rec.Pub_Pages_Snap);
               Cpu_Times_Page.Export_Snapshot (Live_Pub_Rec.Cpu_Times_Snap);
               Device_Memory_Diagnostics.Export_Snapshot (Live_Pub_Rec.Dev_Diag_Snap);
               Mem_Copy (Cap_VA + Storage_Offset (Cursor), Live_Pub_Rec'Address, Pub_Bytes);
               Add_Section (KSA.Sec_Publications, Cursor, Pub_Bytes);
               Cursor := Align8 (Cursor + Pub_Bytes);
            end if;
         end;

         --  4. Sec_Time_And_Timers
         declare
            Time_Sz    : constant Unsigned_64 := Align8 (Unsigned_64 (Time.Hot_Swap_Snapshot'Size / 8));
            WT_Sz      : constant Unsigned_64 := Process.Wait_Timers.Hot_Swap_State_Bytes;
            TT_Total   : constant Unsigned_64 := Time_Sz + Align8 (WT_Sz);
            WT_Written : Unsigned_64 := 0;
         begin
            if not Export_OK or else Cursor + TT_Total > Max_Cap_Bytes then
               Export_OK := False;
            else
               declare
                  T_Out : Time.Hot_Swap_Snapshot
                    with Import, Address => Cap_VA + Storage_Offset (Cursor);
               begin
                  Time.Export_Snapshot (Live_Time_Snap);
                  T_Out := Live_Time_Snap;
               end;
               Process.Wait_Timers.Export_Hot_Swap_State
                 (Cap_VA + Storage_Offset (Cursor + Time_Sz),
                  WT_Sz,
                  WT_Written);
               if WT_Written /= WT_Sz then
                  Export_OK := False;
               else
                  Add_Section (KSA.Sec_Time_And_Timers, Cursor, TT_Total);
                  Cursor := Align8 (Cursor + TT_Total);
               end if;
            end if;
         end;

         --  5..23 Dynamic state sections
         Emit_Dynamic (KSA.Sec_ACPI_Snapshot,   acpi.Hot_Swap_State_Bytes'Access,                      acpi.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_Interrupt_Lines, Interrupt_Lines.Hot_Swap_State_Bytes'Access,           Interrupt_Lines.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_Device_Vectors,  Device_Interrupts.Hot_Swap_State_Bytes'Access,         Device_Interrupts.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_Platform_Pool,   Platform_Pool.Hot_Swap_State_Bytes'Access,             Platform_Pool.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_IOMMU,           DMA_Remapping.Hot_Swap_State_Bytes'Access,             DMA_Remapping.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_Storage_Pools,   StoragePools.Hot_Swap_State_Bytes'Access,              StoragePools.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_Memory_Accounts, Memory_Accounting.Hot_Swap_State_Bytes'Access,         Memory_Accounting.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_Boot_Modules,    Modules.Hot_Swap_State_Bytes'Access,                   Modules.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_Image_Shares,    Image_Shares.Hot_Swap_State_Bytes'Access,              Image_Shares.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_Trust_Domains,   Process.Domains.Hot_Swap_State_Bytes'Access,           Process.Domains.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_Owned_Memory,    Process.Owned_Memory.Hot_Swap_State_Bytes'Access,      Process.Owned_Memory.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_DMA_Records,     Process.DMA.Hot_Swap_State_Bytes'Access,               Process.DMA.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_Memory_Objects,  Process.Memory_Objects.Hot_Swap_State_Bytes'Access,    Process.Memory_Objects.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_Endpoints,       Process.Created_Endpoints.Hot_Swap_State_Bytes'Access, Process.Created_Endpoints.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_Notifications,   Process.Notifications.Hot_Swap_State_Bytes'Access,     Process.Notifications.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_Process_Reports, Process.Reports.Hot_Swap_State_Bytes'Access,           Process.Reports.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_Processes,       Process.Hot_Swap_State_Bytes'Access,                   Process.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_Debug_Sessions,  Debug_Sessions.Hot_Swap_State_Bytes'Access,            Debug_Sessions.Export_Hot_Swap_State'Access);
         Emit_Dynamic (KSA.Sec_VM_Objects,      VM_Objects.Hot_Swap_State_Bytes'Access,                VM_Objects.Export_Hot_Swap_State'Access);

         --  24. Sec_Phys_Buddy (LAST so it captures all cutover allocations)
         declare
            Buddy_Bytes : constant Unsigned_64 := Unsigned_64 (BuddyAllocator.Hot_Swap_Snapshot'Size / 8);
         begin
            if not Export_OK or else Cursor + Buddy_Bytes > Max_Cap_Bytes then
               Export_OK := False;
            else
               BuddyAllocator.Export_Snapshot (Live_Buddy_Snap);
               Mem_Copy (Cap_VA + Storage_Offset (Cursor), Live_Buddy_Snap'Address, Buddy_Bytes);
               Add_Section (KSA.Sec_Phys_Buddy, Cursor, Buddy_Bytes);
               Cursor := Align8 (Cursor + Buddy_Bytes);
            end if;
         end;

         if not Export_OK or else Sec_Idx /= Live_Section_Count then
            if Commit_Caller /= Process.NO_THREAD then
               Process.threadtab (Commit_Caller).state := Saved_State;
            end if;
            Release_Parked_APs_To_Kernel_A;
            x86.sti;
            Hotswap_Quiesce.End_Quiesce;
            Cleanup_Cutover;
            if WDT_Armed then
               declare Ign : constant Boolean := Hotswap_Watchdog.Disarm; pragma Unreferenced (Ign); begin null; end;
            end if;
            KUS.Abort_Pre_Resume (Upgrade_State, State_Res);
            Spinlocks.exitCriticalSection (Upgrade_Lock);
            Result := ABI.Capsule_Overflow;
            return;
         end if;

         Live_Total_Bytes := Cursor;
         for I in 1 .. Sec_Idx loop
            KSA.Encode_Section_Entry
              (Live_Export_Dir (I),
               Cap_Buf,
               Natural (Dir_Base) + (I - 1) * KSA.Section_Entry_Bytes);
         end loop;

         Live_Export_Header := (others => <>);
         Live_Export_Header.Magic                 := KSA.Capsule_Magic;
         Live_Export_Header.ABI_Major_Ver         := KSA.ABI_Major;
         Live_Export_Header.ABI_Minor_Ver         := KSA.ABI_Minor;
         Live_Export_Header.Header_Flags          := Header_Flag_Live_Takeover;
         Live_Export_Header.Mode                  := KSA.Mode_Hot_Swap;
         Live_Export_Header.Digest_Alg            := KSA.Digest_Alg_SHA384;
         Live_Export_Header.Section_Count         := Unsigned_32 (Sec_Idx);
         Live_Export_Header.Dir_Offset            := KSA.Header_Bytes;
         Live_Export_Header.Total_Bytes           := Live_Total_Bytes;
         Live_Export_Header.Swap_Generation       := Upgrade_State.Swap_Generation;
         Live_Export_Header.Old_Kernel_Phys_Base  := Own_Base;
         Live_Export_Header.Old_Kernel_Bytes      := Own_Bytes;
         Live_Export_Header.New_Kernel_Phys_Base  := Upgrade_State.Staged_Phys_Base;
         Live_Export_Header.New_Kernel_Bytes      := Upgrade_State.Staged_Bytes;
         Live_Export_Header.New_Kernel_Phys_Delta := Upgrade_State.Staged_Phys_Delta;
         Live_Export_Header.Trampoline_Code_Phys  := Unsigned_64 (Tramp_Code_Phys);
         Live_Export_Header.Trampoline_Data_Phys  := Unsigned_64 (Tramp_Data_Phys);
         Live_Export_Header.Abort_Back_Entry_Virt := Unsigned_64 (Tramp_Code_Phys) + Abort_Off;
         Live_Export_Header.Abort_Back_CR3        := Unsigned_64 (Tramp_TTBR0_Phys);
         Live_Export_Header.Capsule_Page_Count    :=
           Unsigned_32 ((Live_Total_Bytes + Page_Bytes - 1) / Page_Bytes);

         KSA.Encode_Header (Live_Export_Header, Cap_Buf);
         declare
            D : constant KSA.Digest_Bytes := Kernel_Crypto.Compute_Capsule_SHA384 (Cap_VA, Live_Total_Bytes);
         begin
            Live_Export_Header.Digest := D;
         end;
         KSA.Encode_Header (Live_Export_Header, Cap_Buf);

         x86.cleanDCachePoC (Cap_VA, Live_Total_Bytes);
      end;

      KUS.Begin_Cutover (Upgrade_State, State_Res);
      if State_Res /= KUS.OK then
         if Commit_Caller /= Process.NO_THREAD then
            Process.threadtab (Commit_Caller).state := Saved_State;
         end if;
         Release_Parked_APs_To_Kernel_A;
         x86.sti;
         Hotswap_Quiesce.End_Quiesce;
         Cleanup_Cutover;
         if WDT_Armed then
            declare Ign : constant Boolean := Hotswap_Watchdog.Disarm; pragma Unreferenced (Ign); begin null; end;
         end if;
         KUS.Abort_Pre_Resume (Upgrade_State, State_Res);
         Spinlocks.exitCriticalSection (Upgrade_Lock);
         Result := ABI.Invalid_Phase;
         return;
      end if;

      TextIO.stopAsynchronous;
      VM_Objects.Teardown_This_CPU;
      println ("hot-swap: live capsule sealed (24 sections) -> jumping to relocated Kernel B...");
      Invoke_And_Catch
        (Tramp_Code_Phys  => To_Address (Integer_Address (Tramp_Code_Phys)),
         Tramp_Data_Phys  => To_Address (Integer_Address (Tramp_Data_Phys)),
         Tramp_TTBR0_Phys => To_Address (Integer_Address (Tramp_TTBR0_Phys)),
         Tramp_Data_Lin   => Virtmem.P2Va (Tramp_Data_Phys));

      --  Only reached on Layer-1 abort-back from Kernel B!
      VM_Objects.Setup_This_CPU;
      if Commit_Caller /= Process.NO_THREAD then
         Process.threadtab (Commit_Caller).state := Saved_State;
      end if;
      Release_Parked_APs_To_Kernel_A;
      x86.sti;
      Hotswap_Quiesce.End_Quiesce;
      Cleanup_Cutover;
      if Hotswap_Watchdog.Disarm then
         println ("hot-swap: disarmed Layer-3 SBSA-GWDT hardware watchdog (abort-back)");
      end if;
      KUS.Abort_Pre_Resume (Upgrade_State, State_Res);
      Spinlocks.exitCriticalSection (Upgrade_Lock);

      println ("hot-swap: Layer-1 abort-back landed cleanly in live Kernel A!");
      Result := ABI.Rehydration_Aborted;
   end Commit_Live_Staged;

   ----------------------------------------------------------------------------
   --  Resume_From_Capsule (Phase A in Kernel B right at kmain entry)
   ----------------------------------------------------------------------------
   procedure Resume_From_Capsule
     (Capsule_Phys : Virtmem.PhysAddress;
      Mode         : out Resume_Mode)
   is
      use type KSA.Admission_Verdict;
      Prefix_Verdict : KSA.Admission_Verdict;
      Computed_Hash  : KSA.Digest_Bytes;
      Cap_VA         : System.Address;
      Own_Base       : Unsigned_64;
      Own_Bytes      : Unsigned_64;
   begin
      Mode := Resume_None;
      if Capsule_Phys = 0 then
         return;
      end if;

      Resume_Capsule_Phys := Capsule_Phys;
      Cap_VA := Virtmem.P2Va (Resume_Capsule_Phys);

      if Get_U64_At (Cap_VA, 0) /= KSA.Capsule_Magic then
         println ("HOT-SWAP Phase-A: capsule magic mismatch");
         return;
      end if;

      Resume_Capsule_Bytes := Get_U64_At (Cap_VA, 24);
      if Resume_Capsule_Bytes < Unsigned_64 (KSA.Header_Bytes)
        or else Resume_Capsule_Bytes > Unsigned_64 (KSA.Max_Capsule_Bytes)
      then
         println ("HOT-SWAP Phase-A: capsule size out of bounds");
         return;
      end if;

      declare
         Full_Buf : KSA.Byte_Buffer (0 .. Natural (Resume_Capsule_Bytes) - 1)
           with Import, Address => Cap_VA;
         Full_Verdict : KSA.Admission_Verdict;
      begin
         KSA.Decode_Header (Full_Buf, Resume_Header, Prefix_Verdict);
         if Prefix_Verdict /= KSA.Admitted then
            println ("HOT-SWAP Phase-A: capsule header decode failed");
            return;
         end if;

         KSA.Admit_Capsule_Structure
           (Full_Buf, Resume_Header, Resume_Dir, Resume_Sec_Total, Full_Verdict);
         if Full_Verdict /= KSA.Admitted then
            println ("HOT-SWAP Phase-A: capsule structural admission failed");
            Call_Abort
              (To_Address (Integer_Address (Resume_Header.Abort_Back_Entry_Virt)),
               To_Address (Integer_Address (Resume_Header.Trampoline_Data_Phys)),
               To_Address (Integer_Address (Resume_Header.Abort_Back_CR3)));
         end if;

         Computed_Hash := Kernel_Crypto.Compute_Capsule_SHA384 (Cap_VA, Resume_Capsule_Bytes);
         if not KSA.Digests_Equal (Computed_Hash, Resume_Header.Digest) then
            println ("HOT-SWAP Phase-A: capsule SHA-384 digest mismatch -> aborting back!");
            Call_Abort
              (To_Address (Integer_Address (Resume_Header.Abort_Back_Entry_Virt)),
               To_Address (Integer_Address (Resume_Header.Trampoline_Data_Phys)),
               To_Address (Integer_Address (Resume_Header.Abort_Back_CR3)));
         end if;
      end;

      --  Verify relocation invariant: K2P(KERNEL_START_VIRT) must equal New_Kernel_Phys_Base
      Own_Kernel_Span (Own_Base, Own_Bytes);
      if Own_Base /= Resume_Header.New_Kernel_Phys_Base then
         println ("HOT-SWAP Phase-A: K2P relocation self-check mismatch -> aborting back!");
         Call_Abort
           (To_Address (Integer_Address (Resume_Header.Abort_Back_Entry_Virt)),
            To_Address (Integer_Address (Resume_Header.Trampoline_Data_Phys)),
            To_Address (Integer_Address (Resume_Header.Abort_Back_CR3)));
      end if;

      println ("HOT-SWAP: entered relocated kernel (CUBITH01)!");
      print ("HOT-SWAP Phase-A: SHA-384 verified; prev_gen=");
      printd (Unsigned_32 (Resume_Header.Swap_Generation));
      print (" K2P=");
      print (Own_Base);
      print (" delta=");
      print (Resume_Header.New_Kernel_Phys_Delta);
      println ("");

      --  Layer-1 dry-run probe returns immediately to Kernel A cleanly!
      if (Resume_Header.Header_Flags and Header_Flag_Dry_Run_Abort) /= 0 then
         println ("HOT-SWAP Phase-A: Header_Flag_Dry_Run_Abort set -> exercising Layer-1 abort-back...");
         Call_Abort
           (To_Address (Integer_Address (Resume_Header.Abort_Back_Entry_Virt)),
            To_Address (Integer_Address (Resume_Header.Trampoline_Data_Phys)),
            To_Address (Integer_Address (Resume_Header.Abort_Back_CR3)));
      end if;

      --  Find & adopt Sec_Platform_Boot into Boot_Info so kmain can read memory map
      declare
         Boot_OK : Boolean := False;
      begin
         Has_Adopted_Boot_Info := False;
         for I in 1 .. Resume_Sec_Total loop
            if Resume_Dir (I).Kind = KSA.Sec_Platform_Boot
              and then Resume_Dir (I).Byte_Length = Unsigned_64 (CuBit_Boot_Info.Raw_Block'Size / 8)
            then
               Mem_Copy
                 (Resume_Boot_Info'Address,
                  Cap_VA + Storage_Offset (Resume_Dir (I).Byte_Offset),
                  Resume_Dir (I).Byte_Length);
               Boot_Info.Adopt_Raw_Block (Resume_Boot_Info, Boot_OK);
               if Boot_OK then
                  Has_Adopted_Boot_Info := True;
                  Boot_Info.Reserve_Hot_Swap_Range (Own_Base, Own_Base + Own_Bytes);
                  Boot_Info.Reserve_Hot_Swap_Range
                    (Unsigned_64 (Resume_Capsule_Phys),
                     Unsigned_64 (Resume_Capsule_Phys) +
                     ((Resume_Capsule_Bytes + Page_Bytes - 1) / Page_Bytes) * Page_Bytes);
                  if Resume_Header.Old_Kernel_Phys_Base /= 0
                    and then Resume_Header.Old_Kernel_Bytes > 0
                  then
                     Boot_Info.Reserve_Hot_Swap_Range
                       (Resume_Header.Old_Kernel_Phys_Base,
                        Resume_Header.Old_Kernel_Phys_Base + Resume_Header.Old_Kernel_Bytes);
                  end if;
               end if;
               exit;
            end if;
         end loop;

         if not Has_Adopted_Boot_Info then
            println ("HOT-SWAP Phase-A: Sec_Platform_Boot adoption failed -> aborting back!");
            Call_Abort
              (To_Address (Integer_Address (Resume_Header.Abort_Back_Entry_Virt)),
               To_Address (Integer_Address (Resume_Header.Trampoline_Data_Phys)),
               To_Address (Integer_Address (Resume_Header.Abort_Back_CR3)));
         end if;
      end;

      if (Resume_Header.Header_Flags and Header_Flag_Live_Takeover) /= 0 then
         Current_Resume_Mode := Resume_Live_System;
      else
         Current_Resume_Mode := Resume_Early_Boot;
         for I in 1 .. Resume_Sec_Total loop
            if Resume_Dir (I).Kind = KSA.Sec_Publications
              and then Resume_Dir (I).Byte_Length >= 16
            then
               Adopted_Log_Header_Phys :=
                 Virtmem.PhysAddress (Get_U64_At (Cap_VA, Storage_Offset (Resume_Dir (I).Byte_Offset)));
               Adopted_Log_Records_Phys :=
                 Virtmem.PhysAddress (Get_U64_At (Cap_VA, Storage_Offset (Resume_Dir (I).Byte_Offset + 8)));
               if Adopted_Log_Header_Phys /= 0 and then Adopted_Log_Records_Phys /= 0 then
                  Has_Log_Adoption := True;
                  Boot_Info.Reserve_Hot_Swap_Range
                    (Unsigned_64 (Adopted_Log_Header_Phys),
                     Unsigned_64 (Adopted_Log_Header_Phys) + Page_Bytes);
                  Boot_Info.Reserve_Hot_Swap_Range
                    (Unsigned_64 (Adopted_Log_Records_Phys),
                     Unsigned_64 (Adopted_Log_Records_Phys) +
                     Unsigned_64 (Kernel_Log_Publication.Record_Pages) * Page_Bytes);
               end if;
               exit;
            end if;
         end loop;
      end if;

      Mode := Current_Resume_Mode;
   end Resume_From_Capsule;

   ----------------------------------------------------------------------------
   --  Complete_Live_Takeover (Phase B in Kernel B before resuming scheduler)
   ----------------------------------------------------------------------------
   procedure Complete_Live_Takeover
     (Areas      : in MemoryAreas.MemoryAreaArray;
      Idle_Entry : System.Address)
   is
      Cap_VA    : constant System.Address := Virtmem.P2Va (Resume_Capsule_Phys);
      Own_Base  : Unsigned_64 := 0;
      Own_Bytes : Unsigned_64 := 0;
      State_Res : KUS.Transition_Outcome;
      use type KUS.Transition_Outcome;

      function Find_Section (Kind : KSA.Section_Kind_Code) return Natural is
      begin
         for I in 1 .. Resume_Sec_Total loop
            if Resume_Dir (I).Kind = Kind then
               return I;
            end if;
         end loop;
         return 0;
      end Find_Section;

      function Sec_Addr (Kind : KSA.Section_Kind_Code) return System.Address is
         Idx : constant Natural := Find_Section (Kind);
      begin
         return Cap_VA + Storage_Offset (Resume_Dir (Idx).Byte_Offset);
      end Sec_Addr;

      function Sec_Len (Kind : KSA.Section_Kind_Code) return Unsigned_64 is
         Idx : constant Natural := Find_Section (Kind);
      begin
         return Resume_Dir (Idx).Byte_Length;
      end Sec_Len;

      procedure Must_Adopt
        (Label   : String;
         Kind    : KSA.Section_Kind_Code;
         Adopt_P : not null access procedure
                     (Src   : System.Address;
                      Bytes : Unsigned_64;
                      OK    : out Boolean))
      is
         Sub_OK : Boolean := False;
      begin
         if Find_Section (Kind) = 0 then
            raise Program_Error with "HOT-SWAP missing section: " & Label;
         end if;
         Adopt_P (Sec_Addr (Kind), Sec_Len (Kind), Sub_OK);
         if not Sub_OK then
            raise Program_Error with "HOT-SWAP section adopt failed: " & Label;
         end if;
      end Must_Adopt;

      function mapIOFrame is new Mem_mgr.mapIOFrame (BuddyAllocator.allocFrame);
   begin
      if Current_Resume_Mode /= Resume_Live_System then
         raise Program_Error with "Complete_Live_Takeover called outside live takeover";
      end if;

      --  1. Adopt Cutover_Meta and Sec_Phys_Buddy FIRST so BuddyAllocator is live
      --     before building Kernel B's final W^X kernelP4 (Mem_mgr.setupWithBuddy).
      if Find_Section (KSA.Sec_Cutover_Meta) = 0
        or else Sec_Len (KSA.Sec_Cutover_Meta) /= Unsigned_64 (Cutover_Meta_Record'Size / 8)
      then
         raise Program_Error with "HOT-SWAP missing or invalid Sec_Cutover_Meta";
      end if;
      Mem_Copy
        (Adopted_Cutover_Meta'Address,
         Sec_Addr (KSA.Sec_Cutover_Meta),
         Sec_Len (KSA.Sec_Cutover_Meta));

      if Find_Section (KSA.Sec_Phys_Buddy) = 0
        or else Sec_Len (KSA.Sec_Phys_Buddy) /= Unsigned_64 (BuddyAllocator.Hot_Swap_Snapshot'Size / 8)
      then
         raise Program_Error with "HOT-SWAP missing or invalid Sec_Phys_Buddy";
      end if;
      declare
         Buddy_Snap : BuddyAllocator.Hot_Swap_Snapshot
           with Import, Address => Sec_Addr (KSA.Sec_Phys_Buddy);
      begin
         BuddyAllocator.Adopt_Snapshot (Buddy_Snap);
      end;

      --  2. Build Kernel B's strict W^X kernelP4 using adopted BuddyAllocator
      --     (never touching BootAllocator) and replay Process_Pool 2 MiB detaches.
      Mem_mgr.setupWithBuddy (Areas);
      TLB_Context.Setup_This_CPU (Boot_CPU => True);
      Mem_mgr.switchAddressSpace;
      Kernel_Window.Setup;

      --  3. Adopt storage & accounting before subsystem tables allocate
      Must_Adopt ("StoragePools",      KSA.Sec_Storage_Pools,   StoragePools.Adopt_Hot_Swap_State'Access);
      Must_Adopt ("Memory_Accounting", KSA.Sec_Memory_Accounts, Memory_Accounting.Adopt_Hot_Swap_State'Access);

      --  4. Adopt persistent publication surfaces + Kernel_Log + Boot_Timeline
      if Find_Section (KSA.Sec_Publications) = 0
        or else Sec_Len (KSA.Sec_Publications) /= Unsigned_64 (Live_Publications_Record'Size / 8)
      then
         raise Program_Error with "HOT-SWAP missing or invalid Sec_Publications";
      end if;
      declare
         Pub : Live_Publications_Record
           with Import, Address => Sec_Addr (KSA.Sec_Publications);
      begin
         Clock_Page.Adopt_Snapshot (Pub.Clock_Snap);
         Publication_Pages.Adopt_Snapshot (Pub.Pub_Pages_Snap);
         Cpu_Times_Page.Adopt_Snapshot (Pub.Cpu_Times_Snap);
         Device_Memory_Diagnostics.Adopt_Snapshot (Pub.Dev_Diag_Snap);
      end;

      Boot_Timeline.Adopt_Publication (Adopted_Cutover_Meta.Boot_Timeline_Phys);
      if Adopted_Cutover_Meta.Log_Header_Phys /= 0
        and then Adopted_Cutover_Meta.Log_Records_Phys /= 0
      then
         Kernel_Log_Mapping.Adopt
           (Adopted_Cutover_Meta.Log_Header_Phys,
            Adopted_Cutover_Meta.Log_Records_Phys);
         Kernel_Log.Install_Storage
           (Virtmem.P2Va (Adopted_Cutover_Meta.Log_Header_Phys),
            Virtmem.P2Va (Adopted_Cutover_Meta.Log_Records_Phys),
            Copy_Early => False);
      end if;
      Kernel_Log.Use_Clock (Time.msTicks'Address);
      Kernel_Log.Enable_Locking;

      --  5. Adopt Time and Process.Wait_Timers
      declare
         Time_Sz : constant Unsigned_64 := Align8 (Unsigned_64 (Time.Hot_Swap_Snapshot'Size / 8));
         WT_Sz   : constant Unsigned_64 := Process.Wait_Timers.Hot_Swap_State_Bytes;
         Expect  : constant Unsigned_64 := Time_Sz + Align8 (WT_Sz);
      begin
         if Find_Section (KSA.Sec_Time_And_Timers) = 0
           or else Sec_Len (KSA.Sec_Time_And_Timers) /= Expect
         then
            raise Program_Error with "HOT-SWAP missing or invalid Sec_Time_And_Timers";
         end if;
         declare
            T_Addr : constant System.Address := Sec_Addr (KSA.Sec_Time_And_Timers);
            T_In   : Time.Hot_Swap_Snapshot with Import, Address => T_Addr;
            WT_OK  : Boolean := False;
         begin
            Time.Adopt_Snapshot (T_In);
            Process.Wait_Timers.Adopt_Hot_Swap_State
              (T_Addr + Storage_Offset (Time_Sz),
               WT_Sz,
               WT_OK);
            if not WT_OK then
               raise Program_Error with "HOT-SWAP Process.Wait_Timers adopt failed";
            end if;
         end;
      end;

      --  6. Adopt ACPI (GICv3 bases, MPIDRs, GTDT watchdog), seal physical ranges,
      --     map architectural MMIO pages into Kernel B's kernelP4, adopt DMA_Remapping
      --     and Interrupts/Lines/Device_Vectors, and re-bind CPU 0 GICv3 & ARM Timer
      --     without resetting GICD (preserving all live SPIs!).
      Must_Adopt ("ACPI", KSA.Sec_ACPI_Snapshot, acpi.Adopt_Hot_Swap_State'Access);
      Physical_Range_Map.Seal_From_Boot;

      if GICv3.GICD_Phys_Base /= 0 then
         for P in Unsigned_64 range 0 .. 15 loop
            if not mapIOFrame (Virtmem.PhysAddress (GICv3.GICD_Phys_Base + P * Page_Bytes)) then
               raise Program_Error with "HOT-SWAP mapIOFrame GICD failed";
            end if;
         end loop;
      end if;
      if GICv3.GICR_Phys_Base /= 0 then
         declare
            Redist_Pages : constant Unsigned_64 :=
              Unsigned_64 (Natural'Max (acpi.numCPUs, 1)) * 32;
         begin
            for P in Unsigned_64 range 0 .. Redist_Pages - 1 loop
               if not mapIOFrame (Virtmem.PhysAddress (GICv3.GICR_Phys_Base + P * Page_Bytes)) then
                  raise Program_Error with "HOT-SWAP mapIOFrame GICR failed";
               end if;
            end loop;
         end;
      end if;
      if GICv3.MSI_Frame_Base /= 0 then
         if not mapIOFrame (Virtmem.PhysAddress (GICv3.MSI_Frame_Base)) then
            raise Program_Error with "HOT-SWAP mapIOFrame GIC MSI failed";
         end if;
      end if;
      for I in 0 .. Acpi_Its.ITS_Count - 1 loop
         declare
            ITS_Phys  : constant Unsigned_64 := Acpi_Its.ITS_Phys_Base (I);
            ITS_Pages : constant Unsigned_64 := Acpi_Its.ITS_MMIO_Bytes / Page_Bytes;
         begin
            if ITS_Phys /= 0 then
               for P in Unsigned_64 range 0 .. ITS_Pages - 1 loop
                  if not mapIOFrame (Virtmem.PhysAddress (ITS_Phys + P * Page_Bytes)) then
                     raise Program_Error with "HOT-SWAP mapIOFrame GIC ITS failed";
                  end if;
               end loop;
            end if;
         end;
      end loop;
      if Acpi_Gtdt.Watchdog.Valid then
         if not mapIOFrame (Virtmem.PhysAddress (Acpi_Gtdt.Watchdog.Refresh_Base))
           or else not mapIOFrame (Virtmem.PhysAddress (Acpi_Gtdt.Watchdog.Control_Base))
         then
            raise Program_Error with "HOT-SWAP mapIOFrame SBSA Watchdog failed";
         end if;
      end if;

      Interrupts.Adopt_APIC_State (Adopted_Cutover_Meta.APIC_State);
      IPI.init (To_Address (Virtmem.P2V (acpi.lapicAddr)));
      Interrupt_Lines.Set_IO_APIC (To_Address (Virtmem.P2V (acpi.lapicAddr)), 0);

      Must_Adopt ("Interrupt_Lines",   KSA.Sec_Interrupt_Lines, Interrupt_Lines.Adopt_Hot_Swap_State'Access);
      Must_Adopt ("Device_Interrupts", KSA.Sec_Device_Vectors,  Device_Interrupts.Adopt_Hot_Swap_State'Access);
      Must_Adopt ("Platform_Pool",     KSA.Sec_Platform_Pool,   Platform_Pool.Adopt_Hot_Swap_State'Access);
      Must_Adopt ("DMA_Remapping",     KSA.Sec_IOMMU,           DMA_Remapping.Adopt_Hot_Swap_State'Access);

      --  Re-bind CPU 0 GICv3 CPU interface & ARM Virtual Timer safely (never GICv3.Initialize)
      GICv3.Init_CPU (0);
      Timer.Initialize;
      Asm ("mrs x9, cntkctl_el1" & ASCII.LF &
           "orr x9, x9, #3"      & ASCII.LF &
           "msr cntkctl_el1, x9" & ASCII.LF &
           "isb",
           Clobber  => "x9",
           Volatile => True);

      --  7. Adopt remaining kernel tables and userspace process/thread state
      Must_Adopt ("Modules",           KSA.Sec_Boot_Modules,    Modules.Adopt_Hot_Swap_State'Access);
      Must_Adopt ("Image_Shares",      KSA.Sec_Image_Shares,    Image_Shares.Adopt_Hot_Swap_State'Access);
      Must_Adopt ("Process.Domains",   KSA.Sec_Trust_Domains,   Process.Domains.Adopt_Hot_Swap_State'Access);
      Must_Adopt ("Process.Owned_Mem", KSA.Sec_Owned_Memory,    Process.Owned_Memory.Adopt_Hot_Swap_State'Access);
      Must_Adopt ("Process.DMA",       KSA.Sec_DMA_Records,     Process.DMA.Adopt_Hot_Swap_State'Access);
      Must_Adopt ("Process.Mem_Obj",   KSA.Sec_Memory_Objects,  Process.Memory_Objects.Adopt_Hot_Swap_State'Access);
      Must_Adopt ("Process.Endpoints", KSA.Sec_Endpoints,       Process.Created_Endpoints.Adopt_Hot_Swap_State'Access);
      Must_Adopt ("Process.Notif",     KSA.Sec_Notifications,   Process.Notifications.Adopt_Hot_Swap_State'Access);
      Must_Adopt ("Process.Reports",   KSA.Sec_Process_Reports, Process.Reports.Adopt_Hot_Swap_State'Access);

      if Find_Section (KSA.Sec_Processes) = 0 then
         raise Program_Error with "HOT-SWAP missing Sec_Processes";
      end if;
      declare
         Proc_OK : Boolean := False;
      begin
         Process.Adopt_Hot_Swap_State
           (Src        => Sec_Addr (KSA.Sec_Processes),
            Bytes      => Sec_Len (KSA.Sec_Processes),
            Idle_Entry => Idle_Entry,
            Wire_User  => Hotswap_Continuations.Wire_User_Thread'Access,
            OK         => Proc_OK);
         if not Proc_OK then
            raise Program_Error with "HOT-SWAP Process.Adopt_Hot_Swap_State failed";
         end if;
      end;

      Must_Adopt ("Debug_Sessions", KSA.Sec_Debug_Sessions, Debug_Sessions.Adopt_Hot_Swap_State'Access);
      Must_Adopt ("VM_Objects",     KSA.Sec_VM_Objects,     VM_Objects.Adopt_Hot_Swap_State'Access);

      --  8. Advance SPARK-proved Upgrade_State to Awaiting_Confirm, restore SVN,
      --     and update live System_Publications kernel identity.
      KUS.Enter_New_Kernel
        (M             => Upgrade_State,
         Prev_Gen      => Resume_Header.Swap_Generation,
         Old_Phys_Base => Adopted_Cutover_Meta.Old_Kernel_Phys_Base,
         Old_Bytes     => Adopted_Cutover_Meta.Old_Kernel_Bytes,
         Outcome       => State_Res);
      if State_Res /= KUS.OK then
         raise Program_Error with "HOT-SWAP Enter_New_Kernel failed";
      end if;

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

      Own_Kernel_Span (Own_Base, Own_Bytes);
      Publication_Pages.Publish_Kernel_Identity
        (Swap_Generation => Upgrade_State.Swap_Generation,
         Phys_Base       => Own_Base);
      Publication_Pages.Set_Memory_Bytes
        (Unsigned_64 (BuddyAllocator.getTotalBytes));

      --  9. Clean up Transition TTBR1 tables and capsule immediately.
      --     If APs are parked in the W^X identity trampoline, hand Tramp_Code,
      --     Tramp_Data, and Tramp_TTBR0_Phys to Release_AP_Schedulers so they
      --     stay valid until every AP lands inside apHotSwapResume on kernelP4.
      for I in 1 .. Natural (Adopted_Cutover_Meta.Trans_PT_Count) loop
         if Adopted_Cutover_Meta.Trans_PT_Frames (I) /= 0 then
            BuddyAllocator.freeFrame (Adopted_Cutover_Meta.Trans_PT_Frames (I));
         end if;
      end loop;
      if Adopted_Cutover_Meta.Trans_P4_Phys /= 0 then
         BuddyAllocator.freeFrame (Virtmem.PhysAddress (Adopted_Cutover_Meta.Trans_P4_Phys));
      end if;
      if Adopted_Cutover_Meta.Capsule_Phys /= 0 and then Adopted_Cutover_Meta.Capsule_Bytes > 0 then
         Free_Kernel_Span (Adopted_Cutover_Meta.Capsule_Phys, Adopted_Cutover_Meta.Capsule_Bytes);
      end if;
      Resume_Capsule_Phys  := 0;
      Resume_Capsule_Bytes := 0;

      Pending_AP_Mask := Adopted_Cutover_Meta.Parked_AP_Mask;
      if Pending_AP_Mask /= 0 then
         declare
            TD : constant System.Address :=
              Virtmem.P2Va (Virtmem.PhysAddress (Adopted_Cutover_Meta.Tramp_Data_Phys));
         begin
            Pending_Tramp_Code_Phys  := Virtmem.PhysAddress (Adopted_Cutover_Meta.Tramp_Code_Phys);
            Pending_Tramp_Data_Phys  := Virtmem.PhysAddress (Adopted_Cutover_Meta.Tramp_Data_Phys);
            Pending_Tramp_TTBR0_Phys := Virtmem.PhysAddress (Adopted_Cutover_Meta.Tramp_TTBR0_Phys);
            Pending_Tramp_PT_Count   := Natural (Adopted_Cutover_Meta.Tramp_PT_Count);
            Pending_Tramp_PT_Frames  := Adopted_Cutover_Meta.Tramp_PT_Frames;

            Set_U64_At (TD, TD_New_Kernel_P4_Phys, Unsigned_64 (Mem_mgr.kernelRoot));
            Set_U64_At (TD, TD_AP_Resume_Entry,    Unsigned_64 (To_Integer (AP_Resume_Stub'Address)));
            x86.cleanDCachePoC (TD, Page_Bytes);
         end;
      else
         for I in 1 .. Natural (Adopted_Cutover_Meta.Tramp_PT_Count) loop
            if Adopted_Cutover_Meta.Tramp_PT_Frames (I) /= 0 then
               BuddyAllocator.freeFrame (Adopted_Cutover_Meta.Tramp_PT_Frames (I));
            end if;
         end loop;
         if Adopted_Cutover_Meta.Tramp_TTBR0_Phys /= 0 then
            BuddyAllocator.freeFrame (Virtmem.PhysAddress (Adopted_Cutover_Meta.Tramp_TTBR0_Phys));
         end if;
         if Adopted_Cutover_Meta.Tramp_Data_Phys /= 0 then
            BuddyAllocator.freeFrame (Virtmem.PhysAddress (Adopted_Cutover_Meta.Tramp_Data_Phys));
         end if;
         if Adopted_Cutover_Meta.Tramp_Code_Phys /= 0 then
            BuddyAllocator.freeFrame (Virtmem.PhysAddress (Adopted_Cutover_Meta.Tramp_Code_Phys));
         end if;
      end if;

      print ("HOT-SWAP Phase-B: adopted live 24-section kernel state (gen=");
      printd (Unsigned_32 (Upgrade_State.Swap_Generation));
      print (", own_phys=");
      print (Own_Base);
      print (", old_phys=");
      print (Upgrade_State.Old_Kernel_Phys_Base);
      println (")");

      Live_Probe_Armed     := Adopted_Cutover_Meta.Live_Probe_Active;
      Has_Probe_PK         := Adopted_Cutover_Meta.Has_Probe_PK;
      Probe_PK             := Adopted_Cutover_Meta.Probe_PK;
      Saved_Rollback_Phys  := Adopted_Cutover_Meta.Rollback_Buf_Phys;
      Saved_Rollback_Order := Adopted_Cutover_Meta.Rollback_Buf_Order;
      Saved_Rollback_Bytes := Adopted_Cutover_Meta.Rollback_Buf_Bytes;

      if Has_Probe_PK and then not Kernel_Crypto.Is_Boot_Locked
        and then not Kernel_Crypto.Has_Trust_Anchor
      then
         Kernel_Crypto.Enroll_Ed25519_Anchor (Probe_PK);
      end if;
      if Kernel_Crypto.Signing_Required then
         Kernel_Crypto.Advance_Min_SVN (Build.SECURITY_VERSION);
      end if;

      Start_Live_Swap_Probe_If_Present;
   end Complete_Live_Takeover;

   ----------------------------------------------------------------------------
   --  SMP AP Release & Gate
   ----------------------------------------------------------------------------
   procedure Release_AP_Schedulers is
      TD : System.Address;
   begin
      if Pending_AP_Mask /= 0 and then Pending_Tramp_Data_Phys /= 0 then
         TD := Virtmem.P2Va (Pending_Tramp_Data_Phys);
         Set_U64_At (TD, TD_AP_Release_Epoch, 1);
         x86.cleanDCachePoC (TD, Page_Bytes);

         declare
            Deadline    : constant Unsigned_64 := Timer.Read_Counter + Timer.Get_Frequency * 3;
            Resumed     : Unsigned_64 := 0;
            All_Resumed : Boolean := False;
         begin
            loop
               Resumed := Get_U64_At (TD, TD_AP_Resumed_Mask);
               if (Resumed and Pending_AP_Mask) = Pending_AP_Mask then
                  All_Resumed := True;
                  exit;
               end if;
               if Timer.Read_Counter >= Deadline then
                  println ("HOT-SWAP: warning: AP resume rendezvous timeout; retaining trampoline frames");
                  exit;
               end if;
               x86.pause;
            end loop;
            print ("HOT-SWAP: SMP AP transition complete (mask=");
            print (Resumed);
            println (")");

            if All_Resumed then
               for I in 1 .. Pending_Tramp_PT_Count loop
                  if Pending_Tramp_PT_Frames (I) /= 0 then
                     BuddyAllocator.freeFrame (Pending_Tramp_PT_Frames (I));
                  end if;
               end loop;
               if Pending_Tramp_TTBR0_Phys /= 0 then
                  BuddyAllocator.freeFrame (Pending_Tramp_TTBR0_Phys);
               end if;
               if Pending_Tramp_Data_Phys /= 0 then
                  BuddyAllocator.freeFrame (Pending_Tramp_Data_Phys);
               end if;
               if Pending_Tramp_Code_Phys /= 0 then
                  BuddyAllocator.freeFrame (Pending_Tramp_Code_Phys);
               end if;
            end if;
            Pending_Tramp_PT_Count := 0;
            Pending_Tramp_TTBR0_Phys := 0;
            Pending_Tramp_Data_Phys := 0;
            Pending_Tramp_Code_Phys := 0;
            Pending_AP_Mask := 0;
         end;
      end if;

      AP_Schedule_Gate_Open := True;
      Asm ("dmb ishst", Clobber => "memory", Volatile => True);
   end Release_AP_Schedulers;

   procedure Wait_For_AP_Scheduler_Gate is
   begin
      while not AP_Schedule_Gate_Open loop
         Asm ("yield", Volatile => True);
      end loop;
   end Wait_For_AP_Scheduler_Gate;

   ----------------------------------------------------------------------------
   --  Early-Boot Kernel_Log Adoption
   ----------------------------------------------------------------------------
   function Has_Adopted_Log return Boolean is (Has_Log_Adoption);

   procedure Adopt_Kernel_Log is
   begin
      if not Has_Log_Adoption then
         return;
      end if;
      Kernel_Log_Mapping.Adopt (Adopted_Log_Header_Phys, Adopted_Log_Records_Phys);
      Kernel_Log.Install_Storage
        (Virtmem.P2Va (Adopted_Log_Header_Phys),
         Virtmem.P2Va (Adopted_Log_Records_Phys),
         Copy_Early => False);
      println ("HOT-SWAP: adopted existing persistent Kernel_Log frames");
   end Adopt_Kernel_Log;

   ----------------------------------------------------------------------------
   --  Confirm_Healthy_Internal & Capability Call Adapter
   ----------------------------------------------------------------------------
   procedure Confirm_Healthy_Internal
     (Generation    : Unsigned_64;
      Reclaim_Old   : out Boolean;
      Reclaim_Base  : out Unsigned_64;
      Reclaim_Bytes : out Unsigned_64;
      Result        : out ABI.Outcome)
   is
      State_Res : KUS.Transition_Outcome;
      use type KUS.Transition_Outcome;
      use type KUS.Upgrade_Phase;
   begin
      Reclaim_Old   := False;
      Reclaim_Base  := 0;
      Reclaim_Bytes := 0;
      Result        := ABI.Invalid_Phase;

      Spinlocks.enterCriticalSection (Upgrade_Lock);
      if Upgrade_State.Phase /= KUS.Awaiting_Confirm then
         Spinlocks.exitCriticalSection (Upgrade_Lock);
         Result := ABI.Invalid_Phase;
         return;
      end if;
      if Generation /= Upgrade_State.Swap_Generation then
         Spinlocks.exitCriticalSection (Upgrade_Lock);
         Result := ABI.Generation_Mismatch;
         return;
      end if;

      KUS.Confirm_Healthy
        (M             => Upgrade_State,
         Generation    => Generation,
         Reclaim_Old   => Reclaim_Old,
         Reclaim_Base  => Reclaim_Base,
         Reclaim_Bytes => Reclaim_Bytes,
         Outcome       => State_Res);
      if State_Res /= KUS.OK then
         Spinlocks.exitCriticalSection (Upgrade_Lock);
         Result := ABI.Invalid_Phase;
         return;
      end if;

      if Hotswap_Watchdog.Disarm then
         println ("hot-swap: disarmed Layer-3 SBSA-GWDT hardware watchdog");
      end if;

      if Reclaim_Old and then Reclaim_Base /= 0 and then Reclaim_Bytes > 0 then
         Free_Kernel_Span (Reclaim_Base, Reclaim_Bytes);
      end if;

      if Kernel_Crypto.Signing_Required then
         Kernel_Crypto.Advance_Min_SVN (Build.SECURITY_VERSION);
      end if;

      print ("HOT-SWAP: Confirm_Healthy committed (gen=");
      printd (Unsigned_32 (Upgrade_State.Swap_Generation));
      print (", reclaimed=");
      print (Reclaim_Base);
      println (")");

      Spinlocks.exitCriticalSection (Upgrade_Lock);
      Result := ABI.OK;
   end Confirm_Healthy_Internal;

   ----------------------------------------------------------------------------
   --  Bundle helper ("CBBNDL01") for boot & live probes
   ----------------------------------------------------------------------------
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

   ----------------------------------------------------------------------------
   --  Boot & Live-Swap Kernel Probes & Userspace Commit Worker
   ----------------------------------------------------------------------------
   procedure Live_Probe_Worker with No_Return is
      Waited_Ms : Natural := 0;
      Res       : ABI.Outcome;
   begin
      while Boot_Timeline.Recording and then Waited_Ms < 8_000 loop
         Process.sleep (250_000);
         Waited_Ms := Waited_Ms + 250;
      end loop;
      Process.sleep (2_500_000);

      println ("HOT-SWAP LIVE PROBE: userspace is up! Triggering live userspace-preserving hot-swap...");
      Commit_Live_Staged
        (Commit_Caller => PerCPUData.getCurrentThread,
         Result        => Res,
         Watchdog_Ms   => 15_000);
      print ("HOT-SWAP LIVE PROBE: Commit_Live_Staged returned ");
      printdln (Unsigned_32 (ABI.Outcome_Word (Res)));
      loop
         Process.suspend;
      end loop;
   end Live_Probe_Worker;

   procedure Chained_Rollback_Probe_Worker with No_Return is
      Res : ABI.Outcome;
      use type ABI.Outcome;
   begin
      Process.sleep (2_500_000);
      if Saved_Rollback_Phys = 0 or else Saved_Rollback_Bytes <= 48 then
         println ("HOT-SWAP ROLLBACK PROBE: rollback buffer not present");
      else
         declare
            Src     : constant System.Address := Virtmem.P2Va (Saved_Rollback_Phys);
            Sig_Len : constant Unsigned_64 := Get_U64_At (Src, 32);
            ELF_Len : constant Unsigned_64 := Get_U64_At (Src, 40);
            Sig_A   : constant System.Address := Src + Storage_Offset (48);
            ELF_A   : constant System.Address := Src + Storage_Offset (48 + Sig_Len);
         begin
            if 48 + Sig_Len + ELF_Len <= Saved_Rollback_Bytes and then ELF_Len > 0 then
               println ("HOT-SWAP ROLLBACK PROBE: staging 'hotswap-rollback-kernel' from Awaiting_Confirm (Layer-2 rollback)...");
               Stage_Raw_ELF
                 (ELF_Virt  => ELF_A,
                  ELF_Bytes => ELF_Len,
                  Result    => Res,
                  Sig_Virt  => (if Sig_Len > 0 then Sig_A else System.Null_Address),
                  Sig_Bytes => Sig_Len);
               if Res = ABI.OK then
                  Commit_Live_Staged
                    (Commit_Caller => PerCPUData.getCurrentThread,
                     Result        => Res,
                     Watchdog_Ms   => 15_000);
                  print ("HOT-SWAP ROLLBACK PROBE: Commit_Live_Staged returned ");
                  printdln (Unsigned_32 (ABI.Outcome_Word (Res)));
               else
                  print ("HOT-SWAP ROLLBACK PROBE: Stage_Raw_ELF failed: ");
                  printdln (Unsigned_32 (ABI.Outcome_Word (Res)));
               end if;
            end if;
         end;
      end if;

      loop
         Process.suspend;
      end loop;
   end Chained_Rollback_Probe_Worker;

   procedure Confirm_Probe_Worker with No_Return is
      Reclaimed     : Boolean;
      Reclaim_Base  : Unsigned_64;
      Reclaim_Bytes : Unsigned_64;
      Res           : ABI.Outcome;
   begin
      Process.sleep (1_000_000);
      Confirm_Healthy_Internal
        (Generation    => Upgrade_State.Swap_Generation,
         Reclaim_Old   => Reclaimed,
         Reclaim_Base  => Reclaim_Base,
         Reclaim_Bytes => Reclaim_Bytes,
         Result        => Res);
      if Saved_Rollback_Phys /= 0 then
         BuddyAllocator.free (Saved_Rollback_Order, Virtmem.P2Va (Saved_Rollback_Phys));
         Saved_Rollback_Phys  := 0;
         Saved_Rollback_Bytes := 0;
      end if;
      print ("HOT-SWAP PROBE: Confirm_Healthy outcome=");
      printdln (Unsigned_32 (ABI.Outcome_Word (Res)));
      loop
         Process.suspend;
      end loop;
   end Confirm_Probe_Worker;

   procedure Live_Commit_Worker with No_Return is
      Res : ABI.Outcome;
   begin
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

   procedure Run_Boot_Probe_If_Present is
      Dry_Name      : constant String := "hotswap-next-kernel";
      Takeover_Name : constant String := "hotswap-takeover-kernel";
      Live_Name     : constant String := "hotswap-live-kernel";
      Bundle_Name   : constant String := "hotswap-bundle";
      type Probe_Kind is (Probe_None, Probe_Dry, Probe_Early_Takeover, Probe_Live, Probe_Bundle);
      Found_Idx : Natural := 0;
      Kind      : Probe_Kind := Probe_None;
      Res       : ABI.Outcome;
      use type ABI.Outcome;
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
               Found_Idx := I; Kind := Probe_Bundle; exit;
            elsif Item.Name.Length = Live_Name'Length
              and then Item.Name.Text (1 .. Item.Name.Length) = Live_Name
            then
               Found_Idx := I; Kind := Probe_Live; exit;
            elsif Item.Name.Length = Takeover_Name'Length
              and then Item.Name.Text (1 .. Item.Name.Length) = Takeover_Name
            then
               Found_Idx := I; Kind := Probe_Early_Takeover; exit;
            elsif Item.Name.Length = Dry_Name'Length
              and then Item.Name.Text (1 .. Item.Name.Length) = Dry_Name
            then
               Found_Idx := I; Kind := Probe_Dry; exit;
            end if;
         end;
      end loop;

      if Found_Idx = 0 then
         return;
      end if;

      if Kind = Probe_Bundle then
         declare
            PK_Addr, ELF_Addr, Sig_Addr : System.Address;
            PK_Len,  ELF_Len,  Sig_Len  : Unsigned_64;
            Has_PK,  Has_ELF,  Has_Sig  : Boolean;
         begin
            Find_Bundle_Item (1, PK_Addr,  PK_Len,  Has_PK);
            Find_Bundle_Item (2, ELF_Addr, ELF_Len, Has_ELF);
            Find_Bundle_Item (3, Sig_Addr, Sig_Len, Has_Sig);
            if Has_PK and then PK_Len = 32 and then not Kernel_Crypto.Is_Boot_Locked then
               declare
                  PK : SPARKNaCl.Bytes_32 with Import, Address => PK_Addr;
               begin
                  Has_Probe_PK := True;
                  Probe_PK     := PK;
                  Kernel_Crypto.Enroll_Ed25519_Anchor (PK);
                  println ("HOT-SWAP PROBE: enrolled FIPS 186-5 Ed25519 trust anchor (fail-closed)");
               end;
            end if;
            if Has_ELF then
               println ("HOT-SWAP PROBE: found 'hotswap-bundle' -> pre-staging signed candidate");
               Stage_Raw_ELF
                 (ELF_Virt  => ELF_Addr,
                  ELF_Bytes => ELF_Len,
                  Result    => Res,
                  Sig_Virt  => (if Has_Sig then Sig_Addr else System.Null_Address),
                  Sig_Bytes => (if Has_Sig then Sig_Len else 0));
               print ("HOT-SWAP PROBE: Stage_Raw_ELF outcome=");
               printdln (Unsigned_32 (ABI.Outcome_Word (Res)));
               if Res = ABI.OK then
                  Live_Probe_Armed := True;
                  --  Preserve rollback kernel + signature in buddy-owned memory before
                  --  Modules.setup releases unconsumed boot modules.
                  declare
                     R_ELF_Addr, R_Sig_Addr : System.Address;
                     R_ELF_Len, R_Sig_Len   : Unsigned_64;
                     Has_R_ELF, Has_R_Sig   : Boolean;
                  begin
                     Find_Bundle_Item (4, R_ELF_Addr, R_ELF_Len, Has_R_ELF);
                     Find_Bundle_Item (5, R_Sig_Addr, R_Sig_Len, Has_R_Sig);
                     if Has_R_ELF and then R_ELF_Len > 0 then
                        declare
                           S_Len : constant Unsigned_64 := (if Has_R_Sig then R_Sig_Len else 0);
                           Total : constant Unsigned_64 := 48 + S_Len + R_ELF_Len;
                           Ord   : constant BuddyAllocator.Order :=
                             BuddyAllocator.getOrder (Storage_Count (Total));
                           Dst   : System.Address := System.Null_Address;
                        begin
                           BuddyAllocator.alloc (Ord, Dst);
                           if Dst /= System.Null_Address then
                              Mem_Zero (Dst, 32);
                              if Has_Probe_PK then
                                 Mem_Copy (Dst, Probe_PK'Address, 32);
                              end if;
                              Set_U64_At (Dst, 32, S_Len);
                              Set_U64_At (Dst, 40, R_ELF_Len);
                              if S_Len > 0 then
                                 Mem_Copy (Dst + Storage_Offset (48), R_Sig_Addr, S_Len);
                              end if;
                              Mem_Copy (Dst + Storage_Offset (48 + S_Len), R_ELF_Addr, R_ELF_Len);
                              Saved_Rollback_Phys  := Virtmem.V2P (Dst);
                              Saved_Rollback_Order := Ord;
                              Saved_Rollback_Bytes := Total;
                           end if;
                        end;
                     end if;
                  end;
               end if;
            end if;
         end;
         return;
      end if;

      declare
         Item : constant Boot_Modules.Image := Boot_Info.Boot_Module (Found_Idx);
         Len  : constant Unsigned_64 := Unsigned_64 (Item.Limit - Item.First);
      begin
         case Kind is
            when Probe_Live =>
               println ("HOT-SWAP PROBE: found 'hotswap-live-kernel' -> pre-staging for post-boot live swap");
               Stage_Raw_ELF (Virtmem.P2Va (Virtmem.PhysAddress (Item.First)), Len, Res);
               print ("HOT-SWAP PROBE: Stage_Raw_ELF outcome=");
               printdln (Unsigned_32 (ABI.Outcome_Word (Res)));
               if Res = ABI.OK then
                  Live_Probe_Armed := True;
               end if;

            when Probe_Early_Takeover =>
               println ("HOT-SWAP PROBE: found boot module 'hotswap-takeover-kernel' (forward Phase-B takeover)");
               Stage_Raw_ELF (Virtmem.P2Va (Virtmem.PhysAddress (Item.First)), Len, Res);
               if Res = ABI.OK then
                  Commit_Staged
                    (Dry_Run_Abort       => False,
                     Early_Boot_Takeover => True,
                     Result              => Res);
                  print ("HOT-SWAP PROBE: Commit_Staged outcome=");
                  printdln (Unsigned_32 (ABI.Outcome_Word (Res)));
               else
                  print ("HOT-SWAP PROBE: Stage_Raw_ELF failed: ");
                  printdln (Unsigned_32 (ABI.Outcome_Word (Res)));
               end if;

            when Probe_Dry =>
               println ("HOT-SWAP PROBE: found boot module 'hotswap-next-kernel'");
               Stage_Raw_ELF (Virtmem.P2Va (Virtmem.PhysAddress (Item.First)), Len, Res);
               if Res = ABI.OK then
                  Commit_Staged
                    (Dry_Run_Abort       => True,
                     Early_Boot_Takeover => False,
                     Result              => Res);
                  print ("HOT-SWAP PROBE: Commit_Staged dry-run outcome=");
                  printdln (Unsigned_32 (ABI.Outcome_Word (Res)));
                  if Res = ABI.Rehydration_Aborted then
                     Abort_Staged (Res);
                  end if;
               else
                  print ("HOT-SWAP PROBE: Stage_Raw_ELF failed: ");
                  printdln (Unsigned_32 (ABI.Outcome_Word (Res)));
               end if;

            when others =>
               null;
         end case;
      end;
   end Run_Boot_Probe_If_Present;

   procedure Start_Live_Swap_Probe_If_Present is
      use type KUS.Upgrade_Phase;
   begin
      if not Live_Probe_Armed then
         return;
      end if;

      if Current_Resume_Mode = Resume_Live_System then
         if Upgrade_State.Phase = KUS.Awaiting_Confirm then
            if Upgrade_State.Swap_Generation = 1
              and then Saved_Rollback_Phys /= 0
              and then Saved_Rollback_Bytes > 48
            then
               Process.startWorker (Chained_Rollback_Probe_Worker'Address, "HotSwapChain    ");
            else
               Process.startWorker (Confirm_Probe_Worker'Address, "HotSwapConfirm  ");
            end if;
         end if;
         return;
      end if;

      if Upgrade_State.Phase = KUS.Staged then
         Process.startWorker (Live_Probe_Worker'Address, "HotSwapLive     ");
      end if;
   end Start_Live_Swap_Probe_If_Present;

   ----------------------------------------------------------------------------
   --  CAP_KERNEL_UPGRADE Kernel_Object_Calls handler
   ----------------------------------------------------------------------------
   procedure Call
     (Caller   : Process.ProcessID;
      Readable : Boolean;
      Writable : Boolean;
      Request  : Process.Message;
      Reply    : out Process.Message)
   is
      use type KUS.Upgrade_Phase;
      use type ABI.Outcome;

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
            Abort_Staged_Locked (Res);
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
              or else Sig_Bytes > Unsigned_64 (KSG.Max_Envelope_Bytes)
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
            Stage_Raw_ELF_Locked (ELF_Virt, ELF_Bytes, Res, Sig_Virt, Sig_Bytes);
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
               Target_Gen := Upgrade_State.Swap_Generation + 1;
               Can_Start  := True;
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
