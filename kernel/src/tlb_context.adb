-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary Address-space tags on x86 (PCIDs): the trusted CR3/TLB adapter
-------------------------------------------------------------------------------
with System.Machine_Code; use System.Machine_Code;
with Build;
with cpuid;
with PerCPUData;
with TextIO; use TextIO;
with x86;

package body TLB_Context is
    use type Tags.Life;

    -- CR4.PCIDE (bit 17).
    CR4_PCIDE : constant Unsigned_64 := 2 ** 17;
    -- INVPCID type 2: every tag's translations, global ones included.
    INVPCID_All_Contexts : constant Unsigned_64 := 2;

    type Life_Table is array (Slot_Tag) of Tags.Life with Atomic_Components;
    -- Row CPU: the life this CPU last loaded each tag for. Only that CPU
    -- reads or writes its row.
    type Loaded_Table is array (CPU_Index, Slot_Tag) of Tags.Life;
    type CPU_Flags is array (CPU_Index) of Boolean with Atomic_Components;
    type CPU_CR3_Table is array (CPU_Index) of Unsigned_64;
    type Atomic_Root_Table is array (CPU_Index) of Unsigned_64 with Atomic_Components;

    -- Decided once on the boot CPU, before any other CPU starts.
    Tagging : Boolean := False with Atomic;
    Lives : Life_Table := (others => Tags.No_Life);
    Loaded : Loaded_Table := (others => (others => Tags.No_Life));
    Loaded_CR3 : CPU_CR3_Table := (others => 0);
    -- Physical page-table root currently active or mid-load on each CPU.
    -- On switches, Pending_Root is published before Write_CR3 and cleared
    -- only after Active_Root reflects the new root (after Write_CR3 flushed
    -- the old one). Readers check Pending_Root then Active_Root after mfence.
    Active_Root  : Atomic_Root_Table := (others => 0);
    Pending_Root : Atomic_Root_Table := (others => 0);
    -- CPUs that have set CR4.PCIDE. Before that a CPU loads untagged CR3
    -- values only (bit 63 and the tag bits would be invalid there).
    Tagged_CPU : CPU_Flags := (others => False);

    Tag_Failure : exception;

    -- The INVPCID descriptor: tag in bits 11:0, then a linear address. Type
    -- 2 ignores both.
    type Descriptor is record
        PCID   : Unsigned_64;
        Linear : Unsigned_64;
    end record with Size => 128, Alignment => 16;

    procedure Invalidate_All_Contexts is
        Every : constant Descriptor := (PCID => 0, Linear => 0);
    begin
        Asm ("invpcid %0, %1",
             Inputs => (Descriptor'Asm_Input ("m", Every),
                        Unsigned_64'Asm_Input ("r", INVPCID_All_Contexts)),
             Volatile => True, Clobber => "memory");
    end Invalidate_All_Contexts;

    procedure Write_CR3 (Value : Unsigned_64) is
    begin
        Asm ("movq %0, %%cr3",
             Inputs => Unsigned_64'Asm_Input ("r", Value),
             Volatile => True, Clobber => "memory");
    end Write_CR3;

    procedure Write_CR3_Tracked
      (CPU     : CPU_Index;
       CR3_Val : Unsigned_64;
       Root    : Unsigned_64)
    is
        Was_Enabled : constant Boolean := x86.getFlags.interrupt;
    begin
        if Was_Enabled then
            x86.cli;
        end if;
        Pending_Root (CPU) := Root;
        Write_CR3 (CR3_Val);
        Active_Root (CPU) := Root;
        Pending_Root (CPU) := 0;
        Loaded_CR3 (CPU) := CR3_Val and not (Unsigned_64 (2) ** 63);
        if Was_Enabled then
            x86.sti;
        end if;
    end Write_CR3_Tracked;

    function Current return Unsigned_64 is
        Value : Unsigned_64;
    begin
        Asm ("movq %%cr3, %0",
             Outputs => Unsigned_64'Asm_Output ("=r", Value),
             Volatile => True);
        return Value;
    end Current;

    function This_CPU return CPU_Index is (CPU_Index (PerCPUData.getCPUNumber));

    function Enabled return Boolean is (Tagging);

    procedure Setup_This_CPU (Boot_CPU : Boolean) is
    begin
        if Boot_CPU then
            Tagging := Build.Tagged_TLB and then cpuid.leaf1ecx.hasPCID
                and then cpuid.leaf7ebx.hasINVPCID;
            println (if Tagging then "Address-space tags (PCID) on"
                     else "Address-space tags (PCID) off");
        end if;
        if not Tagging then
            declare
                Now_CR3 : constant Unsigned_64 := Current;
            begin
                Loaded_CR3 (This_CPU) := Now_CR3;
                Active_Root (This_CPU) := Tags.Root_Of (Now_CR3);
                Pending_Root (This_CPU) := 0;
            end;
            return;
        end if;
        -- CR4.PCIDE may be set only while CR3's tag bits are 0 (Intel SDM
        -- Vol. 3A, 4.10.1): the kernel's tables are loaded untagged here.
        if Tags.Tag_Of (Current) /= Tags.Kernel_Tag then
            raise Tag_Failure with "PCIDE needs an untagged CR3";
        end if;
        x86.setCR4 (x86.getCR4 or CR4_PCIDE);
        -- Translations cached so far carry tag 0 and are the kernel's; drop
        -- them anyway so every CPU starts from nothing.
        Invalidate_All_Contexts;
        declare
            Now_CR3 : constant Unsigned_64 := Current;
        begin
            Loaded_CR3 (This_CPU) := Now_CR3;
            Active_Root (This_CPU) := Tags.Root_Of (Now_CR3);
            Pending_Root (This_CPU) := 0;
        end;
        Tagged_CPU (This_CPU) := True;
    end Setup_This_CPU;

    procedure Begin_Life (T : Slot_Tag) is
        Was : constant Tags.Life := Lives (T);
    begin
        if Was = Tags.Life'Last then
            raise Tag_Failure with "address-space tag out of lives";
        end if;
        Lives (T) := Tags.Next_Life (Was);
    end Begin_Life;

    procedure Load_Raw (CR3 : Unsigned_64) is
    begin
        Write_CR3_Tracked (This_CPU, CR3, Tags.Root_Of (CR3));
    end Load_Raw;

    procedure Load_Process (Root : Unsigned_64; T : Slot_Tag) is
        CPU : constant CPU_Index := This_CPU;
    begin
        if not Tagged_CPU (CPU) then
            declare
                Life : constant Tags.Life := Lives (T);
                Keep : constant Boolean := Tags.Keep (Loaded (CPU, T), Life);
            begin
                Loaded (CPU, T) := Life;
                if Keep and then Loaded_CR3 (CPU) = Root then
                    return;
                end if;
                Write_CR3_Tracked (CPU, Root, Root);
            end;
            return;
        end if;
        if not Tags.Valid_Root (Root) then
            raise Tag_Failure with "page-table root outside CR3's address bits";
        end if;
        declare
            Life   : constant Tags.Life := Lives (T);
            Keep   : constant Boolean := Tags.Keep (Loaded (CPU, T), Life);
            Target : constant Unsigned_64 := Tags.CR3_Value (Root, T, False);
        begin
            if Life = Tags.No_Life then
                raise Tag_Failure with "address space loaded before its life began";
            end if;
            Loaded (CPU, T) := Life;
            -- Already loaded with its translations kept: nothing to change.
            if Keep and then Loaded_CR3 (CPU) = Target then
                return;
            end if;
            Write_CR3_Tracked (CPU, Tags.CR3_Value (Root, T, Keep), Root);
        end;
    end Load_Process;

    procedure Load_Kernel (Root : Unsigned_64) is
        CPU : constant CPU_Index := This_CPU;
    begin
        if not Tagged_CPU (CPU) then
            -- Untagged, every load drops translations: skip a needless one.
            if Loaded_CR3 (CPU) /= Root then
                Write_CR3_Tracked (CPU, Root, Root);
            end if;
            return;
        end if;
        if not Tags.Valid_Root (Root) then
            raise Tag_Failure with "kernel root outside CR3's address bits";
        end if;
        -- One life, never replaced: its translations are always its own.
        -- Kernel mapping changes flush every tag (Flush_All).
        declare
            Target : constant Unsigned_64 := Tags.CR3_Value (Root, Tags.Kernel_Tag, False);
        begin
            if Loaded_CR3 (CPU) /= Target then
                Write_CR3_Tracked (CPU, Tags.CR3_Value (Root, Tags.Kernel_Tag, True), Root);
            end if;
        end;
    end Load_Kernel;

    procedure Flush_All is
    begin
        if Tagging then
            -- INVPCID works with CR4.PCIDE still clear (a starting CPU).
            Invalidate_All_Contexts;
        else
            -- Untagged: reloading CR3 drops every non-global translation,
            -- and CR4.PGE is clear, so none is global.
            Write_CR3 (Current);
        end if;
    end Flush_All;

    procedure Flush_Page (Virtual : Unsigned_64) is
    begin
        Asm ("invlpg (%0)",
             Inputs => Unsigned_64'Asm_Input ("r", Virtual),
             Volatile => True, Clobber => "memory");
    end Flush_Page;

    function CPU_May_Hold_Root (CPU : CPU_Index; Root : Unsigned_64) return Boolean is
        P : constant Unsigned_64 := Pending_Root (CPU);
        A : constant Unsigned_64 := Active_Root (CPU);
    begin
        return P = Root or else A = Root;
    end CPU_May_Hold_Root;
end TLB_Context;
