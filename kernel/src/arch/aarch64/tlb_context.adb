-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary Address-space tags on AArch64 (ASIDs): TTBR0_EL1 / TTBR1_EL1 adapter
--
-- TTBR1_EL1 permanently maps the kernel higher half (0xFFFF_8000_0000_0000+).
-- TTBR0_EL1 maps the active user lower half (0x0000_0000_0000_0000 ..
-- 0x0000_FFFF_FFFF_FFFF), tagged with 16-bit ASIDs in bits [63:48] when
-- hardware supports 16-bit ASIDs (ID_AA64MMFR0_EL1.ASIDBits = 2) and
-- Build.Tagged_TLB is enabled.
-------------------------------------------------------------------------------
with System.Machine_Code; use System.Machine_Code;
with Build;
with PerCPUData;
with TextIO; use TextIO;
with x86;

package body TLB_Context is
    use type Tags.Life;

    -- ID_AA64MMFR0_EL1.ASIDBits [7:4] = 2 means 16-bit ASIDs supported.
    ASID_BITS_MASK : constant Unsigned_64 := 16#F0#;
    ASID_BITS_16   : constant Unsigned_64 := 16#20#;
    TCR_AS_BIT     : constant Unsigned_64 := 2 ** 36;
    MAIR_AARCH64   : constant Unsigned_64 := 16#0000_0000_0044_FF00#;
    ROOT_MASK_48   : constant Unsigned_64 := 16#0000_FFFF_FFFF_F000#;
    ASID_SHIFT     : constant Natural := 48;

    type Life_Table is array (Slot_Tag) of Tags.Life with Atomic_Components;
    type Loaded_Table is array (CPU_Index, Slot_Tag) of Tags.Life;
    type CPU_Flags is array (CPU_Index) of Boolean with Atomic_Components;
    type CPU_TTBR_Table is array (CPU_Index) of Unsigned_64;
    type Atomic_Root_Table is array (CPU_Index) of Unsigned_64 with Atomic_Components;

    Tagging      : Boolean := False with Atomic;
    Lives        : Life_Table := [others => Tags.No_Life];
    Loaded       : Loaded_Table := [others => [others => Tags.No_Life]];
    Loaded_TTBR0 : CPU_TTBR_Table := [others => 0];
    Active_Root  : Atomic_Root_Table := [others => 0];
    Pending_Root : Atomic_Root_Table := [others => 0];
    Tagged_CPU   : CPU_Flags := [others => False];

    Tag_Failure : exception;

    function Read_TTBR0 return Unsigned_64 with Inline is
        Val : Unsigned_64;
    begin
        Asm ("mrs %0, ttbr0_el1",
             Outputs  => Unsigned_64'Asm_Output ("=r", Val),
             Volatile => True);
        return Val;
    end Read_TTBR0;

    function Read_TTBR1 return Unsigned_64 with Inline is
        Val : Unsigned_64;
    begin
        Asm ("mrs %0, ttbr1_el1",
             Outputs  => Unsigned_64'Asm_Output ("=r", Val),
             Volatile => True);
        return Val;
    end Read_TTBR1;

    procedure Write_TTBR0 (Value : Unsigned_64) with Inline is
    begin
        Asm ("msr ttbr0_el1, %0" & ASCII.LF & ASCII.HT & "isb",
             Inputs   => Unsigned_64'Asm_Input ("r", Value),
             Volatile => True,
             Clobber  => "memory");
    end Write_TTBR0;

    procedure Write_TTBR1_And_Flush (Value : Unsigned_64) with Inline is
    begin
        Asm ("dsb ishst" & ASCII.LF & ASCII.HT &
             "msr ttbr1_el1, %0" & ASCII.LF & ASCII.HT &
             "isb" & ASCII.LF & ASCII.HT &
             "tlbi vmalle1is" & ASCII.LF & ASCII.HT &
             "dsb ish" & ASCII.LF & ASCII.HT &
             "isb",
             Inputs   => Unsigned_64'Asm_Input ("r", Value),
             Volatile => True,
             Clobber  => "memory");
    end Write_TTBR1_And_Flush;

    procedure Flush_Local_All with Inline is
    begin
        Asm ("dsb nshst" & ASCII.LF & ASCII.HT &
             "tlbi vmalle1" & ASCII.LF & ASCII.HT &
             "dsb nsh" & ASCII.LF & ASCII.HT &
             "isb",
             Volatile => True,
             Clobber  => "memory");
    end Flush_Local_All;

    procedure Flush_ASID_Local (ASID : Unsigned_64) with Inline is
        Arg : constant Unsigned_64 := Shift_Left (ASID, ASID_SHIFT);
    begin
        Asm ("dsb nshst" & ASCII.LF & ASCII.HT &
             "tlbi aside1, %0" & ASCII.LF & ASCII.HT &
             "dsb nsh" & ASCII.LF & ASCII.HT &
             "isb",
             Inputs   => Unsigned_64'Asm_Input ("r", Arg),
             Volatile => True,
             Clobber  => "memory");
    end Flush_ASID_Local;

    function Has_16Bit_ASID return Boolean is
        MMFR0 : Unsigned_64;
    begin
        Asm ("mrs %0, id_aa64mmfr0_el1",
             Outputs  => Unsigned_64'Asm_Output ("=r", MMFR0),
             Volatile => True);
        return (MMFR0 and ASID_BITS_MASK) = ASID_BITS_16;
    end Has_16Bit_ASID;

    procedure Enable_16Bit_ASID_TCR is
        TCR : Unsigned_64;
    begin
        Asm ("mrs %0, tcr_el1",
             Outputs  => Unsigned_64'Asm_Output ("=r", TCR),
             Volatile => True);
        TCR := TCR or TCR_AS_BIT;
        Asm ("msr tcr_el1, %0" & ASCII.LF & ASCII.HT & "isb",
             Inputs   => Unsigned_64'Asm_Input ("r", TCR),
             Volatile => True,
             Clobber  => "memory");
    end Enable_16Bit_ASID_TCR;

    function This_CPU return CPU_Index is
        TPIDR : Unsigned_64;
    begin
        Asm ("mrs %0, tpidr_el1",
             Outputs  => Unsigned_64'Asm_Output ("=r", TPIDR),
             Volatile => True);
        if TPIDR = 0 then
            return 0;
        end if;
        return CPU_Index (PerCPUData.getCPUNumber);
    end This_CPU;

    procedure Write_TTBR0_Tracked
      (CPU          : CPU_Index;
       TTBR0_Val    : Unsigned_64;
       Root         : Unsigned_64;
       Flush_All_TLB : Boolean := False;
       Flush_ASID    : Boolean := False;
       ASID          : Unsigned_64 := 0)
    is
        Was_Enabled : constant Boolean := x86.getFlags.interrupt;
    begin
        if Was_Enabled then
            x86.cli;
        end if;
        Pending_Root (CPU) := Root;
        Write_TTBR0 (TTBR0_Val);
        if Flush_All_TLB then
            Flush_Local_All;
        elsif Flush_ASID then
            Flush_ASID_Local (ASID);
        end if;
        Active_Root (CPU) := Root;
        Pending_Root (CPU) := 0;
        Loaded_TTBR0 (CPU) := TTBR0_Val;
        if Was_Enabled then
            x86.sti;
        end if;
    end Write_TTBR0_Tracked;

    function Current return Unsigned_64 is
        Raw  : constant Unsigned_64 := Read_TTBR0;
        Root : constant Unsigned_64 := Raw and ROOT_MASK_48;
        ASID : constant Unsigned_64 := Shift_Right (Raw, ASID_SHIFT) and 16#FFFF#;
    begin
        if Tagging then
            return Root or (ASID and Tags.Tag_Mask);
        end if;
        return Root;
    end Current;

    function Enabled return Boolean is (Tagging);

    procedure Setup_This_CPU (Boot_CPU : Boolean) is
        CPU      : constant CPU_Index := This_CPU;
        Now_Root : Unsigned_64;
    begin
        -- Ensure Attr0=0x00, Attr1=0xFF, Attr2=0x44 on every CPU.
        Asm ("msr mair_el1, %0" & ASCII.LF & ASCII.HT & "isb",
             Inputs   => Unsigned_64'Asm_Input ("r", MAIR_AARCH64),
             Volatile => True,
             Clobber  => "memory");

        if Boot_CPU then
            Tagging := Build.Tagged_TLB and then Has_16Bit_ASID;
            println (if Tagging then "Address-space tags (AArch64 ASID) on"
                     else "Address-space tags (AArch64 ASID) off");
        end if;

        if not Tagging then
            Now_Root := Read_TTBR0 and ROOT_MASK_48;
            Loaded_TTBR0 (CPU) := Now_Root;
            Active_Root (CPU) := Now_Root;
            Pending_Root (CPU) := 0;
            return;
        end if;

        Enable_16Bit_ASID_TCR;
        Flush_Local_All;
        Now_Root := Read_TTBR0 and ROOT_MASK_48;
        Loaded_TTBR0 (CPU) := Now_Root;
        Active_Root (CPU) := Now_Root;
        Pending_Root (CPU) := 0;
        Tagged_CPU (CPU) := True;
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
        CPU  : constant CPU_Index := This_CPU;
        Root : constant Unsigned_64 := CR3 and ROOT_MASK_48;
    begin
        Write_TTBR0_Tracked (CPU, Root, Root, Flush_All_TLB => True);
    end Load_Raw;

    procedure Load_Process (Root : Unsigned_64; T : Slot_Tag) is
        CPU      : constant CPU_Index := This_CPU;
        Clean_Rt : constant Unsigned_64 := Root and ROOT_MASK_48;
    begin
        if not Tagged_CPU (CPU) then
            declare
                Life : constant Tags.Life := Lives (T);
                Keep : constant Boolean := Tags.Keep (Loaded (CPU, T), Life);
            begin
                Loaded (CPU, T) := Life;
                if Keep and then Loaded_TTBR0 (CPU) = Clean_Rt then
                    return;
                end if;
                Write_TTBR0_Tracked (CPU, Clean_Rt, Clean_Rt, Flush_All_TLB => True);
            end;
            return;
        end if;

        if not Tags.Valid_Root (Clean_Rt) then
            raise Tag_Failure with "page-table root outside TTBR0 address bits";
        end if;

        declare
            Life   : constant Tags.Life := Lives (T);
            Keep   : constant Boolean := Tags.Keep (Loaded (CPU, T), Life);
            Target : constant Unsigned_64 :=
                Shift_Left (Unsigned_64 (T), ASID_SHIFT) or Clean_Rt;
        begin
            if Life = Tags.No_Life then
                raise Tag_Failure with "address space loaded before its life began";
            end if;
            Loaded (CPU, T) := Life;
            if Keep and then Loaded_TTBR0 (CPU) = Target then
                return;
            end if;
            Write_TTBR0_Tracked
              (CPU, Target, Clean_Rt,
               Flush_ASID => not Keep,
               ASID       => Unsigned_64 (T));
        end;
    end Load_Process;

    procedure Load_Kernel (Root : Unsigned_64) is
        CPU      : constant CPU_Index := This_CPU;
        Clean_Rt : constant Unsigned_64 := Root and ROOT_MASK_48;
    begin
        if not Tags.Valid_Root (Clean_Rt) then
            raise Tag_Failure with "kernel root outside TTBR1 address bits";
        end if;

        if (Read_TTBR1 and ROOT_MASK_48) /= Clean_Rt then
            Write_TTBR1_And_Flush (Clean_Rt);
        end if;

        if Loaded_TTBR0 (CPU) /= Clean_Rt then
            Write_TTBR0_Tracked (CPU, Clean_Rt, Clean_Rt);
        end if;
    end Load_Kernel;

    procedure Flush_All is
    begin
        Flush_Local_All;
    end Flush_All;

    procedure Flush_Page (Virtual : Unsigned_64) is
        VA_Page : constant Unsigned_64 :=
            Shift_Right (Virtual, 12) and 16#0000_0FFF_FFFF_FFFF#;
    begin
        Asm ("dsb ishst" & ASCII.LF & ASCII.HT &
             "tlbi vaae1is, %0" & ASCII.LF & ASCII.HT &
             "dsb ish" & ASCII.LF & ASCII.HT &
             "isb",
             Inputs   => Unsigned_64'Asm_Input ("r", VA_Page),
             Volatile => True,
             Clobber  => "memory");
    end Flush_Page;

    function CPU_May_Hold_Root (CPU : CPU_Index; Root : Unsigned_64) return Boolean is
        P : constant Unsigned_64 := Pending_Root (CPU);
        A : constant Unsigned_64 := Active_Root (CPU);
    begin
        return P = Root or else A = Root;
    end CPU_May_Hold_Root;

end TLB_Context;
