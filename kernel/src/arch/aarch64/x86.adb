-------------------------------------------------------------------------------
-- CuBit OS
-- AArch64 implementation of architecture instruction wrappers (x86.ads)
-------------------------------------------------------------------------------
with Ada.Unchecked_Conversion;
with System.Machine_Code; use System.Machine_Code;
with PL011;

package body x86 with
    SPARK_Mode => Off
is

    function "+" (Left : IOPort; Right : Unsigned_8) return IOPort is
    begin
        return Left + IOPort (Right);
    end "+";

    ---------------------------------------------------------------------------
    -- Port I/O (not present on AArch64: safe no-ops / 0)
    ---------------------------------------------------------------------------
    procedure out8 (port : in IOPort; data : in Unsigned_8) is
        pragma Unreferenced (port, data);
    begin
        null;
    end out8;

    procedure out16 (port : in IOPort; data : in Unsigned_16) is
        pragma Unreferenced (port, data);
    begin
        null;
    end out16;

    procedure out32 (port : in IOPort; data : in Unsigned_32) is
        pragma Unreferenced (port, data);
    begin
        null;
    end out32;

    procedure outs16 (port  : in IOPort;
                      addr  : in System.Address;
                      count : in Unsigned_32)
    is
        pragma Unreferenced (port, addr, count);
    begin
        null;
    end outs16;

    procedure outs32 (port  : in IOPort;
                      addr  : in System.Address;
                      count : in Unsigned_32)
    is
        pragma Unreferenced (port, addr, count);
    begin
        null;
    end outs32;

    procedure in8 (port : in IOPort; val : out Unsigned_8) is
        pragma Unreferenced (port);
    begin
        val := 0;
    end in8;

    procedure in16 (port : in IOPort; val : out Unsigned_16) is
        pragma Unreferenced (port);
    begin
        val := 0;
    end in16;

    procedure in32 (port : in IOPort; val : out Unsigned_32) is
        pragma Unreferenced (port);
    begin
        val := 0;
    end in32;

    procedure ins16 (port  : in IOPort;
                     addr  : in System.Address;
                     count : in Unsigned_32)
    is
        pragma Unreferenced (port, addr, count);
    begin
        null;
    end ins16;

    procedure ins32 (port  : in IOPort;
                     addr  : in System.Address;
                     count : in Unsigned_32)
    is
        pragma Unreferenced (port, addr, count);
    begin
        null;
    end ins32;

    ---------------------------------------------------------------------------
    -- Descriptor tables (not present on AArch64)
    ---------------------------------------------------------------------------
    procedure lidt (idtpPtr : System.Address) is
        pragma Unreferenced (idtpPtr);
    begin
        null;
    end lidt;

    procedure lgdt (gdtPtr : System.Address) is
        pragma Unreferenced (gdtPtr);
    begin
        null;
    end lgdt;

    procedure ltr (selector : Unsigned_16) is
        pragma Unreferenced (selector);
    begin
        null;
    end ltr;

    ---------------------------------------------------------------------------
    -- Interrupt flag state via DAIF (bit 7 = IRQ mask; 0 => IRQs enabled)
    ---------------------------------------------------------------------------
    function getFlags return RFlags is
        daif : Unsigned_64;
        res  : RFlags := (IOPrivilege => 0, reserved5 => 0, others => False);
    begin
        Asm ("mrs %0, daif",
             Outputs  => Unsigned_64'Asm_Output ("=r", daif),
             Volatile => True);
        res.interrupt := (daif and 16#80#) = 0;
        return res;
    end getFlags;

    ---------------------------------------------------------------------------
    -- Control / Debug / Translation registers
    ---------------------------------------------------------------------------
    function getCR0 return Unsigned_64 is
    begin
        return 0;
    end getCR0;

    procedure setCR0 (cr0 : Unsigned_64) is
        pragma Unreferenced (cr0);
    begin
        null;
    end setCR0;

    procedure clearTaskSwitched is
    begin
        null;
    end clearTaskSwitched;

    function getDR6 return Unsigned_64 is
    begin
        return 0;
    end getDR6;

    procedure setDR6 (value : Unsigned_64) is
        pragma Unreferenced (value);
    begin
        null;
    end setDR6;

    procedure setDR0 (value : Unsigned_64) is
        pragma Unreferenced (value);
    begin
        null;
    end setDR0;

    procedure setDR7 (value : Unsigned_64) is
        pragma Unreferenced (value);
    begin
        null;
    end setDR7;

    function getCR2 return Unsigned_64 is
        far : Unsigned_64;
    begin
        Asm ("mrs %0, far_el1",
             Outputs  => Unsigned_64'Asm_Output ("=r", far),
             Volatile => True);
        return far;
    end getCR2;

    function getCR3 return Integer_Address is
        ttbr0 : Integer_Address;
    begin
        Asm ("mrs %0, ttbr0_el1",
             Outputs  => Integer_Address'Asm_Output ("=r", ttbr0),
             Volatile => True);
        return ttbr0;
    end getCR3;

    function getCR4 return Unsigned_64 is
    begin
        return 0;
    end getCR4;

    function getXCR0 return Unsigned_64 is
    begin
        return 0;
    end getXCR0;

    procedure setCR4 (cr4 : Unsigned_64) is
        pragma Unreferenced (cr4);
    begin
        null;
    end setCR4;

    procedure xsave (saveArea : System.Address) is
        pragma Unreferenced (saveArea);
    begin
        null;
    end xsave;

    procedure xsaveopt (saveArea : System.Address) is
        pragma Unreferenced (saveArea);
    begin
        null;
    end xsaveopt;

    procedure xrstor (saveArea : System.Address) is
        pragma Unreferenced (saveArea);
    begin
        null;
    end xrstor;

    procedure stac is
    begin
        Asm ("dmb sy", Clobber => "memory", Volatile => True);
    end stac;

    procedure clac is
    begin
        Asm ("dmb sy", Clobber => "memory", Volatile => True);
    end clac;

    function getRBP return Unsigned_64 is
        fp : Unsigned_64;
    begin
        Asm ("mov %0, x29",
             Outputs  => Unsigned_64'Asm_Output ("=r", fp),
             Volatile => True);
        return fp;
    end getRBP;

    procedure swapgs is
    begin
        null;
    end swapgs;

    ---------------------------------------------------------------------------
    -- Interrupt masking (DAIF.I)
    ---------------------------------------------------------------------------
    procedure sti is
    begin
        Asm ("msr daifclr, #2", Volatile => True, Clobber => "memory");
        interruptsEnabled := True;
    end sti;

    procedure cli is
    begin
        Asm ("msr daifset, #2", Volatile => True, Clobber => "memory");
        interruptsEnabled := False;
    end cli;

    ---------------------------------------------------------------------------
    -- Atomic 32-bit exchange via AArch64 ldaxr/stlxr
    ---------------------------------------------------------------------------
    procedure xchg (var    : in out Unsigned_32;
                    newval : in Unsigned_32;
                    oldval : out Unsigned_32)
    is
        status : Unsigned_32;
        old    : Unsigned_32;
    begin
        Asm ("1:" & ASCII.LF & ASCII.HT &
             "ldaxr %w0, %2" & ASCII.LF & ASCII.HT &
             "stlxr %w1, %w3, %2" & ASCII.LF & ASCII.HT &
             "cbnz %w1, 1b",
             Outputs  => [Unsigned_32'Asm_Output ("=&r", old),
                          Unsigned_32'Asm_Output ("=&r", status),
                          Unsigned_32'Asm_Output ("+Q", var)],
             Inputs   => Unsigned_32'Asm_Input ("r", newval),
             Clobber  => "memory",
             Volatile => True);
        oldval := old;
    end xchg;

    ---------------------------------------------------------------------------
    -- Panic and Halt
    ---------------------------------------------------------------------------
    procedure panic is
    begin
        panicked := True;
        PL011.Put_Line ("");
        PL011.Put_Line ("CUBIT AARCH64 KERNEL PANIC");
        loop
            Asm ("msr daifset, #15" & ASCII.LF & ASCII.HT & "wfi",
                 Volatile => True,
                 Clobber  => "memory");
        end loop;
    end panic;

    procedure halt is
    begin
        Asm ("wfi", Volatile => True);
    end halt;

    ---------------------------------------------------------------------------
    -- MSRs (x86-specific; safe no-ops / 0)
    ---------------------------------------------------------------------------
    function rdmsr (msraddr : in MSR) return Unsigned_64 is
        pragma Unreferenced (msraddr);
    begin
        return 0;
    end rdmsr;

    procedure wrmsr (msraddr : in MSR; val : in Unsigned_64) is
        pragma Unreferenced (msraddr, val);
    begin
        null;
    end wrmsr;

    ---------------------------------------------------------------------------
    -- Generic Virtual Counter (CNTVCT_EL0)
    ---------------------------------------------------------------------------
    function rdtsc return Unsigned_64 is
        cnt : Unsigned_64;
    begin
        Asm ("mrs %0, cntvct_el0",
             Outputs  => Unsigned_64'Asm_Output ("=r", cnt),
             Volatile => True);
        return cnt;
    end rdtsc;

    function readOrderedTSC return Unsigned_64 is
        cnt : Unsigned_64;
    begin
        Asm ("isb" & ASCII.LF & ASCII.HT &
             "mrs %0, cntvct_el0" & ASCII.LF & ASCII.HT &
             "isb",
             Outputs  => Unsigned_64'Asm_Output ("=r", cnt),
             Clobber  => "memory",
             Volatile => True);
        return cnt;
    end readOrderedTSC;

    function rdtscp (chip : out Unsigned_32; core : out Unsigned_32)
        return Unsigned_64
    is
        cnt   : Unsigned_64;
        mpidr : Unsigned_64;
    begin
        Asm ("isb" & ASCII.LF & ASCII.HT &
             "mrs %0, cntvct_el0" & ASCII.LF & ASCII.HT &
             "mrs %1, mpidr_el1" & ASCII.LF & ASCII.HT &
             "isb",
             Outputs  => [Unsigned_64'Asm_Output ("=r", cnt),
                          Unsigned_64'Asm_Output ("=r", mpidr)],
             Clobber  => "memory",
             Volatile => True);
        chip := Unsigned_32 (Shift_Right (mpidr, 8) and 16#FF#);
        core := Unsigned_32 (mpidr and 16#FF#);
        return cnt;
    end rdtscp;

    ---------------------------------------------------------------------------
    -- Memory copy / fill / compare
    ---------------------------------------------------------------------------
    procedure rep_movsb (dst : in System.Address;
                         src : in System.Address;
                         len : in System.Storage_Elements.Storage_Count)
    is
        type Byte is mod 2 ** 8 with Size => 8, Alignment => 1;
        type Word is mod 2 ** 64 with Size => 64, Alignment => 1;
        type Byte_Ptr is access all Byte;
        type Word_Ptr is access all Word;
        pragma No_Strict_Aliasing (Byte_Ptr);
        pragma No_Strict_Aliasing (Word_Ptr);
        function To_Byte is new Ada.Unchecked_Conversion (System.Address, Byte_Ptr);
        function To_Word is new Ada.Unchecked_Conversion (System.Address, Word_Ptr);

        D : System.Address := dst;
        S : System.Address := src;
        R : Storage_Count := len;
    begin
        if (To_Integer (D) or To_Integer (S)) mod 8 = 0 then
            while R >= 8 loop
                To_Word (D).all := To_Word (S).all;
                D := D + 8;
                S := S + 8;
                R := R - 8;
            end loop;
        end if;
        while R > 0 loop
            To_Byte (D).all := To_Byte (S).all;
            D := D + 1;
            S := S + 1;
            R := R - 1;
        end loop;
    end rep_movsb;

    procedure rep_stosb (dst   : in System.Address;
                         value : in System.Storage_Elements.Storage_Element;
                         len   : in System.Storage_Elements.Storage_Count)
    is
        type Byte is mod 2 ** 8 with Size => 8, Alignment => 1;
        type Word is mod 2 ** 64 with Size => 64, Alignment => 1;
        type Byte_Ptr is access all Byte;
        type Word_Ptr is access all Word;
        pragma No_Strict_Aliasing (Byte_Ptr);
        pragma No_Strict_Aliasing (Word_Ptr);
        function To_Byte is new Ada.Unchecked_Conversion (System.Address, Byte_Ptr);
        function To_Word is new Ada.Unchecked_Conversion (System.Address, Word_Ptr);

        B    : constant Byte := Byte (value);
        W64  : constant Unsigned_64 := Unsigned_64 (value) * 16#0101_0101_0101_0101#;
        W    : constant Word := Word (W64);
        D    : System.Address := dst;
        R    : Storage_Count := len;
    begin
        while R > 0 and then To_Integer (D) mod 8 /= 0 loop
            To_Byte (D).all := B;
            D := D + 1;
            R := R - 1;
        end loop;
        while R >= 8 loop
            To_Word (D).all := W;
            D := D + 8;
            R := R - 8;
        end loop;
        while R > 0 loop
            To_Byte (D).all := B;
            D := D + 1;
            R := R - 1;
        end loop;
    end rep_stosb;

    function compare_memory (left  : in System.Address;
                             right : in System.Address;
                             len   : in System.Storage_Elements.Storage_Count)
        return Integer
    is
        type Byte is mod 2 ** 8 with Size => 8, Alignment => 1;
        type Byte_Ptr is access all Byte;
        pragma No_Strict_Aliasing (Byte_Ptr);
        function To_Byte is new Ada.Unchecked_Conversion (System.Address, Byte_Ptr);

        L : System.Address := left;
        R : System.Address := right;
        Rem_Len : Storage_Count := len;
        LB, RB : Byte;
    begin
        while Rem_Len > 0 loop
            LB := To_Byte (L).all;
            RB := To_Byte (R).all;
            if LB /= RB then
                return Integer (LB) - Integer (RB);
            end if;
            L := L + 1;
            R := R + 1;
            Rem_Len := Rem_Len - 1;
        end loop;
        return 0;
    end compare_memory;

    ---------------------------------------------------------------------------
    -- FPU state save/restore (NEON q0..q31 + FPCR/FPSR) and User TLS base
    ---------------------------------------------------------------------------
    procedure aarch64_fpu_save (saveArea : System.Address)
      with Import => True, Convention => C,
           External_Name => "aarch64_fpu_save";

    procedure aarch64_fpu_restore (saveArea : System.Address)
      with Import => True, Convention => C,
           External_Name => "aarch64_fpu_restore";

    procedure fxsave (saveArea : System.Address) is
        use type System.Address;
    begin
        if saveArea /= System.Null_Address then
            aarch64_fpu_save (saveArea);
        end if;
    end fxsave;

    procedure fxrstor (saveArea : System.Address) is
        use type System.Address;
    begin
        if saveArea /= System.Null_Address then
            aarch64_fpu_restore (saveArea);
        end if;
    end fxrstor;

    function rdfsbase return Unsigned_64 is
        val : Unsigned_64;
    begin
        Asm ("mrs %0, tpidr_el0",
             Outputs  => Unsigned_64'Asm_Output ("=r", val),
             Volatile => True);
        return val;
    end rdfsbase;

    procedure wrfsbase (val : Unsigned_64) is
    begin
        Asm ("msr tpidr_el0, %0",
             Inputs   => Unsigned_64'Asm_Input ("r", val),
             Volatile => True);
    end wrfsbase;

    procedure clearUserGSBase is
    begin
        Asm ("msr tpidrro_el0, xzr", Volatile => True);
    end clearUserGSBase;

    procedure verwScrub is
    begin
        null;
    end verwScrub;

    procedure pause is
    begin
        Asm ("yield", Volatile => True);
    end pause;

    procedure memoryFence is
    begin
        Asm ("dsb sy", Volatile => True, Clobber => "memory");
    end memoryFence;

    procedure storeFence is
    begin
        Asm ("dsb st", Volatile => True, Clobber => "memory");
    end storeFence;

    procedure releaseFence is
    begin
        Asm ("dmb ish", Volatile => True, Clobber => "memory");
    end releaseFence;

    function activePageTableRoot return Unsigned_64 is
    begin
        return Unsigned_64 (getCR3) and 16#0000_FFFF_FFFF_F000#;
    end activePageTableRoot;

    function kernelPerCPUBase return Unsigned_64 is
        Value : Unsigned_64;
    begin
        Asm ("mrs %0, tpidr_el1",
             Outputs  => Unsigned_64'Asm_Output ("=r", Value),
             Volatile => True);
        return Value;
    end kernelPerCPUBase;

    function saveFlagsAndDisable return Unsigned_64 is
        Flags : Unsigned_64;
    begin
        Asm ("mrs %0, daif" & ASCII.LF & ASCII.HT &
             "msr daifset, #2" & ASCII.LF & ASCII.HT &
             "isb",
             Outputs  => Unsigned_64'Asm_Output ("=r", Flags),
             Volatile => True,
             Clobber  => "memory");
        return Flags;
    end saveFlagsAndDisable;

    procedure restoreFlags (Flags : Unsigned_64) is
    begin
        Asm ("msr daif, %0" & ASCII.LF & ASCII.HT &
             "isb",
             Inputs   => Unsigned_64'Asm_Input ("r", Flags),
             Volatile => True,
             Clobber  => "memory");
    end restoreFlags;

    procedure cleanDCachePoC (Addr : System.Address; Len : Unsigned_64) is
        procedure Clean_Raw (A : System.Address; L : Unsigned_64)
          with Import, Convention => C, External_Name => "aarch64_clean_dcache_poc";
    begin
        Clean_Raw (Addr, Len);
    end cleanDCachePoC;

    procedure invalidateICacheAllIS is
    begin
        Asm ("dsb ish" & ASCII.LF & ASCII.HT &
             "ic ialluis" & ASCII.LF & ASCII.HT &
             "dsb ish" & ASCII.LF & ASCII.HT &
             "isb",
             Volatile => True,
             Clobber  => "memory");
    end invalidateICacheAllIS;

end x86;
