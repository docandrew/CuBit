-------------------------------------------------------------------------------
-- CuBit OS — AArch64 CPU Identification Adapter (cpuid.ads)
-------------------------------------------------------------------------------
with System.Machine_Code; use System.Machine_Code;
with TextIO; use TextIO;

package body cpuid with
    SPARK_Mode => On
is
    maxStdLeaf : Unsigned_32 := 0;
    maxExtLeaf : Unsigned_32 := 0;

    function Physical_Address_Limit return Unsigned_64
        with SPARK_Mode => Off
    is
        mmfr0   : Unsigned_64;
        parange : Unsigned_64;
        bits    : Natural;
    begin
        Asm ("mrs %0, id_aa64mmfr0_el1",
             Outputs  => Unsigned_64'Asm_Output ("=r", mmfr0),
             Volatile => True);
        parange := mmfr0 and 16#0F#;
        case parange is
            when 0 => bits := 32;
            when 1 => bits := 36;
            when 2 => bits := 40;
            when 3 => bits := 42;
            when 4 => bits := 44;
            when 5 => bits := 48;
            when 6 => bits := 52;
            when others => bits := 40;
        end case;
        return Shift_Left (Unsigned_64 (1), bits);
    end Physical_Address_Limit;

    procedure getVendor (vendor : out CpuVendorString) is
    begin
        vendor := "Armv8-A     ";
    end getVendor;

    procedure getBrandString (brand : out CpuBrandString) is
    begin
        brand := "AArch64 Generic Armv8-A                         ";
    end getBrandString;

    procedure printCacheInfo with
        SPARK_Mode => On
    is
    begin
        println ("Cache Configuration: AArch64");
    end printCacheInfo;

    function getMaxStandardFunction return Unsigned_32 is
    begin
        return maxStdLeaf;
    end getMaxStandardFunction;

    function getMaxExtendedFunction return Unsigned_32 is
    begin
        return maxExtLeaf;
    end getMaxExtendedFunction;

    procedure setupCPUID with
        SPARK_Mode => Off
    is
    begin
        maxStdLeaf := 0;
        maxExtLeaf := 0;
        getVendor (cpuVendor);
        getBrandString (cpuBrand);

        leaf1eax    := toRecord (0);
        leaf1ebx    := toRecord (0);
        leaf1ecx    := toRecord (0);
        leaf1edx    := toRecord (0);
        leaf6eax    := toRecord (0);
        leaf6ebx    := toRecord (0);
        leaf6ecx    := toRecord (0);
        leaf7ebx    := toRecord (0);
        leaf7ecx    := toRecord (0);
        leaf7edx    := toRecord (0);
        extLeaf1ecx := toRecord (0);
        extLeaf1edx := toRecord (0);

        hasInvariantTSC := True;
        hasAMD_IBPB     := False;
        smtShift        := 0;
        initialized     := True;
    end setupCPUID;

    procedure cpuid (leaf : in Unsigned_32;
                     eax  : out Unsigned_32;
                     ebx  : out Unsigned_32;
                     ecx  : out Unsigned_32;
                     edx  : out Unsigned_32)
    is
        pragma Unreferenced (leaf);
    begin
        eax := 0;
        ebx := 0;
        ecx := 0;
        edx := 0;
    end cpuid;

    procedure cpuid (leaf, ecxIn : in Unsigned_32;
                     eax, ebx, ecx, edx : out Unsigned_32)
    is
        pragma Unreferenced (leaf, ecxIn);
    begin
        eax := 0;
        ebx := 0;
        ecx := 0;
        edx := 0;
    end cpuid;

end cpuid;
