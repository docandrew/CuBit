-------------------------------------------------------------------------------
-- CuBitOS — AArch64 Utility Functions
-------------------------------------------------------------------------------
with System.Machine_Code; use System.Machine_Code;
with x86;

package body Util with
    SPARK_Mode => On
is

    procedure setBit (var : in out Unsigned_8; bit : in Natural)
        with SPARK_Mode => On
    is
    begin
        var := var or Shift_Left (1, bit);
    end setBit;

    procedure setBit (var : in out Unsigned_16; bit : in Natural)
        with SPARK_Mode => On
    is
    begin
        var := var or Shift_Left (1, bit);
    end setBit;

    procedure setBit (var : in out Unsigned_32; bit : in Natural)
        with SPARK_Mode => On
    is
    begin
        var := var or Shift_Left (1, bit);
    end setBit;

    procedure setBit (var : in out Unsigned_64; bit : in Natural)
        with SPARK_Mode => On
    is
    begin
        var := var or Shift_Left (1, bit);
    end setBit;

    procedure clearBit (var : in out Unsigned_8; bit : in Natural)
        with SPARK_Mode => On
    is
        mask : constant Unsigned_8 := not Shift_Left (1, bit);
    begin
        var := var and mask;
    end clearBit;

    procedure clearBit (var : in out Unsigned_16; bit : in Natural)
        with SPARK_Mode => On
    is
        mask : constant Unsigned_16 := not Shift_Left (1, bit);
    begin
        var := var and mask;
    end clearBit;

    procedure clearBit (var : in out Unsigned_32; bit : in Natural)
        with SPARK_Mode => On
    is
        mask : constant Unsigned_32 := not Shift_Left (1, bit);
    begin
        var := var and mask;
    end clearBit;

    procedure clearBit (var : in out Unsigned_64; bit : in Natural)
        with SPARK_Mode => On
    is
        mask : constant Unsigned_64 := not Shift_Left (1, bit);
    begin
        var := var and mask;
    end clearBit;

    function isBitSet (var : in Unsigned_8; bit : in Natural) return Boolean
        with SPARK_Mode => On
    is
        mask : constant Unsigned_8 := Shift_Left (1, bit);
    begin
        return (var and mask) /= 0;
    end isBitSet;

    function isBitSet (var : in Unsigned_16; bit : in Natural) return Boolean
        with SPARK_Mode => On
    is
        mask : constant Unsigned_16 := Shift_Left (1, bit);
    begin
        return (var and mask) /= 0;
    end isBitSet;

    function isBitSet (var : in Unsigned_32; bit : in Natural) return Boolean
        with SPARK_Mode => On
    is
        mask : constant Unsigned_32 := Shift_Left (1, bit);
    begin
        return (var and mask) /= 0;
    end isBitSet;

    function isBitSet (var : in Unsigned_64; bit : in Natural) return Boolean
        with SPARK_Mode => On
    is
        mask : constant Unsigned_64 := Shift_Left (1, bit);
    begin
        return (var and mask) /= 0;
    end isBitSet;

    function getByte (var : in Unsigned_16; n : in Natural) return Unsigned_8
        with SPARK_Mode => On
    is
        mask : constant Unsigned_16 := Shift_Left (16#FF#, n * 8);
    begin
        return Unsigned_8 (Shift_Right (var and mask, n * 8));
    end getByte;

    function getByte (var : in Unsigned_32; n : in Natural) return Unsigned_8
        with SPARK_Mode => On
    is
        mask : constant Unsigned_32 := Shift_Left (16#FF#, n * 8);
    begin
        return Unsigned_8 (Shift_Right (var and mask, n * 8));
    end getByte;

    function getByte (var : in Unsigned_64; n : in Natural) return Unsigned_8
        with SPARK_Mode => On
    is
        mask : constant Unsigned_64 := Shift_Left (16#FF#, n * 8);
    begin
        return Unsigned_8 (Shift_Right (var and mask, n * 8));
    end getByte;

    function min (a : in T; b : in T) return T
        with SPARK_Mode => On
    is
    begin
        return (if a < b then a else b);
    end min;

    function max (a : in T; b : in T) return T
        with SPARK_Mode => On
    is
    begin
        return (if a > b then a else b);
    end max;

    function getFirstSetBit (var : in Unsigned_64) return Natural
        with SPARK_Mode => Off
    is
        ret : Unsigned_64;
    begin
        Asm ("rbit %0, %1" & ASCII.LF & ASCII.HT &
             "clz %0, %0",
             Outputs => Unsigned_64'Asm_Output ("=r", ret),
             Inputs  => Unsigned_64'Asm_Input ("r", var));
        return Natural (ret);
    end getFirstSetBit;

    function memset (addr : System.Address;
                     val  : System.Storage_Elements.Storage_Element;
                     len  : System.Storage_Elements.Storage_Count)
                     return System.Address
        with SPARK_Mode => Off
    is
    begin
        x86.rep_stosb (addr, val, len);
        return addr;
    end memset;

    function memcmp (s1  : System.Address;
                     s2  : System.Address;
                     len : Natural) return Integer
        with SPARK_Mode => Off
    is
    begin
        return x86.compare_memory (s1, s2, Storage_Count (len));
    end memcmp;

    function memcpy (dest : System.Address;
                     src  : System.Address;
                     len  : System.Storage_Elements.Storage_Count) return System.Address
        with SPARK_Mode => Off
    is
    begin
        x86.rep_movsb (dest, src, len);
        return dest;
    end memcpy;

    function memmove (dest : System.Address;
                      src  : System.Address;
                      len  : System.Storage_Elements.Storage_Count) return System.Address
        with SPARK_Mode => Off
    is
        use type System.Address;

        memd : Storage_Array (1 .. len)
            with Import, Volatile, Address => dest;

        mems : Storage_Array (1 .. len)
            with Import, Volatile, Address => src;
    begin
        if dest < src then
            return memcpy (dest, src, len);
        else
            for i in reverse 1 .. len loop
                memd (i) := mems (i);
            end loop;
        end if;
        return dest;
    end memmove;

    procedure memCopy (dest : in System.Address;
                       src  : in System.Address;
                       len  : in System.Storage_Elements.Storage_Count)
        with SPARK_Mode => Off
    is
        dummy : System.Address;
        pragma Unreferenced (dummy);
    begin
        dummy := memcpy (dest, src, len);
    end memCopy;

    function nextPow2 (n : in Unsigned_64) return Unsigned_64
        with SPARK_Mode => Off
    is
        leadingZeroes : Unsigned_64;
        m             : Unsigned_64;
    begin
        if n <= 1 then
            return 1;
        end if;
        m := n - 1;
        Asm ("clz %0, %1",
             Outputs => Unsigned_64'Asm_Output ("=r", leadingZeroes),
             Inputs  => Unsigned_64'Asm_Input ("r", m));
        if leadingZeroes = 0 then
            return 0;
        end if;
        return Shift_Left (Unsigned_64 (1), Natural (64 - leadingZeroes));
    end nextPow2;

    function roundToNearest (num : T; multiple : T) return T
        with SPARK_Mode => On
    is
        remainder : T;
    begin
        if multiple = 0 then
            return num;
        end if;

        remainder := num rem multiple;
        if remainder = 0 then
            return num;
        end if;

        return num + multiple - remainder;
    end roundToNearest;

end Util;
