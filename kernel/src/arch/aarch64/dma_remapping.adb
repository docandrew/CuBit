-------------------------------------------------------------------------------
-- CuBitOS — AArch64 DMA Remapping Stub (dma_remapping.ads)
-------------------------------------------------------------------------------
pragma Ada_2022;

package body DMA_Remapping with SPARK_Mode => Off is

    procedure Setup is
    begin
        null;
    end Setup;

    function Translating return Boolean is
    begin
        return False;
    end Translating;

    procedure Map_Grant
      (Requester : Unsigned_16;
       Owner     : Unsigned_64;
       Physical  : Unsigned_64;
       Pages     : Unsigned_64;
       Writable  : Boolean;
       Domain    : out Unsigned_64;
       Result    : out Grant_Result)
    is
        pragma Unreferenced (Requester, Owner, Physical, Pages, Writable);
    begin
        Domain := 0;
        Result := Unconfined;
    end Map_Grant;

    procedure Unmap_Grant
      (Domain   : Unsigned_64;
       Physical : Unsigned_64;
       Pages    : Unsigned_64;
       Released : out Boolean)
    is
        pragma Unreferenced (Domain, Physical, Pages);
    begin
        Released := True;
    end Unmap_Grant;

    procedure Release_Owner (Owner : Unsigned_64) is
        pragma Unreferenced (Owner);
    begin
        null;
    end Release_Owner;

    procedure Service_Faults is
    begin
        null;
    end Service_Faults;

    function Hot_Swap_State_Bytes return Unsigned_64 is
    begin
        return 0;
    end Hot_Swap_State_Bytes;

    procedure Export_Hot_Swap_State
      (Dest      : System.Address;
       Max_Bytes : Unsigned_64;
       Written   : out Unsigned_64)
    is
        pragma Unreferenced (Dest, Max_Bytes);
    begin
        Written := 0;
    end Export_Hot_Swap_State;

    procedure Adopt_Hot_Swap_State
      (Src   : System.Address;
       Bytes : Unsigned_64;
       OK    : out Boolean)
    is
        pragma Unreferenced (Src, Bytes);
    begin
        OK := True;
    end Adopt_Hot_Swap_State;

end DMA_Remapping;
