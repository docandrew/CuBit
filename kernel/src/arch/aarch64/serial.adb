-------------------------------------------------------------------------------
-- CuBit OS — AArch64 Serial Adapter (backed by PL011 UART0)
-------------------------------------------------------------------------------
with System.Machine_Code; use System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;
with PL011;

package body serial with
    SPARK_Mode => Off
is
    UARTDR_Offset : constant Unsigned_64 := 16#00#;
    UARTFR_Offset : constant Unsigned_64 := 16#18#;
    UARTFR_RXFE   : constant Unsigned_32 := 16#10#;
    UARTFR_TXFF   : constant Unsigned_32 := 16#20#;

    -- Explicit single-register MMIO reads to satisfy Apple Silicon HVF ISV.
    function Read32 (Addr : Unsigned_64) return Unsigned_32 with Inline is
        Val : Unsigned_32;
    begin
        Asm ("ldr %w0, [%1]",
             Outputs  => Unsigned_32'Asm_Output ("=r", Val),
             Inputs   => Unsigned_64'Asm_Input ("r", Addr),
             Clobber  => "memory",
             Volatile => True);
        return Val;
    end Read32;

    function RBR (port : in SerialPort) return IOPort is (IOPort (port));
    function THR (port : in SerialPort) return IOPort is (IOPort (port));
    function DLL (port : in SerialPort) return IOPort is (IOPort (port));
    function DLM (port : in SerialPort) return IOPort is (IOPort (port + 1));
    function IER (port : in SerialPort) return IOPort is (IOPort (port + 1));
    function IIR (port : in SerialPort) return IOPort is (IOPort (port + 2));
    function FCR (port : in SerialPort) return IOPort is (IOPort (port + 2));
    function LCR (port : in SerialPort) return IOPort is (IOPort (port + 3));
    function MCR (port : in SerialPort) return IOPort is (IOPort (port + 4));
    function LSR (port : in SerialPort) return IOPort is (IOPort (port + 5));
    function MSR (port : in SerialPort) return IOPort is (IOPort (port + 6));

    procedure init (port : in SerialPort) is
        pragma Unreferenced (port);
    begin
        null;
    end init;

    procedure init (port     : in SerialPort;
                    rate     : in BaudRate;
                    protocol : in LineControl;
                    fifo     : in FIFOControl;
                    modem    : in ModemControl)
    is
        pragma Unreferenced (port, rate, protocol, fifo, modem);
    begin
        null;
    end init;

    procedure send (port : in SerialPort; c : in Character) is
        pragma Unreferenced (port);
    begin
        PL011.Put (c);
    end send;

    function transmitReady (port : SerialPort) return Boolean is
        pragma Unreferenced (port);
        Base : constant Unsigned_64 := PL011.Virt_Base;
    begin
        if Base = 0 then
            return True;
        end if;
        return (Read32 (Base + UARTFR_Offset) and UARTFR_TXFF) = 0;
    end transmitReady;

    procedure sendBytes (port : SerialPort; Addr : System.Address; Count : Natural) is
        pragma Unreferenced (port);
    begin
        if not PL011.Is_Enabled then
            return;
        end if;
        for I in 0 .. Count - 1 loop
            declare
                B : Unsigned_8 with Import, Address => Addr + Storage_Offset (I);
            begin
                PL011.Put (Character'Val (B));
            end;
        end loop;
    end sendBytes;

    function hasData (port : in SerialPort) return Boolean is
        pragma Unreferenced (port);
        Base : constant Unsigned_64 := PL011.Virt_Base;
    begin
        if Base = 0 then
            return False;
        end if;
        return (Read32 (Base + UARTFR_Offset) and UARTFR_RXFE) = 0;
    end hasData;

    function recv (port : in SerialPort) return Character is
        pragma Unreferenced (port);
        Base : constant Unsigned_64 := PL011.Virt_Base;
        Val  : Unsigned_32;
    begin
        if Base = 0 then
            return ASCII.NUL;
        end if;
        Val := Read32 (Base + UARTDR_Offset);
        return Character'Val (Val and 16#FF#);
    end recv;

end serial;
