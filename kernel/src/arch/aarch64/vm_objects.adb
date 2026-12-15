-------------------------------------------------------------------------------
-- CuBit OS — AArch64 VM Objects Stub (vm_objects.ads)
-------------------------------------------------------------------------------
pragma Ada_2022;
with VM_ABI;

package body VM_Objects with SPARK_Mode => Off is

    procedure Setup_This_CPU is
    begin
        null;
    end Setup_This_CPU;

    procedure Teardown_This_CPU is
    begin
        null;
    end Teardown_This_CPU;

    function Has_Live_VMs return Boolean is
    begin
        return False;
    end Has_Live_VMs;

    procedure Kick_All_VCPUs is
    begin
        null;
    end Kick_All_VCPUs;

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

    function Available return Boolean is
    begin
        return False;
    end Available;

    procedure Call (Caller  : Process.ProcessID;
                    Cap     : Capabilities.Capability;
                    Request : Process.Message;
                    Reply   : out Process.Message)
    is
        pragma Unreferenced (Caller, Cap);
    begin
        Reply := Process.NULL_MESSAGE;
        Reply.tag.label  := Request.tag.label;
        Reply.tag.length := 1;
        Reply.words (0)  := Unsigned_64 (VM_ABI.Outcome'Enum_Rep (VM_ABI.Not_Supported));
    end Call;

    procedure Process_Ended (Pid : Process.ProcessID) is
        pragma Unreferenced (Pid);
    begin
        null;
    end Process_Ended;

    procedure Expire_Halts (Now_Ms : Unsigned_64) is
        pragma Unreferenced (Now_Ms);
    begin
        null;
    end Expire_Halts;

end VM_Objects;
