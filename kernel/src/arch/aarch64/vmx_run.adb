-------------------------------------------------------------------------------
-- CuBit OS — AArch64 VMX Stub (vmx_run.ads)
-------------------------------------------------------------------------------
package body VMX_Run with SPARK_Mode => Off is

    procedure Enable_This_CPU (CPU : Natural; OK : out Boolean) is
        pragma Unreferenced (CPU);
    begin
        OK := False;
    end Enable_This_CPU;

    procedure Disable_This_CPU (CPU : Natural; Region_Phys : out Virtmem.PhysAddress) is
        pragma Unreferenced (CPU);
    begin
        Region_Phys := 0;
    end Disable_This_CPU;

    function VMXON_Region (CPU : Natural) return Virtmem.PhysAddress is
        pragma Unreferenced (CPU);
    begin
        return 0;
    end VMXON_Region;

    procedure Prepare_Maps (OK : out Boolean) is
    begin
        OK := False;
    end Prepare_Maps;

    procedure Prepare_VMCS (VMCS : System.Address) is
        pragma Unreferenced (VMCS);
    begin
        null;
    end Prepare_VMCS;

    procedure INVEPT (EPTP : Unsigned_64; All_Contexts : Boolean := False) is
        pragma Unreferenced (EPTP, All_Contexts);
    begin
        null;
    end INVEPT;

    procedure Request_EPT_Flush (CPU : Natural; EPTP : Unsigned_64) is
        pragma Unreferenced (CPU, EPTP);
    begin
        null;
    end Request_EPT_Flush;

    procedure Service_EPT_Flush (CPU : Natural) is
        pragma Unreferenced (CPU);
    begin
        null;
    end Service_EPT_Flush;

    procedure Enter
      (State       : System.Address;
       VMCS        : System.Address;
       Lists       : System.Address;
       GPRs        : System.Address;
       EPT_Root    : Unsigned_64;
       VPID        : Unsigned_64;
       Flush_Tag   : Boolean;
       Spec_Ctrl   : System.Address;
       Pass_Spec_Ctrl_Writes : Boolean)
    is
        pragma Unreferenced
          (State, VMCS, Lists, GPRs, EPT_Root, VPID, Flush_Tag, Spec_Ctrl,
           Pass_Spec_Ctrl_Writes);
    begin
        null;
    end Enter;

end VMX_Run;
