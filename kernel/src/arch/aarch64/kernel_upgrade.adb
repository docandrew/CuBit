-------------------------------------------------------------------------------
-- CuBitOS — AArch64 Kernel Upgrade Stub (kernel_upgrade.ads)
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Kernel_Upgrade with SPARK_Mode => Off is

    procedure Call
      (Caller   : Process.ProcessID;
       Readable : Boolean;
       Writable : Boolean;
       Request  : Process.Message;
       Reply    : out Process.Message)
    is
        pragma Unreferenced (Caller, Readable, Writable);
    begin
        Reply := Process.NULL_MESSAGE;
        Reply.tag.label  := Request.tag.label;
        Reply.tag.length := 1;
        Reply.words (Kernel_Upgrade_ABI.Outcome_Word_Idx) :=
          Kernel_Upgrade_ABI.Outcome_Word (Kernel_Upgrade_ABI.Not_Permitted);
    end Call;

    procedure Stage_Raw_ELF
      (ELF_Virt  : System.Address;
       ELF_Bytes : Unsigned_64;
       Result    : out Kernel_Upgrade_ABI.Outcome;
       Sig_Virt  : System.Address := System.Null_Address;
       Sig_Bytes : Unsigned_64    := 0)
    is
        pragma Unreferenced (ELF_Virt, ELF_Bytes, Sig_Virt, Sig_Bytes);
    begin
        Result := Kernel_Upgrade_ABI.ABI_Incompatible;
    end Stage_Raw_ELF;

    procedure Abort_Staged (Result : out Kernel_Upgrade_ABI.Outcome) is
    begin
        Result := Kernel_Upgrade_ABI.Invalid_Phase;
    end Abort_Staged;

    procedure Commit_Staged
      (Dry_Run_Abort       : Boolean;
       Early_Boot_Takeover : Boolean := False;
       Result              : out Kernel_Upgrade_ABI.Outcome)
    is
        pragma Unreferenced (Dry_Run_Abort, Early_Boot_Takeover);
    begin
        Result := Kernel_Upgrade_ABI.Invalid_Phase;
    end Commit_Staged;

    procedure Commit_Live_Staged
      (Commit_Caller : Process.ThreadID;
       Result        : out Kernel_Upgrade_ABI.Outcome;
       Watchdog_Ms   : Unsigned_32 := 15_000)
    is
        pragma Unreferenced (Commit_Caller, Watchdog_Ms);
    begin
        Result := Kernel_Upgrade_ABI.Invalid_Phase;
    end Commit_Live_Staged;

    procedure Resume_From_Capsule
      (Capsule_Phys : Virtmem.PhysAddress;
       Mode         : out Resume_Mode)
    is
        pragma Unreferenced (Capsule_Phys);
    begin
        Mode := Resume_None;
    end Resume_From_Capsule;

    procedure Complete_Live_Takeover
      (Areas      : in MemoryAreas.MemoryAreaArray;
       Idle_Entry : System.Address)
    is
        pragma Unreferenced (Areas, Idle_Entry);
    begin
        null;
    end Complete_Live_Takeover;

    procedure Release_AP_Schedulers is
    begin
        null;
    end Release_AP_Schedulers;

    procedure Wait_For_AP_Scheduler_Gate is
    begin
        null;
    end Wait_For_AP_Scheduler_Gate;

    function Has_Adopted_Log return Boolean is
    begin
        return False;
    end Has_Adopted_Log;

    procedure Adopt_Kernel_Log is
    begin
        null;
    end Adopt_Kernel_Log;

    procedure Run_Boot_Probe_If_Present is
    begin
        null;
    end Run_Boot_Probe_If_Present;

    procedure Start_Live_Swap_Probe_If_Present is
    begin
        null;
    end Start_Live_Swap_Probe_If_Present;

end Kernel_Upgrade;
