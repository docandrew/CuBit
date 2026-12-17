-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The Intel VMX back end of VM_Objects (VMM-001 slice 1, the N150's).
--
-- @description
-- VM_Objects keeps every vCPU's guest state in one state page laid out as
-- an SVM VMCB (SVM_Layout), whichever back end runs it, so admission, state
-- access and injection are one code path. On VMX the state page is a
-- software copy: Enter writes it into the vCPU's VMCS, runs the guest once
-- and reads it back, translating the exit into the SVM codes and
-- information words the state page carries (exit reason to exit code, the
-- I/O and EPT-violation qualifications to SVM's EXITINFO forms, IDT
-- vectoring to EXITINTINFO, VM-entry interruption from EVENTINJ). The VMCS
-- is VMCLEARed after every exit, so the thread may move to another CPU
-- before its next entry (no VMCS is ever active on two CPUs: vCPU_Bound).
-------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with System;
with Virtmem;

package VMX_Run with SPARK_Mode => Off is

    -- This CPU: IA32_FEATURE_CONTROL, CR0/CR4 fixed bits, CR4.VMXE and
    -- VMXON on a region of its own. OK False leaves VMX off here.
    procedure Enable_This_CPU (CPU : Natural; OK : out Boolean);

    -- Leave VMX root operation on this CPU (VMXOFF + clear CR4.VMXE),
    -- returning the physical address of its VMXON region (or 0 if inactive).
    -- Safe with interrupts disabled and no locks held (hot-swap / S3 / S4).
    procedure Disable_This_CPU (CPU : Natural; Region_Phys : out Virtmem.PhysAddress);

    -- Tracked physical address of CPU's active VMXON region (0 if none).
    function VMXON_Region (CPU : Natural) return Virtmem.PhysAddress;

    -- The shared I/O and MSR bitmaps (every port and MSR exits but the
    -- MSRs the VMCS or its MSR lists switch, SPEC_CTRL reads and PRED_CMD
    -- writes). Two MSR bitmaps: one where SPEC_CTRL writes exit, one where
    -- they reach the MSR (Guest_Speculation).
    procedure Prepare_Maps (OK : out Boolean);

    -- A fresh VMCS page: the revision identifier, launch state clear.
    procedure Prepare_VMCS (VMCS : System.Address);

    -- Invalidate EPT translations for EPTP on this CPU, or all EPT contexts
    -- when All_Contexts is True.
    procedure INVEPT (EPTP : Unsigned_64; All_Contexts : Boolean := False);

    -- Request and service an EPT invalidation of the current VM's EPT root
    -- on a CPU. Service is called from the shootdown/interrupt path before
    -- the CPU acknowledges an IPI round.
    procedure Request_EPT_Flush (CPU : Natural; EPTP : Unsigned_64);
    procedure Service_EPT_Flush (CPU : Natural);

    -- Run the guest once on this CPU (interrupts disabled throughout).
    procedure Enter
      (State       : System.Address;    -- the SVM-layout state page
       VMCS        : System.Address;    -- this vCPU's VMCS region
       Lists       : System.Address;    -- this vCPU's MSR-list page
       GPRs        : System.Address;    -- rbx .. r15 (VM_Objects' order)
       EPT_Root    : Unsigned_64;
       VPID        : Unsigned_64;
       Flush_Tag   : Boolean;
       Spec_Ctrl   : System.Address;    -- the vCPU's SPEC_CTRL block (VM_Objects)
       Pass_Spec_Ctrl_Writes : Boolean);
end VMX_Run;
