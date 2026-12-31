-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2020 Jon Andrew
--
-- Syscall privileged/management handler implementations: capabilities,
-- port I/O, process management, system configuration.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Conversion;
with System;
with System.Storage_Elements; use System.Storage_Elements;

with acpi;
with Platform_Power_Port_Guard;
with Boot_Timeline;
with Capabilities;
with Cpu_Times_Page;
with Device_Interrupts;
with Device_Memory_Diagnostics;
with Device_Memory_Admission;
with Device_Memory_Authority;
with Physical_Range_Map;
with Physical_Ranges;
with Platform_Pool;
with Platform_Pool_ABI;
with Platform_Pool_Sets;
with Kernel_Log_Mapping;
with Process_Stops;
with Device_Vector_ABI;
with Capabilities.Operations;
with Capability_ABI;
with Capability_Derivation;
with Process.Domains;
with Process_Capabilities;
with Interrupt_Lines;
with Interrupt_Line_ABI;
with Process;
with Memory_Accounting;
with Process.Created_Endpoints;
with Process.Memory_Objects;
with Process.Object_Closes;
with Process.Reports;
with Process.User_Memory;
with Process_Launch;
with Process_Identities;
with Spinlocks;
with Process_Lifetime;
with Boot_Output;
with Publication_Pages;
with System_Publications;
with TextIO; use TextIO;
with Time;
with x86;

use type Process.MessageTag;
use type Process.ProcessMode;
use type Capabilities.Operations.OperationStatus;

package body Syscall.Admin is
    use type Process_Capabilities.Tables.Slot_Base;

    function toErr is
        new Ada.Unchecked_Conversion (Long_Integer, Unsigned_64);
    reterr : constant Unsigned_64 := toErr (-1);

    ---------------------------------------------------------------------------
    -- findOwn
    -- The capability a handle names in the caller's own table, if it is of
    -- Kind and holds Rights (CAP-002: authority is always named by handle;
    -- nothing searches a table for "a capability of this type"). A snapshot
    -- taken under the caller's mailbox lock, which serializes edits of its
    -- table; objects are generation-checked by the caller as before.
    ---------------------------------------------------------------------------
    function findOwn (callerPID : Process.ProcessID;
                      handle    : Unsigned_64;
                      kind      : Capabilities.CapabilityType;
                      rights    : Capabilities.CapabilityRights)
                      return Process_Capabilities.Found
    is
        found : Process_Capabilities.Found;
    begin
        Spinlocks.enterCriticalSection (Process.tableLock (callerPID));
        found := Process_Capabilities.Find
          (Process.proctab(callerPID).caps, handle, kind, rights);
        Spinlocks.exitCriticalSection (Process.tableLock (callerPID));
        return found;
    end findOwn;

    -- The capability a handle names in the caller's table (a snapshot), or
    -- the null capability.
    function ownCap (callerPID : Process.ProcessID; handle : Unsigned_64)
                     return Capabilities.Capability
    is
        found : Process_Capabilities.Found;
    begin
        Spinlocks.enterCriticalSection (Process.tableLock (callerPID));
        found := Process_Capabilities.Find_Any (Process.proctab(callerPID).caps, handle);
        Spinlocks.exitCriticalSection (Process.tableLock (callerPID));
        return (if found.OK then found.Cap else Capabilities.NULL_CAPABILITY);
    end ownCap;

    function onlyRight (right : Capabilities.CapabilityRight)
                        return Capabilities.CapabilityRights
    is
        rights : Capabilities.CapabilityRights := Capabilities.NO_RIGHTS;
    begin
        rights (right) := True;
        return rights;
    end onlyRight;

    -- A notification capability names service roles ref .. ref + param - 1.
    function coversRole (cap : Capabilities.Capability; role : Unsigned_64)
                         return Boolean is
        (cap.object.param > 0 and then role >= cap.object.ref
         and then role - cap.object.ref < cap.object.param);

    ---------------------------------------------------------------------------
    -- Process authority
    -- The caller's handle names a CAP_PROCESS with Right over targetPID: one
    -- naming that process (in its current incarnation), or the wildcard
    -- (ref = 0, the device manager's boot root and procmgr's copy of it).
    --
    -- The lookup (processAuthority) takes the caller's mailbox lock, so a
    -- handler that locks the target's mailbox looks the caller's authority
    -- up first and checks it against the target (coversProcess) under the
    -- target's lock, where the target's generation cannot change. Looked up
    -- under the target's lock, it would take a second mailbox lock out of
    -- order: the caller's own again when it names itself (the spinlock
    -- refuses the re-entry and the kernel halts), or a deadlock when two
    -- processes name each other (IDIOT-001;
    -- tests/mailbox-locks/check_own_lookups.py).
    ---------------------------------------------------------------------------
    function processAuthority (callerPID : Process.ProcessID;
                               handle    : Unsigned_64;
                               right     : Capabilities.CapabilityRight)
                               return Process_Capabilities.Found is
      (findOwn (callerPID, handle, Capabilities.CAP_PROCESS, onlyRight (right)));

    function coversProcess (authority : Process_Capabilities.Found;
                            targetPID : Process.ProcessID) return Boolean is
      (authority.OK and then
       (authority.Cap.object.ref = 0 or else
        (authority.Cap.object.ref = Unsigned_64 (targetPID) and then
         authority.Cap.gen = Process.generationOf (targetPID))));

    function holdsProcessAuthority (callerPID : Process.ProcessID;
                                    handle    : Unsigned_64;
                                    targetPID : Process.ProcessID;
                                    right     : Capabilities.CapabilityRight)
                                    return Boolean is
      (coversProcess (processAuthority (callerPID, handle, right), targetPID));


    ---------------------------------------------------------------------------
    -- callRoleAuthority (CAP_NOTIFICATION Calls: publish facts, map logstore
    -- diagnostics, publish role identity)
    ---------------------------------------------------------------------------
    procedure callRoleAuthority (callerPID : Process.ProcessID;
                                 handle    : Unsigned_64;
                                 authority : Capabilities.Capability;
                                 request   : Process.Message;
                                 reply     : out Process.Message;
                                 handled   : out Boolean) with
        SPARK_Mode => Off
    is
        package SP renames System_Publications;

        procedure answer (w0 : Unsigned_64) is
        begin
            reply :=
              (tag          => (label => request.tag.label, length => 1, protocol => 0,
                                ipc => Capability_ABI.No_IPC_Flags, reserved => 0),
               authorityTag => 0,
               words        => [w0, 0, 0, 0],
               senderDomain => <>);
        end answer;
    begin
        reply := Process.NULL_MESSAGE;
        handled := False;

        case request.tag.label is
            when SP.Publish_Label =>
                handled := True;
                declare
                    val  : constant Unsigned_64 := request.words (0);
                    word : constant Unsigned_64 := request.words (1);
                begin
                    if not authority.rights (Capabilities.RIGHT_WRITE) then
                        answer (1);
                        return;
                    end if;
                    if val = SP.Published_Value'Enum_Rep (SP.Wall_Clock_Offset) then
                        if not coversRole (authority, Unsigned_64 (SP.Role_Clock)) then
                            println ("PUBLISH: denied, authority does not cover clock role");
                            answer (1);
                            return;
                        end if;
                        Publication_Pages.Set_Wall_Clock (word);
                        answer (0);
                    elsif val = SP.Published_Value'Enum_Rep (SP.Boot_Display_Native) then
                        if not coversRole (authority, Unsigned_64 (SP.Role_Devmgr)) then
                            println ("PUBLISH: denied, authority does not cover devmgr role");
                            answer (1);
                            return;
                        elsif word > 1 then
                            answer (1);
                            return;
                        end if;
                        if word = 1 then
                            Boot_Output.Retire;
                        end if;
                        Publication_Pages.Set_Boot_Display_Native (word = 1);
                        answer (0);
                    else
                        println ("PUBLISH: unknown value");
                        answer (1);
                    end if;
                end;

            when SP.Map_Logstore_Label =>
                handled := True;
                declare
                    bound  : Process_Capabilities.Found;
                    mapped : Boolean;
                begin
                    -- Bind the handle in the lookup's critical section so it
                    -- never moves on to a second logstore.
                    Spinlocks.enterCriticalSection (Process.tableLock (callerPID));
                    Process_Capabilities.Bind
                      (Process.proctab (callerPID).caps, handle,
                       Capabilities.CAP_NOTIFICATION,
                       onlyRight (Capabilities.RIGHT_WRITE), bound);
                    Spinlocks.exitCriticalSection (Process.tableLock (callerPID));
                    if not bound.OK
                      or else not coversRole (bound.Cap, Unsigned_64 (SP.Role_Logstore))
                    then
                        answer (1);
                        return;
                    end if;
                    Device_Memory_Diagnostics.Map_Into (callerPID, mapped);
                    if not mapped then
                        println ("MAP_LOGSTORE: refused, diagnostics page unmapped");
                        answer (1);
                        return;
                    end if;
                    Kernel_Log_Mapping.Map_Into (callerPID, mapped);
                    if not mapped then
                        println ("MAP_LOGSTORE: refused, kernel log unmapped");
                        answer (1);
                        return;
                    end if;
                    answer (0);
                end;

            when SP.Publish_Role_Label =>
                handled := True;
                declare
                    role  : constant Unsigned_64 := request.words (0);
                    bound : Process_Capabilities.Found;
                    ident : Unsigned_64;
                begin
                    if role > Unsigned_64 (SP.Maximum_Role) then
                        answer (reterr);
                        return;
                    end if;
                    Spinlocks.enterCriticalSection (Process.tableLock (callerPID));
                    Process_Capabilities.Bind
                      (Process.proctab (callerPID).caps, handle,
                       Capabilities.CAP_NOTIFICATION,
                       onlyRight (Capabilities.RIGHT_WRITE), bound);
                    Spinlocks.exitCriticalSection (Process.tableLock (callerPID));
                    if not bound.OK or else not coversRole (bound.Cap, role) then
                        answer (reterr);
                        return;
                    end if;
                    ident := Process_Identities.To_Word (Process.identityOf (callerPID));
                    Publication_Pages.Set_Registered (SP.Service_Role (role), ident);
                    if SP.Service_Role (role) = SP.Role_Procmgr then
                        Process.Reports.Set_Manager (callerPID);
                    else
                        Process.Reports.Wake_Manager;
                    end if;
                    Boot_Timeline.Note_Event (Natural (callerPID), Boot_Timeline.Registered);
                    answer (ident);
                end;

            when others =>
                null;
        end case;
    end callRoleAuthority;

    ---------------------------------------------------------------------------
    -- handlePortIO (CAP_IOPORT Call, S4b.1)
    ---------------------------------------------------------------------------
    procedure handlePortIO (callerPID : Process.ProcessID;
                            cap       : Capabilities.Capability;
                            opLabel   : Unsigned_32;
                            arg0, arg1 : Unsigned_64;
                            retval    : out Unsigned_64) with
        SPARK_Mode => Off
    is
        use type Capabilities.CapabilityType;
        capAllowed : Boolean;

        procedure checkPortAccess (port, accessSize : Unsigned_64;
                                   forWrite : Boolean; allowed : out Boolean) is
        begin
            allowed := cap.capType = Capabilities.CAP_IOPORT
              and then port >= cap.object.ref
              and then port - cap.object.ref <= cap.object.param
              and then accessSize <= cap.object.param - (port - cap.object.ref)
              and then (if forWrite then cap.rights (Capabilities.RIGHT_WRITE)
                        else cap.rights (Capabilities.RIGHT_READ));
        end checkPortAccess;

        procedure logDenied (port : Unsigned_64;
                             size : Unsigned_64;
                             writeAccess : Boolean) is
        begin
            print ("PORTIO: denied pid=");
            print (Unsigned_16 (callerPID));
            print (" op=");
            print (Unsigned_64 (opLabel));
            print (" port=");
            print (port and 16#FFFF#);
            print (" size=");
            print (size);
            print (" write=");
            println (writeAccess);
        end logDenied;

        -- KERN-004: sleep and reset go only through the platform power
        -- object; a port capability over the PM1 or reset ports (acpi.svc
        -- holds one for AML) never starts them by a raw write.
        function powerRefused (port : Unsigned_64; width : Platform_Power_Port_Guard.Width;
                               value : Unsigned_64) return Boolean is
            Refused : constant Boolean := Platform_Power_Port_Guard.Refuses
              (acpi.powerRegisters, Platform_Power_Port_Guard.Port (port and 16#FFFF#),
               width, Unsigned_32 (value and 16#FFFF_FFFF#));
        begin
            if Refused then
                print ("PORTIO: refused pid=");
                print (Unsigned_16 (callerPID));
                print (" port=");
                print (port and 16#FFFF#);
                print (" size=");
                print (Unsigned_64 (width));
                println (": sleep and reset go through the platform power object (KERN-004)");
            end if;
            return Refused;
        end powerRefused;
    begin
        case opLabel is
            when Capability_ABI.Port_In_8_Label =>
                checkPortAccess (arg0 and 16#FFFF#, 1, False, capAllowed);
                if not capAllowed then
                    logDenied (arg0, 1, False);
                    retval := reterr;
                else
                    declare
                        val : Unsigned_8;
                    begin
                        x86.in8 (x86.IOPort(arg0 and 16#FFFF#), val);
                        retval := Unsigned_64(val);
                    end;
                end if;

            when Capability_ABI.Port_Out_8_Label =>
                checkPortAccess (arg0 and 16#FFFF#, 1, True, capAllowed);
                if not capAllowed then
                    logDenied (arg0, 1, True);
                    retval := reterr;
                elsif powerRefused (arg0, 1, arg1 and 16#FF#) then
                    retval := reterr;
                else
                    x86.out8 (x86.IOPort(arg0 and 16#FFFF#),
                              Unsigned_8(arg1 and 16#FF#));
                    retval := 0;
                end if;

            when Capability_ABI.Port_In_16_Label =>
                checkPortAccess (arg0 and 16#FFFF#, 2, False, capAllowed);
                if not capAllowed then
                    logDenied (arg0, 2, False);
                    retval := reterr;
                else
                    declare
                        val : Unsigned_16;
                    begin
                        x86.in16 (x86.IOPort(arg0 and 16#FFFF#), val);
                        retval := Unsigned_64(val);
                    end;
                end if;

            when Capability_ABI.Port_Out_16_Label =>
                checkPortAccess (arg0 and 16#FFFF#, 2, True, capAllowed);
                if not capAllowed then
                    logDenied (arg0, 2, True);
                    retval := reterr;
                elsif powerRefused (arg0, 2, arg1 and 16#FFFF#) then
                    retval := reterr;
                else
                    x86.out16 (x86.IOPort(arg0 and 16#FFFF#),
                               Unsigned_16(arg1 and 16#FFFF#));
                    retval := 0;
                end if;

            when Capability_ABI.Port_In_32_Label =>
                checkPortAccess (arg0 and 16#FFFF#, 4, False, capAllowed);
                if not capAllowed then
                    logDenied (arg0, 4, False);
                    retval := reterr;
                else
                    declare
                        val : Unsigned_32;
                    begin
                        x86.in32 (x86.IOPort(arg0 and 16#FFFF#), val);
                        retval := Unsigned_64(val);
                    end;
                end if;

            when Capability_ABI.Port_Out_32_Label =>
                checkPortAccess (arg0 and 16#FFFF#, 4, True, capAllowed);
                if not capAllowed then
                    logDenied (arg0, 4, True);
                    retval := reterr;
                elsif powerRefused (arg0, 4, arg1 and 16#FFFF_FFFF#) then
                    retval := reterr;
                else
                    x86.out32 (x86.IOPort(arg0 and 16#FFFF#),
                               Unsigned_32(arg1 and 16#FFFF_FFFF#));
                    retval := 0;
                end if;

            when others =>
                retval := reterr;
        end case;
    end handlePortIO;


    ---------------------------------------------------------------------------
    -- inspectCap (CAP_PROCESS Call, E8)
    ---------------------------------------------------------------------------
    procedure inspectCap (callerPID       : Process.ProcessID;
                          handle, outAddr : Unsigned_64;
                          retval          : out Unsigned_64) with
        SPARK_Mode => Off
    is
        use type Capabilities.CapabilityType;
        found     : Process_Capabilities.Found;
        cap       : Capabilities.Capability;
        -- outAddr is a user pointer: a Capability_ABI.Inspection, built here
        -- and copied out through Process.User_Memory.
        result    : aliased Capability_ABI.Inspection := [others => 0];
        copied    : Boolean;
    begin
        -- handle: a handle in the caller's own table. Another process's
        -- entries are never read.
        Spinlocks.enterCriticalSection (Process.tableLock (callerPID));
        found := Process_Capabilities.Find_Any (Process.proctab(callerPID).caps, handle);
        Spinlocks.exitCriticalSection (Process.tableLock (callerPID));
        if not found.OK then
            retval := Capability_ABI.Refusal_Word (found.Why);
            return;
        end if;
        cap := found.Cap;
        declare
            objWord : Unsigned_64 := cap.object.ref;
        begin
            if cap.capType = Capabilities.CAP_ENDPOINT
              and then cap.object.ref /= 0
            then
                declare
                    ownerPID : Process.ProcessID;
                    ownerGen : Capabilities.Generation;
                    live     : Boolean;
                begin
                    Process.Created_Endpoints.Resolve_Creator
                      (cap.object.ref, cap.gen, ownerPID, ownerGen, live);
                    if live then
                        objWord := Process_Identities.To_Word
                          (Process_Identities.Encode
                             (Process_Identities.Slot (ownerPID),
                              Process_Identities.Generation (ownerGen)));
                    end if;
                end;
            elsif cap.capType = Capabilities.CAP_PROCESS
              and then cap.object.ref /= 0
              and then cap.object.ref <= Unsigned_64 (Process.ProcessID'Last)
            then
                objWord := Process_Identities.To_Word (Process_Identities.Encode
                  (Process_Identities.Slot (cap.object.ref),
                   Process_Identities.Generation (cap.gen)));
            end if;
            result :=
              [Capability_ABI.Capability_Kind =>
                 Unsigned_64 (Capabilities.CapabilityType'Pos (cap.capType)),
               Capability_ABI.Rights_Mask   => Capability_Derivation.Mask_Of (cap.rights),
               Capability_ABI.Authority_Tag => cap.authorityTag,
               -- Its process by identity (the slot and generation it was made
               -- for), not the bare slot.
               Capability_ABI.Object        => objWord,
               Capability_ABI.Parameter     => cap.object.param,
               Capability_ABI.Generation    => Unsigned_64 (cap.gen)];
        end;
        Process.User_Memory.Copy_To_User
          (callerPID, outAddr, result'Address, result'Size / 8, copied);
        -- 0 on success, like CLOSE_HANDLE: every nonzero word is a refusal
        -- code (1 is Invalid_Handle), so success can never look like one.
        retval := (if copied then 0
                   else Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument));
    end inspectCap;

    ---------------------------------------------------------------------------
    -- Insert_Into_Pool (Platform_Pool_ABI Call on CAP_DEVICE_MEM with
    -- PLATFORM_POOL_TAG, ACPI-POOL-001): Pool is the caller's pool capability,
    -- which must carry Grant (devmgr's root; the ACPI pair's copy has none).
    --   * Source = the pool itself: declare the pool's size (Base members,
    --     Length claims, Narrow), derived from devmgr's discovery.
    --   * Source = an untagged device-memory root: add a member. The
    --     derivation narrows it to whole pages inside it (the ordinary
    --     derivation check: Grant on the source, never wider), inside the
    --     pool capability's own range, of device-mappable pages that are not
    --     the boot framebuffer; Set_Tag with Tag = the member's kind
    --     (Platform_Pool_ABI.Member_Kind_Word), which must be given.
    -- 0, or a refusal code.
    ---------------------------------------------------------------------------
    function Insert_Into_Pool
      (callerPID  : Process.ProcessID;
       Pool       : Capabilities.Capability;
       derivation : Capability_ABI.Derivation) return Unsigned_64
    is
        use type Capabilities.CapabilityType;
        use type Physical_Ranges.Range_Class;
        package PR renames Physical_Ranges;
        package PA renames Platform_Pool_ABI;
        M      : PR.Map renames Physical_Range_Map.Kernel_Map;
        source : constant Capabilities.Capability :=
          ownCap (callerPID, derivation (Capability_ABI.Source));
        given  : constant Capability_Derivation.Request := Capability_Derivation.Decode (derivation);
        -- The kind travels in the Tag word; the derivation proper is untagged.
        item   : constant Capability_Derivation.Request :=
          (given with delta Set_Tag => False, Tag => Capabilities.NO_AUTHORITY_TAG);
        outcome : constant Capability_Derivation.Outcome := Capability_Derivation.Derive (source, item);
        kind   : Platform_Pool_Sets.Pool_Member_Kind;
    begin
        if not Pool.rights (Capabilities.RIGHT_GRANT) then
            return Capability_ABI.Refusal_Word (Capability_ABI.Insufficient_Rights);
        elsif source.capType = Capabilities.CAP_DEVICE_MEM
          and then source.authorityTag = Capabilities.PLATFORM_POOL_TAG
        then
            -- The declaration: the pool names itself. With Set_Tag, the Tag
            -- word is the late room (Platform_Pool_ABI.Declaration words).
            if not given.Narrow then
                return Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument);
            end if;
            return Platform_Pool.Declare_Pool
              (callerPID, given.Base, given.Length,
               (if given.Set_Tag then Unsigned_64 (given.Tag) else 0));
        elsif source.capType /= Capabilities.CAP_DEVICE_MEM
          or else source.authorityTag /= Capabilities.NO_AUTHORITY_TAG
        then
            return Capability_ABI.Refusal_Word (Capability_ABI.Wrong_Kind);
        elsif not given.Narrow or else not given.Set_Tag
          or else item.Base mod Platform_Pool_Sets.Page_Bytes /= 0
          or else item.Length mod Platform_Pool_Sets.Page_Bytes /= 0
        then
            return Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument);
        elsif given.Tag = PA.Member_Kind_Word (PA.Device_BAR) then
            kind := Platform_Pool_Sets.Device_BAR;
        elsif given.Tag = PA.Member_Kind_Word (PA.Chipset_Shared) then
            kind := Platform_Pool_Sets.Chipset_Shared;
        else
            return Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument);
        end if;
        if not outcome.Accepted then
            return Capability_ABI.Refusal_Word (outcome.Why);
        elsif not Device_Memory_Admission.Covers
                    (Pool.object.ref, Pool.object.param, item.Base, item.Length)
          or else not Device_Memory_Authority.Mint_Admissible (M, item.Base, item.Length)
        then
            return Capability_ABI.Refusal_Word (Capability_ABI.Not_Permitted);
        end if;
        for I in 1 .. M.Count loop
            if M.Spans (I).Class = PR.Firmware_Framebuffer
              and then M.Spans (I).First <= item.Base + (item.Length - 1)
              and then item.Base <= M.Spans (I).Last
            then
                return Capability_ABI.Refusal_Word (Capability_ABI.Not_Permitted);
            end if;
        end loop;
        return Platform_Pool.Insert (item.Base, item.Length, kind);
    end Insert_Into_Pool;

    procedure callPlatformPool (callerPID : Process.ProcessID;
                                pool      : Capabilities.Capability;
                                derivAddr : Unsigned_64;
                                retval    : out Unsigned_64) with
        SPARK_Mode => Off
    is
        derivation : aliased Capability_ABI.Derivation := [others => 0];
        copied     : Boolean;
    begin
        retval := Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument);
        Process.User_Memory.Copy
          (callerPID, derivAddr, derivation'Address, Capability_ABI.Derivation_Bytes, copied);
        if not copied or else not Capability_Derivation.Well_Formed (derivation) then
            return;
        end if;
        retval := Insert_Into_Pool (callerPID, pool, derivation);
    end callPlatformPool;

    ---------------------------------------------------------------------------
    -- deriveCap (CAP_PROCESS Call, E8): the caller derives a copy of one
    -- of its own capabilities into its own table.
    ---------------------------------------------------------------------------
    procedure deriveCap (callerPID : Process.ProcessID;
                         derivAddr : Unsigned_64;
                         retval    : out Unsigned_64) with
        SPARK_Mode => Off
    is
        derivation : aliased Capability_ABI.Derivation := [others => 0];
        copied     : Boolean;
        source     : Process_Capabilities.Found;
    begin
        retval := Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument);
        Process.User_Memory.Copy
          (callerPID, derivAddr, derivation'Address, Capability_ABI.Derivation_Bytes, copied);
        if not copied or else not Capability_Derivation.Well_Formed (derivation) then
            return;
        end if;
        Spinlocks.enterCriticalSection (Process.tableLock (callerPID));
        source := Process_Capabilities.Find_Any
          (Process.proctab(callerPID).caps, derivation (Capability_ABI.Source));
        if not source.OK then
            retval := Capability_ABI.Refusal_Word (source.Why);
        else
            declare
                outcome : constant Capability_Derivation.Outcome :=
                  Capability_Derivation.Derive
                    (source.Cap, Capability_Derivation.Decode (derivation));
            begin
                if not outcome.Accepted then
                    retval := Capability_ABI.Refusal_Word (outcome.Why);
                else
                    Process_Capabilities.Insert
                      (Process.proctab(callerPID).caps, outcome.Copy, retval);
                    if Capability_ABI.Is_Handle_Word (retval)
                      and then Capabilities."=" (outcome.Copy.capType, Capabilities.CAP_MEMORY)
                    then
                        Process.Memory_Objects.Copy_Counted_Locked (outcome.Copy);
                    end if;
                end if;
            end;
        end if;
        Spinlocks.exitCriticalSection (Process.tableLock (callerPID));
    end deriveCap;

    ---------------------------------------------------------------------------
    -- handleCloseHandle (CLOSE_HANDLE): give up one of the caller's own
    -- entries. 0, or a refusal code (the handle was not current).
    ---------------------------------------------------------------------------
    procedure handleCloseHandle (callerPID : Process.ProcessID;
                                 arg0      : Unsigned_64;
                                 retval    : out Unsigned_64) with
        SPARK_Mode => Off
    is
    begin
        -- The handle's object ends, or is marked ending, in the hold of
        -- the drop (Process.Object_Closes, by kind).
        Process.Object_Closes.Close_Handle (callerPID, arg0, retval);
    end handleCloseHandle;

    procedure handleResume (callerPID : Process.ProcessID;
                            arg0, arg1, arg2, arg3, arg4, arg5 : Unsigned_64;
                            retval    : out Unsigned_64) with
        SPARK_Mode => Off
    is
        use type Process.ProcessState;

        targetPID : Process.ProcessID;
        -- Looked up before the target's lock (processAuthority).
        authority : constant Process_Capabilities.Found :=
          processAuthority (callerPID, arg1, Capabilities.RIGHT_EXECUTE);
    begin
        targetPID := Process.processOfIdentity (Process_Identities.From_Word (arg0));
        if targetPID = Process.NO_PROCESS then
            println ("RESUME: invalid target identity");
            retval := reterr;
            return;
        elsif (arg4 and not System_Publications.All_Publications) /= 0 then
            println ("RESUME: unknown publication granted");
            retval := reterr;
            return;
        elsif arg5 > 3 then
            println ("RESUME: invalid bootstrap flag");
            retval := reterr;
            return;
        end if;

        declare
            Scope_OK : Boolean := True;
        begin
            Process.Domains.Ensure_Image_Scope (targetPID, Scope_OK);
            if not Scope_OK then
                println ("RESUME: failed to isolate shared image for Trust Domain");
                retval := reterr;
                return;
            end if;
        end;

        declare
            procedure performLocked is
                candidateQuota : Process.ResourceQuota := Process.proctab(targetPID).quota;
                quotaAccepted, mapped : Boolean;
            begin
                if not Process.proctab(targetPID).admitted or else
                   Process_Lifetime.Closing (Process.threadOf (targetPID).lifetime) then
                    retval := reterr;
                    return;
                end if;

                if not coversProcess (authority, targetPID) then
                    println ("RESUME: denied, no RIGHT_EXECUTE");
                    retval := reterr;
                elsif Process.threadOf (targetPID).state /= Process.SUSPENDED then
                    println ("RESUME: target not suspended");
                    retval := reterr;
                else
                    -- The quota is the launcher's explicit choice (arg2 =
                    -- most frames, 0 unlimited; arg3 = CPU quota in the low
                    -- 32 bits and its period in the high 32, 0 unlimited).
                    candidateQuota.maxFrames := arg2;
                    candidateQuota.cpuQuotaUs := Unsigned_32 (arg3 and 16#FFFF_FFFF#);
                    candidateQuota.cpuPeriodUs := Unsigned_32 (Shift_Right (arg3, 32));
                    candidateQuota.cpuUsedTicks := 0;
                    candidateQuota.periodStartTick := Time.msTicks;

                    -- Optional kernel publications granted to the child (KERN-002).
                    if arg4 /= 0 then
                        Process.lockAddressSpace (targetPID);
                        if (arg4 and System_Publications.Bit
                              (System_Publications.CPU_Times)) /= 0
                        then
                            Cpu_Times_Page.Map_Into (Process.addrtab (targetPID), mapped);
                            if not mapped then
                                Process.unlockAddressSpace (targetPID);
                                println ("RESUME: CPU times publication unmapped");
                                retval := reterr;
                                return;
                            end if;
                        end if;
                        if (arg4 and System_Publications.Bit
                              (System_Publications.Boot_Timeline)) /= 0
                        then
                            Boot_Timeline.Map_Into (Process.addrtab (targetPID), mapped);
                            if not mapped then
                                Process.unlockAddressSpace (targetPID);
                                println ("RESUME: boot timeline publication unmapped");
                                retval := reterr;
                                return;
                            end if;
                        end if;
                        Process.unlockAddressSpace (targetPID);
                    end if;

                    -- Launch arguments can no longer be installed.
                    Memory_Accounting.Adopt (Process.proctab(targetPID).memoryAccount,
                      candidateQuota.maxFrames, quotaAccepted);
                    if not quotaAccepted then
                        println ("RESUME: memory quota below existing charge");
                        retval := reterr;
                        return;
                    end if;
                    -- IPC rev 2 (M3): when the launcher delivers the launch
                    -- envelope as a CAP_MEMORY handle in Batch 0, pass the
                    -- child's own self-recv handle in RSI (RDI stays 0).
                    if (arg5 and 1) /= 0 then
                        Process.threadOf (targetPID).kernelStack.interruptFrame.rdi := 0;
                        Process.threadOf (targetPID).kernelStack.interruptFrame.rsi :=
                          Process.proctab(targetPID).selfRecvHandle;
                    end if;
                    -- Immutable strict W^X owned-execute permission (manifest-gated).
                    Process.proctab(targetPID).allowOwnedExecute := (arg5 and 2) /= 0;
                    Process.proctab(targetPID).quota := candidateQuota;
                    Process.proctab(targetPID).launch := Process_Launch.Started;
                    Process.resume (targetPID);
                    print ("RESUME: resumed PID ");
                    println (Integer (targetPID));
                    retval := 0;
                end if;
            end performLocked;
        begin
            Spinlocks.enterCriticalSection (Process.tableLock (targetPID));
            performLocked;
            Spinlocks.exitCriticalSection (Process.tableLock (targetPID));
        end;
    end handleResume;

    ---------------------------------------------------------------------------
    -- handleKill
    ---------------------------------------------------------------------------
    procedure handleKill (callerPID : Process.ProcessID;
                          arg0, arg1 : Unsigned_64;
                          retval    : out Unsigned_64) with
        SPARK_Mode => Off
    is
        use type Process.ProcessState;

        targetPID : Process.ProcessID;
        generation : Capabilities.Generation;
    begin
        Process.resolveIdentity (Process_Identities.From_Word (arg0), targetPID, generation);
        if targetPID = Process.NO_PROCESS then
            println ("KILL: invalid target identity");
            retval := reterr;
            return;
        end if;

        if Process.threadOf (targetPID).state = Process.INVALID then
            println ("KILL: target not active");
            retval := reterr;
            return;
        end if;

        if not holdsProcessAuthority (callerPID, arg1, targetPID,
                                      Capabilities.RIGHT_WRITE)
        then
            println ("KILL: denied, no RIGHT_WRITE");
            retval := reterr;
            return;
        end if;

        if targetPID = callerPID then
            -- Self-kill: use kill which enters scheduler (never returns)
            Process.kill (targetPID);
            -- unreachable
            retval := 0;
        else
            -- Kill another process: terminate and continue
            if Process.killProcess (targetPID, generation) then
                -- Who stopped it, typed, under its identity (LOG-004).
                Process_Stops.Report_Stopped (targetPID, callerPID);
                print ("KILL: stop requested for PID ");
                println (Integer (targetPID));
                retval := 0;
            else
                retval := reterr;
            end if;
        end if;
    end handleKill;

    ---------------------------------------------------------------------------
    -- handleEnableIrq
    ---------------------------------------------------------------------------
    procedure handleEnableIrq (callerPID  : Process.ProcessID;
                               arg0, arg1, arg2, arg3, arg4 : Unsigned_64;
                               retval     : out Unsigned_64) with
        SPARK_Mode => Off
    is
        package LA renames Interrupt_Line_ABI;
        use type LA.Route_Outcome;
        outcome   : LA.Route_Outcome;
        targetPID : Process.ProcessID;

        -- The caller's handle names a CAP_IRQ (RIGHT_GRANT: it may route the
        -- line to someone) whose range holds the vector: the device
        -- manager's legacy-line root or a copy of it.
        function legacyLineHeld (handle, vector : Unsigned_64) return Boolean is
            found : constant Process_Capabilities.Found :=
              findOwn (callerPID, handle, Capabilities.CAP_IRQ,
                       onlyRight (Capabilities.RIGHT_GRANT));
        begin
            return found.OK and then found.Cap.object.param > 0
              and then vector >= found.Cap.object.ref
              and then vector - found.Cap.object.ref < found.Cap.object.param;
        end legacyLineHeld;

        procedure refuse (why : LA.Route_Outcome; text : String) is
        begin
            println ("ENABLE_IRQ: " & text);
            retval := LA.Outcome_Word (why);
        end refuse;
        -- The owner form (Interrupt_Line_ABI.Route_Acknowledge): the caller
        -- has cleared its source and enables its own line again. arg4 is its
        -- read handle naming exactly the one line arg0; it names no one
        -- else (arg1, arg3 zero). No routing authority is involved: only
        -- an owner the device manager routed the line to is accepted.
        procedure acknowledge is
            found : constant Process_Capabilities.Found :=
              findOwn (callerPID, arg4, Capabilities.CAP_IRQ,
                       onlyRight (Capabilities.RIGHT_READ));
            accepted  : Boolean;
            delivered : LA.Delivery_Count;
        begin
            if arg1 /= LA.No_Owner_Word or else arg3 /= LA.No_Authority_Word then
                retval := LA.Outcome_Word (LA.Malformed_Acknowledge);
            elsif not found.OK or else found.Cap.object.param /= 1 or else
                  found.Cap.object.ref not in Unsigned_64 (LA.Line_Vector'First) ..
                                              Unsigned_64 (LA.Line_Vector'Last)
            then
                --  No handle, or a device-vector block or several lines.
                retval := LA.Outcome_Word (LA.No_Line_Authority);
            elsif found.Cap.object.ref /= arg0 then
                retval := LA.Outcome_Word (LA.Malformed_Acknowledge);
            else
                Interrupt_Lines.Acknowledge
                  (LA.Line_Vector (arg0), Unsigned_64 (callerPID),
                   accepted, delivered);
                retval := (if accepted then LA.Acknowledged_Word (delivered)
                           else LA.Outcome_Word (LA.Not_Line_Owner));
            end if;
        end acknowledge;
    begin
        -- Validate args before cap check (arg1 is the owner PID)
        -- Only legacy lines with installed device-interrupt stubs may be
        -- routed. Never turn a missing IDT entry (or an exception/IPI
        -- vector) into a device route, even for a process-management
        -- authority holder; device vectors are allocated, never enabled.
        if arg0 not in Unsigned_64 (LA.Line_Vector'First) ..
          Unsigned_64 (LA.Line_Vector'Last)
        then
            refuse (LA.Not_A_Line, "not a legacy line vector");
            return;
        elsif LA.Is_Acknowledge_Route (arg2) then
            -- The hot path (one per level interrupt): no logging.
            acknowledge;
            return;
        elsif not LA.Defined_Route (arg2) then
            refuse (LA.Undefined_Route, "undefined route bits");
            return;
        end if;

        targetPID := Process.processOfIdentity (Process_Identities.From_Word (arg1));
        if targetPID = Process.NO_PROCESS then
            refuse (LA.Invalid_Owner, "invalid owner identity");
            return;
        end if;
        -- The caller's authority, looked up before the owner's lock
        -- (processAuthority); checked against the owner under it.
        declare
            authority : constant Process_Capabilities.Found :=
              processAuthority (callerPID, arg3, Capabilities.RIGHT_GRANT);
            lineHeld : constant Boolean := legacyLineHeld (arg4, arg0);
        begin
            -- The owner's admission stable (admissionLock), then its table.
            Spinlocks.enterCriticalSection (Process.admissionLock (targetPID));
            Spinlocks.enterCriticalSection (Process.tableLock (targetPID));
            if not Process.proctab(targetPID).admitted or else
               Process_Lifetime.Closing (Process.threadOf (targetPID).lifetime)
            then
                outcome := LA.Invalid_Owner;
            elsif not coversProcess (authority, targetPID) then
                outcome := LA.No_Process_Authority;
            elsif not lineHeld then
                outcome := LA.No_Line_Authority;
            else
                --  The owner set, the trigger/polarity agreement and the
                --  I/O APIC entry, under the lines' lock.
                Interrupt_Lines.Route
                  (Vector   => LA.Line_Vector (arg0),
                   Owner    => Unsigned_64 (targetPID),
                   CPU      => LA.CPU_Of (arg2),
                   Trigger  => LA.Trigger_Of (arg2),
                   Polarity => LA.Polarity_Of (arg2),
                   Outcome  => outcome);
                -- Only the owner may acknowledge the line: its one-line
                -- handles are bound to it from now on (IPC-013 H1, review
                -- HC-2), under the lock its moves are staged under.
                if outcome = LA.Routed then
                    Process_Capabilities.Bind_Line (Process.proctab(targetPID).caps, arg0);
                end if;
            end if;
            Spinlocks.exitCriticalSection (Process.tableLock (targetPID));
            Spinlocks.exitCriticalSection (Process.admissionLock (targetPID));
        end;
        if outcome /= LA.Routed then
            print ("ENABLE_IRQ: refused, vector");
            print (Unsigned_32 (arg0));
            print (" outcome");
            println (Unsigned_32 (LA.Outcome_Word (outcome)));
        end if;
        retval := LA.Outcome_Word (outcome);
    end handleEnableIrq;

    ---------------------------------------------------------------------------
    -- hasVectorAuthority
    -- The caller's handle names a CAP_IRQ over the whole device range with
    -- the given right: the device manager's vector authority (Modules).
    ---------------------------------------------------------------------------
    function hasVectorAuthority (callerPID : Process.ProcessID;
                                 handle    : Unsigned_64;
                                 right     : Capabilities.CapabilityRight)
                                 return Boolean
    is
        found : constant Process_Capabilities.Found :=
          findOwn (callerPID, handle, Capabilities.CAP_IRQ, onlyRight (right));
    begin
        return found.OK and then
          found.Cap.object.ref = Device_Vector_ABI.First_Vector and then
          found.Cap.object.param = Device_Vector_ABI.Vector_Count;
    end hasVectorAuthority;

    ---------------------------------------------------------------------------
    -- handleAllocateDeviceVectors
    ---------------------------------------------------------------------------
    procedure handleAllocateDeviceVectors
      (callerPID      : Process.ProcessID;
       arg0, arg1, arg2, arg3, arg4 : Unsigned_64;
       allocationWord : out Unsigned_64;
       ownerHandle    : out Unsigned_64;
       retval         : out Unsigned_64) with
        SPARK_Mode => Off
    is
        use type Device_Interrupts.Allocation_Outcome;
        use type Process_Launch.Launch_Phase;
        targetPID : Process.ProcessID;
        expectedGeneration : Capabilities.Generation;
    begin
        allocationWord := 0;
        ownerHandle := 0;
        retval := Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument);
        if not hasVectorAuthority (callerPID, arg4, Capabilities.RIGHT_GRANT) then
            println ("ALLOCATE_DEVICE_VECTORS: denied, no vector authority");
            retval := Capability_ABI.Refusal_Word (Capability_ABI.Not_Permitted);
            return;
        elsif arg1 not in 1 .. Device_Vector_ABI.Max_Block_Vectors then
            println ("ALLOCATE_DEVICE_VECTORS: invalid count");
            return;
        elsif arg3 > Unsigned_64 (Natural'Last) then
            println ("ALLOCATE_DEVICE_VECTORS: invalid CPU");
            return;
        end if;

        Process.resolveIdentity (Process_Identities.From_Word (arg0),
                                 targetPID, expectedGeneration);
        if targetPID = Process.NO_PROCESS then
            println ("ALLOCATE_DEVICE_VECTORS: invalid owner identity");
            retval := Capability_ABI.Refusal_Word (Capability_ABI.Target_Gone);
            return;
        end if;
        if not holdsProcessAuthority (callerPID, arg2, targetPID, Capabilities.RIGHT_GRANT) then
            println ("ALLOCATE_DEVICE_VECTORS: denied by process authority");
            retval := Capability_ABI.Refusal_Word (Capability_ABI.Not_Permitted);
            return;
        end if;

        declare
            head        : Device_Interrupts.Vector := Device_Vector_ABI.First_Vector;
            destination : Device_Vector_ABI.Destination_ID := 0;
            outcome     : Device_Interrupts.Allocation_Outcome := Device_Interrupts.Invalid_CPU;
            count       : constant Device_Interrupts.Block_Size :=
              Device_Interrupts.Block_Size (arg1);
            ownerWord   : Unsigned_64 := 0;
            word        : Unsigned_64 := 0;
            allocated   : Boolean := False;
        begin
            Spinlocks.enterCriticalSection (Process.admissionLock (targetPID));
            if expectedGeneration /= Process.generationOf (targetPID) or else
               not Process.proctab(targetPID).admitted or else
               Process_Lifetime.Closing (Process.threadOf (targetPID).lifetime)
            then
                retval := Capability_ABI.Refusal_Word (Capability_ABI.Target_Gone);
            elsif Process.proctab(targetPID).launch = Process_Launch.Started then
                retval := Capability_ABI.Refusal_Word (Capability_ABI.Sealed);
            else
                ownerWord := Process_Identities.To_Word (Process.identityOf (targetPID));
                Device_Interrupts.allocate
                  (targetPID, count, Natural (arg3), head, destination, outcome);
                case outcome is
                    when Device_Interrupts.Allocated =>
                        allocated := True;
                    when Device_Interrupts.Vectors_Exhausted =>
                        println ("ALLOCATE_DEVICE_VECTORS: device vectors exhausted");
                        retval := Capability_ABI.Refusal_Word (Capability_ABI.Out_Of_Memory);
                    when Device_Interrupts.Invalid_CPU =>
                        println ("ALLOCATE_DEVICE_VECTORS: CPU not running");
                end case;
            end if;
            Spinlocks.exitCriticalSection (Process.admissionLock (targetPID));

            if allocated then
                -- Place the read-only (non-grant) CAP_IRQ into the caller's table;
                -- the caller moves it into the driver during the bootstrap meeting.
                Spinlocks.enterCriticalSection (Process.tableLock (callerPID));
                Process_Capabilities.Insert
                  (Process.proctab(callerPID).caps,
                   (capType      => Capabilities.CAP_IRQ,
                    rights       => Capabilities.READ_ONLY,
                    authorityTag => ownerWord,
                    object       => (ref   => Unsigned_64 (head),
                                     param => Unsigned_64 (count)),
                    gen          => Capabilities.INITIAL_GENERATION),
                   word);
                Spinlocks.exitCriticalSection (Process.tableLock (callerPID));
                if not Capability_ABI.Is_Handle_Word (word) then
                    declare
                        released : Boolean;
                        ignoreCount : Device_Interrupts.Block_Size;
                        ignoreOwner : Unsigned_64;
                    begin
                        Device_Interrupts.release
                          (head, ignoreCount, ignoreOwner, released);
                    end;
                    retval := word;
                    return;
                end if;
                allocationWord := Device_Vector_ABI.Allocation_Word (head, count, destination);
                ownerHandle := word;
                retval := 0;
            end if;
        end;
    end handleAllocateDeviceVectors;

    ---------------------------------------------------------------------------
    -- handleReleaseDeviceVectors
    ---------------------------------------------------------------------------
    procedure handleReleaseDeviceVectors
      (callerPID : Process.ProcessID;
       arg0, arg1 : Unsigned_64;
       retval    : out Unsigned_64) with
        SPARK_Mode => Off
    is
        use type Capabilities.CapabilityType;
        count : Device_Interrupts.Block_Size;
        owner : Unsigned_64;
        released : Boolean;
        ownerPID : Process.ProcessID;
    begin
        retval := reterr;
        if not hasVectorAuthority (callerPID, arg1, Capabilities.RIGHT_GRANT) then
            println ("RELEASE_DEVICE_VECTORS: denied, no vector authority");
            return;
        elsif arg0 not in Device_Vector_ABI.First_Vector .. Device_Vector_ABI.Last_Vector then
            return;
        end if;

        Device_Interrupts.release
          (Device_Interrupts.Vector (arg0), count, owner, released);
        if not released then
            println ("RELEASE_DEVICE_VECTORS: not the first vector of a block");
            return;
        end if;

        -- The owner may still live (setup failed, or a device was taken
        -- away): withdraw the capability that named the block.
        ownerPID := Process.processOfIdentity (Process_Identities.From_Word (owner));
        if ownerPID /= Process.NO_PROCESS then
            Spinlocks.enterCriticalSection (Process.tableLock (ownerPID));
            -- Revocation from outside: the owner's handle reports Revoked.
            for slot in 0 .. Process_Capabilities.Tables.High_Water
                               (Process.proctab(ownerPID).caps) - 1
            loop
                if Process_Capabilities.Tables.Is_Live_At (Process.proctab(ownerPID).caps, slot)
                then
                    declare
                        cap : constant Capabilities.Capability :=
                          Process_Capabilities.Tables.Item_At (Process.proctab(ownerPID).caps, slot);
                    begin
                        if cap.capType = Capabilities.CAP_IRQ and then
                           cap.object.ref = arg0 and then
                           cap.object.param = Unsigned_64 (count)
                        then
                            Process_Capabilities.Revoke_At (Process.proctab(ownerPID).caps, slot);
                        end if;
                    end;
                end if;
            end loop;
            Spinlocks.exitCriticalSection (Process.tableLock (ownerPID));
        end if;
        retval := 0;
    end handleReleaseDeviceVectors;

    ---------------------------------------------------------------------------
    -- handleReadDeviceVector
    ---------------------------------------------------------------------------
    procedure handleReadDeviceVector
      (callerPID  : Process.ProcessID;
       arg0, arg1, arg2 : Unsigned_64;
       retval     : out Unsigned_64) with
        SPARK_Mode => Off
    is
        use Device_Vector_ABI;
        v : Device_Interrupts.Vector;
    begin
        retval := reterr;
        if not hasVectorAuthority (callerPID, arg2, Capabilities.RIGHT_READ) or else
           arg0 not in First_Vector .. Last_Vector
        then
            return;
        end if;
        v := Device_Interrupts.Vector (arg0);
        if arg1 = Read_Field'Enum_Rep (Interrupt_Count) then
            retval := Device_Interrupts.interruptCount (v);
        elsif arg1 = Read_Field'Enum_Rep (Owner_Identity) then
            retval := Device_Interrupts.ownerIdentity (v);
        elsif arg1 = Read_Field'Enum_Rep (Binding_State) then
            retval := Vector_Binding'Enum_Rep (Device_Interrupts.binding (v));
        end if;
    end handleReadDeviceVector;

    ---------------------------------------------------------------------------
    -- handleBindMSIDevice
    ---------------------------------------------------------------------------
    procedure handleBindMSIDevice
      (callerPID      : Process.ProcessID;
       arg0, arg1, arg2, arg3, arg4 : Unsigned_64;
       doorbellPhys   : out Unsigned_64;
       eventBase      : out Unsigned_64;
       needsCustom    : out Unsigned_64;
       retval         : out Unsigned_64) with
        SPARK_Mode => Off
    is
        use Device_Vector_ABI;
        evBase     : Unsigned_32 := 0;
        customFlag : Boolean := False;
        ok         : Boolean := False;
    begin
        doorbellPhys := 0;
        eventBase := 0;
        needsCustom := 0;
        retval := reterr;

        if not hasVectorAuthority (callerPID, arg4, Capabilities.RIGHT_GRANT) then
            println ("BIND_MSI_DEVICE: denied, no vector authority");
            return;
        elsif arg0 not in First_Vector .. Last_Vector
          or else arg1 not in 1 .. Max_Block_Vectors
          or else arg2 > 16#FFFF#
          or else arg3 > Unsigned_64 (Natural'Last)
        then
            return;
        end if;

        Device_Interrupts.bindMSIDevice
          (head         => Device_Vector (arg0),
           count        => Block_Size (arg1),
           requesterID  => Unsigned_16 (arg2),
           cpu          => Natural (arg3),
           doorbellPhys => doorbellPhys,
           eventBase    => evBase,
           needsCustom  => customFlag,
           boundOK      => ok);
        if ok then
            eventBase := Unsigned_64 (evBase);
            needsCustom := (if customFlag then 1 else 0);
            retval := 0;
        end if;
    end handleBindMSIDevice;

end Syscall.Admin;
