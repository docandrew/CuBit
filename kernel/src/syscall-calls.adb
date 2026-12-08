-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- CALL (152), SEND (153) and REPLY_RECV (155) (IPC revision 2, E7b).
-------------------------------------------------------------------------------
pragma Ada_2022;

with Ada.Unchecked_Conversion;
with System;

with Boot_Timeline;
with Boot_Timeline_Layout;
with Capabilities;
with Capability_ABI;
with Capability_Transfer;
with Clock_Publication;
with Domain_Identities;
with Endpoint_ABI;
with IPC_Labels;
with Kernel_Object_Calls;
with PerCPUData;
with Process.Created_Endpoints;
with Process.User_Memory;
with Process_Capabilities;
with Process_Identities;
with Spinlocks;
with Syscall.Admin;
with Syscall.Handle_Lists;
with Syscall.Lookups;
with Transfer_Bundles;

package body Syscall.Calls is
    use type System.Address;
    use type Process.ProcessID;
    use type Process.MessageTag;
    use type Capabilities.CapabilityType;
    use type Process.Recv_Outcome;

    package ABI renames Capability_ABI;
    package EP renames Endpoint_ABI;
    package CE renames Process.Created_Endpoints;

    reterr : constant Unsigned_64 := Unsigned_64'Last;

    function tagToU64 is new Ada.Unchecked_Conversion
        (Process.MessageTag, Unsigned_64);
    function u64ToTag is new Ada.Unchecked_Conversion
        (Unsigned_64, Process.MessageTag);

    ---------------------------------------------------------------------------
    -- Register-only Forever Call fastpath (OPT.2: zero user-memory access)
    ---------------------------------------------------------------------------
    procedure callRegisters (callerPID : Process.ProcessID;
                             handle, tagWord, w0, w1, w2, w3 : Unsigned_64;
                             retval : out Unsigned_64)
    is
        me       : constant Process.ThreadID := PerCPUData.getCurrentThread;
        localMsg : constant Process.Message :=
          (tag => u64ToTag (tagWord), authorityTag => 0, words => [w0, w1, w2, w3],
           senderDomain => Domain_Identities.No_Domain);
        replyMsg : Process.Message;
    begin
        if Boot_Timeline.Recording then
            declare
                Started : constant Unsigned_64 := Boot_Timeline.Now;
                Target  : Unsigned_64 := Boot_Timeline_Layout.No_Identity;
            begin
                CE.Call_Plain_Fast (handle, localMsg, replyMsg);
                if replyMsg.tag = Process.NULL_TAG
                  and then Process.threadtab (me).callRefusal = 0
                then
                    declare
                        Outcome : Kernel_Object_Calls.Outcome;
                        use type Kernel_Object_Calls.Outcome;
                    begin
                        Kernel_Object_Calls.Call (callerPID, handle, localMsg, replyMsg, Outcome);
                        if Outcome /= Kernel_Object_Calls.Answered then
                            replyMsg := Process.NULL_MESSAGE;
                        end if;
                    end;
                end if;
                if Process.threadtab (me).callTarget /= Process.NO_PROCESS then
                    Target := Process_Identities.To_Word
                      (Process.identityOf (Process.threadtab (me).callTarget));
                end if;
                Boot_Timeline.Note_Wait
                  (Slot    => Natural (callerPID),
                   Waiter  => Process_Identities.To_Word (Process.identityOf (callerPID)),
                   Kind    => Boot_Timeline_Layout.Call,
                   Label   => localMsg.tag.label,
                   Target  => Target,
                   Started => Started);
            end;
        else
            CE.Call_Plain_Fast (handle, localMsg, replyMsg);
            if replyMsg.tag = Process.NULL_TAG
              and then Process.threadtab (me).callRefusal = 0
            then
                declare
                    Outcome : Kernel_Object_Calls.Outcome;
                    use type Kernel_Object_Calls.Outcome;
                begin
                    Kernel_Object_Calls.Call (callerPID, handle, localMsg, replyMsg, Outcome);
                    if Outcome /= Kernel_Object_Calls.Answered then
                        replyMsg := Process.NULL_MESSAGE;
                    end if;
                end;
            end if;
        end if;
        Process.threadtab (me).kernelStack.interruptFrame.rdi := replyMsg.authorityTag;
        Process.threadtab (me).kernelStack.interruptFrame.rsi := replyMsg.words (0);
        Process.threadtab (me).kernelStack.interruptFrame.rdx := replyMsg.words (1);
        Process.threadtab (me).kernelStack.interruptFrame.r8  := replyMsg.words (2);
        Process.threadtab (me).kernelStack.interruptFrame.r9  := replyMsg.words (3);
        Process.threadtab (me).kernelStack.interruptFrame.r12 :=
          Domain_Identities.To_Word (replyMsg.senderDomain);
        retval := tagToU64 (replyMsg.tag);
    end callRegisters;

    ---------------------------------------------------------------------------
    -- A call without handles (the IPC fast path)
    ---------------------------------------------------------------------------
    procedure callPlain (callerPID : Process.ProcessID;
                         arg0, arg1, deadlineUs : Unsigned_64;
                         oneWay : Boolean;
                         retval : out Unsigned_64)
    is
        localMsg : Process.Message;
        replyTag : Process.MessageTag;
        ok       : Boolean;
        me       : constant Process.ThreadID := PerCPUData.getCurrentThread;
    begin
        if not Process.User_Memory.Message_Writable (callerPID, arg1) then
            retval := reterr;
            return;
        end if;
        Process.User_Memory.Read_Message (callerPID, arg1, localMsg, ok);
        if not ok then
            retval := reterr;
            return;
        end if;
        declare
            Recording : constant Boolean := Boot_Timeline.Recording;
            Started   : constant Unsigned_64 :=
              (if Recording then Boot_Timeline.Now else 0);
            Target    : Unsigned_64 := Boot_Timeline_Layout.No_Identity;
        begin
            replyTag := CE.Call_Plain
              (handle => arg0, msg => localMsg,
               deadlineUs => Clock_Publication.Microseconds (deadlineUs),
               oneWay => oneWay);
            -- The endpoint path refuses every handle that is not a live
            -- CAP_ENDPOINT, with no effect. Only then is it resolved as a
            -- kernel object (ABI-002): the endpoint fast path is unchanged.
            if replyTag = Process.NULL_TAG and then not oneWay
              and then Process.threadtab (me).callRefusal = 0
            then
                declare
                    Reply   : Process.Message;
                    Outcome : Kernel_Object_Calls.Outcome;
                    use type Kernel_Object_Calls.Outcome;
                begin
                    Kernel_Object_Calls.Call (callerPID, arg0, localMsg, Reply, Outcome);
                    if Outcome = Kernel_Object_Calls.Answered then
                        Process.User_Memory.Write_Message (callerPID, arg1, Reply, ok);
                        retval := (if ok then tagToU64 (Reply.tag) else reterr);
                        return;
                    end if;
                end;
            end if;
            if Recording then
                if Process.threadtab (me).callTarget /= Process.NO_PROCESS then
                    Target := Process_Identities.To_Word
                      (Process.identityOf (Process.threadtab (me).callTarget));
                end if;
                Boot_Timeline.Note_Wait
                  (Slot    => Natural (callerPID),
                   Waiter  => Process_Identities.To_Word (Process.identityOf (callerPID)),
                   Kind    => Boot_Timeline_Layout.Call,
                   Label   => localMsg.tag.label,
                   Target  => Target,
                   Started => Started);
            end if;
        end;
        if oneWay then
            retval := (if Unsigned_64 (replyTag.label) = EP.Taken then EP.Taken
                       elsif replyTag.label = IPC_Labels.REPLY_TIMEOUT then EP.Send_Timed_Out
                       else EP.Not_Delivered);
            return;
        end if;
        if replyTag = Process.NULL_TAG then
            Process.User_Memory.Write_Message (callerPID, arg1, Process.NULL_MESSAGE, ok);
        else
            Process.User_Memory.Write_Message
              (callerPID, arg1, Process.threadtab (me).replyMsg, ok);
        end if;
        retval := (if ok then tagToU64 (replyTag) else reterr);
    end callPlain;

    ---------------------------------------------------------------------------
    -- A call or Send carrying a Transfer_List (IPC-013 H1)
    ---------------------------------------------------------------------------
    procedure callListed_In (callerPID : Process.ProcessID;
                             arg0, arg1, arg2, deadlineUs : Unsigned_64;
                             oneWay : Boolean;
                             list   : in out Syscall.Handle_Lists.List;
                             retval : out Unsigned_64)
    is
        me         : constant Process.ThreadID := PerCPUData.getCurrentThread;
        localMsg   : Process.Message;
        replyTag   : Process.MessageTag;
        refusal    : Unsigned_64;
        refused    : Capability_Transfer.Handle_Count;
        words      : Capability_Transfer.Word_Array;
        replyCount : Capability_Transfer.Handle_Count;
        answered   : Boolean;
        met        : Boolean;
        ok         : Boolean;
        written    : Boolean;
    begin
        retval := (if oneWay then EP.Not_Delivered else tagToU64 (Process.NULL_TAG));
        if not Process.User_Memory.Message_Writable (callerPID, arg1)
          or else not Process.User_Memory.Writable_Range
                        (callerPID, arg2, ABI.Transfer_List_Bytes)
        then
            return;
        end if;
        Process.User_Memory.Read_Message (callerPID, arg1, localMsg, ok);
        if not ok then
            return;
        end if;
        Syscall.Handle_Lists.Read (callerPID, arg2, list, refusal, refused);
        if refusal /= 0 then
            Syscall.Handle_Lists.Write_Results
              (callerPID, arg2, 0, [others => 0], refused, refusal,
               ABI.Not_Answered, written);
            return;
        end if;
        -- Device memory sent to the server is a claim on the platform pool
        -- for it, recorded before the meeting moves the handles.
        declare
            callee : constant Process_Capabilities.Found :=
              Syscall.Lookups.findOwn
                (callerPID, arg0, Capabilities.CAP_ENDPOINT, Capabilities.NO_RIGHTS);
            claimTarget : Process.ProcessID := Process.NO_PROCESS;
        begin
            if callee.OK and then callee.Cap.object.ref /= 0 then
                declare
                    ownerGen : Capabilities.Generation;
                    found    : Boolean;
                begin
                    CE.Resolve_Creator
                      (callee.Cap.object.ref, callee.Cap.gen, claimTarget, ownerGen, found);
                    if not found then
                        claimTarget := Process.NO_PROCESS;
                    end if;
                end;
            end if;
            if claimTarget /= Process.NO_PROCESS
              and then not Syscall.Handle_Lists.Claim (callerPID, claimTarget, list)
            then
                Syscall.Handle_Lists.Write_Results
                  (callerPID, arg2, 0, [others => 0], 0,
                   ABI.Refusal_Word (ABI.Table_Full), ABI.Not_Answered, written);
                return;
            end if;
        end;
        replyTag := CE.Call_Listed
          (handle     => arg0,
           msg        => localMsg,
           deadlineUs => Clock_Publication.Microseconds (deadlineUs),
           oneWay     => oneWay,
           entries    => list.Entries'Address,
           count      => list.Count,
           capacity   => list.Capacity,
           words      => words,
           replyCount => replyCount,
           answered   => answered,
           met        => met,
           refusal    => refusal,
           refusedAt  => refused);
        if oneWay then
            Process.threadtab (me).replyMsg := Process.NULL_MESSAGE;
            Syscall.Handle_Lists.Write_Results
              (callerPID, arg2, 0, words, refused,
               (if met then 0 elsif refusal /= 0 then refusal
                else ABI.Refusal_Word (ABI.Target_Gone)),
               ABI.Not_Answered, written);
            retval := (if met then EP.Taken
                       elsif replyTag.label = IPC_Labels.REPLY_TIMEOUT then EP.Send_Timed_Out
                       else EP.Not_Delivered);
            return;
        end if;
        if refusal /= 0 then
            Syscall.Handle_Lists.Write_Results
              (callerPID, arg2, 0, words, refused, refusal, ABI.Not_Answered, written);
            return;
        end if;
        if not answered then
            Syscall.Handle_Lists.Write_Results
              (callerPID, arg2, 0, words, 0,
               ABI.Refusal_Word (ABI.Target_Gone), ABI.Not_Answered, written);
            return;
        end if;
        Syscall.Handle_Lists.Write_Results
          (callerPID, arg2, replyCount, words, 0,
           (if met or else list.Count = 0 then 0
            else ABI.Refusal_Word (ABI.Not_Accepted)),
           ABI.Answered, written);
        Process.User_Memory.Write_Message
          (callerPID, arg1, Process.threadtab (me).replyMsg, ok);
        Process.threadtab (me).replyMsg := Process.NULL_MESSAGE;
        retval := (if ok and then written then tagToU64 (replyTag) else reterr);
    end callListed_In;

    procedure callListed (callerPID : Process.ProcessID;
                          arg0, arg1, arg2, deadlineUs : Unsigned_64;
                          oneWay : Boolean;
                          retval : out Unsigned_64)
    is
        me   : constant Process.ThreadID := PerCPUData.getCurrentThread;
        page : System.Address;
    begin
        Transfer_Bundles.Allocate (Process.proctab (callerPID).memoryAccount, page);
        if page = System.Null_Address then
            retval := (if oneWay then EP.Not_Delivered else tagToU64 (Process.NULL_TAG));
            return;
        end if;
        Spinlocks.enterCriticalSection (Process.ipcLocks (me));
        Process.threadtab (me).callList := page;
        Spinlocks.exitCriticalSection (Process.ipcLocks (me));
        declare
            list : Syscall.Handle_Lists.List with Import, Address => page;
        begin
            callListed_In (callerPID, arg0, arg1, arg2, deadlineUs, oneWay, list, retval);
        end;
        Spinlocks.enterCriticalSection (Process.ipcLocks (me));
        Process.threadtab (me).callList := System.Null_Address;
        Spinlocks.exitCriticalSection (Process.ipcLocks (me));
        Transfer_Bundles.Release (page);
    end callListed;

    procedure handleCall (callerPID : Process.ProcessID;
                          arg0, arg1, arg2, arg3, arg4, arg5, arg6 : Unsigned_64;
                          retval : out Unsigned_64) is
    begin
        if arg2 = EP.Call_In_Registers then
            callRegisters (callerPID, arg0, arg1, arg3, arg4, arg5, arg6, retval);
        elsif arg2 = 0 then
            callPlain (callerPID, arg0, arg1, arg3, False, retval);
        else
            callListed (callerPID, arg0, arg1, arg2, arg3, False, retval);
        end if;
    end handleCall;

    procedure handleSend (callerPID : Process.ProcessID;
                          arg0, arg1, arg2, arg3 : Unsigned_64;
                          retval : out Unsigned_64) is
    begin
        if arg2 = 0 then
            callPlain (callerPID, arg0, arg1, arg3, True, retval);
        else
            callListed (callerPID, arg0, arg1, arg2, arg3, True, retval);
        end if;
    end handleSend;

    ---------------------------------------------------------------------------
    -- REPLY_RECV (155)
    ---------------------------------------------------------------------------
    function identityWord (pid : Process.ProcessID) return Unsigned_64 is
      (if pid = Process.NO_PROCESS then 0
       else Process_Identities.To_Word (Process.identityOf (pid)));

    -- A reply carrying a Transfer_List (in a page tracked by replyBundlePage,
    -- E1 MEDIUM-1, so a kill mid-copy releases the page cleanly).
    procedure replyListed_In (callerPID : Process.ProcessID;
                              target, replyAt, listAt : Unsigned_64;
                              saved, sync : Boolean;
                              list   : in out Syscall.Handle_Lists.List;
                              retval : out Unsigned_64)
    is
        me        : constant Process.ThreadID := PerCPUData.getCurrentThread;
        replyMsg  : Process.Message;
        refusal   : Unsigned_64;
        refused   : Capability_Transfer.Handle_Count := 0;
        targetPID : Process.ProcessID := Process.NO_PROCESS;
        targetTID : Process.ThreadID := Process.NO_THREAD;
        ok        : Boolean;
        written   : Boolean;
        found     : Process_Capabilities.Found;
    begin
        retval := ABI.Refusal_Word (ABI.Invalid_Argument);
        if not Process.User_Memory.Writable_Range (callerPID, listAt, ABI.Transfer_List_Bytes) then
            return;
        end if;
        Process.User_Memory.Read_Message (callerPID, replyAt, replyMsg, ok);
        if not ok then
            return;
        end if;
        Syscall.Handle_Lists.Read (callerPID, listAt, list, refusal, refused);
        if refusal /= 0 then
            Syscall.Handle_Lists.Write_Results
              (callerPID, listAt, 0, [others => 0], refused, refusal,
               ABI.Not_Answered, written);
            retval := refusal;
            return;
        end if;
        -- Device memory given in the reply is a claim on the platform pool.
        if saved then
            Spinlocks.enterCriticalSection (Process.tableLock (callerPID));
            found := Process_Capabilities.Find_Any (Process.proctab (callerPID).caps, target);
            Spinlocks.exitCriticalSection (Process.tableLock (callerPID));
            if found.OK then
                CE.Reply_Target_Of (found.Cap, targetPID, targetTID);
            end if;
        else
            Spinlocks.enterCriticalSection (Process.ipcLocks (me));
            CE.Reply_Target_Of (Process.threadtab (me).replyCap, targetPID, targetTID);
            Spinlocks.exitCriticalSection (Process.ipcLocks (me));
        end if;
        if targetPID /= Process.NO_PROCESS
          and then not Syscall.Handle_Lists.Claim (callerPID, targetPID, list)
        then
            retval := ABI.Refusal_Word (ABI.Table_Full);
            Syscall.Handle_Lists.Write_Results
              (callerPID, listAt, 0, [others => 0], 0, retval, ABI.Not_Answered, written);
            return;
        end if;
        replyMsg.authorityTag := 0;
        if saved then
            CE.Reply_Saved_With_Handles
              (callerPID, target, replyMsg, list.Entries, list.Count, sync, refused, retval);
        else
            CE.Reply_Current_With_Handles
              (callerPID, replyMsg, list.Entries, list.Count, sync, refused, retval);
        end if;
        Syscall.Handle_Lists.Write_Results
          (callerPID, listAt, 0, [others => 0], refused,
           (if ABI.Is_Handle_Word (retval) then 0 else retval),
           ABI.Not_Answered, written);
    end replyListed_In;

    procedure replyListed (callerPID : Process.ProcessID;
                           target, replyAt, listAt : Unsigned_64;
                           saved, sync : Boolean;
                           retval : out Unsigned_64)
    is
        me   : constant Process.ThreadID := PerCPUData.getCurrentThread;
        page : System.Address;
    begin
        Transfer_Bundles.Allocate (Process.proctab (callerPID).memoryAccount, page);
        if page = System.Null_Address then
            retval := ABI.Refusal_Word (ABI.Out_Of_Memory);
            return;
        end if;
        Spinlocks.enterCriticalSection (Process.ipcLocks (me));
        Process.threadtab (me).replyBundlePage := page;
        Spinlocks.exitCriticalSection (Process.ipcLocks (me));
        declare
            list : Syscall.Handle_Lists.List with Import, Address => page;
        begin
            replyListed_In (callerPID, target, replyAt, listAt, saved, sync, list, retval);
        end;
        Spinlocks.enterCriticalSection (Process.ipcLocks (me));
        Process.threadtab (me).replyBundlePage := System.Null_Address;
        Spinlocks.exitCriticalSection (Process.ipcLocks (me));
        Transfer_Bundles.Release (page);
    end replyListed;

    procedure releaseHeld is
        held : Boolean;
        why  : Unsigned_64;
    begin
        if Process.threadtab (PerCPUData.getCurrentThread).heldSlots > 0 then
            CE.Hold_Slots (0, held, why);
        end if;
    end releaseHeld;

    procedure receiveCapacity (callerPID : Process.ProcessID; listAt : Unsigned_64;
                               capacity : out Capability_Transfer.Handle_Count;
                               ok : out Boolean)
    is
        me     : constant Process.ThreadID := PerCPUData.getCurrentThread;
        header : aliased ABI.Transfer_Header := [others => 0];
        page   : System.Address;
    begin
        capacity := 0;
        ok := True;
        if listAt = 0 then
            releaseHeld;
            return;
        end if;
        Process.User_Memory.Copy
          (callerPID, listAt, header'Address, ABI.Transfer_Header_Bytes, ok);
        if not ok or else header (ABI.Take_Capacity) > ABI.Max_Message_Handles
          or else header (ABI.Sent_Count) /= 0
          or else ABI.Takes_Unsupported (header)
        then
            ok := False;
            return;
        end if;
        capacity := Capability_Transfer.Handle_Count (header (ABI.Take_Capacity));
        if capacity = 0 then
            releaseHeld;
            return;
        end if;
        if Process.threadtab (me).recvPage = System.Null_Address then
            Transfer_Bundles.Allocate (Process.proctab (callerPID).memoryAccount, page);
            if page = System.Null_Address then
                ok := False;
                return;
            end if;
            Spinlocks.enterCriticalSection (Process.ipcLocks (me));
            Process.threadtab (me).recvPage := page;
            Spinlocks.exitCriticalSection (Process.ipcLocks (me));
        end if;
        if capacity > 0 then
            declare
                held : Boolean;
                why  : Unsigned_64;
            begin
                CE.Hold_Slots (capacity, held, why);
                if not held then
                    capacity := Process.threadtab (me).heldSlots;
                end if;
            end;
        end if;
    end receiveCapacity;

    procedure writeReceived (callerPID : Process.ProcessID; listAt : Unsigned_64;
                             count : Capability_Transfer.Handle_Count;
                             written : out Boolean) is
        me    : constant Process.ThreadID := PerCPUData.getCurrentThread;
        words : Capability_Transfer.Word_Array := [others => 0];
    begin
        written := True;
        if listAt = 0 or else count = 0 then
            return;
        end if;
        declare
            R : Transfer_Bundles.Reply_Page
              with Import, Address => Process.threadtab (me).recvPage;
        begin
            for K in 1 .. count loop
                words (K) := Process_Capabilities.Tables.To_Word (R.Handles (K));
            end loop;
        end;
        Syscall.Handle_Lists.Write_Results
          (callerPID, listAt, count, words, 0, 0, ABI.Not_Answered, written);
    end writeReceived;

    procedure undelivered (callerPID : Process.ProcessID; from : Process.ProcessID;
                           count : Capability_Transfer.Handle_Count) is
        me           : constant Process.ThreadID := PerCPUData.getCurrentThread;
        closedResult : Unsigned_64;
    begin
        if count > 0 then
            declare
                R : Transfer_Bundles.Reply_Page
                  with Import, Address => Process.threadtab (me).recvPage;
            begin
                for K in 1 .. count loop
                    Syscall.Admin.handleCloseHandle
                      (callerPID, Process_Capabilities.Tables.To_Word (R.Handles (K)), closedResult);
                end loop;
            end;
        end if;
        CE.End_Undelivered (from, Natural (count));
    end undelivered;

    -- REPLY_RECV (155):
    --   arg0: No_Reply (0) | Reply_Current (1) | Save_Current (2) | saved CAP_REPLY handle
    --   arg1: reply message address (or 0)
    --   arg2: reply Transfer_List address (or 0)
    --   arg3: receive CAP_ENDPOINT_RECV handle word (or 0: no receive)
    --   arg4: receive message address (or 0)
    --   arg5: receive Transfer_List address (or 0)
    --   arg6: deadline (Now, Forever, or absolute user monotonic microseconds)
    procedure handleReplyRecv (callerPID : Process.ProcessID;
                               arg0, arg1, arg2, arg3, arg4, arg5, arg6 : Unsigned_64;
                               retval : out Unsigned_64)
    is
        me         : constant Process.ThreadID := PerCPUData.getCurrentThread;
        receiving  : constant Boolean := arg3 /= 0;
        isSave     : constant Boolean := arg0 = EP.Save_Current;
        isCurrent  : constant Boolean := arg0 = EP.Reply_Current;
        isSaved    : constant Boolean := ABI.Is_Handle_Word (arg0);
        replying   : constant Boolean := isCurrent or else isSaved;
        listed     : Boolean;
        replyMsg   : Process.Message;
        msg        : Process.Message;
        from       : Process.ProcessID;
        outcome    : Process.Recv_Outcome;
        count      : Capability_Transfer.Handle_Count := 0;
        capacity   : Capability_Transfer.Handle_Count;
        ok         : Boolean;
        wakee      : Process.ThreadID := Process.NO_THREAD;
        wakeeGen   : Capabilities.Generation := 0;
    begin
        retval := EP.Nothing;
        -- Register-only fastpath (OPT.2: zero user-memory access):
        --   arg0 = Reply_Current_In_Registers (3) or No_Reply_In_Registers (4)
        --   arg1 = recvHandle, arg2 = replyTag, arg3..arg6 = reply words(0..3)
        if arg0 = EP.Reply_Current_In_Registers or else arg0 = EP.No_Reply_In_Registers then
            if arg1 = 0 then
                if arg0 = EP.Reply_Current_In_Registers then
                    replyMsg :=
                      (tag => u64ToTag (arg2), authorityTag => 0,
                       words => [arg3, arg4, arg5, arg6],
                       senderDomain => Domain_Identities.No_Domain);
                    CE.Reply_Current (callerPID, replyMsg, sync => False, retval => retval);
                else
                    retval := EP.Refused;
                end if;
                return;
            end if;
            if Process.threadtab (me).heldSlots > 0 then
                releaseHeld;
            end if;
            if arg0 = EP.Reply_Current_In_Registers then
                replyMsg :=
                  (tag => u64ToTag (arg2), authorityTag => 0,
                   words => [arg3, arg4, arg5, arg6],
                   senderDomain => Domain_Identities.No_Domain);
                CE.Prepare_Reply_Current (callerPID, replyMsg, wakee, wakeeGen, retval);
            end if;
            CE.Receive_On_Endpoint
              (recvHandle     => arg1,
               deadlineUs     => Clock_Publication.Microseconds (EP.Forever),
               capacity       => 0,
               page           => System.Null_Address,
               from           => from,
               msg            => msg,
               count          => count,
               outcome        => outcome,
               directWakee    => wakee,
               directWakeeGen => wakeeGen);
            case outcome is
                when Process.Recv_Message =>
                    Process.threadtab (me).kernelStack.interruptFrame.rdi := tagToU64 (msg.tag);
                    Process.threadtab (me).kernelStack.interruptFrame.rsi := msg.authorityTag;
                    Process.threadtab (me).kernelStack.interruptFrame.rdx := msg.words (0);
                    Process.threadtab (me).kernelStack.interruptFrame.r8  := msg.words (1);
                    Process.threadtab (me).kernelStack.interruptFrame.r9  := msg.words (2);
                    Process.threadtab (me).kernelStack.interruptFrame.r10 := msg.words (3);
                    Process.threadtab (me).kernelStack.interruptFrame.r12 :=
                      Domain_Identities.To_Word (msg.senderDomain);
                    retval := identityWord (from);
                when Process.Recv_Notification =>
                    retval := EP.Notification_Woken;
                when Process.Recv_Timed_Out =>
                    retval := EP.Nothing;
                when Process.Recv_Ended =>
                    retval := EP.Endpoint_Ended;
                when Process.Recv_Refused | Process.Recv_Pending =>
                    retval := EP.Refused;
            end case;
            return;
        end if;

        -- Validate arg0: must be 0 (No_Reply), 1 (Reply_Current), 2 (Save_Current),
        -- or a valid handle word (top 32 generation bits nonzero).
        if arg0 /= EP.No_Reply and then not isSave and then not replying then
            retval := EP.Refused;
            return;
        end if;
        if isSave then
            if receiving then
                retval := EP.Refused;
            else
                CE.Save_Current (callerPID, retval);
            end if;
            return;
        end if;

        -- Validate receive destination BEFORE consuming anything or replying.
        if receiving then
            if not Process.User_Memory.Message_Writable (callerPID, arg4) then
                retval := EP.Refused;
                return;
            end if;
            if arg5 = 0 and then Process.threadtab (me).heldSlots = 0 then
                capacity := 0;
            else
                receiveCapacity (callerPID, arg5, capacity, ok);
                if not ok then
                    retval := EP.Refused;
                    return;
                end if;
            end if;
        else
            capacity := 0;
        end if;

        -- Phase 1: Reply (if requested). Passing sync => receiving enables
        -- zero-scan directSwitch via yieldToSyncWakee when entering receive!
        if replying then
            if arg2 /= 0 then
                replyListed (callerPID, arg0, arg1, arg2,
                             saved => isSaved, sync => receiving, retval => retval);
            else
                Process.User_Memory.Read_Message (callerPID, arg1, replyMsg, ok);
                if not ok then
                    retval := EP.Refused;
                    return;
                end if;
                if isSaved then
                    CE.Reply_Saved (callerPID, arg0, replyMsg,
                                    sync => receiving, retval => retval);
                elsif receiving then
                    CE.Prepare_Reply_Current
                      (callerPID, replyMsg, wakee, wakeeGen, retval);
                else
                    CE.Reply_Current (callerPID, replyMsg,
                                      sync => False, retval => retval);
                end if;
            end if;
        end if;

        if not receiving then
            return;
        end if;

        -- Phase 2: Receive on CAP_ENDPOINT_RECV handle arg3.
        CE.Receive_On_Endpoint
          (recvHandle     => arg3,
           deadlineUs     => Clock_Publication.Microseconds (arg6),
           capacity       => capacity,
           page           => Process.threadtab (me).recvPage,
           from           => from,
           msg            => msg,
           count          => count,
           outcome        => outcome,
           directWakee    => wakee,
           directWakeeGen => wakeeGen);

        case outcome is
            when Process.Recv_Message =>
                Process.User_Memory.Write_Message (callerPID, arg4, msg, ok);
                writeReceived (callerPID, arg5, count, listed);
                ok := ok and then listed;
                if not ok then
                    undelivered (callerPID, from, count);
                end if;
                retval := (if ok then identityWord (from) else EP.Refused);
            when Process.Recv_Notification =>
                retval := EP.Notification_Woken;
            when Process.Recv_Timed_Out =>
                Process.User_Memory.Write_Message (callerPID, arg4, Process.NULL_MESSAGE, ok);
                writeReceived (callerPID, arg5, 0, listed);
                retval := EP.Nothing;
            when Process.Recv_Ended =>
                retval := EP.Endpoint_Ended;
            when Process.Recv_Refused | Process.Recv_Pending =>
                retval := EP.Refused;
        end case;
    end handleReplyRecv;

end Syscall.Calls;
