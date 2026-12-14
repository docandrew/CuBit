-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- Stackless thread continuations for live hot-swap resume.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Conversion;
with Interfaces; use Interfaces;
with System; use System;

with Capability_ABI;
with Capability_Transfer;
with Channel_Wake_ABI;
with Domain_Identities;
with Endpoint_ABI;
with Interrupt_State;
with IPC_Labels;
with Notification_ABI;
with PerCPUData;
with Process.Created_Endpoints;
with Process.User_Memory;
with Process.Wait_Timers;
with Process_Capabilities;
with Process_Identities;
with Process_Launch;
with Spinlocks;
with Syscall.Handle_Lists;
with Transfer_Bundles;

package body Hotswap_Continuations with SPARK_Mode => Off is

   package ABI renames Capability_ABI;
   package CE  renames Process.Created_Endpoints;
   package EP  renames Endpoint_ABI;
   package NA  renames Notification_ABI;
   package Tables renames Process_Capabilities.Tables;

   use type Process.One_Wait_Kind;
   use type Process.One_Wait_Status;
   use type Process.ProcessID;
   use type Process.ProcessState;
   use type Process.Recv_Outcome;
   use type Process.MessageTag;
   use type Process_Launch.Launch_Phase;

   reterr : constant Unsigned_64 := Unsigned_64'Last;

   function tagToU64 is new Ada.Unchecked_Conversion
     (Process.MessageTag, Unsigned_64);

   function identityWord (pid : Process.ProcessID) return Unsigned_64 is
     (if pid = Process.NO_PROCESS then 0
      else Process_Identities.To_Word (Process.identityOf (pid)));

   procedure Enter_Continuation is
   begin
      PerCPUData.resumeHandoff (Interrupt_State.Initial_Context);
      Spinlocks.exitCriticalSection (Process.lock);
   end Enter_Continuation;

   ---------------------------------------------------------------------------
   -- 1. Resume_Ready: preempted in Ring 3 (or rewound at syscall entry, or
   --    hot-swap commit caller with reply already placed in interruptFrame).
   ---------------------------------------------------------------------------
   procedure Resume_Ready is
   begin
      Enter_Continuation;
      -- Return directly to interruptReturn.
   end Resume_Ready;

   ---------------------------------------------------------------------------
   -- 2. Resume_Sleep: blocked in SYSCALL_WAIT_ONE (Timer) / Process.sleep.
   ---------------------------------------------------------------------------
   procedure Resume_Sleep is
      me : constant Process.ThreadID := PerCPUData.getCurrentThread;
   begin
      Enter_Continuation;
      if Process.threadtab (me).oneWaitTimed then
         Process.Wait_Timers.Disarm (me);
      end if;
      Process.threadtab (me).oneWaitKind   := Process.No_One_Wait;
      Process.threadtab (me).oneWaitStatus := Process.Wait_Pending;
      Process.threadtab (me).kernelStack.interruptFrame.rax := 0;
      Process.serviceReschedule;
      Process.checkTermination;
   end Resume_Sleep;

   ---------------------------------------------------------------------------
   -- 3. Resume_Wait_One: blocked in SYSCALL_WAIT_ONE (Notification / Futex).
   ---------------------------------------------------------------------------
   procedure Resume_Wait_One is
      me     : constant Process.ThreadID := PerCPUData.getCurrentThread;
      kind   : constant Process.One_Wait_Kind := Process.threadtab (me).oneWaitKind;
      status : constant Process.One_Wait_Status := Process.threadtab (me).oneWaitStatus;
      bits   : constant Unsigned_64 := Process.threadtab (me).oneWaitBits;
      retval : Unsigned_64 := 0;
   begin
      Enter_Continuation;
      if Process.threadtab (me).oneWaitTimed then
         Process.Wait_Timers.Disarm (me);
      end if;
      Process.threadtab (me).oneWaitKind   := Process.No_One_Wait;
      Process.threadtab (me).oneWaitStatus := Process.Wait_Pending;
      Process.threadtab (me).oneWaitBits   := 0;

      if kind = Process.Notification_Wait then
         case status is
            when Process.Wait_Woken   => retval := bits;
            when Process.Wait_Ended   => retval := NA.Ended;
            when Process.Wait_Revoked => retval := NA.Revoked;
            when others               => retval := 0;
         end case;
      elsif kind = Process.Private_Word_Wait then
         case status is
            when Process.Wait_Timed_Out => retval := NA.Timed_Out;
            when others                 => retval := NA.Woken;
         end case;
      end if;

      Process.threadtab (me).kernelStack.interruptFrame.rax := retval;
      Process.serviceReschedule;
      Process.checkTermination;
   end Resume_Wait_One;

   ---------------------------------------------------------------------------
   -- 4. Resume_Wait_Activity: blocked in SYSCALL_WAIT_ONE (Endpoint_Activity).
   ---------------------------------------------------------------------------
   procedure Resume_Wait_Activity is
      me        : constant Process.ThreadID  := PerCPUData.getCurrentThread;
      mypid     : constant Process.ProcessID := PerCPUData.getCurrentPID;
      arg2      : constant Unsigned_64       :=
        Process.threadtab (me).kernelStack.interruptFrame.rdx;
      takeEvent : constant Boolean           := arg2 /= 0;
      got       : Process.Recv_Outcome;
      retval    : Unsigned_64 := CE.Activity_Work;
      event     : Process.Message := Process.NULL_MESSAGE;
      ok        : Boolean := True;
   begin
      Enter_Continuation;
      if Process.threadtab (me).oneWaitTimed then
         Process.Wait_Timers.Disarm (me);
         Process.threadtab (me).oneWaitKind := Process.No_One_Wait;
      end if;
      CE.Unlink_Receiver_If_Linked (me);
      Process.threadtab (me).waitActivityOnly := False;
      got := Process.threadtab (me).recvOutcome;

      if got = Process.Recv_Notification then
         if takeEvent then
            declare
               Badges : Unsigned_64;
            begin
               Spinlocks.enterCriticalSection (Process.lock);
               Badges := Process.threadtab (me).Bound_Badges
                 or Process.proctab (mypid).Activity_Wake_Badges;
               Process.threadtab (me).Bound_Badges := 0;
               Process.proctab (mypid).Activity_Wake_Badges := 0;
               Spinlocks.exitCriticalSection (Process.lock);
               event.tag.label := Channel_Wake_ABI.Wake_Label;
               event.words (0) := Badges;
            end;
            Process.User_Memory.Write_Message (mypid, arg2, event, ok);
            retval := (if ok then CE.Activity_Event else NA.Activity_Closed);
         else
            retval := CE.Activity_Work;
         end if;
      elsif got = Process.Recv_Ended then
         retval := CE.Activity_Closed;
      elsif got = Process.Recv_Timed_Out then
         retval := CE.Activity_Deadline;
      else
         retval := CE.Activity_Work;
      end if;

      Process.threadtab (me).kernelStack.interruptFrame.rax := retval;
      Process.serviceReschedule;
      Process.checkTermination;
   end Resume_Wait_Activity;

   ---------------------------------------------------------------------------
   -- 5. Resume_Receive: blocked in SYSCALL_REPLY_RECV receive phase.
   ---------------------------------------------------------------------------
   procedure Resume_Receive is
      me      : constant Process.ThreadID  := PerCPUData.getCurrentThread;
      mypid   : constant Process.ProcessID := PerCPUData.getCurrentPID;
      arg0    : constant Unsigned_64       :=
        Process.threadtab (me).kernelStack.interruptFrame.rdi;
      arg4    : constant Unsigned_64       :=
        Process.threadtab (me).kernelStack.interruptFrame.r8;
      arg5    : constant Unsigned_64       :=
        Process.threadtab (me).kernelStack.interruptFrame.r9;
      inRegs  : constant Boolean           :=
        arg0 = EP.Reply_Current_In_Registers or else arg0 = EP.No_Reply_In_Registers;
      outcome : Process.Recv_Outcome;
      from    : Process.ProcessID := Process.NO_PROCESS;
      msg     : Process.Message := Process.NULL_MESSAGE;
      count   : Capability_Transfer.Handle_Count := 0;
      retval  : Unsigned_64 := EP.Nothing;
      ok      : Boolean := True;
      written : Boolean := True;
      page    : System.Address := System.Null_Address;
   begin
      Enter_Continuation;
      CE.Unlink_Receiver_If_Linked (me);
      outcome := Process.threadtab (me).recvOutcome;
      if outcome = Process.Recv_Message then
         from  := Process.threadtab (me).recvExpectedFrom;
         msg   := Process.threadtab (me).recvMsg;
         count := Process.threadtab (me).recvCount;
      end if;

      if Process.threadtab (me).oneWaitTimed then
         Process.Wait_Timers.Disarm (me);
         Process.threadtab (me).oneWaitKind := Process.No_One_Wait;
      end if;
      Process.threadtab (me).recvCapacity := 0;

      if inRegs then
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
      else
         case outcome is
            when Process.Recv_Message =>
               Process.User_Memory.Write_Message (mypid, arg4, msg, ok);
               if arg5 /= 0 then
                  Spinlocks.enterCriticalSection (Process.ipcLocks (me));
                  page := Process.threadtab (me).recvPage;
                  Spinlocks.exitCriticalSection (Process.ipcLocks (me));
                  if page /= System.Null_Address then
                     declare
                        P     : Transfer_Bundles.Reply_Page with Import, Address => page;
                        Words : Capability_Transfer.Word_Array := [others => 0];
                     begin
                        for K in 1 .. count loop
                           Words (K) := Tables.To_Word (P.Handles (K));
                        end loop;
                        Syscall.Handle_Lists.Write_Results
                          (mypid, arg5, count, Words, 0, 0, ABI.Answered, written);
                     end;
                  else
                     Syscall.Handle_Lists.Write_Results
                       (mypid, arg5, 0, [others => 0], 0, 0, ABI.Answered, written);
                  end if;
               end if;
               ok := ok and then written;
               if not ok then
                  CE.End_Undelivered (from, 0);
               end if;
               retval := (if ok then identityWord (from) else EP.Refused);
            when Process.Recv_Notification =>
               retval := EP.Notification_Woken;
            when Process.Recv_Timed_Out =>
               Process.User_Memory.Write_Message (mypid, arg4, Process.NULL_MESSAGE, ok);
               if arg5 /= 0 then
                  Syscall.Handle_Lists.Write_Results
                    (mypid, arg5, 0, [others => 0], 0, 0, ABI.Not_Answered, written);
               end if;
               retval := EP.Nothing;
            when Process.Recv_Ended =>
               retval := EP.Endpoint_Ended;
            when Process.Recv_Refused | Process.Recv_Pending =>
               retval := EP.Refused;
         end case;
      end if;

      Process.threadtab (me).kernelStack.interruptFrame.rax := retval;
      Process.serviceReschedule;
      Process.checkTermination;
   end Resume_Receive;

   ---------------------------------------------------------------------------
   -- 6. Resume_Call: blocked in SYSCALL_CALL or SYSCALL_SEND (SENDING or
   --    WAITINGFORREPLY).
   ---------------------------------------------------------------------------
   procedure Resume_Call is
      me         : constant Process.ThreadID  := PerCPUData.getCurrentThread;
      mypid      : constant Process.ProcessID := PerCPUData.getCurrentPID;
      arg1       : constant Unsigned_64       :=
        Process.threadtab (me).kernelStack.interruptFrame.rsi;
      arg2       : constant Unsigned_64       :=
        Process.threadtab (me).kernelStack.interruptFrame.rdx;
      oneWay     : constant Boolean           := Process.threadtab (me).oneWay;
      inRegs     : constant Boolean           :=
        not oneWay and then arg2 = EP.Call_In_Registers;
      hasList    : constant Boolean           :=
        arg2 /= 0 and then arg2 /= EP.Call_In_Registers;
      met        : Boolean := False;
      answered   : Boolean := False;
      refusal    : Unsigned_64 := 0;
      refusedAt  : Capability_Transfer.Handle_Count := 0;
      replyTag   : Process.MessageTag := Process.NULL_TAG;
      replyMsg   : Process.Message := Process.NULL_MESSAGE;
      xferPage   : System.Address := System.Null_Address;
      listPage   : System.Address := System.Null_Address;
      words      : Capability_Transfer.Word_Array := [others => 0];
      replyCount : Capability_Transfer.Handle_Count := 0;
      listCount  : Capability_Transfer.Handle_Count := 0;
      retval     : Unsigned_64 := 0;
      ok         : Boolean := True;
      written    : Boolean := True;
   begin
      Enter_Continuation;
      if Process.threadtab (me).oneWaitTimed then
         Process.Wait_Timers.Disarm (me);
         Process.threadtab (me).oneWaitKind := Process.No_One_Wait;
      end if;

      Spinlocks.enterCriticalSection (Process.ipcLocks (me));
      Process.threadtab (me).callWaiting := False;
      met       := Process.threadtab (me).callMet;
      answered  := Process.threadtab (me).callAnswered;
      refusal   := Process.threadtab (me).callRefusal;
      refusedAt := Process.threadtab (me).callRefusedAt;
      if answered then
         replyMsg := Process.threadtab (me).replyMsg;
         replyTag := replyMsg.tag;
      else
         replyTag := Process.NULL_TAG;
      end if;
      xferPage := Process.threadtab (me).callTransfer;
      listPage := Process.threadtab (me).callList;
      Process.threadtab (me).callTransfer := System.Null_Address;
      Process.threadtab (me).callList     := System.Null_Address;
      Process.threadtab (me).callEntries  := System.Null_Address;
      Process.threadtab (me).callCount    := 0;
      Spinlocks.exitCriticalSection (Process.ipcLocks (me));

      if xferPage /= System.Null_Address then
         if hasList and then answered then
            declare
               P : Transfer_Bundles.Call_Page with Import, Address => xferPage;
            begin
               replyCount := P.Reply_Count;
               for K in 1 .. replyCount loop
                  words (K) := Tables.To_Word (P.Handles (K));
               end loop;
            end;
         end if;
         Transfer_Bundles.Release (xferPage);
      end if;

      if listPage /= System.Null_Address then
         declare
            L : Syscall.Handle_Lists.List with Import, Address => listPage;
         begin
            listCount := L.Count;
         end;
         Transfer_Bundles.Release (listPage);
      end if;

      if inRegs then
         Process.threadtab (me).kernelStack.interruptFrame.rdi := replyMsg.authorityTag;
         Process.threadtab (me).kernelStack.interruptFrame.rsi := replyMsg.words (0);
         Process.threadtab (me).kernelStack.interruptFrame.rdx := replyMsg.words (1);
         Process.threadtab (me).kernelStack.interruptFrame.r8  := replyMsg.words (2);
         Process.threadtab (me).kernelStack.interruptFrame.r9  := replyMsg.words (3);
         Process.threadtab (me).kernelStack.interruptFrame.r12 :=
           Domain_Identities.To_Word (replyMsg.senderDomain);
         retval := tagToU64 (replyMsg.tag);
      elsif not hasList then
         if oneWay then
            retval := (if Unsigned_64 (replyTag.label) = EP.Taken then EP.Taken
                       elsif replyTag.label = IPC_Labels.REPLY_TIMEOUT then EP.Send_Timed_Out
                       else EP.Not_Delivered);
         else
            if replyTag = Process.NULL_TAG then
               Process.User_Memory.Write_Message (mypid, arg1, Process.NULL_MESSAGE, ok);
            else
               Process.User_Memory.Write_Message (mypid, arg1, replyMsg, ok);
            end if;
            retval := (if ok then tagToU64 (replyTag) else reterr);
         end if;
      else
         if oneWay then
            Process.threadtab (me).replyMsg := Process.NULL_MESSAGE;
            Syscall.Handle_Lists.Write_Results
              (mypid, arg2, 0, words, refusedAt,
               (if met then 0 elsif refusal /= 0 then refusal
                else ABI.Refusal_Word (ABI.Target_Gone)),
               ABI.Not_Answered, written);
            retval := (if met then EP.Taken
                       elsif replyTag.label = IPC_Labels.REPLY_TIMEOUT then EP.Send_Timed_Out
                       else EP.Not_Delivered);
         elsif refusal /= 0 then
            Syscall.Handle_Lists.Write_Results
              (mypid, arg2, 0, words, refusedAt, refusal, ABI.Not_Answered, written);
            retval := tagToU64 (Process.NULL_TAG);
         elsif not answered then
            Syscall.Handle_Lists.Write_Results
              (mypid, arg2, 0, words, 0,
               ABI.Refusal_Word (ABI.Target_Gone), ABI.Not_Answered, written);
            retval := tagToU64 (Process.NULL_TAG);
         else
            Syscall.Handle_Lists.Write_Results
              (mypid, arg2, replyCount, words, 0,
               (if met or else listCount = 0 then 0
                else ABI.Refusal_Word (ABI.Not_Accepted)),
               ABI.Answered, written);
            Process.User_Memory.Write_Message (mypid, arg1, replyMsg, ok);
            Process.threadtab (me).replyMsg := Process.NULL_MESSAGE;
            retval := (if ok and then written then tagToU64 (replyTag) else reterr);
         end if;
      end if;

      Process.threadtab (me).kernelStack.interruptFrame.rax := retval;
      Process.serviceReschedule;
      Process.checkTermination;
   end Resume_Call;

   ---------------------------------------------------------------------------
   -- Wire_User_Thread: re-point a live user thread's SavedState context into
   -- Kernel B's stackless continuation stub + interruptReturn.
   ---------------------------------------------------------------------------
   procedure Wire_User_Thread (Thr : in out Process.Thread) is
      Target_RIP : System.Address := Resume_Ready'Address;
   begin
      case Thr.state is
         when Process.READY | Process.RUNNING =>
            Target_RIP := Resume_Ready'Address;
         when Process.SUSPENDED =>
            if Thr.frozenByDomain then
               Target_RIP := Resume_Ready'Address;
            elsif Process.proctab (Thr.process).launch = Process_Launch.Unstarted
              or else Process.proctab (Thr.process).launch = Process_Launch.Arguments_Installed
            then
               Target_RIP := Process.start'Address;
            else
               Target_RIP := Resume_Ready'Address;
            end if;
         when Process.SLEEPING =>
            Target_RIP := Resume_Sleep'Address;
         when Process.FUTEXWAITING =>
            Target_RIP := Resume_Wait_One'Address;
         when Process.RECEIVING =>
            if Thr.waitActivityOnly then
               Target_RIP := Resume_Wait_Activity'Address;
            else
               Target_RIP := Resume_Receive'Address;
            end if;
         when Process.SENDING | Process.WAITINGFORREPLY =>
            Target_RIP := Resume_Call'Address;
         when others =>
            Target_RIP := Resume_Ready'Address;
      end case;

      Thr.kernelStack.canary        := Process.KSTACK_CANARY;
      Thr.kernelStack.context       := (rip => Target_RIP, others => 0);
      Thr.kernelStack.returnAddress := Interrupt_Return_Sym'Address;
      Thr.context                   := Thr.kernelStack.context'Address;
   end Wire_User_Thread;

end Hotswap_Continuations;
