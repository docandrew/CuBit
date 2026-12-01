pragma Ada_2022;

package body Saved_Reply_Timer with SPARK_Mode is

   procedure Answer_Caller (S : in out State; Target_Round : Call_Round; Mode : Breakage) is
   begin
      if Target_Round = 0 then
         return;
      end if;
      if S.C_Call_Waiting and then S.C_Round = Target_Round then
         if S.C_Reaped then
            --  Under Process.lock(6), a reaped caller is NEVER readied.
            S.C_Call_Waiting := False;
         else
            S.C_Call_Waiting := False;
            S.C_Phase := C_Done;
            if S.C_Answers < Count'Last then
               S.C_Answers := S.C_Answers + 1;
            end if;
            --  Disarm any still-armed timer (if already popped, Timeout_Check_Ipc
            --  will check waitToken / callWaiting and ignore it).
            S.Timer_Armed := False;
         end if;
      elsif Mode = Stale_Timer_Poisons_Next
        and then S.C_Call_Waiting and then S.C_Round /= Target_Round
      then
         S.C_Bad_Wake := True;
      end if;
   end Answer_Caller;

   procedure Do_Start_Call (S : in out State; Deadlines : Boolean) is
   begin
      S.C_Round := 1;
      S.C_Call_Waiting := False;
      if S.R_Table_Cleaned then
         --  Endpoint already ended: Call returns Ended immediately.
         S.C_Phase := C_Done;
         S.C_Answers := 1;
      else
         S.C_Phase := C_Queued;
         S.C_Answers := 0;
         if Deadlines then
            S.Timer_Armed := True;
            S.Timer_Token := 1;
         end if;
      end if;
   end Do_Start_Call;

   procedure Do_Start_Second_Call (S : in out State; Deadlines : Boolean) is
   begin
      S.C_Round := 2;
      S.C_Call_Waiting := False;
      if S.R_Table_Cleaned then
         S.C_Phase := C_Done;
         S.C_Answers := 1;
      else
         S.C_Phase := C_Queued;
         S.C_Answers := 0;
         if Deadlines and then not S.Timer_Popped then
            S.Timer_Armed := True;
            S.Timer_Token := 2;
         end if;
      end if;
   end Do_Start_Second_Call;

   procedure Do_Meet (S : in out State) is
   begin
      S.C_Phase := C_Awaiting;
      S.C_Call_Waiting := True;
      S.R_Phase := R_Serving;
      S.R_Slot := S.C_Round;
   end Do_Meet;

   procedure Do_Reply_Direct (S : in out State; Mode : Breakage) is
      Target : constant Call_Round := S.R_Slot;
   begin
      --  Under C.ipcLock(3b): clear R.Slot inside the hold and answer C.
      S.R_Slot := 0;
      Answer_Caller (S, Target, Mode);
      S.R_Phase := R_Done;
   end Do_Reply_Direct;

   procedure Do_Save_Reply (S : in out State) is
   begin
      --  Under R.table(4) (CLI held): insert CAP_REPLY and clear R.Slot.
      S.R_Saved := S.R_Slot;
      S.R_Slot := 0;
   end Do_Save_Reply;

   procedure Do_Send_Saved_Peek (S : in out State; Mode : Breakage) is
   begin
      S.R_Peeked := S.R_Saved;
      if Mode = Saved_Drop_Before_Lock then
         --  Broken: dropped during peek before taking C.ipcLock(3b).
         S.R_Saved := 0;
      end if;
      S.R_Phase := R_Peek_Send;
   end Do_Send_Saved_Peek;

   procedure Do_Send_Saved_Commit (S : in out State; Mode : Breakage) is
      Target : constant Call_Round := S.R_Peeked;
   begin
      if Mode = Saved_Drop_Before_Lock then
         if Target /= 0 then
            Answer_Caller (S, Target, Mode);
         end if;
      elsif S.R_Saved = Target and then Target /= 0 then
         --  Recheck & drop inside C.ipcLock(3b) -> R.table(4).
         S.R_Saved := 0;
         Answer_Caller (S, Target, Mode);
      end if;
      S.R_Peeked := 0;
      S.R_Phase := (if S.R_Slot /= 0 then R_Serving else R_Done);
   end Do_Send_Saved_Commit;

   procedure Do_Close_Saved_Peek (S : in out State; Mode : Breakage) is
   begin
      S.R_Peeked := S.R_Saved;
      if Mode = Saved_Drop_Before_Lock then
         S.R_Saved := 0;
      end if;
      S.R_Phase := R_Peek_Close;
   end Do_Close_Saved_Peek;

   procedure Do_Close_Saved_Commit (S : in out State; Mode : Breakage) is
      Target : constant Call_Round := S.R_Peeked;
   begin
      if Mode = Saved_Drop_Before_Lock then
         if Target /= 0 then
            Answer_Caller (S, Target, Mode);
         end if;
      elsif S.R_Saved = Target and then Target /= 0 then
         S.R_Saved := 0;
         Answer_Caller (S, Target, Mode);
      end if;
      S.R_Peeked := 0;
      S.R_Phase := (if S.R_Slot /= 0 then R_Serving else R_Done);
   end Do_Close_Saved_Commit;

   procedure Do_Displace_Begin (S : in out State; Mode : Breakage) is
   begin
      if Mode = Displace_Clear_Outside_Lock then
         --  Broken: clears R.Slot before acquiring C.ipcLock(3b).
         S.R_Peeked := S.R_Slot;
         S.R_Slot := 0;
      end if;
      S.R_Phase := R_Displacing;
   end Do_Displace_Begin;

   procedure Do_Displace_Finish (S : in out State; Mode : Breakage) is
      Target : constant Call_Round :=
        (if Mode = Displace_Clear_Outside_Lock then S.R_Peeked else S.R_Slot);
   begin
      if Mode = Displace_Clear_Outside_Lock then
         S.R_Peeked := 0;
      else
         S.R_Slot := 0;
      end if;
      if Target /= 0 then
         Answer_Caller (S, Target, Mode);
      end if;
      S.R_Phase := R_Done;
   end Do_Displace_Finish;

   procedure Do_Pop_Timer (S : in out State) is
   begin
      S.Timer_Armed := False;
      S.Timer_Popped := True;
   end Do_Pop_Timer;

   procedure Do_Timeout_Check_E (S : in out State; Mode : Breakage) is
      Tok : constant Call_Round := S.Timer_Token;
   begin
      S.Timer_Popped := False;
      if S.C_Round = Tok then
         if not S.C_Reaped then
            S.C_Phase := C_Done;
            if S.C_Answers < Count'Last then
               S.C_Answers := S.C_Answers + 1;
            end if;
         end if;
      elsif Mode = Stale_Timer_Poisons_Next then
         --  Broken: ignores waitToken and times out round 2 with round 1's timer.
         S.C_Bad_Wake := True;
      end if;
   end Do_Timeout_Check_E;

   procedure Do_Timeout_Check_Ipc (S : in out State; Mode : Breakage) is
      Tok : constant Call_Round := S.Timer_Token;
   begin
      S.Timer_Popped := False;
      if Mode = Expire_Drops_Awaiting and then S.C_Call_Waiting and then S.C_Round = Tok then
         --  Broken: dropped popped timer without falling through to C.ipcLock(3b).
         S.C_Bad_Wake := True;
      elsif Tok /= 0 then
         Answer_Caller (S, Tok, Mode);
      end if;
   end Do_Timeout_Check_Ipc;

   procedure Do_Kill_Caller (S : in out State) is
   begin
      S.C_Killed := True;
   end Do_Kill_Caller;

   procedure Do_Reap_Caller (S : in out State) is
   begin
      S.C_Reaped := True;
      if S.C_Phase in C_Queued | C_Awaiting then
         S.C_Phase := C_Gone;
      end if;
      S.C_Call_Waiting := False;
      S.Timer_Armed := False;
   end Do_Reap_Caller;

   procedure Do_Kill_Receiver (S : in out State) is
   begin
      S.R_Killed := True;
      S.R_Phase := R_Gone;
      S.R_Peeked := 0;
   end Do_Kill_Receiver;

   procedure Do_Clean_R_Slot (S : in out State; Mode : Breakage) is
      Target : constant Call_Round := S.R_Slot;
   begin
      if Target /= 0 then
         S.R_Slot := 0;
         Answer_Caller (S, Target, Mode);
      end if;
      S.R_Slot_Cleaned := True;
   end Do_Clean_R_Slot;

   procedure Do_Clean_R_Table (S : in out State; Mode : Breakage) is
      Target : constant Call_Round := S.R_Saved;
   begin
      if Target /= 0 then
         S.R_Saved := 0;
         Answer_Caller (S, Target, Mode);
      end if;
      --  Release_Held also ends E and drains a queued caller.
      if S.C_Phase = C_Queued and then not S.C_Reaped then
         S.C_Phase := C_Done;
         if S.C_Answers < Count'Last then
            S.C_Answers := S.C_Answers + 1;
         end if;
         S.Timer_Armed := False;
      end if;
      S.R_Table_Cleaned := True;
   end Do_Clean_R_Table;

   procedure Step (S : in out State; A : Action; Mode : Breakage; Deadlines : Boolean) is
   begin
      case A is
         when Start_Call         => Do_Start_Call (S, Deadlines);
         when Start_Second_Call  => Do_Start_Second_Call (S, Deadlines);
         when Meet               => Do_Meet (S);
         when Reply_Direct       => Do_Reply_Direct (S, Mode);
         when Save_Reply         => Do_Save_Reply (S);
         when Send_Saved_Peek    => Do_Send_Saved_Peek (S, Mode);
         when Send_Saved_Commit  => Do_Send_Saved_Commit (S, Mode);
         when Close_Saved_Peek   => Do_Close_Saved_Peek (S, Mode);
         when Close_Saved_Commit => Do_Close_Saved_Commit (S, Mode);
         when Displace_Begin     => Do_Displace_Begin (S, Mode);
         when Displace_Finish    => Do_Displace_Finish (S, Mode);
         when Pop_Timer          => Do_Pop_Timer (S);
         when Timeout_Check_E    => Do_Timeout_Check_E (S, Mode);
         when Timeout_Check_Ipc  => Do_Timeout_Check_Ipc (S, Mode);
         when Kill_Caller        => Do_Kill_Caller (S);
         when Reap_Caller        => Do_Reap_Caller (S);
         when Kill_Receiver      => Do_Kill_Receiver (S);
         when Clean_R_Slot       => Do_Clean_R_Slot (S, Mode);
         when Clean_R_Table      => Do_Clean_R_Table (S, Mode);
      end case;
   end Step;

end Saved_Reply_Timer;
