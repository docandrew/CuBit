pragma Ada_2022;

package body Created_Meet with SPARK_Mode is

   procedure Answer (S : in out State; K : Caller_Index; Mode : Breakage) is
   begin
      if S.C (K).Phase in C_Queued | C_Awaiting then
         if S.C (K).Reaped then
            if Mode = Ready_Reaped_Caller then
               S.C (K).Ready_While_Reaped := True;
            end if;
            S.C (K).Phase := C_Gone;
         else
            S.C (K).Phase := C_Done;
            if S.C (K).Answers < Count'Last then
               S.C (K).Answers := S.C (K).Answers + 1;
            end if;
         end if;
      end if;
   end Answer;

   procedure Do_Call (S : in out State; K : Caller_Index; Mode : Breakage) is
   begin
      if S.Ended then
         S.C (K).Phase := C_Done;
         if S.C (K).Answers < Count'Last then
            S.C (K).Answers := S.C (K).Answers + 1;
         end if;
      elsif Mode = Split_Join and then not Any_Receiver_In_E (S) then
         S.C (K).Phase := C_Checked;
      else
         S.Holder := K;
         S.C (K).Phase := C_Scanning;
      end if;
   end Do_Call;

   procedure Do_Scan_Skip (S : in out State; J : Receiver_Index) is
   begin
      if S.R_Killed then
         S.R (J).Phase := R_Gone;
      else
         --  R_Bound_Woken detached by caller while holding E(3).
         S.R (J).Phase := R_Done;
         S.R (J).Bound_Pending := False;
      end if;
   end Do_Scan_Skip;

   procedure Do_Scan_Pick (S : in out State; K : Caller_Index; J : Receiver_Index; Mode : Breakage) is
   begin
      if S.R (J).Phase = R_Bound_Woken then
         --  Ring_No_Claim: picked a receiver already woken by Bound_Ring.
         S.R (J).Double_Delivered := True;
      end if;
      S.R (J).Phase := R_Picked;
      S.C (K).Phase := C_In_Meet;
      S.C (K).Partner := J;
      if Mode = Install_Outside_Hold then
         S.Holder := No_Caller;
      end if;
   end Do_Scan_Pick;

   procedure Do_Scan_Join (S : in out State; K : Caller_Index) is
   begin
      S.C (K).Phase := C_Queued;
      S.Holder := No_Caller;
   end Do_Scan_Join;

   procedure Do_Join (S : in out State; K : Caller_Index) is
   begin
      if S.Ended then
         S.C (K).Phase := C_Done;
         if S.C (K).Answers < Count'Last then
            S.C (K).Answers := S.C (K).Answers + 1;
         end if;
      else
         S.C (K).Phase := C_Queued;
      end if;
   end Do_Join;

   procedure Do_Meet_Install (S : in out State; K : Caller_Index; Mode : Breakage) is
      pragma Unreferenced (Mode);
      P : constant Receiver_Or_None := S.C (K).Partner;
   begin
      if P = No_Receiver then
         return;
      end if;
      S.C (K).Partner := No_Receiver;
      if S.Holder = K then
         S.Holder := No_Caller;
      end if;
      --  Install CAP_REPLY into R.Slot inside the pick's E(3) hold (before
      --  Process.lock(6)). If R was killed during MEETING, cleanThread's
      --  Wait_Pass serializes behind E(3) so Slot_Pass will see R.Slot = K
      --  and answer C with REPLY_ENDED. Slot_First / Install_Outside_Hold
      --  break this by running Slot_Pass before this install.
      S.R (P).Slot := K;
      S.R (P).Phase := R_Serving;
      S.R (P).Bound_Pending := False;
      S.C (K).Held_At := P;
      S.C (K).Phase := C_Awaiting;
   end Do_Meet_Install;

   procedure Do_Meet_Refuse (S : in out State; K : Caller_Index; Mode : Breakage) is
      P : constant Receiver_Or_None := S.C (K).Partner;
   begin
      if P = No_Receiver then
         return;
      end if;
      S.C (K).Partner := No_Receiver;
      S.Holder := No_Caller;
      --  Caller's call is refused immediately.
      S.C (K).Phase := C_Done;
      if S.C (K).Answers < Count'Last then
         S.C (K).Answers := S.C (K).Answers + 1;
      end if;
      --  Rollback R from MEETING under E(3) -> Process.lock(6).
      if S.R_Killed then
         S.R (P).Phase := R_Gone;
         S.R (P).Bound_Pending := False;
      elsif Mode /= Rollback_Drops_Ring and then S.R (P).Bound_Pending then
         --  Ring arrived during MEETING: wake R instead of re-blocking!
         S.R (P).Phase := R_Done;
         S.R (P).Bound_Pending := False;
      else
         --  Re-insert R into E.Receivers as R_Queued (broken if Bound_Pending!).
         S.R (P).Phase := R_Queued;
      end if;
   end Do_Meet_Refuse;

   procedure Do_Receive (S : in out State; J : Receiver_Index) is
   begin
      if S.Ended or else S.R (J).Bound_Pending then
         S.R (J).Phase := R_Done;
         S.R (J).Bound_Pending := False;
      else
         S.R (J).Phase := R_Queued;
      end if;
   end Do_Receive;

   procedure Do_Receive_Take (S : in out State; K : Caller_Index; J : Receiver_Index) is
   begin
      S.R (J).Slot := K;
      S.R (J).Phase := R_Serving;
      S.R (J).Bound_Pending := False;
      S.C (K).Held_At := J;
      S.C (K).Phase := C_Awaiting;
   end Do_Receive_Take;

   procedure Do_Bound_Ring (S : in out State; J : Receiver_Index) is
   begin
      --  Process.lock(6) ONLY: set Bound_Pending; wake if RECEIVING (R_Queued).
      S.R (J).Bound_Pending := True;
      if S.R (J).Phase = R_Queued then
         S.R (J).Phase := R_Bound_Woken;
      end if;
   end Do_Bound_Ring;

   procedure Do_Bound_Detach (S : in out State; J : Receiver_Index) is
   begin
      S.R (J).Phase := R_Done;
      S.R (J).Bound_Pending := False;
   end Do_Bound_Detach;

   procedure Do_Reply (S : in out State; J : Receiver_Index; Mode : Breakage) is
      K : constant Caller_Or_None := S.R (J).Slot;
   begin
      S.R (J).Slot := No_Caller;
      if K /= No_Caller then
         Answer (S, K, Mode);
      end if;
      S.R (J).Phase := R_Done;
   end Do_Reply;

   procedure Do_Expire_Caller (S : in out State; K : Caller_Index; Mode : Breakage) is
   begin
      Answer (S, K, Mode);
   end Do_Expire_Caller;

   procedure Do_Expire_Receiver (S : in out State; J : Receiver_Index) is
   begin
      S.R (J).Phase := R_Done;
      S.R (J).Bound_Pending := False;
   end Do_Expire_Receiver;

   procedure Do_Close (S : in out State) is
   begin
      S.Ended := True;
   end Do_Close;

   procedure Do_Drain_Caller (S : in out State; K : Caller_Index; Mode : Breakage) is
   begin
      Answer (S, K, Mode);
   end Do_Drain_Caller;

   procedure Do_Drain_Receiver (S : in out State; J : Receiver_Index) is
   begin
      if S.R_Killed then
         S.R (J).Phase := R_Gone;
      else
         S.R (J).Phase := R_Done;
      end if;
      S.R (J).Bound_Pending := False;
   end Do_Drain_Receiver;

   procedure Do_Release_Id (S : in out State) is
   begin
      S.Id_Released := True;
   end Do_Release_Id;

   procedure Do_Kill_Receivers (S : in out State) is
   begin
      S.R_Killed := True;
   end Do_Kill_Receivers;

   procedure Do_Clean_Receiver (S : in out State; J : Receiver_Index; Mode : Breakage) is
      P : constant Pass := Next_Pass (S.R (J), Mode);
      K : Caller_Or_None;
   begin
      case P is
         when Wait_Pass =>
            if In_E_Receivers (S.R (J)) then
               S.R (J).Phase := R_Gone;
               S.R (J).Bound_Pending := False;
            end if;
            S.R (J).Wait_Cleaned := True;
         when Slot_Pass =>
            K := S.R (J).Slot;
            S.R (J).Slot := No_Caller;
            if K /= No_Caller then
               Answer (S, K, Mode);
            end if;
            if S.R (J).Phase = R_Serving then
               S.R (J).Phase := R_Gone;
            end if;
            S.R (J).Slot_Cleaned := True;
         when No_Pass =>
            null;
      end case;
   end Do_Clean_Receiver;

   procedure Do_Release_Pass (S : in out State) is
   begin
      S.Released := True;
      S.Ended := True;
   end Do_Release_Pass;

   procedure Do_Kill_Caller (S : in out State; K : Caller_Index) is
   begin
      S.C (K).Killed := True;
   end Do_Kill_Caller;

   procedure Do_Reap_Caller (S : in out State; K : Caller_Index) is
   begin
      S.C (K).Reaped := True;
      if S.C (K).Phase = C_Awaiting then
         S.C (K).Phase := C_Gone;
      end if;
   end Do_Reap_Caller;

   procedure Do_Clean_Caller (S : in out State; K : Caller_Index; Mode : Breakage) is
   begin
      if Mode /= No_Caller_Cancel and then S.C (K).Phase = C_Queued then
         S.C (K).Phase := C_Gone;
      end if;
      S.C (K).Cleaned := True;
   end Do_Clean_Caller;

   procedure Step (S : in out State; M : Move; Mode : Breakage; Deadlines : Boolean) is
      pragma Unreferenced (Deadlines);
   begin
      case M.Kind is
         when Call            => Do_Call (S, M.K, Mode);
         when Scan_Skip       => Do_Scan_Skip (S, M.J);
         when Scan_Pick       => Do_Scan_Pick (S, M.K, M.J, Mode);
         when Scan_Join       => Do_Scan_Join (S, M.K);
         when Join            => Do_Join (S, M.K);
         when Meet_Install    => Do_Meet_Install (S, M.K, Mode);
         when Meet_Refuse     => Do_Meet_Refuse (S, M.K, Mode);
         when Receive         => Do_Receive (S, M.J);
         when Receive_Take    => Do_Receive_Take (S, M.K, M.J);
         when Bound_Ring      => Do_Bound_Ring (S, M.J);
         when Bound_Detach    => Do_Bound_Detach (S, M.J);
         when Reply           => Do_Reply (S, M.J, Mode);
         when Expire_Caller   => Do_Expire_Caller (S, M.K, Mode);
         when Expire_Receiver => Do_Expire_Receiver (S, M.J);
         when Close           => Do_Close (S);
         when Drain_Caller    => Do_Drain_Caller (S, M.K, Mode);
         when Drain_Receiver  => Do_Drain_Receiver (S, M.J);
         when Release_Id      => Do_Release_Id (S);
         when Kill_Receivers  => Do_Kill_Receivers (S);
         when Clean_Receiver  => Do_Clean_Receiver (S, M.J, Mode);
         when Release_Pass    => Do_Release_Pass (S);
         when Kill_Caller     => Do_Kill_Caller (S, M.K);
         when Reap_Caller     => Do_Reap_Caller (S, M.K);
         when Clean_Caller    => Do_Clean_Caller (S, M.K, Mode);
      end case;
   end Step;

end Created_Meet;
