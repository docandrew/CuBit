------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles.Devices;
with CuBit.Handles.Notifications;
with CuBit.Monotonic;
with CuBit.Threads;

package body Display_Flip_Worker is
   package N renames CuBit.Handles.Notifications;
   use type N.ABI.Outcome;

   GPU_Target    : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Urgency_Auth  : CuBit.Handles.Scheduling := CuBit.Handles.No_Scheduling;
   Work_Notif    : N.Waitable := N.No_Waitable;
   Work_Waker    : N.Waker := N.No_Waker;
   Done_Notif    : N.Waitable := N.No_Waitable;
   Done_Waker    : N.Waker := N.No_Waker;
   Main_Waker    : N.Waker := N.No_Waker;

   Worker_Ready  : Boolean := False;
   Busy_Flag     : Boolean := False;

   Job_Request   : Message := NULL_MESSAGE with Volatile;
   Job_Deadline  : Unsigned_64 := 0 with Volatile;
   Job_Pending   : Boolean := False with Atomic;
   Job_Completed : Boolean := False with Atomic;
   Stop_Flag     : Boolean := False with Atomic;

   Result_Tag    : MessageTag := NULL_TAG with Volatile;
   Result_Reply  : Message := NULL_MESSAGE with Volatile;

   procedure Worker_Loop (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
      Local_Msg : Message;
      Local_Deadline : Unsigned_64;
      Local_Tag : MessageTag;
   begin
      if CuBit.Handles.Valid (Urgency_Auth) then
         --  Admit the flip worker into the real-time band under display.svc's
         --  scheduling grant (550 / 8333 us = 6.6% share, covered by 750/4167)
         --  so it lends urgency to GPU Present calls and wakes ahead of CPU
         --  load when vblank latches complete.
         Ignored := CuBit.Handles.Devices.Reserve_Realtime
           (Period_Us => 8_333,
            Budget_Us => 550,
            Flags     => 0,
            Authority => Urgency_Auth);
      end if;
      loop
         Ignored := N.Wait (Work_Notif, N.Forever);
         exit when Stop_Flag;
         if Job_Pending then
            Local_Msg := Job_Request;
            Local_Deadline := Job_Deadline;
            Job_Pending := False;
            Local_Tag := capCall (GPU_Target, Local_Msg, Deadline_After (Local_Deadline));
            Result_Tag := Local_Tag;
            Result_Reply := Local_Msg;
            Job_Completed := True;
            if N.Valid (Main_Waker) then
               Ignored := N.Wake (Main_Waker);
            end if;
            if N.Valid (Done_Waker) then
               Ignored := N.Wake (Done_Waker);
            end if;
         end if;
      end loop;
   end Worker_Loop;

   procedure Start
     (Self_Process : CuBit.Handles.Process;
      GPU_Endpoint : CuBit.Handles.Endpoint;
      Urgency      : CuBit.Handles.Scheduling := CuBit.Handles.No_Scheduling)
   is
      Started : Boolean := False;
   begin
      if Worker_Ready or else not CuBit.Handles.Valid (GPU_Endpoint) then
         return;
      end if;
      GPU_Target := GPU_Endpoint;
      Urgency_Auth := Urgency;
      if N.Create (Self_Process, Work_Notif) /= N.ABI.Ok
        or else N.Mint_Waker (Work_Notif, 1, Grant => False, Result => Work_Waker) /= N.ABI.Ok
        or else N.Create (Self_Process, Done_Notif) /= N.ABI.Ok
        or else N.Mint_Waker (Done_Notif, 1, Grant => False, Result => Done_Waker) /= N.ABI.Ok
        or else N.Mint_Thread_Waker (N.Self_Root_Badge, Grant => False, Result => Main_Waker) /= N.ABI.Ok
      then
         return;
      end if;
      CuBit.Threads.Start (Worker_Loop'Access, 0, Started);
      Worker_Ready := Started;
   end Start;

   function Ready return Boolean is (Worker_Ready);

   function Busy return Boolean is (Busy_Flag);

   function Completed return Boolean is (Busy_Flag and then Job_Completed);

   procedure Submit (Request : Message; Deadline_Ms : Unsigned_64) is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      --  Drain any stale wake on Done_Notif before posting a new flip.
      Ignored := N.Wait (Done_Notif, N.Now);
      Job_Completed := False;
      Job_Request := Request;
      Job_Deadline := Deadline_Ms;
      Busy_Flag := True;
      Job_Pending := True;
      Ignored := N.Wake (Work_Waker);
   end Submit;

   procedure Take (Tag : out MessageTag; Reply : out Message) is
   begin
      Tag := Result_Tag;
      Reply := Result_Reply;
      Job_Completed := False;
      Busy_Flag := False;
   end Take;

   procedure Wait_Done (Timeout_Ms : Unsigned_64 := 0) is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
      Deadline_Us : Unsigned_64;
      Now_Us : Unsigned_64;
   begin
      if Timeout_Ms = 0 then
         while Busy_Flag and then not Job_Completed loop
            Ignored := N.Wait (Done_Notif, N.Forever);
         end loop;
         return;
      end if;
      Deadline_Us := CuBit.Monotonic.Microseconds + Timeout_Ms * 1_000;
      while Busy_Flag and then not Job_Completed loop
         Now_Us := CuBit.Monotonic.Microseconds;
         exit when Now_Us >= Deadline_Us;
         Ignored := N.Wait (Done_Notif, Deadline_Us);
      end loop;
   end Wait_Done;

   procedure Stop is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      if not Worker_Ready then
         return;
      end if;
      Stop_Flag := True;
      if N.Valid (Work_Waker) then
         Ignored := N.Wake (Work_Waker);
      end if;
      Worker_Ready := False;
   end Stop;
end Display_Flip_Worker;
