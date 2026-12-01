------------------------------------------------------------------------------
--  Deterministic typed-input publication and recovery regression.
------------------------------------------------------------------------------
with CuBit.Console_Route;
with CuBit.Waits;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements;

with CuBit.Channel_Protocol;
with CuBit.Channels;
with CuBit.Input; use CuBit.Input;
with CuBit.Input_Rings;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.Services;
with Startup;

procedure Main is
   use ASCII;
   package IR renames CuBit.Input_Rings;

   pointerConsumer  : Process_ID := No_Process;
   keyboardConsumer : Process_ID := No_Process;
   desktopConsumer  : Process_ID := No_Process;
   Desktop_Input    : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Pointer_Channel  : CuBit.Channels.Channel;
   Keyboard_Channel : CuBit.Channels.Channel;
   Pointer_Ring     : IR.Channels.Producer;
   Keyboard_Ring    : IR.Channels.Producer;
   pointerSequence  : Source_Sequence := 0;
   keyboardSequence : Source_Sequence := 0;
   ignored          : Unsigned_64;
   passed           : Boolean := True;
   resyncReports    : Natural := 0;

   function Address_Of (Base : Unsigned_64) return System.Address is
     (System.Storage_Elements.To_Address (System.Storage_Elements.Integer_Address (Base)));

   function Pack_Signed_12 (value : Integer) return Unsigned_64 is
     (Unsigned_64 (value mod 4096) and 16#FFF#);

   procedure Publish
     (Chan   : CuBit.Channels.Channel;
      Ring   : in out IR.Channels.Producer;
      report : Source_Report)
   is
      pending : Source_Report := report;
      Msg     : Message;
      Words   : Report_Words;
      Pushed, Need_Ring : Boolean := False;
      Sig_Res : CuBit.Channels.Signal_Result;
   begin
      for attempt in 1 .. 100 loop
         Msg := Encode (pending);
         Words := (Sequence => Msg.words (0), Header => Msg.words (1),
                   Payload  => Msg.words (2), Snapshot => Msg.words (3));
         IR.Channels.Push (Ring, Words, Pushed, Need_Ring);
         if Pushed then
            if Need_Ring then
               CuBit.Channels.Signal (Chan, Sync => False, Result => Sig_Res, Urgent => True);
            end if;
            if pending.flags (RESYNCHRONIZE) then
               resyncReports := resyncReports + 1;
            end if;
            return;
         end if;
         pending.flags (RESYNCHRONIZE) := True;
         ignored := CuBit.Waits.Sleep_For (1);
      end loop;
      passed := False;
   end Publish;

   procedure Publish_Pointer
     (dx, dy  : Integer;
      buttons : Unsigned_64;
      resync  : Boolean := False)
   is
      packed : constant Unsigned_64 :=
        (buttons and 16#FF#) or
        Shift_Left (Pack_Signed_12 (dx), 8) or
        Shift_Left (Pack_Signed_12 (dy), 20);
   begin
      pointerSequence := Next_Sequence (pointerSequence);
      Publish
        (Pointer_Channel, Pointer_Ring,
         (sourceIdentity => 0,
          sequence => pointerSequence,
          generation => 1,
          device => RELATIVE_POINTER,
          delivery => ACCUMULABLE_DISPLACEMENT,
          flags => (RESYNCHRONIZE => resync),
          payload => packed,
          snapshot => buttons));
   end Publish_Pointer;

   procedure Publish_Key (scancode : Unsigned_8) is
   begin
      keyboardSequence := Next_Sequence (keyboardSequence);
      Publish
        (Keyboard_Channel, Keyboard_Ring,
         (sourceIdentity => 0,
          sequence => keyboardSequence,
          generation => 1,
          device => KEYBOARD,
          delivery => ORDERED_TRANSITION,
          flags => NO_REPORT_FLAGS,
          payload => Unsigned_64 (scancode),
          snapshot => 0));
   end Publish_Key;

begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("input-stress: waiting for input consumers" & LF);
   for attempt in 1 .. 200 loop
      pointerConsumer :=
        Registered_Driver (DRIVER_MOUSE);
      keyboardConsumer :=
        Registered_Driver (DRIVER_KEYBOARD);
      desktopConsumer :=
        Registered_Driver (DRIVER_DESKTOP);
      exit when desktopConsumer /= No_Process and then
        pointerConsumer = desktopConsumer and then
        keyboardConsumer = desktopConsumer;
      ignored := CuBit.Waits.Sleep_For (10);
   end loop;

   if desktopConsumer = No_Process or else
      pointerConsumer /= desktopConsumer or else
      keyboardConsumer /= desktopConsumer
   then
      debugPrint ("input-stress: consumers unavailable FAIL" & LF);
      passed := False;
   else
      declare
         use type CuBit.Channels.Introduction_Result, CuBit.Channels.Open_Result;
         Introduced : CuBit.Channels.Introduction_Result;
         Opened_P, Opened_K : CuBit.Channels.Open_Result;
         Refusal    : CuBit.Channel_Protocol.Open_Refusal;
      begin
         CuBit.Channels.Introduce
           (CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr),
            IR.Contract, Desktop_Input, Introduced, Refusal,
            Deadline => Deadline_After (5_000));
         if Introduced = CuBit.Channels.Introduced then
            CuBit.Channels.Open
              (Desktop_Input, IR.Contract, CuBit.Channels.Producing, Pointer_Channel, Opened_P, Refusal,
               Deadline => Deadline_After (5_000));
            CuBit.Channels.Open
              (Desktop_Input, IR.Contract, CuBit.Channels.Producing, Keyboard_Channel, Opened_K, Refusal,
               Deadline => Deadline_After (5_000));
            if Opened_P = CuBit.Channels.Opened and then Opened_K = CuBit.Channels.Opened then
               IR.Channels.Attach_Producer
                 (Pointer_Ring, Address_Of (Pointer_Channel.Own_Base), Address_Of (Pointer_Channel.Peer_Base));
               IR.Channels.Attach_Producer
                 (Keyboard_Ring, Address_Of (Keyboard_Channel.Own_Base), Address_Of (Keyboard_Channel.Peer_Base));
            else
               passed := False;
            end if;
         else
            passed := False;
         end if;
      end;
      --  Let the optional Workbench acceptance client finish opening. The
      --  stream assertions do not depend on it, but the headless profile also
      --  verifies that ordinary motion over a rich editor does not trigger a
      --  client repaint for every report.
      ignored := CuBit.Waits.Sleep_For (500);

      --  Move from desktop's deterministic boot position into the center of
      --  the Workbench source editor before exercising the paced stream.
      Publish_Pointer (320, -220, 0);
      ignored := CuBit.Waits.Sleep_For (10);

      --  A paced motion stream should remain continuous under admitted load.
      for sample in 1 .. 128 loop
         Publish_Pointer (1, (if sample mod 2 = 0 then 1 else -1), 0);
         ignored := CuBit.Waits.Sleep_For (1);
      end loop;

      Publish_Pointer (0, 0, 1);
      Publish_Pointer (0, 0, 0);

      --  Deliberately skip one source sequence. The following state-bearing
      --  report must be accepted as an explicit resynchronization boundary.
      pointerSequence := Next_Sequence (pointerSequence);
      Publish_Pointer (1, 0, 0, resync => True);

      Publish_Key (16#1E#);  -- A down
      Publish_Key (16#9E#);  -- A up

      --  Wake desktop after its one-second telemetry window so the headless
      --  gate can observe the accumulated continuity/rejection counters.
      ignored := CuBit.Waits.Sleep_For (1_200);
      Publish_Pointer (0, 0, 0);
   end if;

   if passed then
      debugPrint ("input-stress: resync reports" & resyncReports'Image & LF);
      debugPrint ("input-stress: publication and recovery PASS" & LF);
   else
      debugPrint ("input-stress: publication and recovery FAIL" & LF);
   end if;

   loop
      ignored := CuBit.Waits.Sleep_For (1_000);
   end loop;
end Main;
