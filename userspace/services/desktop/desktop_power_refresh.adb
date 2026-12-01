pragma Ada_2022;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Notifications;
with CuBit.Handles.Startup;
with CuBit.Messages;
with CuBit.Startup_Tables;
with Desktop_Endpoints;
with Desktop_Status_Machines;

package body Desktop_Power_Refresh is
   use Interfaces;
   use CuBit.Messages;
   package HIPC renames CuBit.Handles.IPC;
   package N renames CuBit.Handles.Notifications;
   package PS renames CuBit.Power_Sources;
   use type N.ABI.Outcome, PS.Summary;

   Watch_Notif : N.Waitable := N.No_Waitable;
   Started : Boolean := False;
   Have_Value, Fresh_Value : Boolean := False;
   Value_Now : PS.Summary;
   Seen : Unsigned_64 := 0;
   Retry_At : Unsigned_64 := 0;
   Next_Id : Unsigned_64 := 1;

   function Granted return Boolean is (CuBit.Handles.Valid (Desktop_Endpoints.Power_Sources));
   function Next_Due return Unsigned_64 is (Retry_At);

   function Decode (Reply : Message) return Boolean is
   begin
      if Reply.tag.label /= PS.Summary_Label or else Reply.tag.length /= PS.Reply_Words
        or else Reply.words (PS.Generation_Word) = 0
        or else not PS.Valid_Summary (Reply.words (PS.Payload_Word), Reply.words (PS.Payload_Word + 1))
      then
         return False;
      end if;
      if Reply.words (PS.Generation_Word) >= Seen then
         declare
            Next : constant PS.Summary :=
              PS.To_Summary (Reply.words (PS.Payload_Word), Reply.words (PS.Payload_Word + 1));
         begin
            if not Have_Value or else Next /= Value_Now then
               Fresh_Value := True;
            end if;
            Value_Now := Next;
            Have_Value := True;
            Seen := Reply.words (PS.Generation_Word);
         end;
      end if;
      return True;
   end Decode;

   procedure Ensure_Notif is
   begin
      if not N.Valid (Watch_Notif) then
         if N.Create (CuBit.Handles.Startup.Process_Named (CuBit.Startup_Tables.Self_Process_Text),
                      Watch_Notif) = N.ABI.Ok
         then
            if N.Bind_Leaf_To_Thread (Watch_Notif, 16#10#) /= N.ABI.Ok then
               declare
                  Ignore : constant Boolean := N.Close (Watch_Notif);
                  pragma Unreferenced (Ignore);
               begin
                  Watch_Notif := N.No_Waitable;
               end;
            end if;
         end if;
      end if;
   end Ensure_Notif;

   procedure Call_Watch (Now : Unsigned_64) is
      Msg : Message := NULL_MESSAGE;
      Waker : N.Waker := N.No_Waker;
      Res : HIPC.Call_Result;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Close);
   begin
      if not Granted or else Next_Id = Unsigned_64'Last then
         return;
      end if;
      Ensure_Notif;
      if not N.Valid (Watch_Notif)
        or else N.Mint_Waker (Watch_Notif, 1, Grant => False, Result => Waker) /= N.ABI.Ok
      then
         Retry_At := Now + Desktop_Status_Machines.Retry_Ms;
         return;
      end if;
      Msg.tag := (label => PS.Summary_Label, length => PS.Summary_Request_Words, protocol => 0, ipc => <>,
                  reserved => 0);
      Msg.words (PS.Request_Word) := Next_Id;
      Msg.words (PS.Seen_Word) := Seen;
      Msg.words (PS.Mode_Word) := PS.Summary_Mode'Enum_Rep (PS.Watch);
      Next_Id := Next_Id + 1;
      Res := HIPC.Call_With
        (Desktop_Endpoints.Power_Sources, Msg, Deadline_After (1_000),
         [1 => HIPC.Moved (Waker)], 0);
      if not Res.Sent_Taken then
         Ignore_Close := N.Close (Waker);
      end if;
      if not Res.Answered then
         if Have_Value then
            Have_Value := False;
            Fresh_Value := True;
         end if;
         Retry_At := Now + Desktop_Status_Machines.Retry_Ms;
      elsif not Decode (Msg) then
         Retry_At := Now + Desktop_Status_Machines.Retry_Ms;
      else
         Retry_At := 0;
      end if;
   end Call_Watch;

   procedure Start (Now : Unsigned_64; Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
   begin
      if not Granted then
         return;
      end if;
      if not Started then
         Started := True;
         Call_Watch (Now);
         return;
      end if;
      if Retry_At /= 0 and then Now >= Retry_At then
         Retry_At := 0;
         Call_Watch (Now);
      elsif N.Valid (Watch_Notif) and then N.Wait (Watch_Notif, N.Now) /= 0 then
         Call_Watch (Now);
      end if;
   end Start;

   procedure Read_Now (Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
      Ignore : Boolean;
      pragma Unreferenced (Ignore);
   begin
      if not Granted or else Next_Id = Unsigned_64'Last then
         return;
      end if;
      Msg.tag := (label => PS.Summary_Label, length => PS.Summary_Request_Words, protocol => 0, ipc => <>,
                  reserved => 0);
      Msg.words (PS.Request_Word) := Next_Id;
      Msg.words (PS.Seen_Word) := Seen;
      Msg.words (PS.Mode_Word) := PS.Summary_Mode'Enum_Rep (PS.Read_Now);
      Next_Id := Next_Id + 1;
      Tag := capCall (Desktop_Endpoints.Power_Sources, Msg, Deadline_After (1_000));
      if Tag /= NULL_TAG then
         Ignore := Decode (Msg);
      end if;
   end Read_Now;

   procedure Take (Value : out PS.Summary; Have, Fresh : out Boolean) is
   begin
      Value := Value_Now;
      Have := Have_Value;
      Fresh := Fresh_Value;
      Fresh_Value := False;
   end Take;
end Desktop_Power_Refresh;
