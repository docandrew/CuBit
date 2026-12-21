pragma Ada_2022;
with Ada.Exceptions;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Notifications;
with CuBit.Handles.Startup;
with CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Startup_Tables;
with Desktop_Endpoints;
with Desktop_Status_Machines;

package body Desktop_Power_Refresh with SPARK_Mode => On is
   use Interfaces;
   use CuBit.Messages;
   package AW   renames Desktop_Async_Worker;
   package HIPC renames CuBit.Handles.IPC;
   package N    renames CuBit.Handles.Notifications;
   package PS   renames CuBit.Power_Sources;
   use type N.ABI.Outcome, PS.Summary;

   Registered    : Boolean := False;
   Watch_Notif   : N.Waitable := N.No_Waitable;
   Started       : Boolean := False;
   Want_Watch    : Boolean := False;
   Want_Read_Now : Boolean := False;
   Have_Value    : Boolean := False;
   Fresh_Value   : Boolean := False;
   Value_Now     : PS.Summary;
   Seen          : Unsigned_64 := 0;
   Retry_At      : Unsigned_64 := 0;
   Next_Id       : Unsigned_64 := 1;

   function Granted return Boolean
   with SPARK_Mode => Off
   is
   begin
      return CuBit.Handles.Valid (Desktop_Endpoints.Power_Sources);
   end Granted;

   function Next_Due return Unsigned_64
   with SPARK_Mode => Off
   is
      Result : Unsigned_64;
   begin
      AW.Lock;
      Result := Retry_At;
      AW.Unlock;
      return Result;
   end Next_Due;

   function Has_Ready return Boolean
   with SPARK_Mode => Off
   is
      Result : Boolean;
   begin
      AW.Lock;
      Result := Fresh_Value;
      AW.Unlock;
      return Result;
   end Has_Ready;

   procedure Decode_Locked (Reply : Message; Decoded : out Boolean)
   with Pre  => AW.Lock_Held,
        Post => AW.Lock_Held,
        Always_Terminates;

   procedure Decode_Locked (Reply : Message; Decoded : out Boolean)
   with SPARK_Mode => Off
   is
   begin
      Decoded := False;
      if Reply.tag.label /= PS.Summary_Label or else Reply.tag.length /= PS.Reply_Words
        or else Reply.words (PS.Generation_Word) = 0
        or else not PS.Valid_Summary (Reply.words (PS.Payload_Word), Reply.words (PS.Payload_Word + 1))
      then
         return;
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
      Decoded := True;
   end Decode_Locked;

   procedure Call_Power_Watch_IPC
     (Local_Req   : Unsigned_64;
      Local_Seen  : Unsigned_64;
      Local_Notif : N.Waitable;
      Waker_OK    : out Boolean;
      Answered    : out Boolean;
      Msg_Out     : out Message;
      Now_Ms      : out Unsigned_64)
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held,
        Always_Terminates;

   procedure Call_Power_Watch_IPC
     (Local_Req   : Unsigned_64;
      Local_Seen  : Unsigned_64;
      Local_Notif : N.Waitable;
      Waker_OK    : out Boolean;
      Answered    : out Boolean;
      Msg_Out     : out Message;
      Now_Ms      : out Unsigned_64)
   with SPARK_Mode => Off
   is
      Waker        : N.Waker := N.No_Waker;
      Res          : HIPC.Call_Result;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Close);
   begin
      Waker_OK := False;
      Answered := False;
      Msg_Out := NULL_MESSAGE;
      begin
         if N.Valid (Local_Notif)
           and then N.Mint_Waker (Local_Notif, 1, Grant => False, Result => Waker) = N.ABI.Ok
         then
            Waker_OK := True;
         end if;
         if Waker_OK then
            Msg_Out.tag := (label => PS.Summary_Label, length => PS.Summary_Request_Words,
                            protocol => 0, ipc => <>, reserved => 0);
            Msg_Out.words (PS.Request_Word) := Local_Req;
            Msg_Out.words (PS.Seen_Word) := Local_Seen;
            Msg_Out.words (PS.Mode_Word) := PS.Summary_Mode'Enum_Rep (PS.Watch);
            Res := HIPC.Call_With
              (Desktop_Endpoints.Power_Sources, Msg_Out, Deadline_After (1_000),
               [1 => HIPC.Moved (Waker)], 0);
            if not Res.Sent_Taken then
               Ignore_Close := N.Close (Waker);
            end if;
            Answered := Res.Answered;
         end if;
      exception
         when E : others =>
            Answered := False;
            begin
               CuBit.Messages.debugPrint
                 ("desktop: power watch ipc exception: " &
                  Ada.Exceptions.Exception_Information (E) & ASCII.LF);
            exception
               when others =>
                  null;
            end;
      end;
      Now_Ms := CuBit.Monotonic.Milliseconds;
   end Call_Power_Watch_IPC;

   procedure Call_Power_Read_IPC
     (Local_Req  : Unsigned_64;
      Local_Seen : Unsigned_64;
      Answered   : out Boolean;
      Msg_Out    : out Message)
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held,
        Always_Terminates;

   procedure Call_Power_Read_IPC
     (Local_Req  : Unsigned_64;
      Local_Seen : Unsigned_64;
      Answered   : out Boolean;
      Msg_Out    : out Message)
   with SPARK_Mode => Off
   is
      Tag : MessageTag;
   begin
      Answered := False;
      Msg_Out := NULL_MESSAGE;
      begin
         Msg_Out.tag := (label => PS.Summary_Label, length => PS.Summary_Request_Words,
                         protocol => 0, ipc => <>, reserved => 0);
         Msg_Out.words (PS.Request_Word) := Local_Req;
         Msg_Out.words (PS.Seen_Word) := Local_Seen;
         Msg_Out.words (PS.Mode_Word) := PS.Summary_Mode'Enum_Rep (PS.Read_Now);
         Tag := capCall (Desktop_Endpoints.Power_Sources, Msg_Out, Deadline_After (1_000));
         Answered := Tag /= NULL_TAG;
      exception
         when E : others =>
            Answered := False;
            begin
               CuBit.Messages.debugPrint
                 ("desktop: power read ipc exception: " &
                  Ada.Exceptions.Exception_Information (E) & ASCII.LF);
            exception
               when others =>
                  null;
            end;
      end;
   end Call_Power_Read_IPC;

   procedure Step_Power_Refresh (More_Work : out Boolean; Notify_Main : out Boolean)
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held;

   procedure Step_Power_Refresh (More_Work : out Boolean; Notify_Main : out Boolean) is
      Do_Watch    : Boolean := False;
      Do_Read     : Boolean := False;
      Local_Req   : Unsigned_64 := 0;
      Local_Seen  : Unsigned_64;
      Local_Notif : N.Waitable;
   begin
      More_Work := False;
      Notify_Main := False;

      AW.Lock;
      if Want_Read_Now then
         Do_Read := True;
         Want_Read_Now := False;
         More_Work := Want_Watch;
      elsif Want_Watch then
         Do_Watch := True;
         Want_Watch := False;
      end if;
      Local_Seen := Seen;
      Local_Notif := Watch_Notif;
      if (Do_Read or else Do_Watch) and then Next_Id < Unsigned_64'Last then
         Local_Req := Next_Id;
         Next_Id := Next_Id + 1;
      end if;
      AW.Unlock;

      if Do_Watch and then Local_Req /= 0 and then Granted then
         declare
            Waker_OK : Boolean;
            Answered : Boolean;
            Decoded  : Boolean;
            Msg      : Message;
            Now_Ms   : Unsigned_64;
         begin
            Call_Power_Watch_IPC (Local_Req, Local_Seen, Local_Notif, Waker_OK, Answered, Msg, Now_Ms);
            AW.Lock;
            if not Waker_OK then
               Retry_At := Now_Ms + Desktop_Status_Machines.Retry_Ms;
            elsif not Answered then
               if Have_Value then
                  Have_Value := False;
                  Fresh_Value := True;
                  Notify_Main := True;
               end if;
               Retry_At := Now_Ms + Desktop_Status_Machines.Retry_Ms;
            else
               Decode_Locked (Msg, Decoded);
               if not Decoded then
                  Retry_At := Now_Ms + Desktop_Status_Machines.Retry_Ms;
               else
                  Retry_At := 0;
                  Notify_Main := Fresh_Value;
               end if;
            end if;
            AW.Set_Ready_Locked (AW.Job_Power_Refresh, Fresh_Value);
            AW.Unlock;
         end;
      elsif Do_Read and then Local_Req /= 0 and then Granted then
         declare
            Answered : Boolean;
            Msg      : Message;
            Decoded  : Boolean;
         begin
            Call_Power_Read_IPC (Local_Req, Local_Seen, Answered, Msg);
            if Answered then
               AW.Lock;
               Decode_Locked (Msg, Decoded);
               Notify_Main := Decoded and then Fresh_Value;
               AW.Set_Ready_Locked (AW.Job_Power_Refresh, Fresh_Value);
               AW.Unlock;
            end if;
         end;
      end if;
   end Step_Power_Refresh;

   procedure Init_Power_Worker_Locked
   with Pre  => AW.Lock_Held,
        Post => AW.Lock_Held,
        Always_Terminates;

   procedure Init_Power_Worker_Locked
   with SPARK_Mode => Off
   is
      Self_Proc : CuBit.Handles.Process;
      Ignored   : Boolean;
      pragma Unreferenced (Ignored);
   begin
      Self_Proc := CuBit.Handles.Startup.Process_Named (CuBit.Startup_Tables.Self_Process_Text);
      if CuBit.Handles.Valid (Self_Proc) and then not N.Valid (Watch_Notif) then
         if N.Create (Self_Proc, Watch_Notif) = N.ABI.Ok then
            if N.Bind_Leaf_To_Thread (Watch_Notif, 16#10#) /= N.ABI.Ok then
               Ignored := N.Close (Watch_Notif);
               Watch_Notif := N.No_Waitable;
            end if;
         end if;
      end if;
      AW.Register_Handler_Locked (AW.Job_Power_Refresh, Step_Power_Refresh'Access);
   end Init_Power_Worker_Locked;

   function Watch_Notif_Fired_Locked return Boolean
   with Pre => AW.Lock_Held;

   function Watch_Notif_Fired_Locked return Boolean
   with SPARK_Mode => Off
   is
   begin
      return N.Valid (Watch_Notif) and then N.Wait (Watch_Notif, N.Now) /= 0;
   end Watch_Notif_Fired_Locked;

   procedure Ensure_Registered
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held;

   procedure Ensure_Registered is
   begin
      AW.Start;
      AW.Lock;
      if Registered then
         AW.Unlock;
         return;
      end if;
      Registered := True;
      Init_Power_Worker_Locked;
      AW.Unlock;
   end Ensure_Registered;

   procedure Start (Now : Unsigned_64; Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
   begin
      if not Granted then
         return;
      end if;
      Ensure_Registered;
      AW.Lock;
      if not Started then
         Started := True;
         Want_Watch := True;
         AW.Set_Pending_Locked (AW.Job_Power_Refresh, True);
      elsif Retry_At /= 0 and then Now >= Retry_At then
         Retry_At := 0;
         Want_Watch := True;
         AW.Set_Pending_Locked (AW.Job_Power_Refresh, True);
      elsif Watch_Notif_Fired_Locked then
         Want_Watch := True;
         AW.Set_Pending_Locked (AW.Job_Power_Refresh, True);
      end if;
      AW.Unlock;
   end Start;

   procedure Read_Now (Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
   begin
      if not Granted then
         return;
      end if;
      Ensure_Registered;
      AW.Lock;
      Want_Read_Now := True;
      AW.Set_Pending_Locked (AW.Job_Power_Refresh, True);
      AW.Unlock;
   end Read_Now;

   procedure Take (Value : out PS.Summary; Have, Fresh : out Boolean) is
   begin
      AW.Lock;
      Value := Value_Now;
      Have := Have_Value;
      Fresh := Fresh_Value;
      Fresh_Value := False;
      AW.Set_Ready_Locked (AW.Job_Power_Refresh, False);
      AW.Unlock;
   end Take;

   procedure Stop is
   begin
      AW.Lock;
      Want_Watch := False;
      Want_Read_Now := False;
      Fresh_Value := False;
      AW.Set_Pending_Locked (AW.Job_Power_Refresh, False);
      AW.Set_Ready_Locked (AW.Job_Power_Refresh, False);
      AW.Unlock;
   end Stop;
end Desktop_Power_Refresh;
