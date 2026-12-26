------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Mixer.Client is

   package M renames CuBit.Messages;
   use type M.Call_Ending;
   use type HIPC.Carried_Kind;
   use type HIPC.Send_Outcome;

   Reply_OK    : constant Unsigned_32 := 16#F000#;
   Reply_Error : constant Unsigned_32 := 16#F001#;

   function Describe (O : Call_Outcome) return String is
   begin
      case O.Kind is
         when Done                => return "ok";
         when Malformed_Reply     => return "malformed mixer reply";
         when Service_Unavailable => return "mixer service unavailable";
         when Timed_Out           => return "mixer service timed out";
         when Handle_Failed       => return "mixer handle transfer failed";
         when Call_Ended          => return "mixer call ended by server";
         when Call_Revoked        => return "mixer endpoint capability revoked";
         when Protocol_Refused    => return "mixer refused request";
      end case;
   end Describe;

   procedure Classify_Reply
     (Tag         : M.MessageTag;
      Msg         : M.Message;
      Reply_Words : out M.MessageWords;
      Reply_Len   : out Unsigned_8;
      Outcome     : out Call_Outcome)
   is
   begin
      Reply_Words := Msg.words;
      Reply_Len := Tag.length;
      case M.Ending_Of (Tag) is
         when M.Call_Answered =>
            if Tag.label = Reply_OK then
               Outcome := (Kind => Done);
            elsif Tag.label = Reply_Error then
               Outcome := (Kind => Protocol_Refused);
            else
               Outcome := (Kind => Malformed_Reply);
            end if;
         when M.Call_Timed_Out     => Outcome := (Kind => Timed_Out);
         when M.Call_Revoked       => Outcome := (Kind => Call_Revoked);
         when M.Call_Ended         => Outcome := (Kind => Call_Ended);
         when M.Call_Not_Delivered => Outcome := (Kind => Service_Unavailable);
      end case;
   end Classify_Reply;

   procedure Call_Contract_No_Loan
     (Target      : H.Endpoint;
      Op          : CM.Op_Kind;
      Words       : M.MessageWords;
      Word_Count  : Unsigned_8;
      Reply_Words : out M.MessageWords;
      Reply_Len   : out Unsigned_8;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      C   : constant F.Operation_Contract := CM.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Reply_Len := 0;
      Outcome := (Kind => Service_Unavailable);
      if not H.Valid (Target) then
         return;
      end if;
      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => Word_Count,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words := Words;
      Tag := M.capCall (Target, Msg, M.Deadline_After (Unsigned_64 (Deadline_Ms)));
      Classify_Reply (Tag, Msg, Reply_Words, Reply_Len, Outcome);
   end Call_Contract_No_Loan;

   procedure Decode_Master_Reply
     (Reply_W   : M.MessageWords;
      Reply_Len : Unsigned_8;
      State     : out AC.State;
      Outcome   : in out Call_Outcome)
   is
   begin
      State := (others => <>);
      if Outcome.Kind /= Done then
         return;
      end if;
      if Reply_Len /= 4
        or else Reply_W (0) > 100
        or else Reply_W (1) > 1
        or else Reply_W (2) > 1
        or else not AC.Valid_Output_Word (Reply_W (3))
      then
         Outcome := (Kind => Malformed_Reply);
         return;
      end if;
      State :=
        (Level          => AC.Percent (Reply_W (0)),
         Muted          => Reply_W (1) = 1,
         Available      => Reply_W (2) = 1,
         Active         => AC.Active_Of (Reply_W (3)),
         Has_HDA        => AC.Has_HDA_Of (Reply_W (3)),
         Has_USB        => AC.Has_USB_Of (Reply_W (3)),
         Has_Bluetooth  => AC.Has_Bluetooth_Of (Reply_W (3)),
         Capture_Active => AC.Capture_Active_Of (Reply_W (3)));
   end Decode_Master_Reply;

   procedure Read_Master_State
     (Target      : H.Endpoint;
      State       : out AC.State;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W   : M.MessageWords;
      Reply_Len : Unsigned_8;
   begin
      Call_Contract_No_Loan
        (Target, CM.Op_Get_Master_State, [others => 0], 0,
         Reply_W, Reply_Len, Outcome, Deadline_Ms);
      Decode_Master_Reply (Reply_W, Reply_Len, State, Outcome);
   end Read_Master_State;

   procedure Set_Master_State
     (Target      : H.Endpoint;
      Level       : AC.Percent;
      Muted       : Boolean;
      State       : out AC.State;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W   : M.MessageWords;
      Reply_Len : Unsigned_8;
   begin
      Call_Contract_No_Loan
        (Target, CM.Op_Set_Master_State,
         [0 => Unsigned_64 (Level), 1 => Boolean'Pos (Muted), 2 => 0, 3 => 0], 2,
         Reply_W, Reply_Len, Outcome, Deadline_Ms);
      Decode_Master_Reply (Reply_W, Reply_Len, State, Outcome);
   end Set_Master_State;

   procedure Select_Output
     (Target      : H.Endpoint;
      Device      : AC.Output_Device;
      State       : out AC.State;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W   : M.MessageWords;
      Reply_Len : Unsigned_8;
   begin
      Call_Contract_No_Loan
        (Target, CM.Op_Set_Output,
         [0 => AC.Output_Device'Enum_Rep (Device), 1 .. 3 => 0], 1,
         Reply_W, Reply_Len, Outcome, Deadline_Ms);
      Decode_Master_Reply (Reply_W, Reply_Len, State, Outcome);
   end Select_Output;

   procedure Open_Stream
     (Target      : H.Endpoint;
      Sample_Rate : Unsigned_32;
      Channels    : Unsigned_16;
      Format      : Unsigned_16;
      Direction   : Stream_Direction := Direction_Playback;
      Result      : out Open_Stream_Result;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      C       : constant F.Operation_Contract := CM.Contract (CM.Op_Audio_Open);
      Msg     : M.Message := M.NULL_MESSAGE;
      Empty   : HIPC.Sent_Handles (1 .. 0);
      Res     : HIPC.Call_Result;
      Dummy_W : M.MessageWords;
      Dummy_L : Unsigned_8;
   begin
      Result := (others => <>);
      Outcome := (Kind => Service_Unavailable);
      if not H.Valid (Target) then
         return;
      end if;
      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => 2,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words :=
        [0 => Unsigned_64 (Sample_Rate),
         1 => Unsigned_64 (Channels)
              or Shift_Left (Unsigned_64 (Format), 16)
              or Shift_Left (Stream_Direction'Enum_Rep (Direction), 32),
         2 => 0,
         3 => 0];
      Res := HIPC.Call_With
        (Target   => Target,
         Msg      => Msg,
         Deadline => M.Deadline_After (Unsigned_64 (Deadline_Ms)),
         Handles  => Empty,
         Capacity => 1);
      Classify_Reply (Res.Tag, Msg, Dummy_W, Dummy_L, Outcome);
      if Outcome.Kind /= Done then
         return;
      end if;
      if Res.Tag.length < 4 or else Msg.words (0) > Unsigned_64 (Stream_ID'Last) then
         Outcome := (Kind => Malformed_Reply);
         return;
      end if;
      if Res.Received.Count /= 1 then
         Outcome := (Kind => Handle_Failed);
         return;
      end if;
      declare
         Item : constant HIPC.Carried := HIPC.Carried_At (Res.Received, 1);
      begin
         if Item.Kind /= HIPC.Present then
            Outcome := (Kind => Handle_Failed);
            return;
         end if;
         declare
            Accepted : constant HIPC.Accepted_Memory := HIPC.Accept_Memory (Item);
         begin
            if not Accepted.OK then
               Outcome := (Kind => Handle_Failed);
               return;
            end if;
            Result.Stream      := Stream_ID (Msg.words (0));
            Result.Ring_Mem    := Accepted.Value;
            Result.Header_Size := Msg.words (2);
            Result.Data_Size   := Msg.words (3);
         end;
      end;
   end Open_Stream;

   procedure Close_Stream
     (Target      : H.Endpoint;
      Stream      : Stream_ID;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W   : M.MessageWords;
      Reply_Len : Unsigned_8;
   begin
      Call_Contract_No_Loan
        (Target, CM.Op_Audio_Close, [0 => Unsigned_64 (Stream), 1 .. 3 => 0], 1,
         Reply_W, Reply_Len, Outcome, Deadline_Ms);
   end Close_Stream;

   procedure Set_Stream_Volume
     (Target      : H.Endpoint;
      Stream      : Stream_ID;
      Volume_16   : Unsigned_32;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W   : M.MessageWords;
      Reply_Len : Unsigned_8;
   begin
      Call_Contract_No_Loan
        (Target, CM.Op_Audio_Set_Vol,
         [0 => Unsigned_64 (Stream), 1 => Unsigned_64 (Volume_16), 2 .. 3 => 0], 2,
         Reply_W, Reply_Len, Outcome, Deadline_Ms);
   end Set_Stream_Volume;

   procedure Get_Stream_Volume
     (Target      : H.Endpoint;
      Stream      : Stream_ID;
      Volume_16   : out Unsigned_32;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W   : M.MessageWords;
      Reply_Len : Unsigned_8;
   begin
      Volume_16 := 0;
      Call_Contract_No_Loan
        (Target, CM.Op_Audio_Get_Vol, [0 => Unsigned_64 (Stream), 1 .. 3 => 0], 1,
         Reply_W, Reply_Len, Outcome, Deadline_Ms);
      if Outcome.Kind = Done then
         if Reply_Len >= 1 and then Reply_W (0) <= Unsigned_64 (Unsigned_32'Last) then
            Volume_16 := Unsigned_32 (Reply_W (0));
         else
            Outcome := (Kind => Malformed_Reply);
         end if;
      end if;
   end Get_Stream_Volume;

   procedure Set_Stream_Pan
     (Target      : H.Endpoint;
      Stream      : Stream_ID;
      Pan_16      : Unsigned_32;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W   : M.MessageWords;
      Reply_Len : Unsigned_8;
   begin
      Call_Contract_No_Loan
        (Target, CM.Op_Audio_Set_Pan,
         [0 => Unsigned_64 (Stream), 1 => Unsigned_64 (Pan_16), 2 .. 3 => 0], 2,
         Reply_W, Reply_Len, Outcome, Deadline_Ms);
   end Set_Stream_Pan;

   procedure Wake_Mixer
     (Target      : H.Endpoint;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      C          : constant F.Operation_Contract := CM.Contract (CM.Op_Audio_Wake);
      Msg        : M.Message := M.NULL_MESSAGE;
      Raw_Ms     : constant Unsigned_64 := Unsigned_64 (Deadline_Ms);
      Bounded_Ms : constant HIPC.Positive_Timeout_Ms :=
        (if Raw_Ms = 0 then HIPC.Positive_Timeout_Ms'First
         elsif Raw_Ms > Unsigned_64 (HIPC.Positive_Timeout_Ms'Last) then
           HIPC.Positive_Timeout_Ms'Last
         else HIPC.Positive_Timeout_Ms (Raw_Ms));
      Res        : HIPC.Send_Outcome;
   begin
      Outcome := (Kind => Service_Unavailable);
      if not H.Valid (Target) then
         return;
      end if;
      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => 0,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Res := HIPC.Send_One_Way (Target, Msg, Timeout => Bounded_Ms);
      case Res is
         when HIPC.Taken         => Outcome := (Kind => Done);
         when HIPC.Timed_Out     => Outcome := (Kind => Timed_Out);
         when HIPC.Not_Delivered => Outcome := (Kind => Service_Unavailable);
      end case;
   end Wake_Mixer;

   procedure Get_Playback_Stats
     (Target      : H.Endpoint;
      Stream      : Stream_ID;
      Stats       : out Playback_Stats;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W   : M.MessageWords;
      Reply_Len : Unsigned_8;
   begin
      Stats := (others => <>);
      Call_Contract_No_Loan
        (Target, CM.Op_Audio_Playback, [0 => Unsigned_64 (Stream), 1 .. 3 => 0], 1,
         Reply_W, Reply_Len, Outcome, Deadline_Ms);
      if Outcome.Kind = Done then
         if Reply_Len >= 3 then
            Stats.Buffered_Frames := Reply_W (0);
            Stats.Device_Frames   := Reply_W (1);
            Stats.Device_Total    := Reply_W (2);
         else
            Outcome := (Kind => Malformed_Reply);
         end if;
      end if;
   end Get_Playback_Stats;

   procedure Attach_BT_Sink
     (Target      : H.Endpoint;
      Ring_Mem    : HIPC.Sent_Handle;
      Exclusive   : Boolean;
      Outcome     : out Call_Outcome;
      Has_Waker   : Boolean               := False;
      Waker       : H.Notifications.Waker := H.Notifications.No_Waker;
      Deadline_Ms : F.Milliseconds        := Default_Deadline_Ms)
   is
      C       : constant F.Operation_Contract := CM.Contract (CM.Op_Attach_BT_Sink);
      Msg     : M.Message := M.NULL_MESSAGE;
      Res     : HIPC.Call_Result;
      Dummy_W : M.MessageWords;
      Dummy_L : Unsigned_8;
   begin
      Outcome := (Kind => Service_Unavailable);
      if not H.Valid (Target) then
         return;
      end if;
      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => 1,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words := [0 => Boolean'Pos (Exclusive), 1 .. 3 => 0];
      if Has_Waker then
         declare
            Sent : constant HIPC.Sent_Handles (1 .. 2) :=
              [1 => Ring_Mem, 2 => HIPC.Moved (Waker)];
         begin
            Res := HIPC.Call_With
              (Target   => Target,
               Msg      => Msg,
               Deadline => M.Deadline_After (Unsigned_64 (Deadline_Ms)),
               Handles  => Sent,
               Capacity => 0);
         end;
      else
         declare
            Sent : constant HIPC.Sent_Handles (1 .. 1) := [1 => Ring_Mem];
         begin
            Res := HIPC.Call_With
              (Target   => Target,
               Msg      => Msg,
               Deadline => M.Deadline_After (Unsigned_64 (Deadline_Ms)),
               Handles  => Sent,
               Capacity => 0);
         end;
      end if;
      Classify_Reply (Res.Tag, Msg, Dummy_W, Dummy_L, Outcome);
      if Outcome.Kind = Service_Unavailable and then not Res.Sent_Taken then
         Outcome := (Kind => Handle_Failed);
      end if;
   end Attach_BT_Sink;

   procedure Detach_BT_Sink
     (Target      : H.Endpoint;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W   : M.MessageWords;
      Reply_Len : Unsigned_8;
   begin
      Call_Contract_No_Loan
        (Target, CM.Op_Detach_BT_Sink, [others => 0], 0,
         Reply_W, Reply_Len, Outcome, Deadline_Ms);
   end Detach_BT_Sink;

end CuBit.Mixer.Client;
