------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Desktop_Messages;
with CuBit.Handles.IPC;

package body CuBit.Display.Client is

   package DM   renames CuBit.Desktop_Messages;
   package HIPC renames CuBit.Handles.IPC;
   package M    renames CuBit.Messages;
   use type M.Call_Ending;
   use type F.Loan_Access;
   use type HIPC.Carried_Kind;
   use type DP.Status_Code;

   function Decode_Status (Raw : Unsigned_64; Status : out DP.Status_Code) return Boolean is
   begin
      for Item in DP.Status_Code loop
         if Unsigned_64 (DP.Status_Code'Enum_Rep (Item)) = Raw then
            Status := Item;
            return True;
         end if;
      end loop;
      Status := DP.Invalid_Request;
      return False;
   end Decode_Status;

   function Map_Status (Status : DP.Status_Code) return Outcome_Kind is
   begin
      case Status is
         when DP.Success             => return Done;
         when DP.Denied              => return Denied;
         when DP.Bad_Object          => return Bad_Object;
         when DP.Bad_State           => return Bad_State;
         when DP.Invalid_Request     => return Invalid_Request;
         when DP.Unsupported         => return Unsupported;
         when DP.Resources_Exhausted => return Resources_Exhausted;
      end case;
   end Map_Status;

   function Describe (O : Call_Outcome) return String is
   begin
      case O.Kind is
         when Done                => return "ok";
         when Denied              => return "display request denied";
         when Bad_Object          => return "display bad object";
         when Bad_State           => return "display bad state";
         when Invalid_Request     => return "invalid display request";
         when Unsupported         => return "unsupported display operation";
         when Resources_Exhausted => return "display resources exhausted";
         when Malformed_Reply     => return "malformed display reply";
         when Service_Unavailable => return "display service unavailable";
         when Timed_Out           => return "display service timed out";
         when Loan_Failed         => return "display memory loan unavailable";
         when Call_Ended          => return "display call ended by server";
         when Call_Revoked        => return "display endpoint capability revoked";
      end case;
   end Describe;

   procedure Classify_Reply
     (Tag          : M.MessageTag;
      Msg          : M.Message;
      Check_Status : Boolean;
      Reply_Words  : out M.MessageWords;
      Reply_Wire   : out DSP.Wire_Message;
      Outcome      : out Call_Outcome)
   is
      Status : DP.Status_Code;
   begin
      Reply_Words := Msg.words;
      Reply_Wire := DM.To_Wire (Msg);
      case M.Ending_Of (Tag) is
         when M.Call_Answered =>
            if not Check_Status then
               Outcome := (Kind => Done, Status => DP.Success);
            elsif Decode_Status (Msg.words (0), Status) then
               Outcome := (Kind => Map_Status (Status), Status => Status);
            else
               Outcome := (Kind => Malformed_Reply, Status => DP.Invalid_Request);
            end if;
         when M.Call_Timed_Out =>
            Outcome := (Kind => Timed_Out, Status => DP.Invalid_Request);
         when M.Call_Revoked =>
            Outcome := (Kind => Call_Revoked, Status => DP.Denied);
         when M.Call_Ended =>
            Outcome := (Kind => Call_Ended, Status => DP.Invalid_Request);
         when M.Call_Not_Delivered =>
            Outcome := (Kind => Service_Unavailable, Status => DP.Invalid_Request);
      end case;
   end Classify_Reply;

   procedure Call_Contract
     (Target       : H.Endpoint;
      Op           : CD.Op_Kind;
      Words        : M.MessageWords;
      Word_Count   : Unsigned_8;
      Loan         : CuBit.Memory_Loans.Buffer;
      Reply_Words  : out M.MessageWords;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds    := Default_Deadline_Ms;
      Flags        : DP.Protocol_Flags := 0;
      Reserved     : Unsigned_16       := 0;
      Check_Status : Boolean           := True;
      Revoke_After : Boolean           := False;
      Reply_Wire   : out DSP.Wire_Message)
   is
      C   : constant F.Operation_Contract := CD.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Reply_Wire := (others => <>);
      Outcome := (Kind => Service_Unavailable, Status => DP.Invalid_Request);
      if not H.Valid (Target) then
         return;
      end if;
      if C.Loan = F.None then
         Call_Contract_No_Loan
           (Target       => Target,
            Op           => Op,
            Words        => Words,
            Word_Count   => Word_Count,
            Reply_Words  => Reply_Words,
            Outcome      => Outcome,
            Deadline_Ms  => Deadline_Ms,
            Flags        => Flags,
            Reserved     => Reserved,
            Check_Status => Check_Status,
            Reply_Wire   => Reply_Wire);
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Loan)
        or else CuBit.Memory_Loans.Byte_Length (Loan) < Unsigned_64 (C.Min_Loan_Bytes)
      then
         Outcome := (Kind => Loan_Failed, Status => DP.Invalid_Request);
         return;
      end if;

      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => Word_Count,
         protocol => M.Protocol_Flags (Flags),
         ipc      => <>,
         reserved => Reserved);
      Msg.words := Words;

      Tag := CuBit.Memory_Loans.Call_Lending
        (Target   => Target,
         Msg      => Msg,
         Item     => Loan,
         Writable => F.Loan_Writable (C.Loan),
         Deadline => M.Deadline_After (Unsigned_64 (Deadline_Ms)));
      if Revoke_After then
         CuBit.Memory_Loans.Revoke_Peers (Loan);
      end if;
      Classify_Reply (Tag, Msg, Check_Status, Reply_Words, Reply_Wire, Outcome);
   end Call_Contract;

   procedure Call_Contract_No_Loan
     (Target       : H.Endpoint;
      Op           : CD.Op_Kind;
      Words        : M.MessageWords;
      Word_Count   : Unsigned_8;
      Reply_Words  : out M.MessageWords;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds    := Default_Deadline_Ms;
      Flags        : DP.Protocol_Flags := 0;
      Reserved     : Unsigned_16       := 0;
      Check_Status : Boolean           := True;
      Reply_Wire   : out DSP.Wire_Message)
   is
      C   : constant F.Operation_Contract := CD.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Reply_Wire := (others => <>);
      Outcome := (Kind => Service_Unavailable, Status => DP.Invalid_Request);
      if not H.Valid (Target) then
         return;
      end if;
      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => Word_Count,
         protocol => M.Protocol_Flags (Flags),
         ipc      => <>,
         reserved => Reserved);
      Msg.words := Words;
      Tag := M.capCall (Target, Msg, M.Deadline_After (Unsigned_64 (Deadline_Ms)));
      Classify_Reply (Tag, Msg, Check_Status, Reply_Words, Reply_Wire, Outcome);
   end Call_Contract_No_Loan;

   procedure Call_Wire
     (Target       : H.Endpoint;
      Op           : CD.Op_Kind;
      Request      : DSP.Wire_Message;
      Reply        : out DSP.Wire_Message;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Check_Status : Boolean        := False)
   is
      Reply_W : M.MessageWords;
      Msg     : constant M.Message := DM.From_Wire (Request);
   begin
      Call_Contract_No_Loan
        (Target       => Target,
         Op           => Op,
         Words        => Msg.words,
         Word_Count   => Msg.tag.length,
         Reply_Words  => Reply_W,
         Outcome      => Outcome,
         Deadline_Ms  => Deadline_Ms,
         Flags        => Request.Flags,
         Reserved     => Request.Reserved,
         Check_Status => Check_Status,
         Reply_Wire   => Reply);
   end Call_Wire;

   procedure Call_Wire_With_Loan
     (Target       : H.Endpoint;
      Op           : CD.Op_Kind;
      Request      : DSP.Wire_Message;
      Loan         : CuBit.Memory_Loans.Buffer;
      Reply        : out DSP.Wire_Message;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Check_Status : Boolean        := True;
      Revoke_After : Boolean        := False)
   is
      Reply_W : M.MessageWords;
      Msg     : constant M.Message := DM.From_Wire (Request);
   begin
      Call_Contract
        (Target       => Target,
         Op           => Op,
         Words        => Msg.words,
         Word_Count   => Msg.tag.length,
         Loan         => Loan,
         Reply_Words  => Reply_W,
         Outcome      => Outcome,
         Deadline_Ms  => Deadline_Ms,
         Flags        => Request.Flags,
         Reserved     => Request.Reserved,
         Check_Status => Check_Status,
         Revoke_After => Revoke_After,
         Reply_Wire   => Reply);
   end Call_Wire_With_Loan;

   procedure Acquire_Display
     (Target      : H.Endpoint;
      Output      : DSP.Output_Number := 0;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds    := Default_Deadline_Ms)
   is
      Wire  : constant DSP.Wire_Message :=
        DSP.With_Output (DSP.Encode_Lease_Request (DSP.Acquire_Display), Output);
      Reply : DSP.Wire_Message;
   begin
      Call_Wire (Target, CD.Op_Acquire_Display, Wire, Reply, Outcome, Deadline_Ms, Check_Status => True);
   end Acquire_Display;

   procedure Release_Display
     (Target      : H.Endpoint;
      Output      : DSP.Output_Number := 0;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds    := Default_Deadline_Ms)
   is
      Wire  : constant DSP.Wire_Message :=
        DSP.With_Output (DSP.Encode_Lease_Request (DSP.Release_Display), Output);
      Reply : DSP.Wire_Message;
   begin
      Call_Wire (Target, CD.Op_Release_Display, Wire, Reply, Outcome, Deadline_Ms, Check_Status => True);
   end Release_Display;

   procedure Attach_Buffer
     (Target      : H.Endpoint;
      Attachment  : DSP.Attachment_Request;
      Loan        : CuBit.Memory_Loans.Buffer;
      Output      : DSP.Output_Number := 0;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds    := Default_Deadline_Ms)
   is
      Wire  : DSP.Wire_Message;
      Reply : DSP.Wire_Message;
   begin
      if not DP.Valid_Layout (Attachment.Layout) then
         Outcome := (Kind => Invalid_Request, Status => DP.Invalid_Request);
         return;
      end if;
      Wire := DSP.With_Output (DSP.Encode_Attachment (Attachment), Output);
      Call_Wire_With_Loan
        (Target, CD.Op_Attach_Buffer, Wire, Loan, Reply, Outcome, Deadline_Ms, Check_Status => True);
   end Attach_Buffer;

   procedure Pool_Attach_Buffer
     (Target      : H.Endpoint;
      Attachment  : DPP.Attachment;
      Loan        : CuBit.Memory_Loans.Buffer;
      Output      : DSP.Output_Number := 0;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds    := Default_Deadline_Ms)
   is
      Wire  : DSP.Wire_Message;
      Reply : DSP.Wire_Message;
   begin
      if not DP.Valid_Layout (Attachment.Source.Layout) then
         Outcome := (Kind => Invalid_Request, Status => DP.Invalid_Request);
         return;
      end if;
      Wire := DSP.With_Output (DPP.Encode (Attachment), Output);
      Call_Wire_With_Loan
        (Target, CD.Op_Pool_Attach_Buffer, Wire, Loan, Reply, Outcome, Deadline_Ms, Check_Status => True);
   end Pool_Attach_Buffer;

   procedure Pool_Lend_Buffer
     (Target      : H.Endpoint;
      Attachment  : DPP.Attachment;
      Damage_Loan : CuBit.Memory_Loans.Buffer;
      Scanout_Mem : out MO.Memory;
      Loan_Info   : out DPP.Loan;
      Output      : DSP.Output_Number := 0;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds    := Default_Deadline_Ms)
   is
      C      : constant F.Operation_Contract := CD.Contract (CD.Op_Pool_Lend_Buffer);
      Wire   : DSP.Wire_Message;
      Msg    : M.Message;
      Sent   : HIPC.Sent_Handles (1 .. 1);
      Res    : HIPC.Call_Result;
      ReplyW : DSP.Wire_Message;
      Dummy  : M.MessageWords;
      Decoded_Loan : DPP.Loan_Decoding;
   begin
      Scanout_Mem := MO.No_Memory;
      Loan_Info := (Buffer => 1, Source => (Buffer_Id => 0, Layout => (others => <>)), On_Screen => False);
      Outcome := (Kind => Service_Unavailable, Status => DP.Invalid_Request);
      if not H.Valid (Target) then
         return;
      end if;
      if not DP.Valid_Layout (Attachment.Source.Layout) then
         Outcome := (Kind => Invalid_Request, Status => DP.Invalid_Request);
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Damage_Loan)
        or else CuBit.Memory_Loans.Byte_Length (Damage_Loan) < Unsigned_64 (C.Min_Loan_Bytes)
      then
         Outcome := (Kind => Loan_Failed, Status => DP.Invalid_Request);
         return;
      end if;

      Wire := DSP.With_Output (DPP.Encode_Lend_Request (Attachment), Output);
      Msg := DM.From_Wire (Wire);
      Sent (1) := CuBit.Memory_Loans.Lend (Damage_Loan, F.Loan_Writable (C.Loan));
      Res := HIPC.Call_With
        (Target   => Target,
         Msg      => Msg,
         Deadline => M.Deadline_After (Unsigned_64 (Deadline_Ms)),
         Handles  => Sent,
         Capacity => 1);
      if not Res.Answered then
         Classify_Reply (Res.Tag, Msg, False, Dummy, ReplyW, Outcome);
         return;
      end if;

      ReplyW := DM.To_Wire (Msg);
      Decoded_Loan := DPP.Decode_Loan (ReplyW);
      if not Decoded_Loan.Valid then
         Classify_Reply (Res.Tag, Msg, True, Dummy, ReplyW, Outcome);
         if Outcome.Kind = Done then
            Outcome := (Kind => Malformed_Reply, Status => DP.Invalid_Request);
         end if;
         return;
      end if;

      if Res.Received.Count = 1 then
         declare
            C_Item : constant HIPC.Carried := HIPC.Carried_At (Res.Received, 1);
         begin
            if C_Item.Kind = HIPC.Present then
               declare
                  Accepted : constant HIPC.Accepted_Memory := HIPC.Accept_Memory (C_Item);
               begin
                  if Accepted.OK then
                     Scanout_Mem := Accepted.Value;
                     Loan_Info := Decoded_Loan.Value;
                     Outcome := (Kind => Done, Status => DP.Success);
                  else
                     Outcome := (Kind => Loan_Failed, Status => DP.Invalid_Request);
                  end if;
               end;
            else
               Outcome := (Kind => Loan_Failed, Status => DP.Invalid_Request);
            end if;
         end;
      else
         Outcome := (Kind => Loan_Failed, Status => DP.Invalid_Request);
      end if;
   end Pool_Lend_Buffer;

   procedure Pool_Open_Session
     (Target      : H.Endpoint;
      Output      : DSP.Output_Number := 0;
      Session_ID  : out DSP.Live_ID;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds    := Default_Deadline_Ms)
   is
      Wire   : constant DSP.Wire_Message := DSP.With_Output (DPP.Encode_Open, Output);
      Reply  : DSP.Wire_Message;
      Status : DP.Status_Code;
   begin
      Session_ID := 1;
      Call_Wire (Target, CD.Op_Pool_Open_Session, Wire, Reply, Outcome, Deadline_Ms, Check_Status => False);
      if Outcome.Kind = Done then
         if Reply.Words (0) >= 1 and then Reply.Length >= 1 then
            Session_ID := DSP.Live_ID (Reply.Words (0));
         elsif Decode_Status (Reply.Words (0), Status) and then Status /= DP.Success then
            Outcome := (Kind => Map_Status (Status), Status => Status);
         else
            Outcome := (Kind => Malformed_Reply, Status => DP.Invalid_Request);
         end if;
      end if;
   end Pool_Open_Session;

   procedure Pool_Submit_Frame
     (Target      : H.Endpoint;
      Frame       : DPP.Frame;
      Output      : DSP.Output_Number := 0;
      Completion  : out DPP.Completion;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds    := Default_Deadline_Ms)
   is
      Wire    : constant DSP.Wire_Message := DSP.With_Output (DPP.Encode (Frame), Output);
      Reply   : DSP.Wire_Message;
      Decoded : DPP.Completion_Decoding;
      Status  : DP.Status_Code;
   begin
      Completion :=
        (Buffer => Frame.Buffer,
         Result =>
           (Session      => Frame.Request.Session,
            Frame        => Frame.Request.Frame,
            Outcome      => DSP.Rejected,
            Buffer_State => DSP.Not_Acquired,
            Timing       => <>));
      Call_Wire (Target, CD.Op_Pool_Submit_Frame, Wire, Reply, Outcome, Deadline_Ms, Check_Status => False);
      if Outcome.Kind = Done then
         Decoded := DPP.Decode_Completion (Reply);
         if Decoded.Valid then
            Completion := Decoded.Value;
         elsif Decode_Status (Reply.Words (0), Status) and then Status /= DP.Success then
            Outcome := (Kind => Map_Status (Status), Status => Status);
         else
            Outcome := (Kind => Malformed_Reply, Status => DP.Invalid_Request);
         end if;
      end if;
   end Pool_Submit_Frame;

end CuBit.Display.Client;
