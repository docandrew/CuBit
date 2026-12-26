------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Desktop_Messages;
with CuBit.Secure_Zero;

package body CuBit.Desktop.Client is

   package DM renames CuBit.Desktop_Messages;
   package M  renames CuBit.Messages;
   use type CD.Op_Kind;
   use type M.Call_Ending;
   use type F.Loan_Access;
   use type DP.Status_Code;
   use type DC.Status;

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
         when Denied              => return "desktop request denied";
         when Bad_Object          => return "desktop bad object";
         when Bad_State           => return "desktop bad state";
         when Invalid_Request     => return "invalid desktop request";
         when Unsupported         => return "unsupported desktop operation";
         when Resources_Exhausted => return "desktop resources exhausted";
         when Capture_Refused     => return DC.Reason (O.Capture_Status);
         when Malformed_Reply     => return "malformed desktop reply";
         when Service_Unavailable => return "desktop service unavailable";
         when Timed_Out           => return "desktop service timed out";
         when Loan_Failed         => return "desktop memory loan unavailable";
         when Call_Ended          => return "desktop call ended by server";
         when Call_Revoked        => return "desktop endpoint capability revoked";
      end case;
   end Describe;

   function Is_Capture_Op (Op : CD.Op_Kind) return Boolean is
     (Op = CD.Op_Capture_Announce or else Op = CD.Op_Capture_Frame);

   procedure Classify_Reply
     (Op           : CD.Op_Kind;
      Tag          : M.MessageTag;
      Msg          : M.Message;
      Check_Status : Boolean;
      Reply_Words  : out M.MessageWords;
      Reply_Wire   : out DP.Wire_Message;
      Outcome      : out Call_Outcome)
   is
      Status  : DP.Status_Code;
      Cap_Dec : DC.Status_Decoding;
   begin
      Reply_Words := Msg.words;
      Reply_Wire := DM.To_Wire (Msg);
      case M.Ending_Of (Tag) is
         when M.Call_Answered =>
            if Is_Capture_Op (Op) then
               Cap_Dec := DC.Decode_Status (Tag.label);
               if Cap_Dec.Valid then
                  if Cap_Dec.Value = DC.Captured then
                     Outcome := (Kind => Done, Status => DP.Success, Capture_Status => DC.Captured);
                  else
                     Outcome :=
                       (Kind           => Capture_Refused,
                        Status         => DP.Denied,
                        Capture_Status => Cap_Dec.Value);
                  end if;
               else
                  Outcome :=
                    (Kind           => Malformed_Reply,
                     Status         => DP.Invalid_Request,
                     Capture_Status => DC.Invalid_Request);
               end if;
            elsif not Check_Status then
               Outcome :=
                 (Kind => Done, Status => DP.Success, Capture_Status => DC.Invalid_Request);
            elsif Decode_Status (Msg.words (0), Status) then
               Outcome :=
                 (Kind           => Map_Status (Status),
                  Status         => Status,
                  Capture_Status => DC.Invalid_Request);
            else
               Outcome :=
                 (Kind           => Malformed_Reply,
                  Status         => DP.Invalid_Request,
                  Capture_Status => DC.Invalid_Request);
            end if;
         when M.Call_Timed_Out =>
            Outcome :=
              (Kind => Timed_Out, Status => DP.Invalid_Request, Capture_Status => DC.Invalid_Request);
         when M.Call_Revoked =>
            Outcome :=
              (Kind => Call_Revoked, Status => DP.Denied, Capture_Status => DC.Not_Authorized);
         when M.Call_Ended =>
            Outcome :=
              (Kind => Call_Ended, Status => DP.Invalid_Request, Capture_Status => DC.Invalid_Request);
         when M.Call_Not_Delivered =>
            Outcome :=
              (Kind           => Service_Unavailable,
               Status         => DP.Invalid_Request,
               Capture_Status => DC.Invalid_Request);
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
      Revoke_After : Boolean           := True;
      Wipe_After   : Boolean           := True;
      Reply_Wire   : out DP.Wire_Message)
   is
      C   : constant F.Operation_Contract := CD.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Reply_Wire := (others => <>);
      Outcome :=
        (Kind           => Service_Unavailable,
         Status         => DP.Invalid_Request,
         Capture_Status => DC.Invalid_Request);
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
         Outcome :=
           (Kind           => Loan_Failed,
            Status         => DP.Invalid_Request,
            Capture_Status => DC.Buffer_Refused);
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
      if Revoke_After
        and then Op /= CD.Op_Attach_Buffer
        and then Op /= CD.Op_Pub_Stage
      then
         CuBit.Memory_Loans.Revoke_Peers (Loan);
      end if;
      Classify_Reply (Op, Tag, Msg, Check_Status, Reply_Words, Reply_Wire, Outcome);
      if Wipe_After and then C.Wipe_Loan then
         CuBit.Secure_Zero.Wipe_Span
           (Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (Loan)));
      end if;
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
      Reply_Wire   : out DP.Wire_Message)
   is
      C   : constant F.Operation_Contract := CD.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Reply_Wire := (others => <>);
      Outcome :=
        (Kind           => Service_Unavailable,
         Status         => DP.Invalid_Request,
         Capture_Status => DC.Invalid_Request);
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
      Classify_Reply (Op, Tag, Msg, Check_Status, Reply_Words, Reply_Wire, Outcome);
   end Call_Contract_No_Loan;

   procedure Call_Wire
     (Target       : H.Endpoint;
      Op           : CD.Op_Kind;
      Request      : DP.Wire_Message;
      Reply        : out DP.Wire_Message;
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
      Request      : DP.Wire_Message;
      Loan         : CuBit.Memory_Loans.Buffer;
      Reply        : out DP.Wire_Message;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Check_Status : Boolean        := False;
      Revoke_After : Boolean        := True;
      Wipe_After   : Boolean        := True)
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
         Wipe_After   => Wipe_After,
         Reply_Wire   => Reply);
   end Call_Wire_With_Loan;

   procedure Hello
     (Target      : H.Endpoint;
      Result      : out DP.Hello_Result;
      Outcome     : out Call_Outcome;
      Revision    : DP.Protocol_Revision := DP.Current_Revision;
      Deadline_Ms : F.Milliseconds       := Default_Deadline_Ms)
   is
      Wire  : constant DP.Wire_Message := DP.Encode_Hello (Revision);
      Reply : DP.Wire_Message;
   begin
      Result := (Status => DP.Invalid_Request);
      Call_Wire (Target, CD.Op_Hello, Wire, Reply, Outcome, Deadline_Ms, Check_Status => False);
      if Outcome.Kind = Done then
         Result := DP.Decode_Hello_Result (Reply);
         if Result.Status /= DP.Success then
            Outcome :=
              (Kind           => Map_Status (Result.Status),
               Status         => Result.Status,
               Capture_Status => DC.Invalid_Request);
         end if;
      end if;
   end Hello;

   procedure Goodbye
     (Target      : H.Endpoint;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Wire  : constant DP.Wire_Message := DP.Encode_Empty_Request (DP.Goodbye);
      Reply : DP.Wire_Message;
   begin
      Call_Wire (Target, CD.Op_Goodbye, Wire, Reply, Outcome, Deadline_Ms, Check_Status => True);
   end Goodbye;

   procedure Get_Information
     (Target      : H.Endpoint;
      Info        : out DP.Information_Result;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Wire  : constant DP.Wire_Message := DP.Encode_Empty_Request (DP.Get_Information);
      Reply : DP.Wire_Message;
   begin
      Info := (Status => DP.Invalid_Request);
      Call_Wire (Target, CD.Op_Get_Information, Wire, Reply, Outcome, Deadline_Ms, Check_Status => False);
      if Outcome.Kind = Done then
         Info := DP.Decode_Information_Result (Reply);
         if Info.Status /= DP.Success then
            Outcome :=
              (Kind           => Map_Status (Info.Status),
               Status         => Info.Status,
               Capture_Status => DC.Invalid_Request);
         end if;
      end if;
   end Get_Information;

   procedure Stage_Buffer
     (Target      : H.Endpoint;
      Request     : Pub.Stage_Request;
      Loan        : CuBit.Memory_Loans.Buffer;
      Receipt     : out Pub.Receipt;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Wire  : constant DP.Wire_Message := Pub.Encode_Stage (Request);
      Reply : DP.Wire_Message;
   begin
      Receipt := (Status => DP.Invalid_Request);
      Call_Wire_With_Loan
        (Target, CD.Op_Pub_Stage, Wire, Loan, Reply, Outcome, Deadline_Ms,
         Check_Status => False, Revoke_After => False, Wipe_After => False);
      if Outcome.Kind = Done then
         Receipt := Pub.Decode_Receipt (Reply, Pub.Stage_Label);
         if Receipt.Status /= DP.Success then
            Outcome :=
              (Kind           => Map_Status (Receipt.Status),
               Status         => Receipt.Status,
               Capture_Status => DC.Invalid_Request);
         end if;
      end if;
   end Stage_Buffer;

   procedure Publish_Buffer
     (Target      : H.Endpoint;
      Request     : Pub.Publish_Request;
      Receipt     : out Pub.Receipt;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Wire  : DP.Wire_Message;
      Reply : DP.Wire_Message;
   begin
      Receipt := (Status => DP.Invalid_Request);
      if not DP.Valid_Damage (Request.Area) then
         Outcome :=
           (Kind           => Invalid_Request,
            Status         => DP.Invalid_Request,
            Capture_Status => DC.Invalid_Request);
         return;
      end if;
      Wire := Pub.Encode_Publish (Request);
      Call_Wire (Target, CD.Op_Pub_Publish, Wire, Reply, Outcome, Deadline_Ms, Check_Status => False);
      if Outcome.Kind = Done then
         Receipt := Pub.Decode_Receipt (Reply, Pub.Publish_Label);
         if Receipt.Status /= DP.Success then
            Outcome :=
              (Kind           => Map_Status (Receipt.Status),
               Status         => Receipt.Status,
               Capture_Status => DC.Invalid_Request);
         end if;
      end if;
   end Publish_Buffer;

   procedure Clipboard_Offer
     (Target       : H.Endpoint;
      Request      : CCP.Offer_Request;
      Payload      : Byte_Array;
      Loan         : CuBit.Memory_Loans.Buffer;
      Receipt      : out CCP.Offer_Receipt;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms)
   is
      Total_Bytes : Natural;
      Wire        : DP.Wire_Message;
      Reply       : DP.Wire_Message;
   begin
      Receipt := (Status => DP.Invalid_Request);
      if not CCP.Well_Formed (Request.Shape) then
         Outcome :=
           (Kind           => Invalid_Request,
            Status         => DP.Invalid_Request,
            Capture_Status => DC.Invalid_Request);
         return;
      end if;
      Total_Bytes := Natural (CCP.Total (Request.Shape));
      if Payload'Length /= Total_Bytes or else Total_Bytes = 0 then
         Outcome :=
           (Kind           => Invalid_Request,
            Status         => DP.Invalid_Request,
            Capture_Status => DC.Invalid_Request);
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Loan)
        or else CuBit.Memory_Loans.Byte_Length (Loan) < Unsigned_64 (Total_Bytes)
      then
         Outcome :=
           (Kind           => Loan_Failed,
            Status         => DP.Invalid_Request,
            Capture_Status => DC.Invalid_Request);
         return;
      end if;

      declare
         Dst : Byte_Array (1 .. Total_Bytes) with Import, Address => Loan.Base;
      begin
         Dst := Payload;
      end;

      Wire := CCP.Encode (Request);
      Call_Wire_With_Loan
        (Target, CD.Op_Clipboard_Offer, Wire, Loan, Reply, Outcome, Deadline_Ms,
         Check_Status => False, Revoke_After => True, Wipe_After => False);
      CuBit.Secure_Zero.Wipe_Span (Loan.Base, Total_Bytes);

      if Outcome.Kind = Done then
         Receipt := CCP.Decode_Offer_Receipt (Reply);
         if Receipt.Status /= DP.Success then
            Outcome :=
              (Kind           => Map_Status (Receipt.Status),
               Status         => Receipt.Status,
               Capture_Status => DC.Invalid_Request);
         end if;
      end if;
   end Clipboard_Offer;

   procedure Clipboard_Paste
     (Target      : H.Endpoint;
      Request     : CCP.Paste_Request;
      Loan        : CuBit.Memory_Loans.Buffer;
      Output      : out Byte_Array;
      Copied_Len  : out Natural;
      Receipt     : out CCP.Paste_Receipt;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Wire        : constant DP.Wire_Message := CCP.Encode (Request);
      Reply       : DP.Wire_Message;
      Total_Bytes : Natural := 0;
   begin
      Output := [others => 0];
      Copied_Len := 0;
      Receipt := (Status => DP.Invalid_Request);
      Call_Wire_With_Loan
        (Target, CD.Op_Clipboard_Paste, Wire, Loan, Reply, Outcome, Deadline_Ms,
         Check_Status => False, Revoke_After => True, Wipe_After => False);
      if Outcome.Kind = Done then
         Receipt := CCP.Decode_Paste_Receipt (Reply);
         if Receipt.Status = DP.Success then
            Total_Bytes := Natural (CCP.Total (Receipt.Shape));
            if Total_Bytes > Output'Length
              or else Unsigned_64 (Total_Bytes) > CuBit.Memory_Loans.Byte_Length (Loan)
            then
               Outcome :=
                 (Kind           => Malformed_Reply,
                  Status         => DP.Invalid_Request,
                  Capture_Status => DC.Invalid_Request);
            elsif Total_Bytes > 0 then
               declare
                  Src : Byte_Array (1 .. Total_Bytes) with Import, Address => Loan.Base;
               begin
                  Output (Output'First .. Output'First + Total_Bytes - 1) := Src;
                  Copied_Len := Total_Bytes;
               end;
            end if;
         else
            Outcome :=
              (Kind           => Map_Status (Receipt.Status),
               Status         => Receipt.Status,
               Capture_Status => DC.Invalid_Request);
         end if;
      end if;
      if CuBit.Memory_Loans.Ready (Loan) then
         CuBit.Secure_Zero.Wipe_Span
           (Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (Loan)));
      end if;
   end Clipboard_Paste;

   procedure Capture_Announce
     (Target      : H.Endpoint;
      State       : DC.Session_State;
      Peer_Text   : String;
      Allowed_Now : out Boolean;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Words   : M.MessageWords := [others => 0];
      Reply_W : M.MessageWords;
      Reply_M : DP.Wire_Message;
      Packed  : array (1 .. DC.Peer_Text_Bytes) of Unsigned_8 := [others => 0];
      Limit   : constant Natural := Natural'Min (Peer_Text'Length, DC.Peer_Text_Bytes);
   begin
      Allowed_Now := False;
      Words (0) := Unsigned_64 (DC.Session_State'Enum_Rep (State));
      for I in 1 .. Limit loop
         Packed (I) := Unsigned_8 (Character'Pos (Peer_Text (Peer_Text'First + I - 1)));
      end loop;
      for Word_Idx in 0 .. 2 loop
         declare
            Acc : Unsigned_64 := 0;
         begin
            for Byte_Idx in 0 .. 7 loop
               Acc := Acc or Shift_Left
                 (Unsigned_64 (Packed (Word_Idx * 8 + Byte_Idx + 1)), Byte_Idx * 8);
            end loop;
            Words (1 + Word_Idx) := Acc;
         end;
      end loop;
      Call_Contract_No_Loan
        (Target       => Target,
         Op           => CD.Op_Capture_Announce,
         Words        => Words,
         Word_Count   => DC.Request_Words,
         Reply_Words  => Reply_W,
         Outcome      => Outcome,
         Deadline_Ms  => Deadline_Ms,
         Check_Status => False,
         Reply_Wire   => Reply_M);
      if Outcome.Kind = Done then
         Allowed_Now := Reply_W (0) /= 0;
      end if;
   end Capture_Announce;

   procedure Capture_Frame
     (Target      : H.Endpoint;
      Output_Idx  : Unsigned_64;
      Area        : DC.Area;
      Loan        : CuBit.Memory_Loans.Buffer;
      Info        : out Capture_Info;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Words   : M.MessageWords := [others => 0];
      Reply_W : M.MessageWords;
      Reply_M : DP.Wire_Message;
   begin
      Info := (others => <>);
      if not CuBit.Memory_Loans.Ready (Loan) then
         Outcome :=
           (Kind           => Loan_Failed,
            Status         => DP.Invalid_Request,
            Capture_Status => DC.Buffer_Refused);
         return;
      end if;
      Words (0) := 0;
      Words (1) := CuBit.Memory_Loans.Byte_Length (Loan);
      Words (2) := Output_Idx;
      Words (3) := DC.Encode_Area (Area);
      Call_Contract
        (Target       => Target,
         Op           => CD.Op_Capture_Frame,
         Words        => Words,
         Word_Count   => DC.Request_Words,
         Loan         => Loan,
         Reply_Words  => Reply_W,
         Outcome      => Outcome,
         Deadline_Ms  => Deadline_Ms,
         Check_Status => False,
         Revoke_After => True,
         Wipe_After   => False,
         Reply_Wire   => Reply_M);
      if Outcome.Kind = Done or else Outcome.Capture_Status = DC.Buffer_Too_Small then
         Info.Width  := DC.Coordinate (Unsigned_64'Min (DC.Width_Of (Reply_W (0)), Unsigned_64 (DC.Coordinate'Last)));
         Info.Height := DC.Coordinate (Unsigned_64'Min (DC.Height_Of (Reply_W (0)), Unsigned_64 (DC.Coordinate'Last)));
         Info.Bytes  := Reply_W (1);
         Info.Serial := Reply_W (2);
      end if;
   end Capture_Frame;

end CuBit.Desktop.Client;
