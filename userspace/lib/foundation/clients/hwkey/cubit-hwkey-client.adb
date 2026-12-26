------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Secure_Zero;

package body CuBit.HWKey.Client is

   package M renames CuBit.Messages;
   use type M.Call_Ending;
   use type F.Loan_Access;

   function Decode_Error (Raw : Unsigned_64) return Outcome_Kind is
   begin
      if Raw = HP.Err_Unauthorized then
         return Unauthorized;
      elsif Raw = HP.Err_No_Key then
         return No_Key;
      elsif Raw = HP.Err_Bad_Request then
         return Bad_Request;
      elsif Raw = HP.Err_Denied then
         return Denied;
      elsif Raw = HP.Err_Transport then
         return Transport_Error;
      elsif Raw = HP.Err_Procmgr then
         return Procmgr_Error;
      else
         return Protocol_Error;
      end if;
   end Decode_Error;

   function Describe (O : Call_Outcome) return String is
   begin
      case O.Kind is
         when Done                => return "ok";
         when Service_Unavailable => return "hardware key service unavailable";
         when Timed_Out           => return "hardware key operation timed out";
         when Loan_Failed         => return "hardware key transfer buffer unavailable";
         when Unauthorized        => return "hardware key operation unauthorized";
         when No_Key              => return "no hardware security key present";
         when Bad_Request         => return "invalid hardware key request";
         when Denied              => return "hardware key operation denied";
         when Transport_Error     => return "hardware key USB transport error";
         when Procmgr_Error       => return "procmgr claims update failed";
         when Protocol_Error      => return "hardware key protocol error";
      end case;
   end Describe;

   procedure Classify_Reply
     (Tag         : M.MessageTag;
      Msg         : M.Message;
      Reply_Words : out M.MessageWords;
      Outcome     : out Call_Outcome)
   is
   begin
      Reply_Words := Msg.words;
      case M.Ending_Of (Tag) is
         when M.Call_Answered =>
            if Tag.label = HP.Reply_OK then
               Outcome := (Kind => Done, Raw_Code => 0);
            elsif Tag.label = HP.Reply_Error then
               Outcome := (Kind => Decode_Error (Msg.words (0)), Raw_Code => Msg.words (0));
            else
               Outcome := (Kind => Protocol_Error, Raw_Code => Unsigned_64 (Tag.label));
            end if;
         when M.Call_Timed_Out =>
            Outcome := (Kind => Timed_Out, Raw_Code => 0);
         when others =>
            Outcome := (Kind => Service_Unavailable, Raw_Code => 0);
      end case;
   end Classify_Reply;

   procedure Call_Contract
     (Target      : H.Endpoint;
      Op          : CH.Op_Kind;
      Words       : M.MessageWords;
      Word_Count  : Unsigned_8;
      Loan        : CuBit.Memory_Loans.Buffer;
      Reply_Words : out M.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms;
      Wipe_After  : Boolean        := True)
   is
      C   : constant F.Operation_Contract := CH.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Outcome := (Kind => Service_Unavailable, Raw_Code => 0);
      if not H.Valid (Target) then
         return;
      end if;
      if C.Loan = F.None then
         Call_Contract_No_Loan (Target, Op, Words, Word_Count, Reply_Words, Outcome, Deadline_Ms);
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Loan)
        or else CuBit.Memory_Loans.Byte_Length (Loan) < Unsigned_64 (C.Min_Loan_Bytes)
      then
         Outcome := (Kind => Loan_Failed, Raw_Code => 0);
         return;
      end if;
      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => Word_Count,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words := Words;
      Tag := CuBit.Memory_Loans.Call_Lending
        (Target   => Target,
         Msg      => Msg,
         Item     => Loan,
         Writable => F.Loan_Writable (C.Loan),
         Deadline => M.Deadline_After (Unsigned_64 (Deadline_Ms)));
      CuBit.Memory_Loans.Revoke_Peers (Loan);
      Classify_Reply (Tag, Msg, Reply_Words, Outcome);
      if Wipe_After and then C.Wipe_Loan then
         CuBit.Secure_Zero.Wipe_Span
           (Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (Loan)));
      end if;
   end Call_Contract;

   procedure Call_Contract_No_Loan
     (Target      : H.Endpoint;
      Op          : CH.Op_Kind;
      Words       : M.MessageWords;
      Word_Count  : Unsigned_8;
      Reply_Words : out M.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      C   : constant F.Operation_Contract := CH.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Outcome := (Kind => Service_Unavailable, Raw_Code => 0);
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
      Classify_Reply (Tag, Msg, Reply_Words, Outcome);
   end Call_Contract_No_Loan;

   procedure Get_Status
     (Target      : H.Endpoint;
      Flags       : out Unsigned_64;
      Generation  : out Unsigned_64;
      Auth_Info   : out Unsigned_64;
      Removals    : out Unsigned_64;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := 1_000)
   is
      Reply_W : M.MessageWords;
   begin
      Flags := 0;
      Generation := 0;
      Auth_Info := 0;
      Removals := 0;
      Call_Contract_No_Loan
        (Target      => Target,
         Op          => CH.Op_Status,
         Words       => [others => 0],
         Word_Count  => 0,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
      if Outcome.Kind = Done then
         Flags      := Reply_W (0);
         Generation := Reply_W (1);
         Auth_Info  := Reply_W (2);
         Removals   := Reply_W (3);
      end if;
   end Get_Status;

   procedure Derive_PIV_ECDH
     (Target          : H.Endpoint;
      PIN             : String;
      Curve           : ECDH_Curve;
      Peer_Public     : HP.Byte_97;
      Peer_Len        : Positive;
      Allow_Provision : Boolean;
      Loan            : CuBit.Memory_Loans.Buffer;
      Shared_Secret   : out HP.Byte_48;
      Shared_Len      : out Natural;
      FIDO_Or_Unlock  : out Unsigned_64;
      Outcome         : out Call_Outcome;
      Deadline_Ms     : F.Milliseconds := Default_Deadline_Ms)
   is
      Alg_Code  : constant Unsigned_8 := (if Curve = Curve_P384 then 16#14# else 16#11#);
      Need_Peer : constant Positive   := (if Curve = Curve_P384 then 97 else 65);
      Reply_W   : M.MessageWords;
   begin
      Shared_Secret := [others => 0];
      Shared_Len := 0;
      FIDO_Or_Unlock := HP.Unlock_PIN_Required;
      if PIN'Length not in 6 .. 8 or else Peer_Len /= Need_Peer then
         Outcome := (Kind => Bad_Request, Raw_Code => HP.Err_Bad_Request);
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Loan)
        or else CuBit.Memory_Loans.Byte_Length (Loan) < Unsigned_64 (CH.Contract (CH.Op_PIV_ECDH_Derive).Min_Loan_Bytes)
      then
         Outcome := (Kind => Loan_Failed, Raw_Code => 0);
         return;
      end if;
      declare
         Wire : HP.Vault_PIV_ECDH_Wire with Import, Address => Loan.Base;
      begin
         CuBit.Secure_Zero.Wipe_Span
           (Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (Loan)));
         Wire := (others => <>);
         Wire.PIN_Len := Unsigned_16 (PIN'Length);
         Wire.Alg_Code := Alg_Code;
         Wire.Peer_Len := Unsigned_8 (Peer_Len);
         Wire.Allow_Provision := (if Allow_Provision then 1 else 0);
         Wire.PIN (1 .. PIN'Length) := PIN;
         Wire.Peer_Pub := Peer_Public;
         Call_Contract
           (Target      => Target,
            Op          => CH.Op_PIV_ECDH_Derive,
            Words       => [others => 0],
            Word_Count  => 0,
            Loan        => Loan,
            Reply_Words => Reply_W,
            Outcome     => Outcome,
            Deadline_Ms => Deadline_Ms,
            Wipe_After  => False);
         if Outcome.Kind = Done then
            FIDO_Or_Unlock := Reply_W (0);
            if FIDO_Or_Unlock = HP.Unlock_Granted and then Reply_W (1) in 32 | 48 then
               Shared_Len := Natural (Reply_W (1));
               Shared_Secret := Wire.Shared_Out;
            end if;
         end if;
         CuBit.Secure_Zero.Wipe_Span
           (Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (Loan)));
      end;
   end Derive_PIV_ECDH;

   procedure Derive_FIDO2_HMAC_Secret
     (Target      : H.Endpoint;
      Is_Make     : Boolean;
      PIN         : String;
      Salt        : HP.Byte_32;
      Cred_ID_In  : HP.Byte_256;
      Cred_Len_In : Natural;
      Loan        : CuBit.Memory_Loans.Buffer;
      Cred_ID_Out : out HP.Byte_256;
      Cred_Len    : out Natural;
      HMAC_Out    : out HP.Byte_32;
      FIDO_Status : out Unsigned_64;
      Retries     : out Unsigned_64;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Op      : constant CH.Op_Kind :=
        (if Is_Make then CH.Op_FIDO2_Make_Vault_Cred else CH.Op_FIDO2_HMAC_Secret);
      Reply_W : M.MessageWords;
   begin
      Cred_ID_Out := [others => 0];
      Cred_Len := 0;
      HMAC_Out := [others => 0];
      FIDO_Status := HP.FIDO2_Transport_Err;
      Retries := 0;
      if PIN'Length = 0 or else PIN'Length > HP.Max_FIDO2_PIN_Len
        or else (not Is_Make and then Cred_Len_In not in 1 .. HP.Max_FIDO2_Cred_ID)
      then
         Outcome := (Kind => Bad_Request, Raw_Code => HP.Err_Bad_Request);
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Loan)
        or else CuBit.Memory_Loans.Byte_Length (Loan) < Unsigned_64 (CH.Contract (Op).Min_Loan_Bytes)
      then
         Outcome := (Kind => Loan_Failed, Raw_Code => 0);
         return;
      end if;
      declare
         Wire : HP.Vault_FIDO2_Wire with Import, Address => Loan.Base;
      begin
         CuBit.Secure_Zero.Wipe_Span
           (Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (Loan)));
         Wire := (others => <>);
         Wire.PIN_Len := Unsigned_16 (PIN'Length);
         Wire.PIN (1 .. PIN'Length) := PIN;
         Wire.Salt := Salt;
         if not Is_Make then
            Wire.Cred_ID_Len := Unsigned_16 (Cred_Len_In);
            Wire.Cred_ID := Cred_ID_In;
         end if;
         Call_Contract
           (Target      => Target,
            Op          => Op,
            Words       => [others => 0],
            Word_Count  => 0,
            Loan        => Loan,
            Reply_Words => Reply_W,
            Outcome     => Outcome,
            Deadline_Ms => Deadline_Ms,
            Wipe_After  => False);
         if Outcome.Kind = Done then
            FIDO_Status := Reply_W (0);
            if FIDO_Status = HP.FIDO2_OK then
               Cred_Len := Natural (Unsigned_64'Min (Reply_W (1), Unsigned_64 (HP.Max_FIDO2_Cred_ID)));
               Cred_ID_Out := Wire.Cred_ID;
               HMAC_Out := Wire.HMAC_Out;
            else
               Retries := Reply_W (1);
            end if;
         end if;
         CuBit.Secure_Zero.Wipe_Span
           (Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (Loan)));
      end;
   end Derive_FIDO2_HMAC_Secret;

end CuBit.HWKey.Client;
