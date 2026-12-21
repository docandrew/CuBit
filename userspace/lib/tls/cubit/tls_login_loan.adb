------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK L6 connection-lending state machine implementation (SEC-029.7).
------------------------------------------------------------------------------
pragma Ada_2022;

package body TLS_Login_Loan with
   SPARK_Mode => On
is
   procedure Offer_Loan
     (State            : in out Loan_State;
      Chan_Owner       : in     Unsigned_64;
      Caller_PID       : in     Unsigned_64;
      Chan_Established : in     Boolean;
      Pending_IO       : in     Boolean;
      Bytes_Tx         : in     Byte_Count;
      Bytes_Rx         : in     Byte_Count;
      Borrower_PID     : in     Unsigned_64;
      New_Token        : in     LHP.Loan_Token;
      Now_Ms           : in     Unsigned_64;
      Timeout_Ms       : in     Unsigned_64;
      Status           : out    Loan_Error;
      OK               : out    Boolean)
   is
   begin
      OK := False;

      if Chan_Owner = 0 or else Chan_Owner /= Caller_PID then
         Status := Err_Wrong_Owner;
         return;
      end if;

      if not Chan_Established then
         Status := Err_Not_Established;
         return;
      end if;

      if Pending_IO then
         Status := Err_Pending_IO;
         return;
      end if;

      if State.Loan_Used or else State.Phase /= Idle then
         Status := Err_Already_Used;
         return;
      end if;

      if Bytes_Tx /= 0 or else Bytes_Rx /= 0 then
         Status := Err_Not_Untouched;
         return;
      end if;

      if Borrower_PID = 0 or else Borrower_PID = Chan_Owner then
         Status := Err_Invalid_Borrower;
         return;
      end if;

      if New_Token = LHP.No_Loan_Token then
         Status := Err_Invalid_Token;
         return;
      end if;

      State.Loan_Used := True;
      State.Phase     := Offered;
      State.Borrower  := Borrower_PID;
      State.Token     := New_Token;
      if Now_Ms <= Unsigned_64'Last - Timeout_Ms then
         State.Deadline_Ms := Now_Ms + Timeout_Ms;
      else
         State.Deadline_Ms := Unsigned_64'Last;
      end if;
      Status := Err_None;
      OK     := True;
   end Offer_Loan;

   procedure Claim_Loan
     (State                : in out Loan_State;
      Has_Login_Helper_Tag : in     Boolean;
      Caller_PID           : in     Unsigned_64;
      Chan_Owner           : in     Unsigned_64;
      Claimed_Owner_PID    : in     Unsigned_64;
      Presented_Token      : in     LHP.Loan_Token;
      Now_Ms               : in     Unsigned_64;
      Should_Close         : out    Boolean;
      Status               : out    Loan_Error;
      OK                   : out    Boolean)
   is
   begin
      Should_Close := False;
      OK           := False;

      if not Has_Login_Helper_Tag then
         Status := Err_Unauthorized_Helper;
         return;
      end if;

      if State.Phase /= Offered then
         Status := Err_Wrong_Phase;
         return;
      end if;

      if Caller_PID = 0 or else Caller_PID /= State.Borrower then
         Status := Err_Invalid_Borrower;
         return;
      end if;

      if Chan_Owner = 0 or else Claimed_Owner_PID /= Chan_Owner then
         Status := Err_Wrong_Owner;
         return;
      end if;

      --  Designated borrower attempted to claim: check expiry and token.
      --  Any bad token or expired claim burns the loan and closes the channel
      --  so brute-forcing the one-shot token is impossible.
      if Now_Ms >= State.Deadline_Ms then
         State.Phase       := Idle;
         State.Borrower    := 0;
         State.Token       := LHP.No_Loan_Token;
         State.Deadline_Ms := Unsigned_64'Last;
         Should_Close      := True;
         Status            := Err_Wrong_Phase;
         return;
      end if;

      if Presented_Token = LHP.No_Loan_Token
        or else not Tokens_Equal (Presented_Token, State.Token)
      then
         State.Phase       := Idle;
         State.Borrower    := 0;
         State.Token       := LHP.No_Loan_Token;
         State.Deadline_Ms := Unsigned_64'Last;
         Should_Close      := True;
         Status            := Err_Invalid_Token;
         return;
      end if;

      State.Phase := Borrowed;
      State.Token := LHP.No_Loan_Token;
      Status      := Err_None;
      OK          := True;
   end Claim_Loan;

   procedure Finish_Loan
     (State                : in out Loan_State;
      Has_Login_Helper_Tag : in     Boolean;
      Caller_PID           : in     Unsigned_64;
      Disposition          : in     LHP.Return_Disposition;
      Should_Close         : out    Boolean;
      Status               : out    Loan_Error;
      OK                   : out    Boolean)
   is
   begin
      Should_Close := False;
      OK           := False;

      if not Has_Login_Helper_Tag then
         Status := Err_Unauthorized_Helper;
         return;
      end if;

      if State.Phase /= Borrowed then
         Status := Err_Wrong_Phase;
         return;
      end if;

      if Caller_PID = 0 or else Caller_PID /= State.Borrower then
         Status := Err_Invalid_Borrower;
         return;
      end if;

      State.Phase       := Idle;
      State.Borrower    := 0;
      State.Token       := LHP.No_Loan_Token;
      State.Deadline_Ms := Unsigned_64'Last;
      Should_Close      := (Disposition = LHP.Close_Failed);
      Status            := Err_None;
      OK                := True;
   end Finish_Loan;

   procedure Force_Abort (State : in out Loan_State) is
   begin
      State.Loan_Used   := True;
      State.Phase       := Idle;
      State.Borrower    := 0;
      State.Token       := LHP.No_Loan_Token;
      State.Deadline_Ms := Unsigned_64'Last;
   end Force_Abort;

end TLS_Login_Loan;
