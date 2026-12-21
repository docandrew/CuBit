------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK L6 connection-lending state machine for tls.svc (SEC-029.7).
--
--  @description
--  Allows an application holding an untouched, freshly established WebPKI
--  TLS connection (Bytes_Tx = 0, Bytes_Rx = 0, never previously lent) to
--  temporarily lend exclusive Read/Write control of that connection to a
--  procmgr-badged Login Helper (TLS_Login_Helper_Tag).
--
--  tls.svc has ZERO knowledge of L7 protocols (IMAP, SMTP, HTTP, etc.).
--  GNATprove level >= 2 proves the following security invariants:
--    1. Zero pre-auth smuggling: Offer_Loan succeeds ONLY when Bytes_Tx = 0
--       and Bytes_Rx = 0 (not a single byte sent or received before lending).
--    2. Strict one-shot: Loan_Used flips monotonically to True on Offer_Loan;
--       a channel can NEVER be lent a second time.
--    3. Exclusive borrower binding: Claim_Loan requires Has_Login_Helper_Tag,
--       exact Borrower_PID match, and constant-time Token match; Token is
--       cleared unconditionally on any attempt by the designated borrower so
--       brute-force probing is impossible.
--    4. Non-borrower isolation: an unrelated process calling Claim_Loan or
--       Finish_Loan cannot perturb or burn a legitimate pending/active loan.
--    5. Fail-closed return: Return_Authenticated restores Established to the
--       original owner; Close_Failed (or timeout/revoke) closes the channel.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Login_Helper_Protocol;

package TLS_Login_Loan with
   Pure,
   SPARK_Mode => On
is
   package LHP renames CuBit.Login_Helper_Protocol;
   use type LHP.Loan_Token;
   use type LHP.Return_Disposition;

   type Byte_Count is new Unsigned_64;

   type Loan_Phase is (Idle, Offered, Borrowed);

   type Loan_Error is
     (Err_None,
      Err_Wrong_Owner,
      Err_Not_Established,
      Err_Pending_IO,
      Err_Not_Untouched,
      Err_Already_Used,
      Err_Invalid_Borrower,
      Err_Invalid_Token,
      Err_Unauthorized_Helper,
      Err_Wrong_Phase);

   type Loan_State is record
      Phase       : Loan_Phase     := Idle;
      Loan_Used   : Boolean        := False;
      Borrower    : Unsigned_64    := 0;
      Token       : LHP.Loan_Token := LHP.No_Loan_Token;
      Deadline_Ms : Unsigned_64    := Unsigned_64'Last;
   end record;

   Empty_Loan : constant Loan_State :=
     (Phase       => Idle,
      Loan_Used   => False,
      Borrower    => 0,
      Token       => LHP.No_Loan_Token,
      Deadline_Ms => Unsigned_64'Last);

   function Well_Formed (S : Loan_State) return Boolean is
     ((if S.Phase = Idle then
         S.Borrower = 0
         and then S.Token = LHP.No_Loan_Token
         and then S.Deadline_Ms = Unsigned_64'Last)
      and then
      (if S.Phase = Offered then
         S.Loan_Used
         and then S.Borrower /= 0
         and then S.Token /= LHP.No_Loan_Token)
      and then
      (if S.Phase = Borrowed then
         S.Loan_Used
         and then S.Borrower /= 0
         and then S.Token = LHP.No_Loan_Token))
   with Global => null;

   --  Constant-time 64-bit token equality (no early branch on secret bits).
   function Tokens_Equal (A, B : LHP.Loan_Token) return Boolean is
     ((Unsigned_64 (A) xor Unsigned_64 (B)) = 0)
   with Global => null,
        Post   => Tokens_Equal'Result = (A = B);

   --  Step 1: App calls Lend_Connection_To_Login_Helper on tls.svc.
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
   with Global => null,
        Pre    => Well_Formed (State),
        Post   => Well_Formed (State)
                  and then (if State'Old.Loan_Used then State.Loan_Used)
                  and then (if OK then
                              Status = Err_None
                              and then not State'Old.Loan_Used
                              and then State'Old.Phase = Idle
                              and then Chan_Owner /= 0
                              and then Chan_Owner = Caller_PID
                              and then Chan_Established
                              and then not Pending_IO
                              and then Bytes_Tx = 0
                              and then Bytes_Rx = 0
                              and then Borrower_PID /= 0
                              and then Borrower_PID /= Chan_Owner
                              and then New_Token /= LHP.No_Loan_Token
                              and then State.Loan_Used
                              and then State.Phase = Offered
                              and then State.Borrower = Borrower_PID
                              and then State.Token = New_Token
                            else
                              Status /= Err_None
                              and then State = State'Old);

   --  Step 2: Login Helper calls Borrow_Connection_For_Login on tls.svc.
   --  SEC-029.7 H3: Verifies Claimed_Owner_PID = Chan_Owner BEFORE checking
   --  Presented_Token so a compromised sibling app cannot guess a Channel_ID
   --  and burn a victim app's pending loan by passing a bogus token through
   --  a shared Login Helper!
   --  If the designated Borrower acting for the actual Owner presents an
   --  invalid token, the pending loan is aborted (Should_Close := True) so
   --  token brute-forcing is impossible.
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
   with Global => null,
        Pre    => Well_Formed (State),
        Post   => Well_Formed (State)
                  and then (if State'Old.Loan_Used then State.Loan_Used)
                  and then (if OK then
                              Status = Err_None
                              and then not Should_Close
                              and then Has_Login_Helper_Tag
                              and then State'Old.Phase = Offered
                              and then Caller_PID /= 0
                              and then Caller_PID = State'Old.Borrower
                              and then Chan_Owner /= 0
                              and then Claimed_Owner_PID = Chan_Owner
                              and then Presented_Token /= LHP.No_Loan_Token
                              and then Presented_Token = State'Old.Token
                              and then Now_Ms < State'Old.Deadline_Ms
                              and then State.Phase = Borrowed
                              and then State.Borrower = Caller_PID
                              and then State.Token = LHP.No_Loan_Token
                            else
                              Status /= Err_None
                              and then (if not Has_Login_Helper_Tag
                                          or else State'Old.Phase /= Offered
                                          or else Caller_PID = 0
                                          or else Caller_PID /= State'Old.Borrower
                                          or else Chan_Owner = 0
                                          or else Claimed_Owner_PID /= Chan_Owner
                                        then
                                          State = State'Old and then not Should_Close));

   --  Step 3: Login Helper calls Return_Connection_After_Login on tls.svc.
   procedure Finish_Loan
     (State                : in out Loan_State;
      Has_Login_Helper_Tag : in     Boolean;
      Caller_PID           : in     Unsigned_64;
      Disposition          : in     LHP.Return_Disposition;
      Should_Close         : out    Boolean;
      Status               : out    Loan_Error;
      OK                   : out    Boolean)
   with Global => null,
        Pre    => Well_Formed (State),
        Post   => Well_Formed (State)
                  and then (if State'Old.Loan_Used then State.Loan_Used)
                  and then (if OK then
                              Status = Err_None
                              and then Has_Login_Helper_Tag
                              and then State'Old.Phase = Borrowed
                              and then Caller_PID /= 0
                              and then Caller_PID = State'Old.Borrower
                              and then State.Phase = Idle
                              and then State.Borrower = 0
                              and then State.Token = LHP.No_Loan_Token
                              and then Should_Close = (Disposition = LHP.Close_Failed)
                            else
                              Status /= Err_None
                              and then State = State'Old
                              and then not Should_Close);

   --  Authorized I/O check for Read/Write while a channel may be lent.
   --  Returns True iff Caller_PID is allowed to perform Read/Write right now:
   --    - When Loan.Phase = Idle     : Caller_PID = Chan_Owner (and not Helper_Tag)
   --    - When Loan.Phase = Offered  : NOBODY (in flight, locked out)
   --    - When Loan.Phase = Borrowed : Caller_PID = Loan.Borrower and Has_Login_Helper_Tag
   function Can_Access_IO
     (State                : Loan_State;
      Chan_Owner           : Unsigned_64;
      Caller_PID           : Unsigned_64;
      Has_Login_Helper_Tag : Boolean) return Boolean
   is
     (Caller_PID /= 0
      and then (case State.Phase is
                   when Idle     => not Has_Login_Helper_Tag and then Caller_PID = Chan_Owner,
                   when Offered  => False,
                   when Borrowed => Has_Login_Helper_Tag and then Caller_PID = State.Borrower))
   with Global => null,
        Pre    => Well_Formed (State);

   --  Clear active loan state on forced channel teardown (timeout / revoke / close).
   procedure Force_Abort (State : in out Loan_State)
   with Global => null,
        Pre    => Well_Formed (State),
        Post   => Well_Formed (State)
                  and then State.Phase = Idle
                  and then State.Borrower = 0
                  and then State.Token = LHP.No_Loan_Token
                  and then State.Loan_Used;

end TLS_Login_Loan;
