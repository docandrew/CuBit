------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with CuBit.Domain_Control_IPC;
with CuBit.Handles;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
with Desktop_Endpoints;
with Desktop_Logs;
with Desktop_Trust_Domains;

package body Desktop_Agent_Consent with SPARK_Mode => Off is
   package DCI renames CuBit.Domain_Control_IPC;
   package ML  renames CuBit.Memory_Loans;
   use type ACP.Agent_Session_Id;
   use type ACP.Consent_State;
   use type ACP.Lifetime_Kind;
   use type ACP.Scope_Mask;
   use type DCA.Monotonic_Ms;

   type FP_Bytes is array (1 .. 32) of Unsigned_8;
   Zero_FP : constant FP_Bytes := [others => 0];

   State            : ACP.Consent_State := ACP.Idle;
   Session_Counter  : ACP.Agent_Session_Id := ACP.No_Session;
   Current_Session  : ACP.Agent_Session_Id := ACP.No_Session;
   Minted_Domain    : DI.Domain_Identity := DI.No_Domain;
   Name_Buf         : String (1 .. 64) := [others => ' '];
   Name_Len         : Natural range 0 .. 64 := 0;
   Cert_FP          : FP_Bytes := Zero_FP;
   Req_Scopes       : Scope_Mask := Scope_None;
   Chk_Scopes       : Scope_Mask := Scope_None;
   Appr_Scopes      : Scope_Mask := Scope_None;
   TTL_Choice       : ACP.Lifetime_Kind := ACP.TTL_1_Hour;
   Expires_At_Ms    : Monotonic_Ms := DCA.No_Deadline;

   function Hex_Nib (V : Unsigned_8) return Character is
      H : constant String (1 .. 16) := "0123456789ABCDEF";
   begin
      return H (Natural (V and 16#0F#) + 1);
   end Hex_Nib;

   function To_Lower_ASCII (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Name_Contains_CI (Needle : String) return Boolean is
   begin
      if Needle'Length = 0 or else Name_Len < Needle'Length then
         return False;
      end if;
      for Start in 1 .. Name_Len - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for K in 0 .. Needle'Length - 1 loop
               if To_Lower_ASCII (Name_Buf (Start + K)) /= To_Lower_ASCII (Needle (Needle'First + K)) then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Name_Contains_CI;

   function Compute_Expiry (Now_Ms : Monotonic_Ms; Choice : ACP.Lifetime_Kind) return Monotonic_Ms is
      Dur : constant Monotonic_Ms := ACP.Lifetime_Duration_Ms (Choice);
   begin
      if Choice = ACP.TTL_Until_Logout or else Now_Ms > DCA.Never_Expires - Dur then
         return DCA.Never_Expires;
      end if;
      return Now_Ms + Dur;
   end Compute_Expiry;

   function Is_Expired (Now_Ms : Monotonic_Ms) return Boolean is
     (TTL_Choice /= ACP.TTL_Until_Logout
      and then Expires_At_Ms /= DCA.No_Deadline
      and then Now_Ms >= Expires_At_Ms);

   function State_Code return Unsigned_64 is
     (Unsigned_64 (ACP.Consent_State'Enum_Rep (State)));

   function Mint_Agent_Domain (Scopes : Scope_Mask) return DI.Domain_Identity is
      Msg         : Message;
      Tag         : MessageTag;
      Want_Net    : constant Boolean := (Scopes and Scope_Network_LAN) /= 0;
      Want_Build  : constant Boolean := (Scopes and Scope_Build_Test) /= 0;
      Want_Pers   : constant Boolean := (Scopes and Scope_Read_Personal) /= 0;
   begin
      if not CuBit.Handles.Valid (Desktop_Endpoints.Process_Manager) then
         return DI.No_Domain;
      end if;
      Msg := DCI.To_Message
        (DCA.Encode_Spawn_Sub
           ((Parent_Domain        => DI.No_Domain,
             Network              => (if Want_Net then DCA.Net_Full else DCA.Net_Offline),
             Storage              =>
               (Has_Root          => Want_Build,
                Allow_Write       => Want_Build,
                Allow_System_RO   => True,
                Ephemeral         => False,
                Agent_Work_Scope  => Want_Build,
                Agent_Personal_RO => Want_Pers,
                Segment_Id        => 0),
             Shielded             => True,
             Headless             => True,
             Require_Hardware_Key => False,
             Rank                 => 0,
             Subdomain_Budget     => 0,
             Principal            => DCA.Principal_Autonomous_Agent)));
      Tag := capCall (Desktop_Endpoints.Process_Manager, Msg, Deadline_After (2_000));
      if Tag /= NULL_TAG and then Tag.label = DCA.Reply_Broker_OK then
         return DI.From_Word (Msg.words (0));
      end if;
      return DI.No_Domain;
   end Mint_Agent_Domain;

   procedure Send_Domain_Lifecycle (Op : Unsigned_32; Dom : DI.Domain_Identity) is
      Msg : Message;
      Tag : MessageTag;
      pragma Unreferenced (Tag);
   begin
      if Dom = DI.No_Domain or else not CuBit.Handles.Valid (Desktop_Endpoints.Process_Manager) then
         return;
      end if;
      Msg := DCI.To_Message (DCA.Encode_Domain_Target (Op, Dom));
      Tag := capCall (Desktop_Endpoints.Process_Manager, Msg, Deadline_After (2_000));
   end Send_Domain_Lifecycle;

   function Handles (Label : Unsigned_32) return Boolean is
     (Label in ACP.Op_Agent_Request_Consent
             | ACP.Op_Agent_Poll_Consent);

   procedure Approve (Now_Ms : Monotonic_Ms) is
      Final_Scopes : constant Scope_Mask := (Chk_Scopes and Req_Scopes) and Valid_Scopes_Mask;
      New_Dom      : DI.Domain_Identity;
   begin
      if State /= ACP.Pending_Consent then
         return;
      end if;
      New_Dom := Mint_Agent_Domain (Final_Scopes);
      if New_Dom = DI.No_Domain or else New_Dom = DI.System_Domain then
         Desktop_Logs.Write ("desktop: agent consent FAILED to mint Agent Zone; denying" & ASCII.LF);
         State := ACP.Denied;
         Appr_Scopes := Scope_None;
         return;
      end if;
      Minted_Domain := New_Dom;
      Appr_Scopes := Final_Scopes;
      Expires_At_Ms := Compute_Expiry (Now_Ms, TTL_Choice);
      State := ACP.Active;
      Desktop_Trust_Domains.Refresh (Now_Ms, Force => True);
      Desktop_Logs.Write ("desktop: agent consent APPROVED -> Agent Zone minted" & ASCII.LF);
   end Approve;

   procedure Deny is
   begin
      if State = ACP.Pending_Consent then
         State := ACP.Denied;
         Appr_Scopes := Scope_None;
         Minted_Domain := DI.No_Domain;
         Desktop_Logs.Write ("desktop: agent consent DENIED" & ASCII.LF);
      end if;
   end Deny;

   procedure Toggle_Pause (Now_Ms : Monotonic_Ms) is
   begin
      if State = ACP.Active then
         Send_Domain_Lifecycle (DCA.Op_Domain_Freeze, Minted_Domain);
         State := ACP.Paused_Frozen;
         Desktop_Logs.Write ("desktop: agent zone PAUSED (Frozen)" & ASCII.LF);
      elsif State = ACP.Paused_Frozen then
         if Is_Expired (Now_Ms) then
            Wipe;
         else
            Send_Domain_Lifecycle (DCA.Op_Domain_Unfreeze, Minted_Domain);
            State := ACP.Active;
            Desktop_Logs.Write ("desktop: agent zone RESUMED (Unfrozen)" & ASCII.LF);
         end if;
      end if;
   end Toggle_Pause;

   procedure Wipe is
   begin
      if Minted_Domain /= DI.No_Domain then
         Send_Domain_Lifecycle (DCA.Op_Domain_Revoke, Minted_Domain);
      end if;
      Minted_Domain := DI.No_Domain;
      Appr_Scopes := Scope_None;
      Cert_FP := Zero_FP;
      Expires_At_Ms := DCA.No_Deadline;
      State := ACP.Revoked_Wiped;
      Desktop_Logs.Write ("desktop: agent zone WIPED (Revoked)" & ASCII.LF);
   end Wipe;

   procedure Check_Expiry (Now_Ms : Monotonic_Ms; Redraw : out Boolean) is
   begin
      Redraw := False;
      if State in ACP.Active | ACP.Paused_Frozen and then Is_Expired (Now_Ms) then
         Wipe;
         Redraw := True;
      end if;
   end Check_Expiry;

   function Next_Expiry_Ms return Monotonic_Ms is
     (if State in ACP.Active | ACP.Paused_Frozen and then TTL_Choice /= ACP.TTL_Until_Logout
        and then Expires_At_Ms /= DCA.No_Deadline
      then Expires_At_Ms else DCA.Never_Expires);

   procedure Handle_Request
     (Sender  : Process_ID;
      Request : Message;
      Now_Ms  : Monotonic_Ms;
      Reply   : out Message;
      Redraw  : out Boolean)
   is
      function Err_Reply return Message is
        ((tag => (label => ACP.Reply_Error, length => 0, protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0, words => [others => 0], senderDomain => <>));
      Exp_Redraw : Boolean;
   begin
      Reply := NULL_MESSAGE; Redraw := False;
      if Request.senderDomain /= DI.System_Domain then
         Reply := Err_Reply; return;
      end if;
      Check_Expiry (Now_Ms, Exp_Redraw);
      Redraw := Exp_Redraw;

      case Request.tag.label is
         when ACP.Op_Agent_Request_Consent =>
            declare
               Len_U64    : constant Unsigned_64 := Request.words (0);
               Req_Mask   : constant Scope_Mask :=
                 Scope_Mask (Request.words (1) and 16#FFFF_FFFF#) and Valid_Scopes_Mask;
               Req_TTL    : constant ACP.Lifetime_Kind := ACP.Decode_Lifetime (Request.words (2));
               Loan_Mem   : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
               Loan_Base  : System.Address := System.Null_Address;
               Loan_Bytes : Unsigned_64 := 0;
               Acquired   : Boolean := False;
               In_FP      : FP_Bytes := Zero_FP;
               In_Name    : String (1 .. 64) := [others => ' '];
               In_Len     : Natural := 0;
            begin
               if Len_U64 not in 1 .. 64 then
                  Reply := Err_Reply; return;
               end if;
               ML.Map_Offered (Sender, ACP.Payload_Min_Bytes, Writable => False,
                               Mem => Loan_Mem, Base => Loan_Base, Mapped_Bytes => Loan_Bytes, OK => Acquired);
               if not Acquired then
                  Reply := Err_Reply; return;
               end if;
               declare
                  Raw_FP     : FP_Bytes with Import, Address => Loan_Base;
                  type Byte_Arr is array (0 .. 95) of Unsigned_8;
                  Raw_All    : Byte_Arr with Import, Address => Loan_Base;
                  Name_Valid : Boolean := True;
               begin
                  In_FP := Raw_FP;
                  In_Len := Natural (Len_U64);
                  for I in 1 .. In_Len loop
                     declare
                        B : constant Unsigned_8 := Raw_All (ACP.Payload_Name_Offset + I - 1);
                     begin
                        if B not in 32 .. 126 then Name_Valid := False; exit; end if;
                        In_Name (I) := Character'Val (B);
                     end;
                  end loop;
                  ML.Close_Mapped (Loan_Mem);
                  if not Name_Valid or else In_FP = Zero_FP then
                     Reply := Err_Reply; return;
                  end if;
               end;

               if State in ACP.Active | ACP.Paused_Frozen then
                  --  An active session belongs to one certified (FP, name)
                  --  pair. Matching both resumes it; any other request is
                  --  refused without wiping the active session.
                  if not (Cert_FP = In_FP and then In_Len = Name_Len
                          and then In_Name (1 .. In_Len) = Name_Buf (1 .. Name_Len)
                          and then not Is_Expired (Now_Ms))
                  then
                     Desktop_Logs.Write ("desktop: refused agent consent request: active session belongs to another peer" & ASCII.LF);
                     Reply := Err_Reply; return;
                  end if;
               else
                  if Minted_Domain /= DI.No_Domain then Wipe; end if;
                  Session_Counter := Session_Counter + 1;
                  Current_Session := Session_Counter;
                  Cert_FP := In_FP; Name_Buf := In_Name; Name_Len := In_Len;
                  Req_Scopes := Req_Mask; Chk_Scopes := Req_Mask and Default_Checkboxes;
                  Appr_Scopes := Scope_None; TTL_Choice := Req_TTL;
                  Expires_At_Ms := DCA.No_Deadline; State := ACP.Pending_Consent; Redraw := True;
                  Desktop_Logs.Write ("desktop: agent consent card opened for " & Agent_Name & ASCII.LF);
               end if;
               Reply.tag := (label => ACP.Reply_OK, length => 2, protocol => 0, ipc => <>, reserved => 0);
               Reply.words (0) := Unsigned_64 (Current_Session);
               Reply.words (1) := State_Code;
            end;

         when ACP.Op_Agent_Poll_Consent =>
            declare
               Asked_Id : constant ACP.Agent_Session_Id := ACP.Agent_Session_Id (Request.words (0));
               Same     : constant Boolean := Asked_Id = Current_Session;
               Eff_Mask : constant Scope_Mask :=
                 (if State = ACP.Active and then Same and then not Is_Expired (Now_Ms)
                  then Appr_Scopes else Scope_None);
            begin
               Reply.tag := (label => ACP.Reply_OK, length => 4, protocol => 0, ipc => <>, reserved => 0);
               Reply.words :=
                 [0 => (if Same then State_Code else Unsigned_64 (ACP.Consent_State'Enum_Rep (ACP.Revoked_Wiped))),
                  1 => Unsigned_64 (Eff_Mask),
                  2 => (if Same then DI.To_Word (Minted_Domain) else 0),
                  3 => Unsigned_64 (Expires_At_Ms)];
            end;

         when others =>
            Reply := Err_Reply;
      end case;
   end Handle_Request;

   function Prompt_Visible return Boolean is (State = ACP.Pending_Consent);
   function Pill_Visible return Boolean is (State in ACP.Active | ACP.Paused_Frozen);
   function Pill_Paused return Boolean is (State = ACP.Paused_Frozen);

   function Is_Autonomous_Agent return Boolean is
     (Name_Contains_CI (".agent.")
      or else Name_Contains_CI ("agent")
      or else Name_Contains_CI ("claude")
      or else Name_Contains_CI ("agy"));

   function Pill_Text return String is
      Prefix : constant String := (if Is_Autonomous_Agent then "Agent" else "Remote");
   begin
      return Prefix & (if State = ACP.Paused_Frozen then " · Paused" else " · Active");
   end Pill_Text;

   function Agent_Name return String is
     (if Name_Len = 0 then "unknown-peer" else Name_Buf (1 .. Name_Len));

   --  Grouped uppercase 16-hex SAS fingerprint ("ABCD-EF12-3456-7890"),
   --  matching the CuBit Bridge enrollment card byte-for-byte.
   function Cert_FP_Short_Hex return String is
      Raw   : String (1 .. 16);
      Out_S : String (1 .. 19);
   begin
      for I in 1 .. 8 loop
         Raw (2 * I - 1) := Hex_Nib (Shift_Right (Cert_FP (I), 4));
         Raw (2 * I)     := Hex_Nib (Cert_FP (I));
      end loop;
      Out_S (1 .. 4)   := Raw (1 .. 4);
      Out_S (5)        := '-';
      Out_S (6 .. 9)   := Raw (5 .. 8);
      Out_S (10)       := '-';
      Out_S (11 .. 14) := Raw (9 .. 12);
      Out_S (15)       := '-';
      Out_S (16 .. 19) := Raw (13 .. 16);
      return Out_S;
   end Cert_FP_Short_Hex;

   function Requested_Scopes return Scope_Mask is (Req_Scopes);
   function Checked_Scopes return Scope_Mask is (Chk_Scopes);
   function Lifetime_Index return Natural is (ACP.Lifetime_Kind'Pos (TTL_Choice));

   function Lifetime_Label return String is
     (case TTL_Choice is
         when ACP.TTL_15_Min       => "15 min",
         when ACP.TTL_1_Hour       => "1 hour",
         when ACP.TTL_Until_Logout => "Until logout");

   function Active_Domain return DI.Domain_Identity is (Minted_Domain);

   procedure Toggle_Checkbox (Bit : Scope_Mask) is
      Clean : constant Scope_Mask := Bit and Req_Scopes and Valid_Scopes_Mask;
   begin
      if State = ACP.Pending_Consent and then Clean /= Scope_None then
         Chk_Scopes := Chk_Scopes xor Clean;
      end if;
   end Toggle_Checkbox;

   procedure Cycle_Lifetime is
   begin
      if State = ACP.Pending_Consent then
         TTL_Choice :=
           (case TTL_Choice is
               when ACP.TTL_15_Min       => ACP.TTL_1_Hour,
               when ACP.TTL_1_Hour       => ACP.TTL_Until_Logout,
               when ACP.TTL_Until_Logout => ACP.TTL_15_Min);
      end if;
   end Cycle_Lifetime;

end Desktop_Agent_Consent;
