------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Waits;
with Remote_Log;
with Startup;

package body Remote_Consent is
   package ML renames CuBit.Memory_Loans;
   package W renames Remote_Wire;
   use type ACP.Consent_State;
   use type DCA.Monotonic_Ms;

   Loan                  : ML.Buffer := ML.Empty_Buffer;
   Loan_Init             : Boolean := False;
   Desktop_Was_Off       : Boolean := False;
   Desktop_Endpoint_Dead : Boolean := False;

   function Last_Desktop_Offline return Boolean is (Desktop_Was_Off);

   procedure Ensure_Loan is
      OK : Boolean;
   begin
      if not Loan_Init then
         ML.Create_Mapped (1, Loan, OK);
         Loan_Init := OK;
      end if;
   end Ensure_Loan;

   procedure Authorize_Peer
     (Peer_Name        : String;
      Peer_FP          : Auth_TOTP.SHA256_Digest_Bytes;
      Requested_Scopes : Scope_Mask;
      Wait_Ms          : Monotonic_Ms;
      Approved_Scopes  : out Scope_Mask;
      Agent_Domain     : out DI.Domain_Identity;
      Authorized       : out Boolean)
   is
      Msg        : Message := NULL_MESSAGE;
      Reply_Msg  : Message := NULL_MESSAGE;
      Tag        : MessageTag;
      Call_OK    : Boolean := False;
      Session_Id : ACP.Agent_Session_Id := ACP.No_Session;
      Deadline   : constant Monotonic_Ms :=
        Monotonic_Ms (CuBit.Monotonic.Milliseconds) + Wait_Ms;
      Name_Len   : constant Natural := Natural'Min (Peer_Name'Length, 64);
   begin
      Approved_Scopes := Scope_None;
      Agent_Domain := DI.No_Domain;
      Authorized := False;
      Desktop_Was_Off := False;

      if Desktop_Endpoint_Dead
        or else not Startup.Desktop.Present
        or else not CuBit.Handles.Valid (Startup.Desktop.Value)
      then
         Desktop_Was_Off := True;
         if not Desktop_Endpoint_Dead then
            Remote_Log.Note ("ccl-remote: mTLS consent denied (desktop.svc unavailable)");
         end if;
         return;
      end if;
      if Name_Len = 0 then
         return;
      end if;
      Ensure_Loan;
      if not Loan_Init then
         return;
      end if;

      declare
         type Raw_Page is array (0 .. 95) of Unsigned_8;
         Buf : Raw_Page with Import, Address => Loan.Base;
      begin
         Buf := [others => 0];
         for I in 0 .. 31 loop
            Buf (ACP.Payload_FP_Offset + I) := Peer_FP (I + 1);
         end loop;
         for I in 0 .. Name_Len - 1 loop
            Buf (ACP.Payload_Name_Offset + I) :=
              Unsigned_8 (Character'Pos (Peer_Name (Peer_Name'First + I)));
         end loop;
      end;

      Msg.tag := (label => ACP.Op_Agent_Request_Consent, length => 3,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Unsigned_64 (Name_Len),
                    1 => Unsigned_64 (Requested_Scopes),
                    2 => Unsigned_64 (ACP.Lifetime_Kind'Enum_Rep (ACP.TTL_1_Hour)),
                    3 => 0];
      ML.Call_Lending
        (Target   => Startup.Desktop.Value,
         Item     => Loan,
         Writable => False,
         Request  => Msg,
         Reply    => Reply_Msg,
         OK       => Call_OK,
         Deadline => Deadline_After (2_000));
      if not Call_OK then
         Desktop_Was_Off := True;
         Desktop_Endpoint_Dead := True;
         return;
      elsif Reply_Msg.tag.label /= ACP.Reply_OK then
         return;
      end if;
      Session_Id := ACP.Agent_Session_Id (Reply_Msg.words (0));

      loop
         Msg := NULL_MESSAGE;
         Msg.tag := (label => ACP.Op_Agent_Poll_Consent, length => 1,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words (0) := Unsigned_64 (Session_Id);
         Tag := capCall (Startup.Desktop.Value, Msg, Deadline_After (1_000));
         if Tag = NULL_TAG or else Tag.label = 0 then
            Desktop_Was_Off := True;
            Desktop_Endpoint_Dead := True;
            return;
         elsif Tag.label /= ACP.Reply_OK then
            return;
         end if;
         declare
            Poll_State : constant ACP.Consent_State := ACP.Decode_State (Msg.words (0));
         begin
            if Poll_State = ACP.Active then
               Approved_Scopes :=
                 Scope_Mask (Msg.words (1) and 16#FFFF_FFFF#) and ACP.Valid_Scopes_Mask;
               Agent_Domain := DI.From_Word (Msg.words (2));
               Authorized := True;
               return;
            elsif Poll_State /= ACP.Pending_Consent then
               --  Denied, Paused, or Wiped!
               return;
            end if;
         end;
         exit when Monotonic_Ms (CuBit.Monotonic.Milliseconds) >= Deadline;
         declare
            Ignore : constant Unsigned_64 := CuBit.Waits.Sleep_For (100);
            pragma Unreferenced (Ignore);
         begin
            null;
         end;
      end loop;
   end Authorize_Peer;

   function Intersect_Grants
     (Base            : W.Grant_Set;
      Approved_Scopes : Scope_Mask) return W.Grant_Set
   is
   begin
      return
        [W.Diagnose => Base (W.Diagnose),
         W.Files    => Base (W.Files) and then (Approved_Scopes and Scope_Build_Test) /= Scope_None,
         W.Builds   => Base (W.Builds) and then (Approved_Scopes and Scope_Build_Test) /= Scope_None,
         W.Mail     => Base (W.Mail) and then (Approved_Scopes and Scope_Build_Test) /= Scope_None,
         W.Capture  => Base (W.Capture) and then (Approved_Scopes and Scope_Capture_Screen) /= Scope_None];
   end Intersect_Grants;

end Remote_Consent;
