pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with Domain_Identities; use Domain_Identities;
with Launch_Attenuation;
with Session_Launch;
with Domain_Policy; use Domain_Policy;
with Domain_Registry;
with Clipboard_Gestures; use Clipboard_Gestures;
with Clipboard_Domain_Policy; use Clipboard_Domain_Policy;
with Desktop_Seat_Policy;
with File_Picker_Policy;

procedure Main is
   package LAtt renames Launch_Attenuation;
   package SL   renames Session_Launch;
   use type LAtt.Rights_Mask;

   Checks : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Label : String) is
   begin
      Checks := Checks + 1;
      if not Cond then
         Failed := Failed + 1;
         Put_Line ("FAIL: " & Label);
      end if;
   end Check;

   --  Domain_Policy checks (DP-1, DP-2)
   Widen_Req  : Domain_Envelope := Empty_Envelope;
   Narrow_Req : Domain_Envelope := Web_Untrusted_Default.Envelope;
   Atten      : Domain_Envelope;
   Bad_Child  : Domain_Spec;

   Local_HW : constant Principal_Claims :=
     (Authenticated => True, Principal_Id => 42, Auth => Hardware_Key,
      Presence => Local_Keyboard, Confirmed_Recently => True,
      Issuer => Issuer_Hardware_Key);
   Remote_PW : constant Principal_Claims :=
     (Authenticated => True, Principal_Id => 42, Auth => Password_Or_PIN,
      Presence => Remote, Confirmed_Recently => False,
      Issuer => Issuer_Local_Password);
   Strict_Req : constant Claim_Requirement :=
     (Require_Auth => True, Min_Auth => Hardware_Key,
      Require_Local_Presence => True, Require_Recent_Confirm => True);

   --  Clipboard_Domain_Policy checks (CP-1)
   Id_Work : constant Domain_Identity := Encode (2, 1);
   Id_Web  : constant Domain_Identity := Encode (3, 1);
   Gest    : Clipboard_Gestures.State := [others => (others => <>)];
   Tok     : Transfer_Token := No_Transfer_Token;
   Out_Res : Paste_Outcome;
   Item    : Entry_Meta;
begin
   --  1. Web_Untrusted_Default bounds & monotonic attenuation.
   Check (Web_Untrusted_Default.Shielded, "Web default Shielded");
   Check (not Web_Untrusted_Default.Envelope.Network.Allow_LAN, "Web denies LAN");
   Check (not Service_Request_Admitted
            (Web_Untrusted_Default.Envelope, SL.Service, Role_Secrets, LAtt.Read_Right),
          "Web denies Secrets role");
   Check (Service_Request_Admitted
            (Web_Untrusted_Default.Envelope, SL.Service, Role_Filesystem, LAtt.Read_Right),
          "Web admits Filesystem role");

   --  Requested widening is monotonically clamped by Attenuate_Envelope.
   Widen_Req.Kinds := [others => True];
   Widen_Req.Service_Rights := LAtt.Read_Right + LAtt.Write_Right;
   Widen_Req.Allowed_Roles := [others => True];
   Widen_Req.Storage :=
     (Has_Root        => True,
      Root_Path       => (Depth => 1, Segments => [1 => 999, others => No_Segment]),
      Allow_Write     => True,
      Allow_System_RO => True,
      Ephemeral       => False,
      Quota_Bytes     => 0);
   Widen_Req.Network := (Profile => Standard_Outbound, Allow_LAN => True,
                         Max_Connections => 512);
   Widen_Req.Allow_Debug_Observe := True;
   Widen_Req.Allow_Subdomains := True;
   Widen_Req.Subdomain_Budget := 5;

   Atten := Attenuate_Envelope (Web_Untrusted_Default.Envelope, Widen_Req);
   Check (Envelope_Covered (Atten, Web_Untrusted_Default.Envelope),
          "Attenuate_Envelope covered by parent");
   Check (not Atten.Allowed_Roles (Role_Secrets), "Secrets stripped");
   Check (not Atten.Storage.Has_Root and then Atten.Storage.Ephemeral,
          "Disjoint storage path denied & ephemeral kept");
   Check (Atten.Network.Profile = Public_Web_Only
          and then not Atten.Network.Allow_LAN
          and then Atten.Network.Max_Connections = 64,
          "Network clamped to Web ceiling");

   --  Hierarchical storage sub-path narrowing: [2] -> [2, 77] succeeds and stays covered!
   Narrow_Req.Storage.Root_Path :=
     (Depth => 2, Segments => [1 => 2, 2 => 77, others => No_Segment]);
   Narrow_Req.Storage.Allow_Write := False;
   Atten := Attenuate_Envelope (Web_Untrusted_Default.Envelope, Narrow_Req);
   Check (Atten.Storage.Has_Root
          and then Atten.Storage.Root_Path.Depth = 2
          and then Atten.Storage.Root_Path.Segments (2) = 77
          and then not Atten.Storage.Allow_Write
          and then Envelope_Covered (Atten, Web_Untrusted_Default.Envelope),
          "Hierarchical sub-path narrowing [2] -> [2, 77] RO succeeds");

   --  2. Sub-domain spawn rules.
   Check (Can_Spawn_Subdomain (Web_Untrusted_Default, Web_Tab_Subdomain_Default),
          "Web -> Tab sub-domain allowed");
   Bad_Child := Web_Tab_Subdomain_Default;
   Bad_Child.Shielded := False;
   Check (not Can_Spawn_Subdomain (Web_Untrusted_Default, Bad_Child),
          "Refuse Shielded downgrade on child");

   --  3. Principal_Claims & optional MILS Classification_Rank guard.
   Check (Satisfies_Claims (Local_HW, Strict_Req), "Local HW satisfies strict req");
   Check (not Satisfies_Claims (Remote_PW, Strict_Req), "Remote PW fails strict req");
   Check (not Allow_Cross_Domain_Transfer
            (Src_Rank => 3, Dst_Rank => 1, Guard_Approved => False,
             Held_Claims => Local_HW, Transfer_Req => Strict_Req),
          "High -> Low blocked without Guard");
   Check (Allow_Cross_Domain_Transfer
            (Src_Rank => 3, Dst_Rank => 1, Guard_Approved => True,
             Held_Claims => Local_HW, Transfer_Req => Strict_Req),
          "High -> Low allowed with Guard + strict claims");

   --  4. Clipboard_Domain_Policy (CP-1).
   Item := (Occupied => True, Owner_Domain => Id_Work, Owner_Rank => 0, Secret => False);
   Issue (Gest, Paste_Gesture, Surface => 10, Now => 1_000);
   Evaluate_Paste
     (Item => Item, Dest_Domain => Id_Work, Dest_Rank => 0, Dest_Surface => 10,
      Source_Frozen => False, Dest_Frozen => False,
      Gestures => Gest, Transfer => Tok, Now => 1_100,
      Outcome => Out_Res);
   Check (Out_Res = Allow_Same_Domain and then not Gest (Paste_Gesture).Live,
          "Same-domain Ctrl+V allowed and consumed");

   --  Default zero-prompt mode: hardware Ctrl+V across unranked peers succeeds seamlessly.
   Issue (Gest, Paste_Gesture, Surface => 20, Now => 2_000);
   Evaluate_Paste
     (Item => Item, Dest_Domain => Id_Web, Dest_Rank => 0, Dest_Surface => 20,
      Source_Frozen => False, Dest_Frozen => False,
      Gestures => Gest, Transfer => Tok, Now => 2_050,
      Outcome => Out_Res, Strict_Prompt => False);
   Check (Out_Res = Allow_Cross_Domain and then not Gest (Paste_Gesture).Live,
          "Zero-prompt hardware Ctrl+V across peers allowed and gesture consumed");

   --  Background/unsolicited read without hardware gesture is ALWAYS refused.
   Evaluate_Paste
     (Item => Item, Dest_Domain => Id_Web, Dest_Rank => 0, Dest_Surface => 20,
      Source_Frozen => False, Dest_Frozen => False,
      Gestures => Gest, Transfer => Tok, Now => 2_060,
      Outcome => Out_Res, Strict_Prompt => False);
   Check (Out_Res = Refuse_No_Gesture,
          "Unsolicited cross-domain paste without hardware gesture refused");

   --  Strict mode returns Cross_Domain_Needs_Gesture (never leaks on bare Ctrl+V).
   Issue (Gest, Paste_Gesture, Surface => 20, Now => 2_080);
   Evaluate_Paste
     (Item => Item, Dest_Domain => Id_Web, Dest_Rank => 0, Dest_Surface => 20,
      Source_Frozen => False, Dest_Frozen => False,
      Gestures => Gest, Transfer => Tok, Now => 2_100,
      Outcome => Out_Res, Strict_Prompt => True);
   Check (Out_Res = Cross_Domain_Needs_Gesture,
          "Strict mode Ctrl+V across domains asks for trusted-path transfer token");

   --  Frozen source domain blocks paste into an Active destination even with fresh token!
   Issue_Transfer_Token (Tok, Source => Id_Work, Dest => Id_Web, Surface => 20,
                         Guard_Approved => True, Now => 2_150);
   Evaluate_Paste
     (Item => Item, Dest_Domain => Id_Web, Dest_Rank => 0, Dest_Surface => 20,
      Source_Frozen => True, Dest_Frozen => False,
      Gestures => Gest, Transfer => Tok, Now => 2_160,
      Outcome => Out_Res);
   Check (Out_Res = Refuse_Frozen and then Tok.Live,
          "Frozen source domain refuses cross-domain paste");

   --  Trusted-path transfer token unlocks single-use cross-domain paste once unfrozen.
   Issue_Transfer_Token (Tok, Source => Id_Work, Dest => Id_Web, Surface => 20,
                         Guard_Approved => False, Now => 2_200);
   Evaluate_Paste
     (Item => Item, Dest_Domain => Id_Web, Dest_Rank => 0, Dest_Surface => 20,
      Source_Frozen => False, Dest_Frozen => False,
      Gestures => Gest, Transfer => Tok, Now => 2_300,
      Outcome => Out_Res);
   Check (Out_Res = Allow_Cross_Domain and then not Tok.Live,
          "Trusted-path cross-domain paste allowed once and consumed");

   --  Secrets NEVER cross domains even with a fresh token.
   Item.Secret := True;
   Issue_Transfer_Token (Tok, Source => Id_Work, Dest => Id_Web, Surface => 20,
                         Guard_Approved => True, Now => 2_400);
   Evaluate_Paste
     (Item => Item, Dest_Domain => Id_Web, Dest_Rank => 0, Dest_Surface => 20,
      Source_Frozen => False, Dest_Frozen => False,
      Gestures => Gest, Transfer => Tok, Now => 2_500,
      Outcome => Out_Res);
   Check (Out_Res = Refuse_Secret_Cross_Domain, "Secret blocked cross-domain");

   --  High -> Low classified clipboard entry requires Guard_Approved.
   Item := (Occupied => True, Owner_Domain => Id_Work, Owner_Rank => 3, Secret => False);
   Issue_Transfer_Token (Tok, Source => Id_Work, Dest => Id_Web, Surface => 20,
                         Guard_Approved => False, Now => 2_600);
   Evaluate_Paste
     (Item => Item, Dest_Domain => Id_Web, Dest_Rank => 1, Dest_Surface => 20,
      Source_Frozen => False, Dest_Frozen => False,
      Gestures => Gest, Transfer => Tok, Now => 2_700,
      Outcome => Out_Res);
   Check (Out_Res = Refuse_Classification_Guard, "High -> Low clipboard blocked without Guard");

   --  Domain_Registry checks: default compartments, sub-domain non-escalation,
   --  bridge classification guard, subtree revoke, and Trust Map snapshot.
   declare
      package DR renames Domain_Registry;
      Reg       : DR.Registry;
      OK        : Boolean;
      Sub_Spec  : Domain_Spec;
      Revoked   : DR.Domain_Count;
      Map       : DR.Trust_Map_Array;
      Map_Count : DR.Domain_Count;
      Id_Vault  : constant Domain_Identity := Encode (4, 1);
      Id_Sub    : constant Domain_Identity := Encode (5, 1);
      Id_Bad    : constant Domain_Identity := Encode (6, 1);
   begin
      DR.Register_Root_Domain (Reg, System_Domain, "System", DR.Accent_System, DR.System_Spec, OK);
      Check (OK, "Register System root domain");
      DR.Register_Root_Domain (Reg, Id_Work, "Work", DR.Accent_Work, DR.Work_Spec, OK);
      Check (OK, "Register Work root domain");
      DR.Register_Root_Domain (Reg, Id_Web, "Web", DR.Accent_Web, DR.Web_Spec, OK);
      Check (OK, "Register Web root domain");
      DR.Register_Root_Domain (Reg, Id_Vault, "Vault", DR.Accent_Vault, DR.Vault_Spec, OK);
      Check (OK, "Register Vault root domain");

      --  Valid narrowed sub-domain under Work.
      Sub_Spec := DR.Work_Spec;
      Sub_Spec.Envelope.Subdomain_Budget := 1;
      Sub_Spec.Envelope.Storage.Root_Path :=
        (Depth => 3, Segments => [1 => DR.Seg_Domains, 2 => DR.Seg_Work, 3 => 99, others => No_Segment]);
      Sub_Spec.Envelope.Network.Allow_LAN := False;
      DR.Register_Subdomain (Reg, Id_Work, Id_Sub, "Work-Sub", DR.Accent_Work, Sub_Spec, OK);
      Check (OK, "Narrowed sub-domain under Work admitted");

      --  Escalation attempt under Web (trying to enable Allow_LAN) refused.
      Sub_Spec := DR.Web_Spec;
      Sub_Spec.Envelope.Subdomain_Budget := 1;
      Sub_Spec.Envelope.Network.Allow_LAN := True;
      DR.Register_Subdomain (Reg, Id_Web, Id_Bad, "Web-Escalated", DR.Accent_Web, Sub_Spec, OK);
      Check (not OK, "Web sub-domain escalating Allow_LAN refused");

      --  Vault (Rank 2) -> Web (Rank 0) bridge refused without Guard, allowed with Guard.
      Check (not DR.Can_Create_Bridge (Reg, Id_Vault, Id_Web, Guard_Approved => False),
             "High -> Low bridge refused without Guard");
      Check (DR.Can_Create_Bridge (Reg, Id_Vault, Id_Web, Guard_Approved => True),
             "High -> Low bridge allowed with Guard");

      --  Trust Map snapshot captures all 5 active domains.
      DR.Snapshot_Trust_Map (Reg, Map, Map_Count);
      Check (Map_Count = 5 and then Map (1).Label_Len = 6
             and then Map (1).Label (1) = 'S',
             "Trust Map snapshot reports all 5 domains");

      --  Revoke Work removes both Work and Work-Sub.
      DR.Revoke_Subtree (Reg, Id_Work, Revoked);
      Check (Revoked = 2 and then not DR.Contains (Reg, Id_Work)
             and then not DR.Contains (Reg, Id_Sub),
             "Revoke_Subtree removes Work and its child sub-domain");

      --  Multi-root principals, Owner vs. Admin, per-root & BYOD Zone claims,
      --  monotonic storage byte quotas, and Lock_Principal_Claims isolation.
      declare
         Id_Alice  : constant Domain_Identity := Encode (10, 1);
         Id_A_Work : constant Domain_Identity := Encode (11, 1);
         Id_Byod   : constant Domain_Identity := Encode (12, 1);
         Id_Agent  : constant Domain_Identity := Encode (13, 1);
         Alice_HW  : constant Principal_Claims :=
           (Authenticated => True, Principal_Id => 1001, Auth => Hardware_Key,
            Presence => Local_Touch, Confirmed_Recently => True,
            Issuer => Issuer_Hardware_Key);
         Byod_MFA  : constant Principal_Claims :=
           (Authenticated => True, Principal_Id => 2002, Auth => Federated_MFA,
            Presence => Local_Touch, Confirmed_Recently => True,
            Issuer => Issuer_Federated_IdP);
         Q_Parent  : Domain_Envelope := DR.Work_Spec.Envelope;
         Q_Req     : Domain_Envelope := DR.Work_Spec.Envelope;
         Q_Atten   : Domain_Envelope;
         Byod_Spec : Domain_Spec := DR.Work_Spec;
         Work_Child : Domain_Spec := DR.Work_Spec;
      begin
         Check (Can_Manage_Ownership (Machine_Owner)
                and then not Can_Manage_Ownership (Admin_User)
                and then not Can_Administer_Principal (Admin_User, Machine_Owner)
                and then Can_Administer_Principal (Machine_Owner, Admin_User),
                "Owner vs. Admin separation enforced");
         Check (not Can_Access_Sealed_Zone (DR.Vault_Spec, Remote_PW)
                and then Can_Access_Sealed_Zone (DR.Vault_Spec, Alice_HW),
                "Sealed Zone requires satisfying Unlock_Claims (Local_Touch)");

         Q_Parent.Storage.Quota_Bytes := 10_000_000;
         Q_Req.Storage.Quota_Bytes := 0; --  attempt unbounded widening
         Q_Atten := Attenuate_Envelope (Q_Parent, Q_Req);
         Check (Q_Atten.Storage.Quota_Bytes = 10_000_000
                and then Envelope_Covered (Q_Atten, Q_Parent),
                "Unbounded child storage quota clamped to parent cap");
         Q_Req.Storage.Quota_Bytes := 50_000_000;
         Q_Atten := Attenuate_Envelope (Q_Parent, Q_Req);
         Check (Q_Atten.Storage.Quota_Bytes = 10_000_000,
                "Oversized child storage quota clamped to parent cap");

         DR.Register_Root_Domain
           (Reg, Id_Alice, "Alice", DR.Accent_Personal, DR.Work_Spec, OK,
            Kind => Machine_Owner, Isolate_Claims => True);
         Check (OK, "Register Alice root principal");
         DR.Register_Root_Domain
           (Reg, Id_Agent, "Agent-Coder", DR.Accent_Agent, DR.Agent_Spec, OK,
            Kind => Autonomous_Agent, Isolate_Claims => True);
         Check (OK, "Register Autonomous Agent root principal");

         Work_Child.Envelope.Subdomain_Budget := 1;
         DR.Register_Subdomain
           (Reg, Id_Alice, Id_A_Work, "Work", DR.Accent_Work, Work_Child, OK);
         Check (OK, "Register Alice/Work child Zone");

         Byod_Spec.Envelope.Subdomain_Budget := 1;
         Byod_Spec.Shielded := True;
         DR.Register_Subdomain
           (Reg, Id_Alice, Id_Byod, "Work-Acme", DR.Accent_Web, Byod_Spec, OK);
         Check (OK, "Register Alice/Work-Acme BYOD child Zone");

         --  Update Alice root claims: inherited by Alice/Work, NEVER leaks to Agent.
         DR.Update_Domain_Claims (Reg, Id_Alice, Alice_HW, OK);
         Check (OK
                and then DR.Effective_Claims (Reg, Id_A_Work) = Alice_HW
                and then not DR.Effective_Claims (Reg, Id_Agent).Authenticated,
                "Per-root claims flow to child Zone without leaking to Agent");

         --  BYOD Zone carries its own independent federated+HW claims.
         DR.Update_Domain_Claims (Reg, Id_Byod, Byod_MFA, OK);
         Check (OK
                and then DR.Effective_Claims (Reg, Id_Byod) = Byod_MFA
                and then DR.Effective_Claims (Reg, Id_A_Work) = Alice_HW,
                "BYOD Zone claim override stays isolated from sibling Zones");

         --  Lock Alice's principal subtree: locks Alice, Alice/Work, and BYOD
         --  without affecting Agent's slot.
         DR.Update_Domain_Claims (Reg, Id_Agent, Remote_PW, OK);
         DR.Lock_Principal_Claims (Reg, Id_Alice, OK);
         Check (OK
                and then not DR.Effective_Claims (Reg, Id_Alice).Authenticated
                and then not DR.Effective_Claims (Reg, Id_A_Work).Authenticated
                and then not DR.Effective_Claims (Reg, Id_Byod).Authenticated
                and then DR.Effective_Claims (Reg, Id_Agent) = Remote_PW,
                "Lock_Principal_Claims locks Alice subtree while leaving Agent untouched");
      end;
   end;

   --  File_Picker_Policy checks (Broker Powerbox).
   declare
      package FP renames File_Picker_Policy;
      use type FP.Pick_Outcome;
      Req : FP.Pick_Request :=
        (Source_Domain => Id_Work, Source_Rank => 0, Source_Frozen => False,
         Dest_Domain => Id_Web, Dest_Rank => 0, Dest_Frozen => False,
         User_Confirmed => True, Guard_Approved => False,
         Request_Write => True, Source_Allows_Read => True, Source_Allows_Write => True);
   begin
      Check (FP.Evaluate_Pick (Req) = FP.Allow_Cross_Domain_RO_Snapshot,
             "Cross-domain file pick downgrades to RO snapshot even if Write requested");
      Req.User_Confirmed := False;
      Check (FP.Evaluate_Pick (Req) = FP.Refuse_Unconfirmed,
             "Unconfirmed file pick refused");
      Req.User_Confirmed := True;
      Req.Source_Rank := 2;
      Check (FP.Evaluate_Pick (Req) = FP.Refuse_Classification_Guard,
             "High -> Low classified file pick refused without Guard");
      Req.Guard_Approved := True;
      Check (FP.Evaluate_Pick (Req) = FP.Allow_Cross_Domain_RO_Snapshot,
             "High -> Low classified file pick allowed as RO snapshot with Guard");
      Req.Dest_Domain := Id_Work;
      Req.Dest_Rank := 2;
      Check (FP.Evaluate_Pick (Req) = FP.Allow_Same_Domain_RW,
             "Same-domain file pick allows RW when requested and permitted");
   end;

   --  Desktop_Seat_Policy checks (Lock/Greeter, Guest isolation, Multi-user).
   declare
      package DSP renames Desktop_Seat_Policy;
      S           : DSP.Seat_State := DSP.Initial_Owner_Seat;
      Id_Alice    : constant Domain_Identity := Encode (20, 1);
      Id_Bob      : constant Domain_Identity := Encode (21, 1);
      Id_Guest    : constant Domain_Identity := Encode (22, 1);
      Revoke_Id   : Domain_Identity;
   begin
      Check (DSP.Valid_Seat (S) and then not DSP.Is_Locked (S)
             and then DSP.Surface_Visible (S, Id_Work, Id_Alice),
             "Initial Owner seat shows local Zones");
      DSP.Lock (S);
      Check (DSP.Is_Locked (S)
             and then not DSP.Surface_Visible (S, Id_Work, Id_Alice)
             and then not DSP.Surface_Visible (S, System_Domain, System_Domain)
             and then not DSP.Clipboard_Permitted (S, Id_Alice, Id_Alice),
             "Locked Greeter hides all surfaces and blocks clipboard");
      DSP.Enter_Guest (S, Id_Guest);
      Check (DSP.Is_Guest_Active (S)
             and then DSP.Surface_Visible (S, Id_Guest, Id_Guest)
             and then not DSP.Surface_Visible (S, Id_Work, Id_Alice)
             and then not DSP.Surface_Visible (S, System_Domain, System_Domain)
             and then DSP.Clipboard_Permitted (S, Id_Guest, Id_Guest)
             and then not DSP.Clipboard_Permitted (S, Id_Alice, Id_Guest)
             and then not DSP.Clipboard_Permitted (S, Id_Guest, Id_Alice),
             "Guest seat isolates surfaces and clipboard from Owner/System");
      DSP.Exit_Guest (S, Revoke_Id);
      Check (Revoke_Id = Id_Guest and then not DSP.Is_Guest_Active (S)
             and then DSP.Surface_Visible (S, Id_Work, Id_Alice),
             "Exit_Guest returns Guest root for atomic Revoke and restores Owner");
      DSP.Unlock_Principal (S, Id_Alice);
      Check (DSP.Surface_Visible (S, Id_Work, Id_Alice)
             and then not DSP.Surface_Visible (S, Id_Web, Id_Bob)
             and then DSP.Clipboard_Permitted (S, Id_Alice, Id_Alice)
             and then not DSP.Clipboard_Permitted (S, Id_Alice, Id_Bob),
             "Multi-user Alice seat hides Bob surfaces and isolates clipboard");
   end;

   Put_Line ("domain-policy:" & Checks'Image & " checks," & Failed'Image & " failed");
   if Failed /= 0 then
      raise Program_Error with "domain-policy test failed";
   end if;
end Main;
