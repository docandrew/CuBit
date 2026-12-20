pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with Domain_Identities; use Domain_Identities;
with Launch_Attenuation;
with Session_Launch;
with Domain_Policy; use Domain_Policy;
with Domain_Registry;
with Zone_Config;
with CCL.Service_Roles;
with CCL.Setting_Codecs.Trust_Policy;
with CCL.Setting_Codecs.Trust_Zone;
with Clipboard_Gestures; use Clipboard_Gestures;
with Clipboard_Domain_Policy; use Clipboard_Domain_Policy;
with Desktop_Seat_Policy;
with File_Picker_Policy;

procedure Main is
   package LAtt renames Launch_Attenuation;
   package SL   renames Session_Launch;
   package SR   renames CCL.Service_Roles;
   package TP   renames CCL.Setting_Codecs.Trust_Policy;
   package TZ   renames CCL.Setting_Codecs.Trust_Zone;
   use type LAtt.Rights_Mask;

   function Cat_Tier (Role : Service_Role_Index) return Role_Tier is
     (Zone_Config.To_DP_Tier (SR.Catalog_Tier_Of (Unsigned_32 (Role))));

   function Load_Fixture
     (Source     : String;
      Seg        : Path_Segment_Id;
      Auth_Floor : Admin_Auth_Policy := Password_Admin_Policy) return Domain_Spec
   is
      Cfg    : TZ.Trust_Zone_Value;
      Dec_OK : Boolean := False;
      P_Kind : Principal_Kind := Standard_User;
      Spec   : Domain_Spec;
      Accent : Unsigned_32 := 0;
      Val_OK : Boolean := False;
      pragma Unreferenced (P_Kind, Accent);
   begin
      TZ.Decode (Source, Cfg, Dec_OK);
      if not Dec_OK then
         raise Program_Error with "Fixture Trust_Zone decode failed";
      end if;
      Zone_Config.To_Domain_Spec
        (Cfg, Seg, P_Kind, Spec, Accent, Val_OK, Auth_Floor => Auth_Floor);
      if not Val_OK then
         raise Program_Error with "Fixture Zone_Config validation failed";
      end if;
      return Spec;
   end Load_Fixture;

   Seg_Work_Fixture  : constant Path_Segment_Id := 20;
   Seg_Web_Fixture   : constant Path_Segment_Id := 30;
   Seg_Vault_Fixture : constant Path_Segment_Id := 40;
   Seg_Agent_Fixture : constant Path_Segment_Id := 50;
   Seg_Admin_Fixture : constant Path_Segment_Id := 55;
   Accent_Work_Test  : constant Unsigned_32 := 16#0016_A34A#;
   Accent_Web_Test   : constant Unsigned_32 := 16#00D9_7706#;
   Accent_Vault_Test : constant Unsigned_32 := 16#00DC_2626#;

   Work_Spec_Cfg : constant Domain_Spec := Load_Fixture
     ("(Trust_Zone label => ""Work"" principal => Zone_Principal.Standard_User template => false default => false " &
      "color => (Zone_RGB red => 22 green => 163 blue => 74) " &
      "storage => (Zone_Storage home => ""@system/domains/work"" rw => ""@system/work"" ro => """" ephemeral => false sys_ro => true) " &
      "network => (Zone_Net profile => Zone_Network.Standard lan => true max_conn => 128 listen_first => 0 listen_last => 0) " &
      "unlock => (Zone_Unlock auth => Zone_Auth.Password presence => false confirm => false) " &
      "shielded => false debug => true subdomains => 2 rank => 0 " &
      "roles => ""desktop filesystem network-stack process-manager tls mixer config logstore clock lexicon secrets hwkey file-picker launcher log-observer log-control metrics metrics-observer process-observer llm debug-target debug-session snapshots-observer printer"" " &
      "categories => ""Development Tools System"")",
      Seg_Work_Fixture);

   Web_Spec_Cfg : constant Domain_Spec := Load_Fixture
     ("(Trust_Zone label => ""Web"" principal => Zone_Principal.Standard_User template => false default => false " &
      "color => (Zone_RGB red => 217 green => 119 blue => 6) " &
      "storage => (Zone_Storage home => ""@system/domains/web"" rw => ""@system/ladybird-profile"" ro => """" ephemeral => true sys_ro => true) " &
      "network => (Zone_Net profile => Zone_Network.Public_Web lan => false max_conn => 64 listen_first => 0 listen_last => 0) " &
      "unlock => (Zone_Unlock auth => Zone_Auth.None presence => false confirm => false) " &
      "shielded => true debug => false subdomains => 2 rank => 0 " &
      "roles => ""desktop filesystem network-stack tls mixer config logstore clock file-picker launcher"" " &
      "categories => ""Web"")",
      Seg_Web_Fixture);

   Vault_Spec_Cfg : constant Domain_Spec := Load_Fixture
     ("(Trust_Zone label => ""Vault"" principal => Zone_Principal.Standard_User template => false default => false " &
      "color => (Zone_RGB red => 220 green => 38 blue => 38) " &
      "storage => (Zone_Storage home => ""@system/domains/vault"" rw => """" ro => """" ephemeral => false sys_ro => false) " &
      "network => (Zone_Net profile => Zone_Network.None lan => false max_conn => 0 listen_first => 0 listen_last => 0) " &
      "unlock => (Zone_Unlock auth => Zone_Auth.Hardware_Key presence => true confirm => true) " &
      "shielded => true debug => false subdomains => 0 rank => 2 " &
      "roles => ""desktop filesystem secrets hwkey config logstore clock file-picker launcher"" " &
      "categories => """")",
      Seg_Vault_Fixture);

   Agent_Spec_Cfg : constant Domain_Spec := Load_Fixture
     ("(Trust_Zone label => ""Agent"" principal => Zone_Principal.Autonomous_Agent template => true default => false " &
      "color => (Zone_RGB red => 124 green => 58 blue => 237) " &
      "storage => (Zone_Storage home => ""@system/users/agent"" rw => """" ro => ""@system/storehouse"" ephemeral => false sys_ro => true) " &
      "network => (Zone_Net profile => Zone_Network.Public_Web lan => false max_conn => 32 listen_first => 0 listen_last => 0) " &
      "unlock => (Zone_Unlock auth => Zone_Auth.None presence => false confirm => false) " &
      "shielded => false debug => false subdomains => 2 rank => 0 " &
      "roles => ""filesystem network-stack tls config secrets logstore clock llm log-observer process-observer"" " &
      "categories => """")",
      Seg_Agent_Fixture);

   SSO_Admin_Spec_Cfg : constant Domain_Spec := Load_Fixture
     ("(Trust_Zone label => ""Ops-SSO"" principal => Zone_Principal.Admin_User template => false default => false " &
      "color => (Zone_RGB red => 14 green => 116 blue => 144) " &
      "storage => (Zone_Storage home => ""@system/domains/ops"" rw => """" ro => """" ephemeral => false sys_ro => true) " &
      "network => (Zone_Net profile => Zone_Network.Standard lan => true max_conn => 128 listen_first => 0 listen_last => 0) " &
      "unlock => (Zone_Unlock auth => Zone_Auth.Federated_MFA presence => false confirm => true) " &
      "shielded => false debug => true subdomains => 1 rank => 0 " &
      "roles => ""desktop filesystem network-stack process-manager config logstore clock snapshots-observer snapshots-control power-sources netmgr wifi device-manager disk-install acpi role:98 role:99"" " &
      "categories => """")",
      Seg_Admin_Fixture,
      Auth_Floor => SSO_Admin_Policy);

   PW_Admin_Source : constant String :=
     "(Trust_Zone label => ""Owner-PW"" principal => Zone_Principal.Machine_Owner template => false default => false " &
     "color => (Zone_RGB red => 37 green => 99 blue => 235) " &
     "storage => (Zone_Storage home => ""@system/domains/owner"" rw => """" ro => """" ephemeral => false sys_ro => true) " &
     "network => (Zone_Net profile => Zone_Network.Standard lan => true max_conn => 128 listen_first => 0 listen_last => 0) " &
     "unlock => (Zone_Unlock auth => Zone_Auth.Password presence => false confirm => true) " &
     "shielded => false debug => true subdomains => 2 rank => 0 " &
     "roles => ""desktop filesystem network-stack config logstore clock snapshots-control power-sources wifi role:98 role:99"" " &
     "categories => """")";

   PW_Admin_Spec_Under_PW : constant Domain_Spec :=
     Load_Fixture (PW_Admin_Source, 56, Auth_Floor => Password_Admin_Policy);
   PW_Admin_Spec_Under_HW : constant Domain_Spec :=
     Load_Fixture (PW_Admin_Source, 57, Auth_Floor => Hardware_Key_Admin_Policy);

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
                         Max_Connections => 512, Allow_Listen => True,
                         Listen_Port_First => 1, Listen_Port_Last => 65535);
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
      DR.Register_Root_Domain (Reg, Id_Work, "Work", Accent_Work_Test, Work_Spec_Cfg, OK);
      Check (OK, "Register Work root domain");
      DR.Register_Root_Domain (Reg, Id_Web, "Web", Accent_Web_Test, Web_Spec_Cfg, OK);
      Check (OK, "Register Web root domain");
      DR.Register_Root_Domain (Reg, Id_Vault, "Vault", Accent_Vault_Test, Vault_Spec_Cfg, OK);
      Check (OK, "Register Vault root domain");

      --  Valid narrowed sub-domain under Work.
      Sub_Spec := Work_Spec_Cfg;
      Sub_Spec.Envelope.Subdomain_Budget := 1;
      Sub_Spec.Envelope.Storage.Root_Path :=
        (Depth => 3, Segments => [1 => DR.Seg_Domains, 2 => Seg_Work_Fixture, 3 => 99, others => No_Segment]);
      Sub_Spec.Envelope.Network.Allow_LAN := False;
      DR.Register_Subdomain (Reg, Id_Work, Id_Sub, "Work-Sub", Accent_Work_Test, Sub_Spec, OK);
      Check (OK, "Narrowed sub-domain under Work admitted");

      --  Escalation attempt under Web (trying to enable Allow_LAN) refused.
      Sub_Spec := Web_Spec_Cfg;
      Sub_Spec.Envelope.Subdomain_Budget := 1;
      Sub_Spec.Envelope.Network.Allow_LAN := True;
      DR.Register_Subdomain (Reg, Id_Web, Id_Bad, "Web-Escalated", Accent_Web_Test, Sub_Spec, OK);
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
         Q_Parent  : Domain_Envelope := Work_Spec_Cfg.Envelope;
         Q_Req     : Domain_Envelope := Work_Spec_Cfg.Envelope;
         Q_Atten   : Domain_Envelope;
         Byod_Spec : Domain_Spec := Work_Spec_Cfg;
         Work_Child : Domain_Spec := Work_Spec_Cfg;
      begin
         Check (Can_Manage_Ownership (Machine_Owner)
                and then not Can_Manage_Ownership (Admin_User)
                and then not Can_Administer_Principal (Admin_User, Machine_Owner)
                and then Can_Administer_Principal (Machine_Owner, Admin_User),
                "Owner vs. Admin separation enforced");
         Check (not Can_Access_Sealed_Zone (Vault_Spec_Cfg, Remote_PW)
                and then Can_Access_Sealed_Zone (Vault_Spec_Cfg, Alice_HW),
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
           (Reg, Id_Alice, "Alice", DR.Accent_User, Work_Spec_Cfg, OK,
            Kind => Machine_Owner, Isolate_Claims => True);
         Check (OK, "Register Alice root principal");
         DR.Register_Root_Domain
           (Reg, Id_Agent, "Agent-Coder", DR.Accent_Agent, Agent_Spec_Cfg, OK,
            Kind => Autonomous_Agent, Isolate_Claims => True);
         Check (OK, "Register Autonomous Agent root principal");

         Work_Child.Envelope.Subdomain_Budget := 1;
         DR.Register_Subdomain
           (Reg, Id_Alice, Id_A_Work, "Work", Accent_Work_Test, Work_Child, OK);
         Check (OK, "Register Alice/Work child Zone");

         Byod_Spec.Envelope.Subdomain_Budget := 1;
         Byod_Spec.Shielded := True;
         DR.Register_Subdomain
           (Reg, Id_Alice, Id_Byod, "Work-Acme", Accent_Web_Test, Byod_Spec, OK);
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
             and then DSP.Is_Locked (S)
             and then not DSP.Surface_Visible (S, Id_Work, Id_Alice)
             and then not DSP.Clipboard_Permitted (S, Id_Alice, Id_Alice),
             "Exit_Guest returns Guest root for atomic Revoke and locks seat to Greeter");
      DSP.Unlock_Principal (S, Id_Alice);
      Check (DSP.Surface_Visible (S, Id_Work, Id_Alice)
             and then not DSP.Surface_Visible (S, Id_Web, Id_Bob)
             and then DSP.Clipboard_Permitted (S, Id_Alice, Id_Alice)
             and then not DSP.Clipboard_Permitted (S, Id_Alice, Id_Bob),
             "Multi-user Alice seat hides Bob surfaces and isolates clipboard");
   end;

   --  Monotonic Trust Domain launch checks (Can_Launch_Into / Is_Within_Subtree).
   declare
      R           : Domain_Registry.Registry;
      Id_Sub      : constant Domain_Identity := Encode (30, 1);
      OK          : Boolean;
      Sub_Spec    : Domain_Spec := Work_Spec_Cfg;
   begin
      Sub_Spec.Envelope.Subdomain_Budget := 1;
      Domain_Registry.Register_Root_Domain
        (R, System_Domain, "System", Domain_Registry.Accent_System,
         Domain_Registry.System_Spec, OK, Kind => System_Principal);
      Check (OK, "Register System_Domain for launch checks");
      Domain_Registry.Register_Root_Domain
        (R, Id_Work, "Work", Accent_Work_Test, Work_Spec_Cfg, OK);
      Check (OK, "Register Work for launch checks");
      Domain_Registry.Register_Root_Domain
        (R, Id_Web, "Web", Accent_Web_Test, Web_Spec_Cfg, OK);
      Check (OK, "Register Web for launch checks");
      Domain_Registry.Register_Subdomain
        (R, Id_Work, Id_Sub, "Work-Child", Accent_Work_Test, Sub_Spec, OK);
      Check (OK, "Register Work child subdomain for launch checks");

      Check (Domain_Registry.Is_Within_Subtree (R, Id_Work, Id_Work),
             "Work is within its own subtree");
      Check (Domain_Registry.Is_Within_Subtree (R, Id_Sub, Id_Work),
             "Work-Child is within Work subtree");
      Check (not Domain_Registry.Is_Within_Subtree (R, Id_Work, Id_Sub),
             "Work is not within Work-Child subtree");
      Check (not Domain_Registry.Is_Within_Subtree (R, Id_Work, Id_Web),
             "Work is not within Web subtree");

      Check (Domain_Registry.Can_Launch_Into (R, System_Domain, Id_Work, False),
             "System_Domain Trusted Path may launch into Work");
      Check (Domain_Registry.Can_Launch_Into (R, System_Domain, Id_Web, False),
             "System_Domain Trusted Path may launch into Web");
      Check (not Domain_Registry.Can_Launch_Into (R, System_Domain, System_Domain, False),
             "Interactive launch into System_Domain is refused");
      Check (Domain_Registry.Can_Launch_Into (R, System_Domain, System_Domain, True),
             "System startup plan may launch into System_Domain");
      Check (Domain_Registry.Can_Launch_Into (R, Id_Work, Id_Work, False),
             "Work may launch into itself");
      Check (Domain_Registry.Can_Launch_Into (R, Id_Work, Id_Sub, False),
             "Work may launch into child subdomain");
      Check (not Domain_Registry.Can_Launch_Into (R, Id_Sub, Id_Work, False),
             "Child subdomain cannot climb into parent Work");
      Check (not Domain_Registry.Can_Launch_Into (R, Id_Web, Id_Work, False),
             "Web cannot move laterally into Work");
      Check (not Domain_Registry.Can_Launch_Into (R, Id_Web, System_Domain, False),
             "Web cannot escalate into System_Domain");

      Domain_Registry.Set_Frozen (R, Id_Work, True, OK);
      Check (OK and then not Domain_Registry.Can_Launch_Into (R, System_Domain, Id_Work, False),
             "Frozen domain refuses launches even from System_Domain");
      Check (not Domain_Registry.Can_Launch_Into (R, System_Domain, Id_Sub, False),
             "Child of frozen parent refuses launches (Any_Ancestor_Frozen)");
      Check (not Domain_Registry.Can_Launch_Into (R, No_Domain, Id_Web, False),
             "No_Domain caller fails closed outside System_Startup");

      --  SEC-027.2: strong-typed witness gates (Vetted_Launch_Target & Vetted_Control_Decision).
      declare
         V_Launch : Domain_Registry.Vetted_Launch_Target;
         D_Ctrl   : Domain_Registry.Vetted_Control_Decision;
         Id_Owner : constant Domain_Identity := Encode (31, 1);
         Id_Admin : constant Domain_Identity := Encode (32, 1);
         Frz_Cnt  : Domain_Registry.Domain_Count := 0;
         Weak_Sub : Domain_Spec := Work_Spec_Cfg;
      begin
         Domain_Registry.Resolve_Launch (R, No_Domain, Id_Web, No_Domain, False, V_Launch);
         Check (not Domain_Registry.Is_Allowed (V_Launch),
                "SEC-027.2: Resolve_Launch fails closed for No_Domain caller");
         Domain_Registry.Resolve_Launch (R, Id_Web, No_Domain, No_Domain, False, V_Launch);
         Check (Domain_Registry.Is_Allowed (V_Launch)
                and then Domain_Registry.Target_Of (V_Launch) = Id_Web,
                "SEC-027.2: Resolve_Launch inherits active non-System caller domain");
         Domain_Registry.Resolve_Launch (R, System_Domain, Id_Web, No_Domain, False, V_Launch);
         Check (Domain_Registry.Is_Allowed (V_Launch)
                and then Domain_Registry.Target_Of (V_Launch) = Id_Web,
                "SEC-027.2: Resolve_Launch allows System Trusted Path into Web");
         Domain_Registry.Resolve_Launch (R, Id_Web, System_Domain, No_Domain, False, V_Launch);
         Check (not Domain_Registry.Is_Allowed (V_Launch),
                "SEC-027.2: Resolve_Launch blocks Web escalating to System");

         --  Unlock_Claims monotonicity on sub-domain spawn.
         Weak_Sub.Envelope.Subdomain_Budget := 1;
         Weak_Sub.Unlock_Claims.Require_Auth := False;
         Check (not Can_Spawn_Subdomain (Work_Spec_Cfg, Weak_Sub),
                "SEC-027.2: Can_Spawn_Subdomain refuses weakening Unlock_Claims");

         --  Ownership separation in Authorize_Mint_Principal & Authorize_Control_Target.
         Domain_Registry.Register_Root_Domain
           (R, Id_Owner, "Owner", Accent_Work_Test, PW_Admin_Spec_Under_PW, OK,
            Kind => Machine_Owner);
         Check (OK, "Register Machine_Owner for control-witness checks");
         Domain_Registry.Register_Root_Domain
           (R, Id_Admin, "Admin", Accent_Work_Test, SSO_Admin_Spec_Cfg, OK,
            Kind => Admin_User);
         Check (OK, "Register Admin_User for control-witness checks");

         Domain_Registry.Authorize_Mint_Principal (R, Id_Admin, True, Machine_Owner, D_Ctrl);
         Check (not Domain_Registry.Is_Authorized (D_Ctrl),
                "SEC-027.2: Admin_User cannot mint Machine_Owner");
         Domain_Registry.Authorize_Mint_Principal (R, Id_Owner, True, Machine_Owner, D_Ctrl);
         Check (Domain_Registry.Is_Authorized (D_Ctrl),
                "SEC-027.2: Machine_Owner with badge may mint Machine_Owner");
         Domain_Registry.Authorize_Control_Target (R, Id_Admin, True, Id_Owner, D_Ctrl);
         Check (not Domain_Registry.Is_Authorized (D_Ctrl),
                "SEC-027.2: Admin_User cannot freeze/revoke Machine_Owner");
         Domain_Registry.Authorize_Control_Target (R, Id_Admin, True, Id_Web, D_Ctrl);
         Check (Domain_Registry.Is_Authorized (D_Ctrl),
                "SEC-027.2: Admin_User with badge may control Standard_User Web");
         Domain_Registry.Authorize_Control_Target (R, Id_Web, True, Id_Work, D_Ctrl);
         Check (not Domain_Registry.Is_Authorized (D_Ctrl),
                "SEC-027.2: Standard_User cannot control sibling even with badge");

         --  Freeze_Subtree cascades to descendants.
         Domain_Registry.Set_Frozen (R, Id_Work, False, OK);
         Domain_Registry.Freeze_Subtree (R, Id_Work, Frz_Cnt);
         Check (Frz_Cnt = 2 and then Domain_Registry.Any_Ancestor_Frozen (R, Id_Sub),
                "SEC-027.2: Freeze_Subtree cascades to Work and Work-Child");
      end;
   end;

   --  CTX-002.1 & Config-Driven Zones: role admission, dynamic tiers, & trust.policy.
   declare
      RW  : constant LAtt.Rights_Mask := LAtt.Read_Right + LAtt.Write_Right;
      Pol : constant Admin_Auth_Policy := Password_Admin_Policy;
   begin
      --  Untrusted Web Zone denied privileged power, network admin, secrets, hwkey, debug, snapshots.
      Check (not Session_Role_Admitted (Standard_User, Web_Spec_Cfg, Pol, SL.Service, Role_Power, Cat_Tier (Role_Power), RW, False),
             "CTX-002.1: Web denied power (role 42)");
      Check (not Session_Role_Admitted (Standard_User, Web_Spec_Cfg, Pol, SL.Observation, Role_Power_Sources, Cat_Tier (Role_Power_Sources), RW, False),
             "CTX-002.1: Web denied power-sources (role 49)");
      Check (not Session_Role_Admitted (Standard_User, Web_Spec_Cfg, Pol, SL.Service, Role_Netmgr, Cat_Tier (Role_Netmgr), RW, False),
             "CTX-002.1: Web denied netmgr (role 12)");
      Check (not Session_Role_Admitted (Standard_User, Web_Spec_Cfg, Pol, SL.Service, Role_WiFi, Cat_Tier (Role_WiFi), RW, False),
             "CTX-002.1: Web denied wifi (role 33)");
      Check (not Session_Role_Admitted (Standard_User, Web_Spec_Cfg, Pol, SL.Service, Role_Secrets, Cat_Tier (Role_Secrets), RW, False),
             "CTX-002.1: Web denied secrets (role 38)");
      Check (not Session_Role_Admitted (Standard_User, Web_Spec_Cfg, Pol, SL.Service, Role_HWKey, Cat_Tier (Role_HWKey), RW, False),
             "CTX-002.1: Web denied hwkey (role 54)");
      Check (not Session_Role_Admitted (Standard_User, Web_Spec_Cfg, Pol, SL.Observation, Role_Snapshots_Observer, Cat_Tier (Role_Snapshots_Observer), RW, False),
             "CTX-002.1: Web denied snapshots-observer (role 55)");
      Check (not Session_Role_Admitted (Standard_User, Web_Spec_Cfg, Pol, SL.Observation, Role_Snapshots_Control, Cat_Tier (Role_Snapshots_Control), RW, False),
             "CTX-002.1: Web denied snapshots-control (role 56)");
      Check (not Session_Role_Admitted (Standard_User, Web_Spec_Cfg, Pol, SL.Observation, Role_Debug_Session, Cat_Tier (Role_Debug_Session), RW, False),
             "CTX-002.1: Web denied debug-session (role 48)");
      Check (Session_Role_Admitted (Standard_User, Web_Spec_Cfg, Pol, SL.Service, Role_Desktop, Cat_Tier (Role_Desktop), RW, False)
             and then Session_Role_Admitted (Standard_User, Web_Spec_Cfg, Pol, SL.Service, Role_Filesystem, Cat_Tier (Role_Filesystem), RW, False)
             and then Session_Role_Admitted (Standard_User, Web_Spec_Cfg, Pol, SL.Outbound_Network, 0, Standard_Role, 0, False),
             "CTX-002.1: Web admitted desktop, filesystem, and outbound web");

      --  Work Zone admitted secrets/debug/snapshots-observer but still denied privileged admin roles.
      Check (Session_Role_Admitted (Standard_User, Work_Spec_Cfg, Pol, SL.Service, Role_Secrets, Cat_Tier (Role_Secrets), RW, False)
             and then Session_Role_Admitted (Standard_User, Work_Spec_Cfg, Pol, SL.Observation, Role_Snapshots_Observer, Cat_Tier (Role_Snapshots_Observer), RW, False)
             and then Session_Role_Admitted (Standard_User, Work_Spec_Cfg, Pol, SL.Observation, Role_Debug_Session, Cat_Tier (Role_Debug_Session), RW, False),
             "CTX-002.1: Work admitted secrets, snapshots-observer, debug-session");
      Check (not Session_Role_Admitted (Standard_User, Work_Spec_Cfg, Pol, SL.Observation, Role_Snapshots_Control, Cat_Tier (Role_Snapshots_Control), RW, False)
             and then not Session_Role_Admitted (Standard_User, Work_Spec_Cfg, Pol, SL.Service, Role_Power, Cat_Tier (Role_Power), RW, False)
             and then not Session_Role_Admitted (Standard_User, Work_Spec_Cfg, Pol, SL.Service, Role_WiFi, Cat_Tier (Role_WiFi), RW, False)
             and then not Session_Role_Admitted (Standard_User, Work_Spec_Cfg, Pol, SL.Service, Role_Installer, Cat_Tier (Role_Installer), RW, False),
             "CTX-002.1: Work denied snapshots-control, power, wifi, installer");

      --  Vault Zone (offline) admitted secrets & hwkey but strictly denied network & privileged roles.
      Check (Session_Role_Admitted (Standard_User, Vault_Spec_Cfg, Pol, SL.Service, Role_Secrets, Cat_Tier (Role_Secrets), RW, False)
             and then Session_Role_Admitted (Standard_User, Vault_Spec_Cfg, Pol, SL.Service, Role_HWKey, Cat_Tier (Role_HWKey), RW, False),
             "CTX-002.1: Vault admitted secrets and hwkey");
      Check (not Session_Role_Admitted (Standard_User, Vault_Spec_Cfg, Pol, SL.Outbound_Network, 0, Standard_Role, 0, False)
             and then not Session_Role_Admitted (Standard_User, Vault_Spec_Cfg, Pol, SL.Service, Role_Netstack, Cat_Tier (Role_Netstack), RW, False)
             and then not Session_Role_Admitted (Standard_User, Vault_Spec_Cfg, Pol, SL.Service, Role_Power, Cat_Tier (Role_Power), RW, False),
             "CTX-002.1: Vault denied outbound network, netstack, and power");

      --  Ephemeral Guest strictly denied secrets, hwkey, snapshots, and privileged roles even if spec tried.
      Check (not Session_Role_Admitted (Ephemeral_Guest, Work_Spec_Cfg, Pol, SL.Service, Role_Secrets, Cat_Tier (Role_Secrets), RW, False)
             and then not Session_Role_Admitted (Ephemeral_Guest, Work_Spec_Cfg, Pol, SL.Service, Role_HWKey, Cat_Tier (Role_HWKey), RW, False)
             and then not Session_Role_Admitted (Ephemeral_Guest, Work_Spec_Cfg, Pol, SL.Observation, Role_Snapshots_Observer, Cat_Tier (Role_Snapshots_Observer), RW, False),
             "CTX-002.1: Ephemeral Guest hard-denied secrets, hwkey, snapshots-observer");

      --  System boot plan retains privileged roles for trusted base services.
      Check (Session_Role_Admitted (System_Principal, Domain_Registry.System_Spec, Pol, SL.Observation, Role_Power_Sources, Cat_Tier (Role_Power_Sources), RW, True)
             and then Session_Role_Admitted (System_Principal, Domain_Registry.System_Spec, Pol, SL.Observation, Role_Snapshots_Control, Cat_Tier (Role_Snapshots_Control), RW, True)
             and then Session_Role_Admitted (System_Principal, Domain_Registry.System_Spec, Pol, SL.Service, 99, TCB_Hardware, RW, True),
             "CTX-002.1: System boot plan retains privileged and dynamic TCB roles");

      --  Policy-configured Principal Claims floor (`trust.policy`) + dynamic Role_Tier checks.
      declare
         Pol_Val : TP.Trust_Policy_Value;
         Pol_OK  : Boolean := False;
         Pol_HW  : Admin_Auth_Policy;
         Hostile_Roles : constant Role_Set :=
           Zone_Config.Parse_Role_Set
             ("desktop power wifi installer snapshots-control netmgr device-manager disk-install filesystem role:98",
              Allow_Admin => False);
         Bad_Cfg       : TZ.Trust_Zone_Value;
         Dec_OK        : Boolean := False;
         Bad_Kind      : Principal_Kind := Standard_User;
         Bad_Spec      : Domain_Spec;
         Bad_Accent    : Unsigned_32 := 0;
         Val_OK        : Boolean := False;
         pragma Unreferenced (Bad_Kind, Bad_Spec, Bad_Accent);
      begin
         TP.Decode
           ("(Trust_Policy admin_min_auth => Policy_Auth.Hardware_Key require_admin_presence => false require_admin_confirm => true)",
            Pol_Val, Pol_OK);
         Pol_HW := Zone_Config.To_Admin_Auth_Policy (Pol_Val);
         Check (Pol_OK and then Pol_HW.Min_Auth = Hardware_Key
                and then not Pol_HW.Require_Local_Presence
                and then Pol_HW.Require_Recent_Confirm,
                "Trust_Policy codec decodes Hardware_Key policy floor");

         --  Password-only Machine_Owner (no hardware key) IS admitted under Password_Admin_Policy!
         Check (Session_Role_Admitted (Machine_Owner, PW_Admin_Spec_Under_PW, Password_Admin_Policy, SL.Observation, Role_Snapshots_Control, Admin_Control, RW, False)
                and then Session_Role_Admitted (Machine_Owner, PW_Admin_Spec_Under_PW, Password_Admin_Policy, SL.Observation, Role_Power_Sources, Standard_Role, RW, False)
                and then Session_Role_Admitted (Machine_Owner, PW_Admin_Spec_Under_PW, Password_Admin_Policy, SL.Service, Role_WiFi, Admin_Control, RW, False)
                and then Session_Role_Admitted (Machine_Owner, PW_Admin_Spec_Under_PW, Password_Admin_Policy, SL.Service, 98, Admin_Control, RW, False),
                "Password-only Machine_Owner admitted admin + dynamic role:98 under Password_Admin_Policy");

         --  Same Password-only Machine_Owner is DENIED under Hardware_Key / SSO policy floors!
         Check (not Session_Role_Admitted (Machine_Owner, PW_Admin_Spec_Under_PW, Pol_HW, SL.Observation, Role_Snapshots_Control, Admin_Control, RW, False)
                and then not Session_Role_Admitted (Machine_Owner, PW_Admin_Spec_Under_PW, SSO_Admin_Policy, SL.Service, 98, Admin_Control, RW, False)
                and then not PW_Admin_Spec_Under_HW.Envelope.Allowed_Roles (Role_Snapshots_Control)
                and then not PW_Admin_Spec_Under_HW.Envelope.Allowed_Roles (Role_WiFi),
                "Password-only Machine_Owner denied admin roles when trust.policy requires Hardware_Key/SSO");

         --  Dynamic third-party TCB_Hardware role #99 is ALWAYS DENIED to non-System even if allowed in config!
         Check (not Session_Role_Admitted (Machine_Owner, PW_Admin_Spec_Under_PW, Password_Admin_Policy, SL.Service, 99, TCB_Hardware, RW, False)
                and then not Session_Role_Admitted (Admin_User, SSO_Admin_Spec_Cfg, SSO_Admin_Policy, SL.Service, 99, TCB_Hardware, RW, False)
                and then not Session_Role_Admitted (Admin_User, SSO_Admin_Spec_Cfg, SSO_Admin_Policy, SL.Startup_Only_Control, 99, TCB_Hardware, RW, False),
                "Dynamic manifest-declared TCB_Hardware role #99 ALWAYS denied to non-System");

         --  Hostile config role list strips catalog admin & TCB roles when Allow_Admin=False.
         Check (Hostile_Roles (Role_Desktop) and then Hostile_Roles (Role_Filesystem)
                and then Hostile_Roles (98)
                and then not Hostile_Roles (Role_Power)
                and then not Hostile_Roles (Role_WiFi)
                and then not Hostile_Roles (Role_Installer)
                and then not Hostile_Roles (Role_Snapshots_Control)
                and then not Hostile_Roles (Role_Netmgr)
                and then not Hostile_Roles (Role_Device_Manager)
                and then not Hostile_Roles (Role_Disk_Install),
                "Zone_Config strips catalog admin & TCB roles when Allow_Admin=False");
         declare
            Wild_User  : constant Role_Set := Zone_Config.Parse_Role_Set ("*", Allow_Admin => False);
            Wild_Admin : constant Role_Set := Zone_Config.Parse_Role_Set ("*", Allow_Admin => True);
         begin
            Check (Wild_User (Role_Desktop) and then Wild_User (Role_Filesystem)
                   and then not Wild_User (Role_Device_Observer)
                   and then not Wild_User (Role_Power)
                   and then not Wild_User (Role_Device_Manager)
                   and then not Wild_User (Role_Disk_Install),
                   "Zone_Config '*' with Allow_Admin=False admits standard roles only");
            Check (Wild_Admin (Role_Desktop) and then Wild_Admin (Role_Device_Observer)
                   and then Wild_Admin (Role_Power) and then Wild_Admin (Role_Graphics_Observer)
                   and then not Wild_Admin (Role_Device_Manager)
                   and then not Wild_Admin (Role_Disk_Install)
                   and then not Wild_Admin (Role_ACPI),
                   "Zone_Config '*' with Allow_Admin=True admits admin roles, never TCB roles");
         end;

         --  SSO-delegated Admin_User zone admits configured admin roles + dynamic role:98, NEVER TCB/hardware roles!
         Check (Session_Role_Admitted (Admin_User, SSO_Admin_Spec_Cfg, SSO_Admin_Policy, SL.Observation, Role_Snapshots_Control, Admin_Control, RW, False)
                and then Session_Role_Admitted (Admin_User, SSO_Admin_Spec_Cfg, SSO_Admin_Policy, SL.Observation, Role_Power_Sources, Standard_Role, RW, False)
                and then Session_Role_Admitted (Admin_User, SSO_Admin_Spec_Cfg, SSO_Admin_Policy, SL.Startup_Only_Control, Role_Netmgr, Admin_Control, RW, False)
                and then Session_Role_Admitted (Admin_User, SSO_Admin_Spec_Cfg, SSO_Admin_Policy, SL.Service, Role_WiFi, Admin_Control, RW, False)
                and then Session_Role_Admitted (Admin_User, SSO_Admin_Spec_Cfg, SSO_Admin_Policy, SL.Service, 98, Admin_Control, RW, False),
                "SSO Admin_User zone admits explicitly delegated catalog & dynamic admin roles");
         Check (not Session_Role_Admitted (Admin_User, SSO_Admin_Spec_Cfg, SSO_Admin_Policy, SL.Service, Role_Device_Manager, Cat_Tier (Role_Device_Manager), RW, False)
                and then not Session_Role_Admitted (Admin_User, SSO_Admin_Spec_Cfg, SSO_Admin_Policy, SL.Startup_Only_Control, Role_Disk_Install, Cat_Tier (Role_Disk_Install), RW, False)
                and then not Session_Role_Admitted (Admin_User, SSO_Admin_Spec_Cfg, SSO_Admin_Policy, SL.Service, Role_ACPI, Cat_Tier (Role_ACPI), RW, False),
                "SSO Admin_User zone NEVER admits irreducible TCB/hardware roles");
         Check (not Session_Role_Admitted (Admin_User, SSO_Admin_Spec_Cfg, SSO_Admin_Policy, SL.Startup_Only_Control, Role_Installer, Admin_Control, RW, False)
                and then not Session_Role_Admitted (Admin_User, SSO_Admin_Spec_Cfg, SSO_Admin_Policy, SL.Startup_Only_Control, Role_Power_Console, Admin_Control, RW, False),
                "SSO Admin_User zone denies Startup_Only_Control roles not explicitly delegated");
         Check (not Session_Role_Admitted (Standard_User, SSO_Admin_Spec_Cfg, Password_Admin_Policy, SL.Observation, Role_Snapshots_Control, Admin_Control, RW, False)
                and then not Session_Role_Admitted (Standard_User, SSO_Admin_Spec_Cfg, Password_Admin_Policy, SL.Service, 98, Admin_Control, RW, False),
                "Standard_User cannot assume catalog or dynamic admin roles even with same Domain_Spec");
         Check (not Zone_Config.Safe_Place_Path ("@system")
                and then not Zone_Config.Safe_Place_Path ("@system/")
                and then not Zone_Config.Safe_Place_Path ("@system//domains")
                and then not Zone_Config.Safe_Place_Path ("@system/domains/..")
                and then not Zone_Config.Safe_Place_Path ("@system/domains/.")
                and then not Zone_Config.Safe_Place_Path ("@system/domains/./x")
                and then not Zone_Config.Safe_Place_Path ("@system/domains/work/")
                and then not Zone_Config.Safe_Place_Path ("relative/path")
                and then Zone_Config.Safe_Place_Path ("@system/domains/custom"),
                "Zone_Config rejects bare @system, traversal, double/trailing slashes, and non-@ paths");
         TZ.Decode
           ("(Trust_Zone label => ""Bad"" principal => Zone_Principal.Standard_User template => false default => false " &
            "color => (Zone_RGB red => 1 green => 2 blue => 3) " &
            "storage => (Zone_Storage home => ""@system"" rw => """" ro => """" ephemeral => false sys_ro => true) " &
            "network => (Zone_Net profile => Zone_Network.None lan => true max_conn => 99 listen_first => 0 listen_last => 0) " &
            "unlock => (Zone_Unlock auth => Zone_Auth.None presence => false confirm => false) " &
            "shielded => false debug => false subdomains => 0 rank => 0 roles => ""desktop"" categories => """")",
            Bad_Cfg, Dec_OK);
         Zone_Config.To_Domain_Spec (Bad_Cfg, 99, Bad_Kind, Bad_Spec, Bad_Accent, Val_OK);
         Check (Dec_OK and then not Val_OK,
                "Zone_Config rejects Trust_Zone with home => @system");
         declare
            Owner_No_Sys_RO : Domain_Spec := SSO_Admin_Spec_Cfg;
         begin
            Owner_No_Sys_RO.Envelope.Storage.Allow_System_RO := False;
            Check (Can_Browse_System_Volumes_RO (Machine_Owner, SSO_Admin_Spec_Cfg, SSO_Admin_Policy)
                   and then Can_Browse_System_Volumes_RO (Admin_User, SSO_Admin_Spec_Cfg, SSO_Admin_Policy),
                   "Machine_Owner and Admin_User satisfying Auth_Floor with Allow_System_RO may browse system volumes RO");
            Check (not Can_Browse_System_Volumes_RO (Machine_Owner, Owner_No_Sys_RO, SSO_Admin_Policy)
                   and then not Can_Browse_System_Volumes_RO (Machine_Owner, SSO_Admin_Spec_Cfg, Hardware_Key_Admin_Policy)
                   and then not Can_Browse_System_Volumes_RO (Standard_User, SSO_Admin_Spec_Cfg, Password_Admin_Policy)
                   and then not Can_Browse_System_Volumes_RO (Autonomous_Agent, SSO_Admin_Spec_Cfg, Password_Admin_Policy)
                   and then not Can_Browse_System_Volumes_RO (Ephemeral_Guest, SSO_Admin_Spec_Cfg, Password_Admin_Policy),
                   "Can_Browse_System_Volumes_RO denies non-admin principals, Allow_System_RO=False, and unmet Auth_Floor");
         end;

         --  Phase 3A/3B: Inbound listen ceilings, headless role stripping,
         --  automatic shielded app sandboxes, and child relative subpaths.
         declare
            Srv_Parent : constant Network_Ceiling :=
              (Profile => Standard_Outbound, Allow_LAN => True, Max_Connections => 128,
               Allow_Listen => True, Listen_Port_First => 8000, Listen_Port_Last => 9000);
            Sub_OK_Net : constant Network_Ceiling :=
              (Profile => Standard_Outbound, Allow_LAN => False, Max_Connections => 32,
               Allow_Listen => True, Listen_Port_First => 8080, Listen_Port_Last => 8080);
            Sub_Wide_Net : constant Network_Ceiling :=
              (Profile => Standard_Outbound, Allow_LAN => False, Max_Connections => 32,
               Allow_Listen => True, Listen_Port_First => 80, Listen_Port_Last => 8080);
            Sub_Disjoint : constant Network_Ceiling :=
              (Profile => Standard_Outbound, Allow_LAN => False, Max_Connections => 32,
               Allow_Listen => True, Listen_Port_First => 22, Listen_Port_Last => 22);
            Att_Wide : constant Network_Ceiling := Attenuate_Network (Srv_Parent, Sub_Wide_Net);
            Att_Disj : constant Network_Ceiling := Attenuate_Network (Srv_Parent, Sub_Disjoint);
            Headless_Roles : constant Role_Set := Strip_Desktop_Roles (Work_Spec_Cfg.Envelope.Allowed_Roles);
            App_Web_Spec : constant Domain_Spec :=
              Attenuate_For_App_Isolation (Work_Spec_Cfg, Shielded_Web_App, 777);
            App_Off_Spec : constant Domain_Spec :=
              Attenuate_For_App_Isolation (Work_Spec_Cfg, Shielded_Offline_App, 778);
         begin
            Check (Network_Covered (Sub_OK_Net, Srv_Parent)
                   and then not Network_Covered (Sub_Wide_Net, Srv_Parent)
                   and then not Network_Covered (Sub_OK_Net, Web_Untrusted_Default.Envelope.Network),
                   "Inbound listen port ranges require monotonic coverage");
            Check (Att_Wide.Allow_Listen
                   and then Att_Wide.Listen_Port_First = 8000
                   and then Att_Wide.Listen_Port_Last = 8080
                   and then not Att_Disj.Allow_Listen
                   and then Att_Disj.Listen_Port_First = No_Port,
                   "Attenuate_Network intersects listen port ranges and closes disjoint ranges");
            Check (Roles_Covered (Headless_Roles, Work_Spec_Cfg.Envelope.Allowed_Roles)
                   and then not Headless_Roles (Role_Desktop)
                   and then not Headless_Roles (Role_Display)
                   and then not Headless_Roles (Role_GPU)
                   and then not Headless_Roles (Role_Mixer)
                   and then not Headless_Roles (Role_File_Picker)
                   and then Headless_Roles (Role_Filesystem)
                   and then Headless_Roles (Role_Netstack),
                   "Strip_Desktop_Roles removes GUI/audio roles while preserving service roles");
            Check (Can_Spawn_Subdomain (Work_Spec_Cfg, App_Web_Spec)
                   and then App_Web_Spec.Shielded
                   and then App_Web_Spec.Envelope.Network.Profile = Public_Web_Only
                   and then not App_Web_Spec.Envelope.Network.Allow_LAN
                   and then not App_Web_Spec.Envelope.Network.Allow_Listen
                   and then not App_Web_Spec.Envelope.Allowed_Roles (Role_Secrets)
                   and then not App_Web_Spec.Envelope.Allowed_Roles (Role_Domain_Control)
                   and then App_Web_Spec.Envelope.Storage.Root_Path.Depth = 3,
                   "Attenuate_For_App_Isolation (Shielded_Web) produces valid shielded web child");
            Check (Can_Spawn_Subdomain (Work_Spec_Cfg, App_Off_Spec)
                   and then App_Off_Spec.Shielded
                   and then App_Off_Spec.Envelope.Network.Profile = No_Network,
                   "Attenuate_For_App_Isolation (Shielded_Offline) produces offline shielded child");
            Check (Zone_Config.Safe_Relative_Subpath ("Shared/Dave")
                   and then Zone_Config.Safe_Relative_Subpath ("Blog/public")
                   and then Zone_Config.Safe_Relative_Subpath (".apps/ladybird")
                   and then not Zone_Config.Safe_Relative_Subpath ("")
                   and then not Zone_Config.Safe_Relative_Subpath ("/abs")
                   and then not Zone_Config.Safe_Relative_Subpath ("@system/zones/home")
                   and then not Zone_Config.Safe_Relative_Subpath ("Shared/../Secret")
                   and then not Zone_Config.Safe_Relative_Subpath ("Shared//Dave")
                   and then not Zone_Config.Safe_Relative_Subpath ("Shared/")
                   and then not Zone_Config.Safe_Relative_Subpath ("."),
                   "Zone_Config.Safe_Relative_Subpath validates child subpaths strictly");

            declare
               Owner_Spec : Domain_Spec := Work_Spec_Cfg;
               Shielded_Owner : Domain_Spec := Work_Spec_Cfg;
               NoSysRO_Owner  : Domain_Spec := Work_Spec_Cfg;
               Floor : constant Admin_Auth_Policy :=
                 (Min_Auth               => Password_Or_PIN,
                  Require_Local_Presence => False,
                  Require_Recent_Confirm => False);
               Cfg_In  : constant DCA.Config_Ceiling_Spec :=
                 (Domain          => Domain_Identities.From_Word (16#0100_0002#),
                  Isolated_RW     => True,
                  Allow_System_RO => True,
                  Allow_System_RW => True,
                  Has_Parent      => False,
                  Parent_Domain   => Domain_Identities.No_Domain);
               Cfg_Enc : constant DCA.Encoded_Control := DCA.Encode_Config_Ceiling (Cfg_In);
               Cfg_Out : DCA.Config_Ceiling_Spec;
               Cfg_OK  : Boolean := False;
            begin
               Owner_Spec.Shielded := False;
               Owner_Spec.Envelope.Storage.Allow_System_RO := True;
               Owner_Spec.Unlock_Claims :=
                 (Require_Auth           => True,
                  Min_Auth               => Password_Or_PIN,
                  Require_Local_Presence => False,
                  Require_Recent_Confirm => False);
               Shielded_Owner := Owner_Spec;
               Shielded_Owner.Shielded := True;
               NoSysRO_Owner := Owner_Spec;
               NoSysRO_Owner.Envelope.Storage.Allow_System_RO := False;

               Check (Can_Write_System_Config (Machine_Owner, Owner_Spec, Floor)
                      and then Can_Write_System_Config (Admin_User, Owner_Spec, Floor)
                      and then not Can_Write_System_Config (Standard_User, Owner_Spec, Floor)
                      and then not Can_Write_System_Config (Autonomous_Agent, Owner_Spec, Floor)
                      and then not Can_Write_System_Config (Ephemeral_Guest, Owner_Spec, Floor)
                      and then not Can_Write_System_Config (Machine_Owner, Shielded_Owner, Floor)
                      and then not Can_Write_System_Config (Machine_Owner, NoSysRO_Owner, Floor),
                      "Can_Write_System_Config grants scoped System config RW only to non-shielded Owner/Admin zones");

               DCA.Decode_Config_Ceiling (Cfg_Enc.Words, Cfg_Enc.Length, Cfg_Out, Cfg_OK);
               Check (Cfg_OK
                      and then Cfg_Out.Allow_System_RW
                      and then Cfg_Out.Allow_System_RO
                      and then Cfg_Out.Isolated_RW,
                      "Domain_Control_ABI.Config_Ceiling round-trips Allow_System_RW");
            end;
         end;
      end;
   end;

   Put_Line ("domain-policy:" & Checks'Image & " checks," & Failed'Image & " failed");
   if Failed /= 0 then
      raise Program_Error with "domain-policy test failed";
   end if;
end Main;
