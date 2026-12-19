pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with Domain_Identities; use Domain_Identities;
with Domain_Control_ABI;
with Test_Partitions; use Test_Partitions;
with Test_Broker_Domains;

procedure Main is
   package BD renames Test_Broker_Domains;
   package DCA renames Domain_Control_ABI;
   use type BD.Update_Result;
   use type DCA.Net_Ceiling_Spec;
   use type DCA.Secrets_Ceiling_Spec;
   use type DCA.Config_Ceiling_Spec;
   use type DCA.Spawn_Sub_Spec;
   use type DCA.Update_Claims_Spec;
   use type DCA.Authority_Query;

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

   T       : Table;
   Res     : Upsert_Result;
   Found   : Boolean;
   Val     : Natural;
   Removed : Boolean;

   B       : BD.Table;
   B_Res   : BD.Update_Result;
   Perm    : Boolean;
   Is_Sys  : Boolean;
   Cfg     : Boolean;
   Frz     : Boolean;
   Old_Val : Natural;

   D1 : constant Domain_Identity := Encode (2, 1);
   D2 : constant Domain_Identity := Encode (3, 1);
   D3 : constant Domain_Identity := Encode (2, 2); --  same slot, newer generation
   D4 : constant Domain_Identity := Encode (4, 1);
   D5 : constant Domain_Identity := Encode (5, 1);
begin
   ---------------------------------------------------------------------------
   --  1. CuBit.Domain_Partitions regression
   ---------------------------------------------------------------------------
   Clear (T);
   Check (Valid (T) and then T.Active_Count = 0, "Clear empty");

   Upsert (T, No_Domain, 99, Res);
   Check (Res = Invalid_Domain and then T.Active_Count = 0, "No_Domain rejected");

   Upsert (T, D1, 100, Res);
   Check (Res = Inserted and then T.Active_Count = 1, "Insert D1");

   Upsert (T, D2, 200, Res);
   Check (Res = Inserted and then T.Active_Count = 2, "Insert D2");

   Upsert (T, D3, 300, Res);
   Check (Res = Inserted and then T.Active_Count = 3, "D3 distinct from D1 (no ABA)");

   Upsert (T, D1, 111, Res);
   Check (Res = Updated and then T.Active_Count = 3, "Update D1 in place");

   Lookup (T, D1, Found, Val);
   Check (Found and then Val = 111, "Lookup D1 returns updated value");

   Revoke_Domain (T, D1, Removed);
   Check (Removed and then not Contains (T, D1) and then T.Active_Count = 2,
          "Revoke D1 removes only D1");

   Lookup (T, D1, Found, Val);
   Check (not Found and then Val = 0, "Lookup D1 after revoke fails");

   Lookup (T, D2, Found, Val);
   Check (Found and then Val = 200, "D2 untouched after D1 revoke");

   Lookup (T, D3, Found, Val);
   Check (Found and then Val = 300, "D3 untouched after D1 revoke");

   Revoke_Domain (T, D1, Removed);
   Check (not Removed and then T.Active_Count = 2, "Double revoke is safe no-op");

   ---------------------------------------------------------------------------
   --  2. CuBit.Broker_Domains lifecycle & fail-closed guarantees
   ---------------------------------------------------------------------------
   BD.Clear (B);
   Check (BD.Valid (B) and then B.Active_Count = 0, "BD: Clear empty");
   Check (BD.Is_Permitted (B, System_Domain) and then not BD.Is_Permitted (B, No_Domain),
          "BD: System_Domain permitted and No_Domain fails closed");
   Check (not BD.Is_Permitted (B, D1), "BD: unconfigured non-System fails closed");
   declare
      V_No, V_Sys, V_D1 : BD.Vetted_Caller;
   begin
      BD.Admit (B, No_Domain, V_No);
      BD.Admit (B, System_Domain, V_Sys);
      BD.Admit (B, D1, V_D1);
      Check (not BD.Is_Admitted (V_No), "BD: Admit denies No_Domain");
      Check (BD.Is_Admitted (V_Sys) and then BD.Is_System (V_Sys)
             and then BD.Domain_Of (V_Sys) = System_Domain,
             "BD: Admit vets System_Domain");
      Check (not BD.Is_Admitted (V_D1), "BD: Admit denies unconfigured D1");
   end;

   BD.Set_Ceiling (B, No_Domain, 7, B_Res);
   Check (B_Res = BD.Invalid_Domain and then B.Active_Count = 0,
          "BD: Set_Ceiling rejects No_Domain");
   BD.Freeze (B, No_Domain, B_Res);
   Check (B_Res = BD.Invalid_Domain and then not BD.Is_Permitted (B, No_Domain),
          "BD: Freeze rejects No_Domain");

   BD.Set_Ceiling (B, System_Domain, 7, B_Res);
   Check (B_Res = BD.Invalid_Domain and then B.Active_Count = 0,
          "BD: Set_Ceiling rejects System_Domain");
   BD.Freeze (B, System_Domain, B_Res);
   Check (B_Res = BD.Invalid_Domain and then BD.Is_Permitted (B, System_Domain),
          "BD: Freeze rejects System_Domain");

   --  Freeze-before-Set tombstone: stays Frozen even after Set_Ceiling!
   BD.Freeze (B, D1, B_Res);
   Check (B_Res = BD.Inserted and then BD.Is_Frozen (B, D1) and then not BD.Is_Permitted (B, D1),
          "BD: Freeze-before-Set inserts Frozen tombstone");
   BD.Unfreeze (B, D1, Found);
   Check (Found and then not BD.Is_Frozen (B, D1) and then not BD.Is_Permitted (B, D1),
          "BD: Unfreeze on unconfigured tombstone stays fail-closed");
   BD.Freeze (B, D1, B_Res);
   Check (B_Res = BD.Updated and then BD.Is_Frozen (B, D1),
          "BD: Re-freeze tombstone before Set_Ceiling");
   BD.Set_Ceiling (B, D1, 42, B_Res);
   Check (B_Res = BD.Updated and then BD.Is_Configured (B, D1)
          and then BD.Is_Frozen (B, D1) and then not BD.Is_Permitted (B, D1),
          "BD: Set_Ceiling preserves Frozen state");
   BD.Lookup_Active (B, D1, Perm, Is_Sys, Val);
   Check (not Perm and then not Is_Sys and then Val = 0,
          "BD: Lookup_Active denies Frozen configured domain");
   BD.Lookup_Stored (B, D1, Found, Cfg, Frz, Val);
   Check (Found and then Cfg and then Frz and then Val = 42,
          "BD: Lookup_Stored exposes frozen ceiling for admin update");
   BD.Unfreeze (B, D1, Found);
   Check (Found and then BD.Is_Permitted (B, D1),
          "BD: Unfreeze activates configured domain");
   BD.Lookup_Active (B, D1, Perm, Is_Sys, Val);
   Check (Perm and then not Is_Sys and then Val = 42,
          "BD: Lookup_Active returns active ceiling after Unfreeze");

   --  Fill to capacity (4 slots) and verify Table_Full leaves table unchanged
   BD.Set_Ceiling (B, D2, 20, B_Res);
   Check (B_Res = BD.Inserted, "BD: insert D2");
   BD.Set_Ceiling (B, D3, 30, B_Res);
   Check (B_Res = BD.Inserted, "BD: insert D3");
   BD.Set_Ceiling (B, D4, 40, B_Res);
   Check (B_Res = BD.Inserted and then B.Active_Count = 4, "BD: insert D4 fills table");
   BD.Set_Ceiling (B, D5, 50, B_Res);
   Check (B_Res = BD.Table_Full and then not BD.Contains (B, D5),
          "BD: Set_Ceiling returns Table_Full cleanly");

   BD.Revoke (B, D2, Removed, Old_Val);
   Check (Removed and then Old_Val = 20 and then not BD.Contains (B, D2)
          and then not BD.Is_Permitted (B, D2) and then BD.Is_Permitted (B, D1),
          "BD: Revoke returns Old_Data and preserves other domains");

   ---------------------------------------------------------------------------
   --  3. Domain_Control_ABI typed codecs: round-trip & malformed rejection
   ---------------------------------------------------------------------------
   declare
      Enc : DCA.Encoded_Control;
      OK  : Boolean;
      Tgt : Domain_Identity;

      Net_In  : constant DCA.Net_Ceiling_Spec :=
        (Domain            => D1,
         Access_Policy     => (Allow_Network => True, Allow_LAN_RFC1918 => True,
                               Allow_DNS => True, Allow_Listen => True),
         Max_Connections   => 64,
         Listen_Port_First => 8000,
         Listen_Port_Last  => 8090);
      Net_Out : DCA.Net_Ceiling_Spec;

      Sec_In  : constant DCA.Secrets_Ceiling_Spec :=
        (Domain             => D2,
         Require_Local      => True,
         Require_Step_Up    => True,
         Min_Auth           => DCA.Auth_Hardware_Key,
         Has_Claims         => True,
         Current_Auth       => DCA.Auth_Federated_MFA,
         Local_Present      => True,
         Confirmed_Recently => True);
      Sec_Out : DCA.Secrets_Ceiling_Spec;

      Cfg_In  : constant DCA.Config_Ceiling_Spec :=
        (Domain          => D3,
         Isolated_RW     => True,
         Allow_System_RO => True,
         Has_Parent      => True,
         Parent_Domain   => D1);
      Cfg_Out : DCA.Config_Ceiling_Spec;

      Sp_In   : constant DCA.Spawn_Sub_Spec :=
        (Parent_Domain        => No_Domain,
         Network              => DCA.Net_Full,
         Storage              =>
           (Has_Root          => True,
            Allow_Write       => True,
            Allow_System_RO   => True,
            Ephemeral         => False,
            Agent_Work_Scope  => True,
            Agent_Personal_RO => False,
            Segment_Id        => 16#CAFE_BABE#),
         Shielded             => True,
         Headless             => True,
         Require_Hardware_Key => True,
         Rank                 => 3,
         Subdomain_Budget     => 5,
         Principal            => DCA.Principal_Autonomous_Agent);
      Sp_Out  : DCA.Spawn_Sub_Spec;

      UC_In   : constant DCA.Update_Claims_Spec :=
        (Principal_Id       => 1001,
         Auth               => DCA.Auth_Hardware_Key,
         Presence           => DCA.Presence_Local_Touch,
         Confirmed_Recently => True,
         Issuer             => DCA.Issuer_Hardware_Key,
         Seat_Switch        => False,
         Has_Target         => True,
         Target_Domain      => D4);
      UC_Out  : DCA.Update_Claims_Spec;

      Bad_Words : DCA.Wire_Words := [others => 0];
   begin
      Enc := DCA.Encode_Domain_Target (DCA.Op_Freeze_Domain, D1);
      DCA.Decode_Domain_Target (Enc.Words, Enc.Length, Tgt, OK);
      Check (OK and then Tgt = D1, "ABI: Domain_Target round-trip");
      DCA.Decode_Domain_Target (Enc.Words, 0, Tgt, OK);
      Check (not OK, "ABI: Domain_Target rejects length 0");

      Enc := DCA.Encode_Net_Ceiling (Net_In);
      DCA.Decode_Net_Ceiling (Enc.Words, Enc.Length, Net_Out, OK);
      Check (OK and then Net_Out = Net_In, "ABI: Net_Ceiling round-trip (with listen ports)");
      Bad_Words := Enc.Words;
      Bad_Words (2) := Shift_Left (Unsigned_64'(1), 48);
      DCA.Decode_Net_Ceiling (Bad_Words, 3, Net_Out, OK);
      Check (not OK, "ABI: Net_Ceiling rejects reserved high bits in word 2");
      Bad_Words := Enc.Words;
      Bad_Words (1) := 16#80#;
      DCA.Decode_Net_Ceiling (Bad_Words, 3, Net_Out, OK);
      Check (not OK, "ABI: Net_Ceiling rejects unknown flag bits");
      Check (DCA.Domain_Create_Meta'Size / 8 = 128,
             "ABI: Domain_Create_Meta is exactly 128 bytes");

      Enc := DCA.Encode_Secrets_Ceiling (Sec_In);
      DCA.Decode_Secrets_Ceiling (Enc.Words, Enc.Length, Sec_Out, OK);
      Check (OK and then Sec_Out = Sec_In, "ABI: Secrets_Ceiling round-trip");
      Bad_Words := Enc.Words;
      Bad_Words (2) := 99;
      DCA.Decode_Secrets_Ceiling (Bad_Words, 4, Sec_Out, OK);
      Check (not OK, "ABI: Secrets_Ceiling rejects invalid Min_Auth");

      Enc := DCA.Encode_Config_Ceiling (Cfg_In);
      DCA.Decode_Config_Ceiling (Enc.Words, Enc.Length, Cfg_Out, OK);
      Check (OK and then Cfg_Out = Cfg_In, "ABI: Config_Ceiling round-trip");

      declare
         use type DCA.Models_Ceiling_Spec;
         Mod_In  : constant DCA.Models_Ceiling_Spec :=
           (Domain                   => D1,
            Shielded                 => False,
            Network_Allowed          => True,
            LAN_Allowed              => False,
            Allow_Open_Text_To_Agent => True,
            Max_Locality             => DCA.Locality_Remote_Cloud,
            Ram_Ceiling_MiB          => 2048);
         Mod_Out : DCA.Models_Ceiling_Spec;
      begin
         Enc := DCA.Encode_Models_Ceiling (Mod_In);
         DCA.Decode_Models_Ceiling (Enc.Words, Enc.Length, Mod_Out, OK);
         Check (OK and then Mod_Out = Mod_In, "ABI: Models_Ceiling round-trip");
         Bad_Words := Enc.Words;
         Bad_Words (1) := 16#80#;
         DCA.Decode_Models_Ceiling (Bad_Words, 3, Mod_Out, OK);
         Check (not OK, "ABI: Models_Ceiling rejects unknown flag bits");
         Bad_Words := Enc.Words;
         Bad_Words (2) := 9;
         DCA.Decode_Models_Ceiling (Bad_Words, 3, Mod_Out, OK);
         Check (not OK, "ABI: Models_Ceiling rejects invalid locality value");
         Bad_Words := Enc.Words;
         Bad_Words (0) := To_Word (System_Domain);
         DCA.Decode_Models_Ceiling (Bad_Words, 3, Mod_Out, OK);
         Check (not OK, "ABI: Models_Ceiling rejects System_Domain");
      end;

      Enc := DCA.Encode_Spawn_Sub (Sp_In);
      DCA.Decode_Spawn_Sub (Enc.Words, Enc.Length, Sp_Out, OK);
      Check (OK and then Sp_Out = Sp_In, "ABI: Spawn_Sub round-trip");
      Bad_Words := Enc.Words;
      Bad_Words (3) := Shift_Left (9, 24);
      DCA.Decode_Spawn_Sub (Bad_Words, 4, Sp_Out, OK);
      Check (not OK, "ABI: Spawn_Sub rejects invalid Principal_Kind");

      Enc := DCA.Encode_Update_Claims (UC_In);
      DCA.Decode_Update_Claims (Enc.Words, Enc.Length, UC_Out, OK);
      Check (OK and then UC_Out = UC_In, "ABI: Update_Claims round-trip");
      DCA.Decode_Update_Claims (Enc.Words, 2, UC_Out, OK);
      Check (not OK, "ABI: Update_Claims rejects truncated length < 3");

      declare
         AQ_In  : constant DCA.Authority_Query :=
           (Target_PID => 42, Target_Domain => D1);
         AQ_Out : DCA.Authority_Query;
         Snap   : DCA.Authority_Snapshot;
      begin
         Enc := DCA.Encode_Authority_Query (AQ_In);
         DCA.Decode_Authority_Query (Enc.Words, Enc.Length, AQ_Out, OK);
         Check (OK and then AQ_Out = AQ_In, "ABI: Authority_Query round-trip");
         DCA.Decode_Authority_Query (Enc.Words, 1, AQ_Out, OK);
         Check (not OK, "ABI: Authority_Query rejects truncated length < 2");
         Check (Snap'Size = 512 * 8, "ABI: Authority_Snapshot wire size is 512 bytes");
      end;
   end;

   Put_Line ("domain-partitions:" & Checks'Image & " checks," & Failed'Image & " failed");
   if Failed /= 0 then
      raise Program_Error with "domain-partitions test failed";
   end if;
end Main;
