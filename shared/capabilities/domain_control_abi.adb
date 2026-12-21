------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK wire decoders & round-trip proofs for Domain_Control_ABI.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Domain_Control_ABI with
   SPARK_Mode => On
is
   function Net_Bits_Valid (Word : Unsigned_64) return Boolean is
     ((Word and not Mask_Net_Valid) = 0);

   function Net_Bits_To_Policy (Word : Unsigned_64) return Net_Access_Policy is
     ((Allow_Network     => (Word and Bit_Net_Allow) /= 0,
       Allow_LAN_RFC1918 => (Word and Bit_Net_LAN) /= 0,
       Allow_DNS         => (Word and Bit_Net_DNS) /= 0,
       Allow_Listen      => (Word and Bit_Net_Listen) /= 0));

   function Raw_To_Auth (Raw : Unsigned_64) return Wire_Auth_Level is
     (case Raw is
         when 0      => Auth_Unauthenticated,
         when 1      => Auth_Password_Or_PIN,
         when 2      => Auth_Hardware_Key,
         when 3      => Auth_Federated_MFA,
         when others => Auth_Unauthenticated);

   function Raw_To_Presence (Raw : Unsigned_64) return Wire_Presence is
     (case Raw is
         when 0      => Presence_Unattended,
         when 1      => Presence_Remote,
         when 2      => Presence_Local_Keyboard,
         when 3      => Presence_Local_Touch,
         when others => Presence_Unattended);

   function Raw_To_Issuer (Raw : Unsigned_64) return Wire_Issuer is
     (case Raw is
         when 0      => Issuer_None,
         when 1      => Issuer_Local_Owner,
         when 2      => Issuer_Local_Password,
         when 3      => Issuer_Hardware_Key,
         when 4      => Issuer_Federated_IdP,
         when others => Issuer_None);

   function Raw_To_Principal (Raw : Unsigned_64) return Wire_Principal_Kind is
     (case Raw is
         when 0      => Principal_System,
         when 1      => Principal_Machine_Owner,
         when 2      => Principal_Admin_User,
         when 3      => Principal_Standard_User,
         when 4      => Principal_Autonomous_Agent,
         when 5      => Principal_Ephemeral_Guest,
         when others => Principal_Standard_User);

   ---------------------------------------------------------------------------
   --  Internal expression-backed decoders (used by both public Decode_* and
   --  the proved round-trip lemmas).
   ---------------------------------------------------------------------------
   function Valid_Net_Ceiling (Words : Wire_Words; Length : Natural) return Boolean is
     (Length >= 3
      and then Is_Restricted_Domain (DI.From_Word (Words (0)))
      and then Net_Bits_Valid (Words (1))
      and then Shift_Right (Words (2), 48) = 0);

   function Extract_Net_Ceiling (Words : Wire_Words) return Net_Ceiling_Spec is
     ((Domain            => DI.From_Word (Words (0)),
       Access_Policy     => Net_Bits_To_Policy (Words (1)),
       Max_Connections   => Connection_Cap (Words (2) and 16#FFFF#),
       Listen_Port_First => Port_Cap (Shift_Right (Words (2), 16) and 16#FFFF#),
       Listen_Port_Last  => Port_Cap (Shift_Right (Words (2), 32) and 16#FFFF#)));

   function Valid_Secrets_Ceiling (Words : Wire_Words; Length : Natural) return Boolean is
     (Length >= 3
      and then Is_Restricted_Domain (DI.From_Word (Words (0)))
      and then (Words (1) and not Mask_Sec_Valid) = 0
      and then Words (2) <= 3
      and then (if Length >= 4 then
                   (Words (3) and not Mask_Claim_Valid) = 0
                   and then (Words (3) and 16#FF#) <= 3));

   function Extract_Secrets_Ceiling (Words : Wire_Words; Length : Natural) return Secrets_Ceiling_Spec is
     ((Domain             => DI.From_Word (Words (0)),
       Require_Local      => (Words (1) and Bit_Sec_Local) /= 0,
       Require_Step_Up    => (Words (1) and Bit_Sec_Step_Up) /= 0,
       Min_Auth           => Raw_To_Auth (Words (2)),
       Has_Claims         => Length >= 4,
       Current_Auth       => (if Length >= 4 then Raw_To_Auth (Words (3) and 16#FF#)
                              else Auth_Unauthenticated),
       Local_Present      => Length >= 4 and then (Words (3) and Bit_Claim_Local) /= 0,
       Confirmed_Recently => Length >= 4 and then (Words (3) and Bit_Claim_Confirm) /= 0));

   function Valid_Config_Ceiling (Words : Wire_Words; Length : Natural) return Boolean is
     (Length >= 2
      and then Is_Restricted_Domain (DI.From_Word (Words (0)))
      and then (Words (1) and not Mask_Cfg_Valid) = 0);

   function Extract_Config_Ceiling (Words : Wire_Words; Length : Natural) return Config_Ceiling_Spec is
     ((Domain          => DI.From_Word (Words (0)),
       Isolated_RW     => (Words (1) and Bit_Cfg_Isolated) /= 0,
       Allow_System_RO => (Words (1) and Bit_Cfg_System_RO) /= 0,
       Allow_System_RW => (Words (1) and Bit_Cfg_System_RW) /= 0,
       Has_Parent      => Length >= 3 and then DI.From_Word (Words (2)) /= DI.No_Domain,
       Parent_Domain   => (if Length >= 3 and then DI.From_Word (Words (2)) /= DI.No_Domain
                           then DI.From_Word (Words (2)) else DI.No_Domain)));

   function Raw_To_Model_Locality (Raw : Unsigned_64) return Wire_Model_Locality is
     (case Raw is
         when 0      => Locality_Local_Shielded,
         when 1      => Locality_Local_Standard,
         when 2      => Locality_Remote_LAN,
         when 3      => Locality_Remote_Cloud,
         when others => Locality_Local_Shielded);

   function Valid_Models_Ceiling (Words : Wire_Words; Length : Natural) return Boolean is
     (Length >= 3
      and then Is_Restricted_Domain (DI.From_Word (Words (0)))
      and then (Words (1) and not Mask_Mod_Valid) = 0
      and then (Words (2) and 16#FFFF#) <= 3
      and then Shift_Right (Words (2), 32) = 0);

   function Extract_Models_Ceiling (Words : Wire_Words) return Models_Ceiling_Spec is
     ((Domain                   => DI.From_Word (Words (0)),
       Shielded                 => (Words (1) and Bit_Mod_Shielded) /= 0,
       Network_Allowed          => (Words (1) and Bit_Mod_Network) /= 0,
       LAN_Allowed              => (Words (1) and Bit_Mod_LAN) /= 0,
       Allow_Open_Text_To_Agent => (Words (1) and Bit_Mod_Open_Text) /= 0,
       Max_Locality             => Raw_To_Model_Locality (Words (2) and 16#FFFF#),
       Ram_Ceiling_MiB          => Unsigned_16 (Shift_Right (Words (2), 16) and 16#FFFF#)));

   function Valid_Spawn_Sub (Words : Wire_Words; Length : Natural) return Boolean is
     (Length >= 4
      and then Net_Bits_Valid (Words (1))
      and then ((Words (2) and 16#FFFF_FFFF#) and not Mask_Sto_Flags_Valid) = 0
      and then Shift_Right (Words (3), 32) = 0
      and then ((Words (3) and 16#FF#) and not Mask_Meta_Flags) = 0
      and then (Shift_Right (Words (3), 8) and 16#FF#) <= Unsigned_64 (Wire_Rank'Last)
      and then (Shift_Right (Words (3), 16) and 16#FF#) <= Unsigned_64 (Wire_Subdomain_Depth'Last)
      and then (Shift_Right (Words (3), 24) and 16#FF#) <= 5);

   function Extract_Spawn_Sub (Words : Wire_Words) return Spawn_Sub_Spec is
     ((Parent_Domain => DI.From_Word (Words (0)),
       Network       => Net_Bits_To_Policy (Words (1)),
       Storage       =>
         (Has_Root          => (Words (2) and Bit_Sto_Has_Root) /= 0,
          Allow_Write       => (Words (2) and Bit_Sto_Allow_Write) /= 0,
          Allow_System_RO   => (Words (2) and Bit_Sto_System_RO) /= 0,
          Ephemeral         => (Words (2) and Bit_Sto_Ephemeral) /= 0,
          Agent_Work_Scope  => (Words (2) and Bit_Sto_Agent_Work) /= 0,
          Agent_Personal_RO => (Words (2) and Bit_Sto_Agent_Pers) /= 0,
          Segment_Id        => Unsigned_32 (Shift_Right (Words (2), 32) and 16#FFFF_FFFF#)),
       Shielded             => (Words (3) and Bit_Meta_Shielded) /= 0,
       Headless             => (Words (3) and Bit_Meta_Headless) /= 0,
       Require_Hardware_Key => (Words (3) and Bit_Meta_HWKey) /= 0,
       Rank                 => Wire_Rank (Shift_Right (Words (3), 8) and 16#FF#),
       Subdomain_Budget     => Wire_Subdomain_Depth (Shift_Right (Words (3), 16) and 16#FF#),
       Principal            => Raw_To_Principal (Shift_Right (Words (3), 24) and 16#FF#)))
   with
      Pre => (Shift_Right (Words (3), 8) and 16#FF#) <= Unsigned_64 (Wire_Rank'Last)
             and then (Shift_Right (Words (3), 16) and 16#FF#) <= Unsigned_64 (Wire_Subdomain_Depth'Last);

   function Valid_Update_Claims (Words : Wire_Words; Length : Natural) return Boolean is
     (Length >= 3
      and then Words (1) <= 3
      and then (Words (2) and not Mask_UC_Valid) = 0
      and then (Shift_Right (Words (2), 4) and 16#0F#) <= 4);

   function Extract_Update_Claims (Words : Wire_Words; Length : Natural) return Update_Claims_Spec is
     ((Principal_Id       => Principal_ID (Words (0)),
       Auth               => Raw_To_Auth (Words (1)),
       Presence           => Raw_To_Presence (Words (2) and 3),
       Confirmed_Recently => (Words (2) and Bit_UC_Confirm) /= 0,
       Issuer             => Raw_To_Issuer (Shift_Right (Words (2), 4) and 16#0F#),
       Seat_Switch        => (Words (2) and Bit_UC_Seat) /= 0,
       Has_Target         => Length >= 4,
       Target_Domain      => (if Length >= 4 then DI.From_Word (Words (3)) else DI.No_Domain)));

   ---------------------------------------------------------------------------
   --  Public Decode_* procedures
   ---------------------------------------------------------------------------
   procedure Decode_Domain_Target
     (Words  : Wire_Words;
      Length : Natural;
      Target : out DI.Domain_Identity;
      Valid  : out Boolean)
   is
   begin
      if Length >= 1 and then DI.From_Word (Words (0)) /= DI.No_Domain then
         Target := DI.From_Word (Words (0));
         Valid := True;
      else
         Target := DI.No_Domain;
         Valid := False;
      end if;
   end Decode_Domain_Target;

   procedure Decode_Net_Ceiling
     (Words  : Wire_Words;
      Length : Natural;
      Spec   : out Net_Ceiling_Spec;
      Valid  : out Boolean)
   is
   begin
      if Valid_Net_Ceiling (Words, Length) then
         Spec := Extract_Net_Ceiling (Words);
         Valid := True;
      else
         Spec := (others => <>);
         Valid := False;
      end if;
   end Decode_Net_Ceiling;

   procedure Decode_Secrets_Ceiling
     (Words  : Wire_Words;
      Length : Natural;
      Spec   : out Secrets_Ceiling_Spec;
      Valid  : out Boolean)
   is
   begin
      if Valid_Secrets_Ceiling (Words, Length) then
         Spec := Extract_Secrets_Ceiling (Words, Length);
         Valid := True;
      else
         Spec := (others => <>);
         Valid := False;
      end if;
   end Decode_Secrets_Ceiling;

   procedure Decode_Config_Ceiling
     (Words  : Wire_Words;
      Length : Natural;
      Spec   : out Config_Ceiling_Spec;
      Valid  : out Boolean)
   is
   begin
      if Valid_Config_Ceiling (Words, Length) then
         Spec := Extract_Config_Ceiling (Words, Length);
         Valid := True;
      else
         Spec := (others => <>);
         Valid := False;
      end if;
   end Decode_Config_Ceiling;

   procedure Decode_Models_Ceiling
     (Words  : Wire_Words;
      Length : Natural;
      Spec   : out Models_Ceiling_Spec;
      Valid  : out Boolean)
   is
   begin
      if Valid_Models_Ceiling (Words, Length) then
         Spec := Extract_Models_Ceiling (Words);
         Valid := True;
      else
         Spec := (others => <>);
         Valid := False;
      end if;
   end Decode_Models_Ceiling;

   procedure Decode_Spawn_Sub
     (Words  : Wire_Words;
      Length : Natural;
      Spec   : out Spawn_Sub_Spec;
      Valid  : out Boolean)
   is
   begin
      if Valid_Spawn_Sub (Words, Length) then
         Spec := Extract_Spawn_Sub (Words);
         Valid := True;
      else
         Spec := (others => <>);
         Valid := False;
      end if;
   end Decode_Spawn_Sub;

   procedure Decode_Update_Claims
     (Words  : Wire_Words;
      Length : Natural;
      Spec   : out Update_Claims_Spec;
      Valid  : out Boolean)
   is
   begin
      if Valid_Update_Claims (Words, Length) then
         Spec := Extract_Update_Claims (Words, Length);
         Valid := True;
      else
         Spec := (others => <>);
         Valid := False;
      end if;
   end Decode_Update_Claims;

   procedure Decode_Authority_Query
     (Words  : Wire_Words;
      Length : Natural;
      Query  : out Authority_Query;
      Valid  : out Boolean)
   is
   begin
      if Length >= 2 then
         Query := (Target_PID => Words (0), Target_Domain => DI.From_Word (Words (1)));
         Valid := True;
      else
         Query := (others => <>);
         Valid := False;
      end if;
   end Decode_Authority_Query;

   ---------------------------------------------------------------------------
   --  Ghost round-trip proof lemmas
   ---------------------------------------------------------------------------
   procedure Lemma_Domain_Target_Roundtrip
     (Label  : Unsigned_32;
      Target : DI.Domain_Identity)
   is
      Enc : constant Encoded_Control := Encode_Domain_Target (Label, Target);
      Dec : DI.Domain_Identity;
      OK  : Boolean;
   begin
      DI.Lemma_From_To_Word (Target);
      Decode_Domain_Target (Enc.Words, Enc.Length, Dec, OK);
      pragma Assert (OK and then Dec = Target);
   end Lemma_Domain_Target_Roundtrip;

   procedure Lemma_Net_Ceiling_Roundtrip (Spec : Net_Ceiling_Spec) is
      Enc : constant Encoded_Control := Encode_Net_Ceiling (Spec);
   begin
      DI.Lemma_From_To_Word (Spec.Domain);
      pragma Assert (Valid_Net_Ceiling (Enc.Words, Enc.Length));
      pragma Assert (Extract_Net_Ceiling (Enc.Words) = Spec);
   end Lemma_Net_Ceiling_Roundtrip;

   procedure Lemma_Secrets_Ceiling_Roundtrip (Spec : Secrets_Ceiling_Spec) is
      Enc : constant Encoded_Control := Encode_Secrets_Ceiling (Spec);
   begin
      DI.Lemma_From_To_Word (Spec.Domain);
      pragma Assert (Valid_Secrets_Ceiling (Enc.Words, Enc.Length));
      pragma Assert (Extract_Secrets_Ceiling (Enc.Words, Enc.Length) = Spec);
   end Lemma_Secrets_Ceiling_Roundtrip;

   procedure Lemma_Config_Ceiling_Roundtrip (Spec : Config_Ceiling_Spec) is
      Enc : constant Encoded_Control := Encode_Config_Ceiling (Spec);
   begin
      DI.Lemma_From_To_Word (Spec.Domain);
      if Spec.Has_Parent then
         DI.Lemma_From_To_Word (Spec.Parent_Domain);
      end if;
      pragma Assert (Valid_Config_Ceiling (Enc.Words, Enc.Length));
      pragma Assert (Extract_Config_Ceiling (Enc.Words, Enc.Length) = Spec);
   end Lemma_Config_Ceiling_Roundtrip;

   procedure Lemma_Models_Ceiling_Roundtrip (Spec : Models_Ceiling_Spec) is
      Enc : constant Encoded_Control := Encode_Models_Ceiling (Spec);
   begin
      DI.Lemma_From_To_Word (Spec.Domain);
      pragma Assert (Valid_Models_Ceiling (Enc.Words, Enc.Length));
      pragma Assert (Extract_Models_Ceiling (Enc.Words) = Spec);
   end Lemma_Models_Ceiling_Roundtrip;

   procedure Lemma_Spawn_Sub_Roundtrip (Spec : Spawn_Sub_Spec) is
      Enc : constant Encoded_Control := Encode_Spawn_Sub (Spec);
   begin
      DI.Lemma_From_To_Word (Spec.Parent_Domain);
      pragma Assert (Valid_Spawn_Sub (Enc.Words, Enc.Length));
      pragma Assert (Extract_Spawn_Sub (Enc.Words) = Spec);
   end Lemma_Spawn_Sub_Roundtrip;

   procedure Lemma_Update_Claims_Roundtrip (Spec : Update_Claims_Spec) is
      Enc : constant Encoded_Control := Encode_Update_Claims (Spec);
   begin
      if Spec.Has_Target then
         DI.Lemma_From_To_Word (Spec.Target_Domain);
      end if;
      pragma Assert (Valid_Update_Claims (Enc.Words, Enc.Length));
      pragma Assert (Extract_Update_Claims (Enc.Words, Enc.Length) = Spec);
   end Lemma_Update_Claims_Roundtrip;

   procedure Lemma_Authority_Query_Roundtrip (Query : Authority_Query) is
      Enc : constant Encoded_Control := Encode_Authority_Query (Query);
      Dec : Authority_Query;
      OK  : Boolean;
   begin
      DI.Lemma_From_To_Word (Query.Target_Domain);
      Decode_Authority_Query (Enc.Words, Enc.Length, Dec, OK);
      pragma Assert (OK and then Dec = Query);
   end Lemma_Authority_Query_Roundtrip;

end Domain_Control_ABI;
