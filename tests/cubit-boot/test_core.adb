------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  Hosted unit tests for Boot_Config, Boot_SHA256 (NIST FIPS 180-4 vectors),
--  Boot_State (atomic rollback state machine), ELF2PE.Converter, ELF_Loader,
--  and CuBit_Boot_Info.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Command_Line;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with Boot_Config;
with Boot_Decompress;
with Boot_Picker_Logic;
with Boot_Policy;
with Boot_Signature;
with Boot_State;
with ELF2PE;
with ELF2PE.Converter;
with ELF_Loader;
with Inflate_Streams;
with CuBit_Boot_Info;
with CuBit_Boot_Info.Reclaim;
with Firmware_Tables;
with Firmware_Tables.TPM2;
with TPM2_Protocol;
with TPM2_Policy_Authorize;
with CuBit_Trust_Chains;
with CuBit_Gatekeeper_Policy;
with SPARKNaCl;
with SPARKTLSCrypto.Ed25519;
with Storehouse;
with Storehouse.Hashing;
with Storehouse.Hex;

procedure Test_Core is
   use type Boot_Config.Parse_Status;
   use type Boot_Config.Boot_Mode;
   use type Boot_Decompress.Decompress_Status;
   use type Boot_State.Boot_Decision;
   use type Boot_State.State_Record;
   use type ELF2PE.Converter.Status;
   use type ELF_Loader.Status;

   procedure Test_SHA256_NIST_Vectors is
      procedure Check_Vector (Input : String; Expected : Storehouse.Hex.Text) is
         Hash : Storehouse.Hashing.Context;
         Buf  : Storehouse.Byte_Array (1 .. (if Input'Length = 0 then 1 else Input'Length)) := [others => 0];
         Dig  : Storehouse.Digest;
      begin
         Storehouse.Hashing.Start (Hash);
         if Input'Length > 0 then
            for I in 1 .. Input'Length loop
               Buf (I) := Unsigned_8 (Character'Pos (Input (Input'First + I - 1)));
            end loop;
            Storehouse.Hashing.Add (Hash, Buf);
         end if;
         Storehouse.Hashing.Finish (Hash, Dig);
         pragma Assert (Storehouse.Hex.Image (Dig) = Expected);
         pragma Assert (Boot_Signature.Matches_Digest_Hex (Dig, Expected));
      end Check_Vector;
   begin
      --  Official NIST FIPS 180-4 SHA-256 test vectors
      Check_Vector ("",
                    "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855");
      Check_Vector ("abc",
                    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad");
      Check_Vector ("abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq",
                    "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1");
   end Test_SHA256_NIST_Vectors;

   procedure Test_Boot_State is
      S0 : constant Boot_State.State_Record := (Current => 1, Pending => 2, Tries => 2, Rolled_Back_From => 0);
      S1, S2, S3, Parsed : Boot_State.State_Record;
      Sel : Unsigned_32;
      Dec : Boot_State.Boot_Decision;
      Wrt : Boolean;
      Buf : String (1 .. 512);
      Len : Natural;
      OK  : Boolean;
   begin
      --  Boot 1: tries pending gen 2, decrements tries 2 -> 1
      Boot_State.Advance_On_Boot (S0, S1, Sel, Dec, Wrt);
      pragma Assert (Dec = Boot_State.Trying_Pending and then Sel = 2 and then Wrt and then S1.Tries = 1);

      --  Boot 2: tries pending gen 2 again, decrements tries 1 -> 0
      Boot_State.Advance_On_Boot (S1, S2, Sel, Dec, Wrt);
      pragma Assert (Dec = Boot_State.Trying_Pending and then Sel = 2 and then Wrt and then S2.Tries = 0);

      --  Boot 3: tries exhausted -> automatic rollback to gen 1
      Boot_State.Advance_On_Boot (S2, S3, Sel, Dec, Wrt);
      pragma Assert (Dec = Boot_State.Rolled_Back and then Sel = 1 and then Wrt
                     and then S3.Pending = 0 and then S3.Rolled_Back_From = 2);

      --  Format -> Parse round-trip
      Boot_State.Format (S3, Buf, Len);
      Boot_State.Parse (Buf (1 .. Len), Parsed, OK);
      pragma Assert (OK and then Parsed = S3);

      --  Healthy confirmation promotes Pending -> Current
      declare
         Confirmed : constant Boot_State.State_Record := Boot_State.Confirm_Healthy (S1);
      begin
         pragma Assert (Confirmed.Current = 2 and then Confirmed.Pending = 0 and then Confirmed.Tries = 0);
      end;
   end Test_Boot_State;

   procedure Test_Boot_Config is
      Good_Src : constant String :=
        "# Comment line" & ASCII.LF &
        "(cubit-boot v1" & ASCII.LF &
        "  (default 2)" & ASCII.LF &
        "  (timeout 5)" & ASCII.LF &
        "  (mode converge)" & ASCII.LF &
        "  (require-digests true)" & ASCII.LF &
        "  (generation 1" & ASCII.LF &
        "    (kernel ""\\BOOT\\GEN1\\KERNEL"")" & ASCII.LF &
        "    (initrd ""\\BOOT\\GEN1\\INITRD.IMG"")" & ASCII.LF &
        "    (kernel-sha256 ""e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"")" & ASCII.LF &
        "    (label ""Previous""))" & ASCII.LF &
        "  (generation 2" & ASCII.LF &
        "    (kernel ""\\BOOT\\GEN2\\KERNEL"")" & ASCII.LF &
        "    (initrd ""\\BOOT\\GEN2\\INITRD.IMG"")" & ASCII.LF &
        "    (label ""Current"")))" & ASCII.LF;
      Cfg : Boot_Config.Manifest;
      St  : Boot_Config.Parse_Status;
      Idx : Natural;
   begin
      Boot_Config.Parse (Good_Src, Cfg, St);
      pragma Assert (St = Boot_Config.Valid);
      pragma Assert (Cfg.Default_Generation = 2);
      pragma Assert (Cfg.Timeout_Seconds = 5);
      pragma Assert (Cfg.Mode = Boot_Config.Converge);
      pragma Assert (Cfg.Require_Digests);
      pragma Assert (Cfg.Count = 2);
      pragma Assert (Cfg.Generations (1).Has_Kernel_SHA256);
      Idx := Boot_Config.Find_Generation (Cfg, 2);
      pragma Assert (Idx = 2);
      pragma Assert (Cfg.Generations (2).Kernel.Data (1 .. Cfg.Generations (2).Kernel.Length) = "\BOOT\GEN2\KERNEL");
      pragma Assert (Cfg.Generations (2).Label.Data (1 .. Cfg.Generations (2).Label.Length) = "Current");

      --  Bad hex length rejected
      Boot_Config.Parse
        ("(cubit-boot v1 (generation 1 (kernel ""\\K"") (initrd ""\\I"") (kernel-sha256 ""deadbeef"")))", Cfg, St);
      pragma Assert (St = Boot_Config.Bad_Value and then Cfg.Count = 0);

      Boot_Config.Parse
        ("(cubit-boot v1 (default 9) (generation 1 (kernel ""\\K"") (initrd ""\\I"")))", Cfg, St);
      pragma Assert (St = Boot_Config.Default_Not_Found and then Cfg.Count = 0);

      Boot_Config.Parse ("(cubit-boot v2 (generation 1 (kernel ""\\K"") (initrd ""\\I"")))", Cfg, St);
      pragma Assert (St = Boot_Config.Bad_Header and then Cfg.Count = 0);
   end Test_Boot_Config;

   procedure Test_ELF2PE_Rejections is
      Tiny : constant ELF2PE.Byte_Array (0 .. 15) := [others => 0];
      OutB : ELF2PE.Byte_Array (0 .. 8191);
      Len  : Natural;
      St   : ELF2PE.Converter.Status;
   begin
      ELF2PE.Converter.Convert (Tiny, OutB, Len, St);
      pragma Assert (St = ELF2PE.Converter.Too_Small and then Len = 0);

      declare
         Bad_Magic : constant ELF2PE.Byte_Array (0 .. 127) := [others => 0];
      begin
         ELF2PE.Converter.Convert (Bad_Magic, OutB, Len, St);
         pragma Assert (St = ELF2PE.Converter.Bad_ELF_Header and then Len = 0);
      end;
   end Test_ELF2PE_Rejections;

   procedure Test_ELF_Loader is
      Tiny : constant ELF_Loader.Byte_Array (0 .. 31) := [others => 0];
      Plan : ELF_Loader.Load_Plan;
      St   : ELF_Loader.Status;
   begin
      ELF_Loader.Parse_Plan (Tiny, 32, Plan, St);
      pragma Assert (St = ELF_Loader.Too_Small and then Plan.Count = 0);
   end Test_ELF_Loader;

   procedure Test_CuBit_Boot_Info is
      use type CuBit_Boot_Info.Admission_Status;
      use type CuBit_Boot_Info.Region_Kind;
      Block  : CuBit_Boot_Info.Raw_Block;
      Map    : CuBit_Boot_Info.Entries (1 .. 16);
      Cnt    : Natural;
      OK     : Boolean;
      Ad_St  : CuBit_Boot_Info.Admission_Status;
      RSDP   : constant CuBit_Boot_Info.RSDP_Info := (others => <>);
   begin
      CuBit_Boot_Info.Initialize (Block);
      CuBit_Boot_Info.Add_Region (Block, 16#0010_0000#, 16#0010_0000#, CuBit_Boot_Info.Wire_Kind_Usable, OK);
      pragma Assert (OK and then Block.Head.Region_Count = 1);
      CuBit_Boot_Info.Add_Region (Block, 16#0020_0000#, 16#0020_0000#, CuBit_Boot_Info.Wire_Kind_Usable, OK);
      pragma Assert (OK and then Block.Head.Region_Count = 1 and then Block.Regions (1).Length = 16#0030_0000#);
      CuBit_Boot_Info.Add_Region (Block, 16#0050_0000#, 16#0001_0000#, CuBit_Boot_Info.Wire_Kind_ACPI_Reclaim, OK);
      pragma Assert (OK and then Block.Head.Region_Count = 2);

      CuBit_Boot_Info.Add_Module (Block, 16#0200_0000#, 16#0210_0000#, "init.img", OK);
      pragma Assert (OK and then Block.Head.Module_Count = 1);

      CuBit_Boot_Info.Set_Framebuffer (Block, 16#8000_0000#, 5120, 1280, 800);
      pragma Assert ((Block.Head.Flags and CuBit_Boot_Info.Flag_Has_Framebuffer) /= 0);

      CuBit_Boot_Info.Set_ACPI_RSDP (Block, RSDP, OK);
      pragma Assert (OK);

      CuBit_Boot_Info.Finalize (Block, Boot_Generation => 2, Secure_Boot_On => True, OK => OK);
      pragma Assert (OK and then Block.Head.Magic = CuBit_Boot_Info.Boot_Magic);

      CuBit_Boot_Info.Admit_Address (CuBit_Boot_Info.Boot_Magic, 16#0200_0000#, CuBit_Boot_Info.Bootstrap_Limit, Ad_St);
      pragma Assert (Ad_St = CuBit_Boot_Info.Success);
      CuBit_Boot_Info.Admit_Address (16#1234#, 16#0200_0000#, CuBit_Boot_Info.Bootstrap_Limit, Ad_St);
      pragma Assert (Ad_St = CuBit_Boot_Info.Wrong_Magic);
      CuBit_Boot_Info.Admit_Address (CuBit_Boot_Info.Boot_Magic, 16#0200_0004#, CuBit_Boot_Info.Bootstrap_Limit, Ad_St);
      pragma Assert (Ad_St = CuBit_Boot_Info.Invalid_Address);

      CuBit_Boot_Info.Validate (Block, 2 ** 47 - 1, Map, Cnt, Ad_St);
      pragma Assert (Ad_St = CuBit_Boot_Info.Success and then Cnt = 2);
      pragma Assert (Map (1).Kind = CuBit_Boot_Info.Usable and then Map (2).Kind = CuBit_Boot_Info.ACPI_Reclaim);
      pragma Assert (CuBit_Boot_Info.Reclaim.Covers (Map (1 .. Cnt), 16#0050_0000#, 16#0050_FFFF#));
      pragma Assert (not CuBit_Boot_Info.Reclaim.Covers (Map (1 .. Cnt), 16#0010_0000#, 16#0010_0FFF#));

      --  Headless (no GOP) clears Flag_Has_Framebuffer cleanly
      CuBit_Boot_Info.Set_Framebuffer (Block, 0, 0, 0, 0);
      pragma Assert ((Block.Head.Flags and CuBit_Boot_Info.Flag_Has_Framebuffer) = 0);
      CuBit_Boot_Info.Validate (Block, 2 ** 47 - 1, Map, Cnt, Ad_St);
      pragma Assert (Ad_St = CuBit_Boot_Info.Success and then Cnt = 2);

      --  Trust Anchor round-trip & invalid-anchor fail-closed checks
      declare
         TA : constant CuBit_Boot_Info.Trust_Anchor_Record :=
           (Algorithm => CuBit_Boot_Info.Trust_Alg_Ed25519,
            Key_Bytes => 32,
            Reserved  => 0,
            Key_ID    => 16#CAFE_BABE_1234_5678#,
            Key_Data  => [others => 16#5A#]);
      begin
         CuBit_Boot_Info.Set_Trust_Anchor
           (Block => Block, Anchor => TA, Embedded => True, Manifest_Signed => True, OK => OK);
         pragma Assert (OK);
         pragma Assert ((Block.Head.Flags and CuBit_Boot_Info.Flag_Has_Trust_Anchor) /= 0);
         pragma Assert ((Block.Head.Flags and CuBit_Boot_Info.Flag_Trust_Anchor_Embedded) /= 0);
         pragma Assert ((Block.Head.Flags and CuBit_Boot_Info.Flag_Boot_Manifest_Signed) /= 0);
         CuBit_Boot_Info.Validate (Block, 2 ** 47 - 1, Map, Cnt, Ad_St);
         pragma Assert (Ad_St = CuBit_Boot_Info.Success and then Cnt = 2);

         --  Embedded anchor without Manifest_Signed must be rejected
         Block.Head.Flags := Block.Head.Flags and (not CuBit_Boot_Info.Flag_Boot_Manifest_Signed);
         CuBit_Boot_Info.Validate (Block, 2 ** 47 - 1, Map, Cnt, Ad_St);
         pragma Assert (Ad_St = CuBit_Boot_Info.Invalid_Trust_Anchor and then Cnt = 0);

         --  Corrupt Key_Bytes must be rejected
         Block.Head.Flags := Block.Head.Flags or CuBit_Boot_Info.Flag_Boot_Manifest_Signed;
         Block.Trust_Anchor.Key_Bytes := 31;
         CuBit_Boot_Info.Validate (Block, 2 ** 47 - 1, Map, Cnt, Ad_St);
         pragma Assert (Ad_St = CuBit_Boot_Info.Invalid_Trust_Anchor and then Cnt = 0);
         Block.Trust_Anchor.Key_Bytes := 32;
      end;

      --  Bad magic fails closed with zero published regions
      Block.Head.Magic := 0;
      CuBit_Boot_Info.Validate (Block, 2 ** 47 - 1, Map, Cnt, Ad_St);
      pragma Assert (Ad_St = CuBit_Boot_Info.Wrong_Magic and then Cnt = 0);
   end Test_CuBit_Boot_Info;

   procedure Test_Boot_Policy is
      use type Boot_Policy.Anchor_Source;
      use type Boot_Policy.Embedded_Decode_Status;
      use type Boot_Policy.Policy_Verdict;
      Slot    : Boot_Policy.Embedded_Slot_Bytes_Array := [others => 0];
      Dec     : Boot_Policy.Decoded_Embedded_Anchor;
      PD      : Boot_Policy.Policy_Decision;
      PK      : constant SPARKNaCl.Bytes_32 := [others => 16#42#];
      KID     : constant Unsigned_64 := Boot_Signature.Compute_Key_ID (PK);
      Lead    : constant String := "CBANCH01";
      Trail   : constant String := "ENDANCH1";
   begin
      pragma Assert (KID /= 0);
      for I in 0 .. 7 loop
         Slot (I) := Unsigned_8 (Character'Pos (Lead (1 + I)));
         Slot (56 + I) := Unsigned_8 (Character'Pos (Trail (1 + I)));
      end loop;
      Slot (8) := 1; -- Version = 1

      --  Unanchored slot decodes cleanly as Anchor_Absent
      Boot_Policy.Decode_Embedded_Anchor (Slot, Dec);
      pragma Assert (Dec.Status = Boot_Policy.Anchor_Absent);

      --  SecureBoot=on with Anchor_Absent MUST refuse
      PD := Boot_Policy.Evaluate
        (Secure_Boot_On      => True,
         Embedded_Status     => Boot_Policy.Anchor_Absent,
         Embedded_Key_ID_OK  => False,
         Manifest_Present    => True,
         ESP_Pub_Exists      => True,
         ESP_Sig_Exists      => True,
         ESP_Pub_Parsed_OK   => True,
         ESP_Sig_Parsed_OK   => True,
         ESP_Pub_Matches_Emb => False,
         Signature_Valid     => True);
      pragma Assert (PD.Verdict = Boot_Policy.Refuse_Secure_Boot_Unanchored);

      --  Populate enrolled embedded Ed25519 anchor
      Slot (10) := 1;  -- Alg = Ed25519
      Slot (12) := 32; -- Key_Bytes = 32
      Slot (14) := 1;  -- Flags = Enrolled
      for I in 0 .. 7 loop
         Slot (16 + I) := Unsigned_8 (Shift_Right (KID, I * 8) and 16#FF#);
      end loop;
      for I in 0 .. 31 loop
         Slot (24 + I) := PK (SPARKNaCl.Index_32 (I));
      end loop;

      Boot_Policy.Decode_Embedded_Anchor (Slot, Dec);
      pragma Assert (Dec.Status = Boot_Policy.Anchor_Present);
      pragma Assert (Dec.Key_ID = KID);
      pragma Assert (Boot_Policy.Keys_Equal (Dec.Ed25519, PK));

      --  Key substitution (ESP BOOT.PUB disagrees with embedded anchor) -> REFUSE
      PD := Boot_Policy.Evaluate
        (Secure_Boot_On      => True,
         Embedded_Status     => Dec.Status,
         Embedded_Key_ID_OK  => True,
         Manifest_Present    => True,
         ESP_Pub_Exists      => True,
         ESP_Sig_Exists      => True,
         ESP_Pub_Parsed_OK   => True,
         ESP_Sig_Parsed_OK   => True,
         ESP_Pub_Matches_Emb => False,
         Signature_Valid     => True);
      pragma Assert (PD.Verdict = Boot_Policy.Refuse_Key_Substitution);

      --  Missing BOOT.SIG under embedded anchor -> REFUSE
      PD := Boot_Policy.Evaluate
        (Secure_Boot_On      => True,
         Embedded_Status     => Dec.Status,
         Embedded_Key_ID_OK  => True,
         Manifest_Present    => True,
         ESP_Pub_Exists      => False,
         ESP_Sig_Exists      => False,
         ESP_Pub_Parsed_OK   => False,
         ESP_Sig_Parsed_OK   => False,
         ESP_Pub_Matches_Emb => False,
         Signature_Valid     => False);
      pragma Assert (PD.Verdict = Boot_Policy.Refuse_Missing_Pub_Or_Sig);

      --  Valid embedded anchor + valid BOOT.SIG -> ALLOW, Force_Require_Digests=True
      PD := Boot_Policy.Evaluate
        (Secure_Boot_On      => True,
         Embedded_Status     => Dec.Status,
         Embedded_Key_ID_OK  => True,
         Manifest_Present    => True,
         ESP_Pub_Exists      => True,
         ESP_Sig_Exists      => True,
         ESP_Pub_Parsed_OK   => True,
         ESP_Sig_Parsed_OK   => True,
         ESP_Pub_Matches_Emb => True,
         Signature_Valid     => True);
      pragma Assert (PD.Verdict = Boot_Policy.Allow_Signed_Boot);
      pragma Assert (PD.Source = Boot_Policy.Embedded_Anchor);
      pragma Assert (PD.Force_Require_Digests and then PD.Embedded_Origin and then PD.Manifest_Signed);

      --  BOOT-001.9: Hardware anti-rollback SVN policy & monotonicity checks
      pragma Assert (Boot_Policy.SVN_Allowed (Enforced => True, Candidate_SVN => 2, Min_SVN => 2));
      pragma Assert (Boot_Policy.SVN_Allowed (Enforced => True, Candidate_SVN => 3, Min_SVN => 2));
      pragma Assert (not Boot_Policy.SVN_Allowed (Enforced => True, Candidate_SVN => 1, Min_SVN => 2));
      pragma Assert (Boot_Policy.SVN_Allowed (Enforced => False, Candidate_SVN => 0, Min_SVN => 5));
      pragma Assert (Boot_Policy.Next_Min_SVN (True, False, 1, 2) = 2);
      pragma Assert (Boot_Policy.Next_Min_SVN (True, True, 1, 2) = 1);   --  pending trial keeps floor
      pragma Assert (Boot_Policy.Next_Min_SVN (True, False, 3, 2) = 3);  --  monotonic (never lowers)
      declare
         SVN_Cfg : constant String :=
           "(cubit-boot v1 (default 1) (generation 1 (kernel ""\\BOOT\\KERNEL"") (initrd ""\\BOOT\\INITRD.IMG"") (security-version 7)))";
         M  : Boot_Config.Manifest;
         St : Boot_Config.Parse_Status;
      begin
         Boot_Config.Parse (SVN_Cfg, M, St);
         pragma Assert (St = Boot_Config.Valid and then M.Count = 1 and then M.Generations (1).Security_Version = 7);
      end;

      --  Corrupt trailing sentinel -> Anchor_Malformed -> REFUSE even with SB=off
      Slot (63) := Unsigned_8 (Character'Pos ('X'));
      Boot_Policy.Decode_Embedded_Anchor (Slot, Dec);
      pragma Assert (Dec.Status = Boot_Policy.Anchor_Malformed);
      PD := Boot_Policy.Evaluate
        (Secure_Boot_On      => False,
         Embedded_Status     => Dec.Status,
         Embedded_Key_ID_OK  => False,
         Manifest_Present    => True,
         ESP_Pub_Exists      => False,
         ESP_Sig_Exists      => False,
         ESP_Pub_Parsed_OK   => False,
         ESP_Sig_Parsed_OK   => False,
         ESP_Pub_Matches_Emb => False,
         Signature_Valid     => False);
      pragma Assert (PD.Verdict = Boot_Policy.Refuse_Malformed_Embedded_Anchor);
   end Test_Boot_Policy;

   procedure Test_Boot_Picker_Logic is
      S : Boot_Picker_Logic.Picker_State :=
        Boot_Picker_Logic.Initial (Count => 3, Default_Index => 2, Timeout_Seconds => 1, Initial_Mode => Boot_Config.Normal);
   begin
      pragma Assert (S.Selected = 2 and then S.Countdown_Active and then not S.Done);
      --  Countdown expiry selects default when untouched
      for I in 1 .. Boot_Picker_Logic.Ticks_Per_Second loop
         Boot_Picker_Logic.Tick (S);
      end loop;
      pragma Assert (S.Done and then S.Selected = 2 and then S.Chosen_Mode = Boot_Config.Normal);

      --  Navigation cancels countdown and wraps around
      S := Boot_Picker_Logic.Initial (Count => 3, Default_Index => 1, Timeout_Seconds => 5, Initial_Mode => Boot_Config.Normal);
      Boot_Picker_Logic.Handle_Key (S, Boot_Picker_Logic.Key_Up);
      pragma Assert (S.Selected = 3 and then not S.Countdown_Active and then not S.Done);
      Boot_Picker_Logic.Handle_Key (S, Boot_Picker_Logic.Key_Down);
      pragma Assert (S.Selected = 1);
      Boot_Picker_Logic.Handle_Key (S, Boot_Picker_Logic.Key_Converge);
      pragma Assert (S.Done and then S.Chosen_Mode = Boot_Config.Converge);

      --  Recovery key commits recovery mode
      S := Boot_Picker_Logic.Initial (Count => 2, Default_Index => 2, Timeout_Seconds => 3, Initial_Mode => Boot_Config.Normal);
      Boot_Picker_Logic.Handle_Key (S, Boot_Picker_Logic.Key_Recovery);
      pragma Assert (S.Done and then S.Chosen_Mode = Boot_Config.Recovery and then S.Selected = 2);

      --  Help modal opens, pauses countdown, ignores Tick, and closes cleanly on Esc
      S := Boot_Picker_Logic.Initial (Count => 2, Default_Index => 1, Timeout_Seconds => 3, Initial_Mode => Boot_Config.Normal);
      Boot_Picker_Logic.Handle_Key (S, Boot_Picker_Logic.Key_Help);
      pragma Assert (S.Help_Open and then not S.Countdown_Active and then not S.Done);
      Boot_Picker_Logic.Tick (S);
      pragma Assert (S.Help_Open and then not S.Done);
      Boot_Picker_Logic.Handle_Key (S, Boot_Picker_Logic.Key_Escape);
      pragma Assert (not S.Help_Open and then not S.Done and then S.Selected = 1);
   end Test_Boot_Picker_Logic;

   function Bytes_To_Hex (B : SPARKNaCl.Byte_Seq) return String is
      Hex : constant String := "0123456789abcdef";
      Out_S : String (1 .. B'Length * 2);
      Pos : Positive := 1;
   begin
      for I in B'Range loop
         Out_S (Pos)     := Hex (Natural (Shift_Right (B (I), 4)) + 1);
         Out_S (Pos + 1) := Hex (Natural (B (I) and 16#0F#) + 1);
         Pos := Pos + 2;
      end loop;
      return Out_S;
   end Bytes_To_Hex;

   procedure Test_Ed25519_Manifest_Signature is
      Seed : constant SPARKNaCl.Bytes_32 := [for I in SPARKNaCl.Index_32 => Unsigned_8 (I + 1)];
      PK   : SPARKNaCl.Bytes_32;
      SK   : SPARKNaCl.Bytes_64;
      Msg  : constant String := "(cubit-boot v1 (generation 1 (kernel ""\\K"") (initrd ""\\I"")))";
      M_B  : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Msg'Length - 1));
      SM   : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Msg'Length + 63));
      Sig  : Boot_Signature.Signature;
      Dec_PK : Boot_Signature.Public_Key;
      Dec_Sig : Boot_Signature.Signature;
      OK : Boolean;
      Tampered : String := Msg;
   begin
      SPARKTLSCrypto.Ed25519.Keypair (Seed, PK, SK);
      for I in 0 .. Msg'Length - 1 loop
         M_B (SPARKNaCl.N32 (I)) := Unsigned_8 (Character'Pos (Msg (1 + I)));
      end loop;
      SPARKTLSCrypto.Ed25519.Sign (SM, M_B, SK);
      for I in SPARKNaCl.Index_64 loop
         Sig (I) := SM (I);
      end loop;

      Boot_Signature.Decode_Hex_Key (Bytes_To_Hex (PK), Dec_PK, OK);
      pragma Assert (OK);
      Boot_Signature.Decode_Hex_Signature (Bytes_To_Hex (Sig), Dec_Sig, OK);
      pragma Assert (OK);

      --  Authentic manifest verifies OK
      pragma Assert (Boot_Signature.Verify_Manifest (Msg, Dec_Sig, Dec_PK));
      --  1-byte tampered manifest MUST fail
      Tampered (Tampered'Last - 2) := 'X';
      pragma Assert (not Boot_Signature.Verify_Manifest (Tampered, Dec_Sig, Dec_PK));
   end Test_Ed25519_Manifest_Signature;

   procedure Test_Zlib_Decompress is
      use type Inflate_Streams.Byte_Array;
      --  zlib.compress(b"CuBitOS compressed boot payload!") -> exact RFC 1950 bytes
      Zlib_Hello : constant Inflate_Streams.Byte_Array :=
        [16#78#, 16#9C#, 16#73#, 16#2E#, 16#75#, 16#CA#, 16#2C#, 16#F1#,
         16#0F#, 16#56#, 16#48#, 16#CE#, 16#CF#, 16#2D#, 16#28#, 16#4A#,
         16#2D#, 16#2E#, 16#4E#, 16#4D#, 16#51#, 16#48#, 16#CA#, 16#CF#,
         16#2F#, 16#51#, 16#28#, 16#48#, 16#AC#, 16#CC#, 16#C9#, 16#4F#,
         16#4C#, 16#51#, 16#04#, 16#00#, 16#C2#, 16#36#, 16#0B#, 16#CE#];
      Zlib_Trailing : constant Inflate_Streams.Byte_Array := Zlib_Hello & [16#00#];
      Dec : Inflate_Streams.Inflater;
      OutB : Inflate_Streams.Byte_Array (1 .. 128) := [others => 0];
      Len  : Natural;
      St   : Boot_Decompress.Decompress_Status;
      Expected : constant String := "CuBitOS compressed boot payload!";
   begin
      pragma Assert (Boot_Decompress.Is_Zlib_Header (Zlib_Hello));
      Boot_Decompress.Inflate_Exact (Dec, Zlib_Hello, OutB, Len, St);
      pragma Assert (St = Boot_Decompress.Decompress_OK and then Len = Expected'Length);
      for I in 1 .. Expected'Length loop
         pragma Assert (OutB (I) = Unsigned_8 (Character'Pos (Expected (I))));
      end loop;

      --  Trailing polyglot byte MUST be refused!
      Boot_Decompress.Inflate_Exact (Dec, Zlib_Trailing, OutB, Len, St);
      pragma Assert (St = Boot_Decompress.Decompress_Trailing_Bytes and then Len = 0);

      --  Output too small MUST be refused!
      declare
         Tiny : Inflate_Streams.Byte_Array (1 .. 8) := [others => 0];
      begin
         Boot_Decompress.Inflate_Exact (Dec, Zlib_Hello, Tiny, Len, St);
         pragma Assert (St = Boot_Decompress.Decompress_Output_Too_Small and then Len = 0);
      end;
   end Test_Zlib_Decompress;

   procedure Sign_File_CLI (In_Path, Pub_Path, Sig_Path : String) is
      use Ada.Streams;
      use Ada.Streams.Stream_IO;
      F      : File_Type;
      Seed   : constant SPARKNaCl.Bytes_32 := [for I in SPARKNaCl.Index_32 => Unsigned_8 (I * 7 + 3)];
      PK     : SPARKNaCl.Bytes_32;
      SK     : SPARKNaCl.Bytes_64;
      Buf    : Stream_Element_Array (1 .. Boot_Config.Max_Source_Bytes);
      Last   : Stream_Element_Offset;
      Out_F  : Ada.Text_IO.File_Type;
   begin
      Open (F, In_File, In_Path);
      Read (F, Buf, Last);
      Close (F);

      declare
         M_Len : constant SPARKNaCl.N32 := SPARKNaCl.N32 (Last);
         M_B   : SPARKNaCl.Byte_Seq (0 .. M_Len - 1);
         SM    : SPARKNaCl.Byte_Seq (0 .. M_Len + 63);
         Sig   : Boot_Signature.Signature;
      begin
         SPARKTLSCrypto.Ed25519.Keypair (Seed, PK, SK);
         for I in 0 .. Natural (Last) - 1 loop
            M_B (SPARKNaCl.N32 (I)) := Unsigned_8 (Buf (Stream_Element_Offset (I + 1)));
         end loop;
         SPARKTLSCrypto.Ed25519.Sign (SM, M_B, SK);
         for I in SPARKNaCl.Index_64 loop
            Sig (I) := SM (I);
         end loop;

         Ada.Text_IO.Create (Out_F, Ada.Text_IO.Out_File, Pub_Path);
         Ada.Text_IO.Put_Line (Out_F, Bytes_To_Hex (PK));
         Ada.Text_IO.Close (Out_F);

         Ada.Text_IO.Create (Out_F, Ada.Text_IO.Out_File, Sig_Path);
         Ada.Text_IO.Put_Line (Out_F, Bytes_To_Hex (Sig));
         Ada.Text_IO.Close (Out_F);
      end;
   end Sign_File_CLI;

   procedure Test_Trust_Chains_And_X509_Auth is
      package TC renames CuBit_Trust_Chains;
      use type TC.Link_Role;
      use type TC.Link_Verdict;
      Chain : TC.Trust_Chain := TC.Empty_Chain;
      OK    : Boolean;
      Out_S : String (1 .. 2048);
      Out_N : Natural := 0;

      CN_Text : constant String := "CuBitOS Boot CA";
      Cert    : Boot_Policy.Byte_Array (0 .. 31) := [others => 0];
      Auth    : Boot_Policy.Byte_Array (0 .. 159) := [others => 0];
      Off, Len : Natural;
      CN_Buf  : String (1 .. 64);
      CN_Len  : Natural;
      X509_GUID : constant Boot_Policy.Byte_Array (0 .. 15) :=
        [16#A1#, 16#59#, 16#C0#, 16#A5#, 16#E4#, 16#94#, 16#A7#, 16#4A#,
         16#87#, 16#B5#, 16#AB#, 16#15#, 16#5C#, 16#2B#, 16#F0#, 16#72#];
   begin
      Chain.Title := TC.Make_Text ("Test Provenance Chain");
      TC.Append_Link
        (Chain,
         (Role            => TC.Role_Artifact,
          Relation        => TC.Rel_None,
          Relation_Detail => TC.Empty_Text,
          Subject         => TC.Make_Text ("CuBitOS Kernel 0.2.0"),
          Detail_Line     => TC.Make_Text ("Key ID: " & TC.Text_Slice (TC.Format_Key_ID (16#ABCD_1234_5678_90EF#))),
          Origin_Line     => TC.Make_Text ("Verified from boot manifest"),
          Technical_Line  => TC.Make_Text ("com.cubit-os.kernel 0.2.0"),
          Verdict         => TC.Verdict_Trusted),
         OK);
      pragma Assert (OK and then Chain.Count = 1);
      pragma Assert (TC.Text_Slice (TC.Format_Key_ID (16#ABCD_1234_5678_90EF#)) = "0xabcd-1234-5678-90ef");
      pragma Assert (TC.Text_Slice (TC.Format_Grouped_Hex ("a8bb3755227c5e21", 4)) = "a8bb-3755-227c-5e21");

      TC.Append_Link
        (Chain,
         (Role            => TC.Role_Authority,
          Relation        => TC.Rel_Signed_By,
          Relation_Detail => TC.Make_Text ("Ed25519"),
          Subject         => TC.Make_Text ("CuBitOS Boot Signing Authority"),
          Detail_Line     => TC.Make_Text ("Fingerprint: " & TC.Text_Slice (TC.Format_Grouped_Hex ("e3b0c44298fc1c14", 4))),
          Origin_Line     => TC.Make_Text ("Built into CuBitOS startup software"),
          Technical_Line  => TC.Make_Text ("X.509 CN: CuBitOS Boot CA"),
          Verdict         => TC.Verdict_Needs_Approval),
         OK);
      pragma Assert (OK and then Chain.Count = 2);

      TC.Format_Text (Chain, Out_S, Out_N, Show_Details => True);
      pragma Assert (Out_N > 60 and then Out_N <= Out_S'Length);

      --  Build synthetic DER certificate snippet: SEQUENCE { ... OID 2.5.4.3, UTF8String CN_Text }
      Cert (0) := 16#30#;
      Cert (1) := 30;
      Cert (2) := 16#06#;
      Cert (3) := 16#03#;
      Cert (4) := 16#55#;
      Cert (5) := 16#04#;
      Cert (6) := 16#03#;
      Cert (7) := 16#0C#;
      Cert (8) := Unsigned_8 (CN_Text'Length);
      for I in 0 .. CN_Text'Length - 1 loop
         Cert (9 + I) := Unsigned_8 (Character'Pos (CN_Text (1 + I)));
      end loop;

      --  Build EFI_VARIABLE_AUTHENTICATION_2 + ESL + X.509 DER
      Auth (16) := 32;      --  dwLength = 32
      Auth (20) := 16#00#;  --  wRevision = 0x0200
      Auth (21) := 16#02#;
      Auth (22) := 16#F1#;  --  wCertificateType = 0x0EF1 (WIN_CERT_TYPE_EFI_GUID)
      Auth (23) := 16#0E#;
      for I in 0 .. 15 loop
         Auth (48 + I) := X509_GUID (I);
      end loop;
      Auth (64) := 76;
      Auth (72) := 48;
      for I in 0 .. 31 loop
         Auth (92 + I) := Cert (I);
      end loop;

      Boot_Policy.Extract_Auth_X509 (Auth (0 .. 123), Off, Len, OK);
      pragma Assert (OK and then Off = 92 and then Len = 32);

      declare
         Extracted : Boot_Policy.Byte_Array (0 .. Len - 1);
      begin
         for I in 0 .. Len - 1 loop
            Extracted (I) := Auth (Off + I);
         end loop;
         Boot_Policy.Extract_X509_CN (Extracted, CN_Buf, CN_Len);
      end;
      pragma Assert (CN_Len = CN_Text'Length and then CN_Buf (1 .. CN_Len) = CN_Text);

      --  Wrong signature type GUID must be rejected
      Auth (48) := 16#00#;
      Boot_Policy.Extract_Auth_X509 (Auth (0 .. 123), Off, Len, OK);
      pragma Assert (not OK and then Len = 0);

      --  TRUST-001.4: Gatekeeper policy & reverse-DNS URL deriver checks
      declare
         package GK renames CuBit_Gatekeeper_Policy;
         use type GK.Approved_Ceiling;
         URL : String (1 .. GK.Max_URL_Length);
         UL  : GK.URL_Length;
         V   : Boolean;
         Opt : GK.Gatekeeper_Options;
      begin
         GK.Derive_Publisher_URL ("com.acme.notes", URL, UL, V);
         pragma Assert (V and then URL (1 .. UL) = "https://acme.com/.well-known/cubit-ca.ccl");

         GK.Derive_Publisher_URL ("org.mozilla", URL, UL, V);
         pragma Assert (V and then URL (1 .. UL) = "https://mozilla.org/.well-known/cubit-ca.ccl");

         --  Reserved OS namespaces, wildcards, bad chars MUST be refused
         GK.Derive_Publisher_URL ("com.cubit-os.kernel", URL, UL, V);
         pragma Assert (not V and then UL = 0);
         GK.Derive_Publisher_URL ("*", URL, UL, V);
         pragma Assert (not V and then UL = 0);
         GK.Derive_Publisher_URL ("com.evil/../../etc", URL, UL, V);
         pragma Assert (not V and then UL = 0);

         --  Tampered/Revoked ALWAYS hard-blocked with zero override
         Opt := GK.Evaluate (GK.Fail_Tampered, "com.acme.notes", True, True);
         pragma Assert (Opt.Hard_Block and then not Opt.Allow_Run_Sandboxed
                        and then not Opt.Allow_Trust_This_App
                        and then Opt.Max_Grant_Ceiling = GK.Ceiling_None);
         Opt := GK.Evaluate (GK.Fail_Revoked, "com.acme.notes", True, True);
         pragma Assert (Opt.Hard_Block and then not Opt.Allow_Run_Sandboxed);

         --  Unknown third-party signer allows graduated options strictly capped at Application_Only
         Opt := GK.Evaluate (GK.Fail_Unknown_Signer, "com.acme.notes", False, True);
         pragma Assert (not Opt.Hard_Block and then Opt.Allow_Run_Sandboxed
                        and then Opt.Allow_Trust_This_App and then Opt.Allow_Lookup_Publisher
                        and then Opt.Max_Grant_Ceiling = GK.Ceiling_Application_Only);

         --  Unknown signer pretending to be com.cubit-os.* is hard-blocked
         Opt := GK.Evaluate (GK.Fail_Unknown_Signer, "com.cubit-os.clock", True, False);
         pragma Assert (Opt.Hard_Block and then not Opt.Allow_Trust_This_App);
      end;

      --  BOOT-001.11: STATE.CCL min-generation floor & unsigned PROVISION.CCL override policy
      pragma Assert (not Boot_Policy.State_Selection_Allowed (Enforced => True, Selected_Gen => 1, Min_Gen => 3));
      pragma Assert (Boot_Policy.State_Selection_Allowed (Enforced => True, Selected_Gen => 3, Min_Gen => 3));
      pragma Assert (Boot_Policy.State_Selection_Allowed (Enforced => False, Selected_Gen => 1, Min_Gen => 3));
      pragma Assert (not Boot_Policy.Provision_Override_Allowed (Enforced => True));
      pragma Assert (Boot_Policy.Provision_Override_Allowed (Enforced => False));

      declare
         Min_CCL : constant String :=
           "(cubit-boot v1 (default 4) (min-generation 3) " &
           "(generation 3 (kernel ""\\K3"") (initrd ""\\I3"")) " &
           "(generation 4 (kernel ""\\K4"") (initrd ""\\I4"")))";
         Cfg : Boot_Config.Manifest;
         St  : Boot_Config.Parse_Status;
      begin
         Boot_Config.Parse (Min_CCL, Cfg, St);
         pragma Assert (St = Boot_Config.Valid and then Cfg.Min_Generation = 3);
      end;

      --  BOOT-001.12 Part 2: Pure SPARK DMAR DRHD pre-boot extraction
      declare
         --  48-byte DMAR header + 24-byte display-only DRHD (00:02.0) + 16-byte INCLUDE_PCI_ALL DRHD = 88 bytes
         Buf  : Firmware_Tables.Bytes (1 .. 88) := [others => 0];
         Plan : Boot_Policy.PreBoot_DRHD_Plan;
         Sum  : Unsigned_8 := 0;

         procedure Put_LE64 (Pos : Positive; V : Unsigned_64) is
         begin
            for K in 0 .. 7 loop
               Buf (Pos + K) := Unsigned_8 (Shift_Right (V, K * 8) and 16#FF#);
            end loop;
         end Put_LE64;
      begin
         Buf (1) := Character'Pos ('D');
         Buf (2) := Character'Pos ('M');
         Buf (3) := Character'Pos ('A');
         Buf (4) := Character'Pos ('R');
         Buf (5) := 88; --  Length LE32
         Buf (9) := 1;  --  Revision
         Buf (37) := 38; --  Host address width (39-bit)
         Buf (38) := 16#05#; --  INTR_REMAP | DMA_CTRL_PLATFORM_OPT_IN_FLAG (bit 2)

         --  Record 1 (offset 48, len 24): DRHD for display-only 00:02.0 (MUST be skipped)
         Buf (49) := 0; Buf (50) := 0; --  Type 0 (DRHD)
         Buf (51) := 24; Buf (52) := 0; --  Length 24
         Buf (53) := 0; --  Flags: NOT INCLUDE_PCI_ALL
         Put_LE64 (57, 16#FED9_0000#);
         --  Device scope (offset 64, len 8): Endpoint (1), len 8, bus 0, dev 2, fn 0
         Buf (65) := 1; Buf (66) := 8; Buf (69) := 0; Buf (70) := 0; Buf (71) := 2; Buf (72) := 0;

         --  Record 2 (offset 72, len 16): DRHD INCLUDE_PCI_ALL at 0xFED91000 (MUST be admitted)
         Buf (73) := 0; Buf (74) := 0; --  Type 0 (DRHD)
         Buf (75) := 16; Buf (76) := 0; --  Length 16
         Buf (77) := 1; --  Flags: INCLUDE_PCI_ALL
         Put_LE64 (81, 16#FED9_1000#);

         for I in Buf'Range loop
            Sum := Sum + Buf (I);
         end loop;
         Buf (10) := 0 - Sum; --  ACPI checksum byte

         Boot_Policy.Extract_PreBoot_DRHDs (Buf, Plan);
         pragma Assert (Plan.Valid);
         pragma Assert (Plan.Opt_In);
         pragma Assert (Plan.Count = 1);
         pragma Assert (Plan.Units (1).Register_Base = 16#FED9_1000#);
         pragma Assert (Plan.Units (1).Include_All);

         --  Corrupt checksum -> MUST reject
         Buf (10) := Buf (10) xor 16#01#;
         Boot_Policy.Extract_PreBoot_DRHDs (Buf, Plan);
         pragma Assert (not Plan.Valid and then Plan.Count = 0);
      end;

      --  BOOT-001.10: Pure SPARK ACPI TPM2 decoder & TPM2_Protocol command/response marshaler
      declare
         package FT renames Firmware_Tables.TPM2;
         package TP renames TPM2_Protocol;
         use type FT.Interface_Kind;
         Tab : Firmware_Tables.Bytes (1 .. 52) := [others => 0];
         Sum : Unsigned_8 := 0;
         D   : FT.Descriptor;
         Cmd : TP.Byte_Array (0 .. 191);
         Len : Natural;
         D256 : constant TP.Bytes_32 := [for I in 0 .. 31 => Unsigned_8 (I + 1)];
         D384 : constant TP.Bytes_48 := [for I in 0 .. 47 => Unsigned_8 (I + 16#40#)];
         Key_Name : constant TP.Byte_Array (0 .. 33) := [0 => 16#00#, 1 => 16#0B#, others => 16#5A#];
      begin
         Tab (1) := Character'Pos ('T');
         Tab (2) := Character'Pos ('P');
         Tab (3) := Character'Pos ('M');
         Tab (4) := Character'Pos ('2');
         Tab (5) := 52; --  Length LE32
         Tab (9) := 4;  --  Revision
         --  Control_Area_Address = 0xFED40040 (CRB offset 0x40 in page 0xFED40000)
         Tab (41) := 16#40#; Tab (42) := 16#00#; Tab (43) := 16#D4#; Tab (44) := 16#FE#;
         Tab (49) := 7; --  Start_Method = 7 (CRB)
         for I in Tab'Range loop
            Sum := Sum + Tab (I);
         end loop;
         Tab (10) := 0 - Sum;
         D := FT.Decode (Tab, 16#0000_FFFF_FFFF_FFFF#);
         pragma Assert (D.Valid and then D.Kind = FT.CRB
                        and then D.MMIO_Base = 16#FED4_0000#
                        and then D.Control_Area_Address = 16#FED4_0040#);

         --  PCR_Read(11, SHA256) wire format check
         TP.Build_PCR_Read (11, TP.TPM_ALG_SHA256, Cmd, Len);
         pragma Assert (Len = 20 and then Cmd (17) = 0 and then Cmd (18) = 16#08# and then Cmd (19) = 0);

         --  PCR_Extend dual bank (SHA-256 + SHA-384) wire format check
         TP.Build_PCR_Extend_Dual (11, D256, D384, Cmd, Len);
         pragma Assert (Len = 115 and then Cmd (0) = 16#80# and then Cmd (1) = 16#02#
                        and then Cmd (13) = 11 and then Cmd (30) = 2);

         --  PolicyPCR, PolicyAuthorize & Quote builders
         TP.Build_Policy_PCR_SHA256 (16#0300_0001#, 11, D256, Cmd, Len);
         pragma Assert (Len = 58);
         TP.Build_Policy_Authorize_SHA256 (16#0300_0001#, D256, Key_Name, D256, 16#4000_0007#, Cmd, Len);
         pragma Assert (Len = 126);
         TP.Build_Quote_SHA256 (16#8101_0001#, 11, D256, Cmd, Len);
         pragma Assert (Len = 73);

         --  Parse a valid TPM2_PCR_Read SHA-256 response
         declare
            Resp : TP.Byte_Array (0 .. 65) := [others => 0];
            Upd  : Unsigned_32;
            OutD : TP.Bytes_32;
            OK   : Boolean;
         begin
            Resp (0) := 16#80#; Resp (1) := 16#01#;
            Resp (5) := 66; --  responseSize = 66
            Resp (13) := 5; --  pcrUpdateCounter = 5
            Resp (17) := 1; --  pcrSelectionOut.count = 1
            Resp (19) := 16#0B#; Resp (20) := 3; Resp (22) := 16#08#;
            Resp (27) := 1; --  pcrValues.count = 1
            Resp (29) := 32; --  digest size = 32
            for I in 0 .. 31 loop
               Resp (30 + I) := Unsigned_8 (16#A0# + I);
            end loop;
            TP.Parse_PCR_Read_SHA256 (Resp, Upd, OutD, OK);
            pragma Assert (OK and then Upd = 5 and then OutD (0) = 16#A0# and then OutD (31) = 16#BF#);
         end;
      end;

      --  BOOT-001.13: Dual-slot CBANCH02 rotation anchor decoding
      declare
         use type Boot_Policy.Embedded_Decode_Status;
         Slot : Boot_Policy.Embedded_Slot_Bytes_Array := [others => 0];
         Dec  : Boot_Policy.Decoded_Embedded_Anchor;
         Lead : constant String := "CBANCH02";
         Trl  : constant String := "ENDANCH2";
      begin
         for I in 0 .. 7 loop
            Slot (I)      := Unsigned_8 (Character'Pos (Lead (1 + I)));
            Slot (56 + I) := Unsigned_8 (Character'Pos (Trl (1 + I)));
         end loop;
         Slot (8) := 1; --  Version 1
         Boot_Policy.Decode_Next_Embedded_Anchor (Slot, Dec);
         pragma Assert (Dec.Status = Boot_Policy.Anchor_Absent);

         --  Enrolled rotation key
         Slot (10) := 1;  --  Ed25519
         Slot (12) := 32; --  Key_Bytes
         Slot (14) := 1;  --  Enrolled
         Slot (16) := 16#77#; --  Key_ID /= 0
         Slot (24) := 16#42#; --  non-zero pubkey byte
         Boot_Policy.Decode_Next_Embedded_Anchor (Slot, Dec);
         pragma Assert (Dec.Status = Boot_Policy.Anchor_Present and then Dec.Key_ID = 16#77#);
      end;

      --  BOOT-001.10: Upgrade-safe TPM2 PolicyAuthorize signed PCR-11 FDE unseal gate
      declare
         package TPA renames TPM2_Policy_Authorize;
         package TP renames TPM2_Protocol;
         use type TPA.Unseal_Verdict;
         Seed  : constant SPARKNaCl.Bytes_32 := [for I in SPARKNaCl.Index_32 => Unsigned_8 (I * 7 + 5)];
         PK    : SPARKNaCl.Bytes_32;
         SK    : SPARKNaCl.Bytes_64;
         KID   : Unsigned_64;
         PCR_A : constant TP.Bytes_32 := [for I in 0 .. 31 => Unsigned_8 (I + 16#10#)];
         PCR_B : constant TP.Bytes_32 := [for I in 0 .. 31 => Unsigned_8 (I + 16#50#)];
         Msg   : TPA.Signed_Message_Bytes;
         SM    : SPARKNaCl.Byte_Seq (0 .. 64 + 70 - 1);
         Rec   : TPA.Policy_Approval_Record;
         Buf   : TPA.Record_Buffer;
         Dec   : TPA.Policy_Approval_Record;
         SigOK : Boolean;
      begin
         SPARKTLSCrypto.Ed25519.Keypair (Seed, PK, SK);
         KID := Boot_Signature.Compute_Key_ID (PK);

         --  Sign Generation 1 (PCR_A, SVN=1)
         TPA.Build_Signing_Message (11, 1, PCR_A, Msg);
         SPARKTLSCrypto.Ed25519.Sign (SM, Msg, SK);
         Rec :=
           (Valid => True, Algorithm => TPA.Alg_Ed25519, PCR => 11, Min_SVN => 1,
            Authority_Key_ID => KID, Approved_PCR11_SHA256 => PCR_A,
            Signature => [others => 0], Signature_P384 => [others => 0]);
         for I in SPARKNaCl.Index_64 loop
            Rec.Signature (I) := SM (I);
         end loop;
         TPA.Encode_Approval (Rec, Buf);
         TPA.Decode_Approval (Buf, Dec);
         SigOK := TPA.Verify_Approval_Ed25519 (Dec, PK, KID);
         pragma Assert (SigOK);
         pragma Assert (TPA.Evaluate_Policy_Unseal (True, SigOK, PCR_A, Dec.Approved_PCR11_SHA256, 1, Dec.Min_SVN)
                        = TPA.Allow_Unseal);
         --  Tampered PCR (PCR_B without Gen-2 approval) MUST refuse!
         pragma Assert (TPA.Evaluate_Policy_Unseal (True, SigOK, PCR_B, Dec.Approved_PCR11_SHA256, 1, Dec.Min_SVN)
                        = TPA.Refuse_PCR_Mismatch);
         --  SVN rollback (live floor=2, approved=1) MUST refuse!
         pragma Assert (TPA.Evaluate_Policy_Unseal (True, SigOK, PCR_A, Dec.Approved_PCR11_SHA256, 2, Dec.Min_SVN)
                        = TPA.Refuse_SVN_Rollback);
         --  Missing TPM MUST refuse!
         pragma Assert (TPA.Evaluate_Policy_Unseal (False, SigOK, PCR_A, Dec.Approved_PCR11_SHA256, 1, Dec.Min_SVN)
                        = TPA.Refuse_No_TPM);
         --  Upgrade to Generation 2 (new PCR_B, SVN=2 signed by same authority) -> unseals cleanly!
         TPA.Build_Signing_Message (11, 2, PCR_B, Msg);
         SPARKTLSCrypto.Ed25519.Sign (SM, Msg, SK);
         Rec.Min_SVN := 2;
         Rec.Approved_PCR11_SHA256 := PCR_B;
         for I in SPARKNaCl.Index_64 loop
            Rec.Signature (I) := SM (I);
         end loop;
         SigOK := TPA.Verify_Approval_Ed25519 (Rec, PK, KID);
         pragma Assert (SigOK);
         pragma Assert (TPA.Evaluate_Policy_Unseal (True, SigOK, PCR_B, Rec.Approved_PCR11_SHA256, 2, Rec.Min_SVN)
                        = TPA.Allow_Unseal);
      end;
   end Test_Trust_Chains_And_X509_Auth;

begin
   if Ada.Command_Line.Argument_Count = 4
     and then Ada.Command_Line.Argument (1) = "--sign-ed25519"
   then
      Sign_File_CLI
        (Ada.Command_Line.Argument (2),
         Ada.Command_Line.Argument (3),
         Ada.Command_Line.Argument (4));
      return;
   end if;

   Test_SHA256_NIST_Vectors;
   Test_Boot_State;
   Test_Boot_Config;
   Test_Boot_Picker_Logic;
   Test_Ed25519_Manifest_Signature;
   Test_Zlib_Decompress;
   Test_ELF2PE_Rejections;
   Test_ELF_Loader;
   Test_CuBit_Boot_Info;
   Test_Boot_Policy;
   Test_Trust_Chains_And_X509_Auth;
   Ada.Text_IO.Put_Line ("cubit-boot core unit tests: PASS");
end Test_Core;
