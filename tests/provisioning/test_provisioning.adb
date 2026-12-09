------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  Hosted unit tests for BOOT-001.4 Converger SPARK libraries:
--    - Disk_Policy (heterogeneous bare-metal / homelab / enterprise topologies,
--      declarative CCL parsing, and non-blank data-safety refusals)
--    - Node_Enrollment (unified Homelab SAS + Enterprise TPM2 EK allowlist
--      enrollment and signed Machine_Claim admission gate)
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with Disk_Policy;
with Node_Enrollment;
with Provisioning_Codec;

procedure Test_Provisioning is
   use type Disk_Policy.Disk_Bus;
   use type Disk_Policy.Disk_State;
   use type Disk_Policy.Parse_Status;
   use type Disk_Policy.Resolve_Verdict;
   use type Node_Enrollment.Enrollment_Verdict;
   use type Node_Enrollment.Claim_Verdict;
   use type Provisioning_Codec.Codec_Status;

   Blocks_Per_GiB_512  : constant Unsigned_64 := 2_097_152;
   Blocks_Per_GiB_4096 : constant Unsigned_64 := 262_144;

   Node_A_HW : constant Node_Enrollment.Hex_64 :=
     "a1b2c3d4e5f60718293a4b5c6d7e8f90a1b2c3d4e5f60718293a4b5c6d7e8f90";
   Node_B_HW : constant Node_Enrollment.Hex_64 :=
     "111122223333444455556666777788889999aaaabbbbccccddddeeeeffff0000";
   EK_Known  : constant Node_Enrollment.Hex_64 :=
     "deadbeef0123456789abcdef0123456789abcdef0123456789abcdefdeadbeef";
   EK_Other  : constant Node_Enrollment.Hex_64 :=
     "0000111122223333444455556666777788889999aaaabbbbccccddddeeeeffff";

   function Make_Disk
     (Num       : Unsigned_32;
      Bus       : Disk_Policy.Disk_Bus;
      State     : Disk_Policy.Disk_State;
      Removable : Boolean;
      Blk       : Disk_Policy.Block_Size_Bytes;
      GiB       : Unsigned_64;
      Model     : String;
      Serial    : String) return Disk_Policy.Inventory_Disk
   is
      Factor : constant Unsigned_64 :=
        (if Blk = 4096 then Blocks_Per_GiB_4096 else Blocks_Per_GiB_512);
   begin
      return
        (Number      => Num,
         Bus         => Bus,
         State       => State,
         Removable   => Removable,
         Block_Bytes => Blk,
         Blocks      => GiB * Factor,
         Model       => Disk_Policy.Make_Text (Model),
         Serial      => Disk_Policy.Make_Text (Serial));
   end Make_Disk;

   procedure Test_IdeaPad_Topology is
      Policy_CCL : constant String :=
        "# Portable workstation/homelab disk policy" & ASCII.LF &
        "(disk-policy v1" & ASCII.LF &
        "  (system" & ASCII.LF &
        "    (bus nvme ufs virtio sata)" & ASCII.LF &
        "    (min-gib 32)" & ASCII.LF &
        "    (allow-removable false)" & ASCII.LF &
        "    (allow-reprovisionable false)" & ASCII.LF &
        "    (prefer fastest)" & ASCII.LF &
        "    (esp-mib 512)" & ASCII.LF &
        "    (inode-ratio 16384)))" & ASCII.LF;
      Pol  : Disk_Policy.Disk_Policy_Spec;
      PSt  : Disk_Policy.Parse_Status;
      Inv  : Disk_Policy.Disk_Inventory;
      Plan : Disk_Policy.Resolved_Plan;
      Verd : Disk_Policy.Resolve_Verdict;
   begin
      Disk_Policy.Parse_Policy (Policy_CCL, Pol, PSt);
      pragma Assert (PSt = Disk_Policy.Parse_Valid);

      --  Disk 1: 32 GiB USB boot media; Disk 2: 128 GiB 4K-sector internal UFS
      Inv.Count := 2;
      Inv.Disks (1) := Make_Disk (0, Disk_Policy.Bus_USB, Disk_Policy.State_Blank, True, 512, 32,
                                  "SanDisk Ultra", "USB-0001");
      Inv.Disks (2) := Make_Disk (1, Disk_Policy.Bus_UFS, Disk_Policy.State_Blank, False, 4096, 128,
                                  "WD SDINFDQ4-128G", "UFS-IDEA-01");

      Disk_Policy.Resolve (Pol, Inv, Plan, Verd);
      pragma Assert (Verd = Disk_Policy.Resolved);
      pragma Assert (Plan.Has_System_Disk and then Plan.System_Disk = 2);
      pragma Assert (Plan.Data_Count = 0);
      pragma Assert (Plan.ESP_MiB = 512);
   end Test_IdeaPad_Topology;

   procedure Test_Enterprise_Server_Topology is
      Policy_CCL : constant String :=
        "(disk-policy v1" & ASCII.LF &
        "  (system" & ASCII.LF &
        "    (bus nvme ufs virtio sata)" & ASCII.LF &
        "    (min-gib 64)" & ASCII.LF &
        "    (max-gib 2048)" & ASCII.LF &
        "    (prefer fastest)" & ASCII.LF &
        "    (esp-mib 1024))" & ASCII.LF &
        "  (data-disks" & ASCII.LF &
        "    (bus sata)" & ASCII.LF &
        "    (min-gib 4000)" & ASCII.LF &
        "    (min-count 4)" & ASCII.LF &
        "    (max-count 4)))" & ASCII.LF;
      Pol  : Disk_Policy.Disk_Policy_Spec;
      PSt  : Disk_Policy.Parse_Status;
      Inv  : Disk_Policy.Disk_Inventory;
      Plan : Disk_Policy.Resolved_Plan;
      Verd : Disk_Policy.Resolve_Verdict;
   begin
      Disk_Policy.Parse_Policy (Policy_CCL, Pol, PSt);
      pragma Assert (PSt = Disk_Policy.Parse_Valid);

      --  1x IPMI USB + 2x NVMe (1000G, 500G) + 4x 8TB SATA
      Inv.Count := 7;
      Inv.Disks (1) := Make_Disk (0, Disk_Policy.Bus_USB,  Disk_Policy.State_Blank, True,  512, 16,   "IPMI Virtual", "BMC-0");
      Inv.Disks (2) := Make_Disk (1, Disk_Policy.Bus_NVMe, Disk_Policy.State_Blank, False, 4096, 1000, "Samsung PM9A3", "NVME-B");
      Inv.Disks (3) := Make_Disk (2, Disk_Policy.Bus_NVMe, Disk_Policy.State_Blank, False, 4096, 500,  "Samsung PM9A3", "NVME-A");
      Inv.Disks (4) := Make_Disk (3, Disk_Policy.Bus_SATA, Disk_Policy.State_Blank, False, 4096, 8000, "Seagate Exos", "SATA-1");
      Inv.Disks (5) := Make_Disk (4, Disk_Policy.Bus_SATA, Disk_Policy.State_Blank, False, 4096, 8000, "Seagate Exos", "SATA-2");
      Inv.Disks (6) := Make_Disk (5, Disk_Policy.Bus_SATA, Disk_Policy.State_Blank, False, 4096, 8000, "Seagate Exos", "SATA-3");
      Inv.Disks (7) := Make_Disk (6, Disk_Policy.Bus_SATA, Disk_Policy.State_Blank, False, 4096, 8000, "Seagate Exos", "SATA-4");

      Disk_Policy.Resolve (Pol, Inv, Plan, Verd);
      pragma Assert (Verd = Disk_Policy.Resolved);
      --  Fastest bus = NVMe; tie-breaker selects smaller NVMe (500 GiB at index 3)
      pragma Assert (Plan.System_Disk = 3);
      pragma Assert (Plan.ESP_MiB = 1024);
      pragma Assert (Plan.Data_Count = 4);
      pragma Assert (Plan.Data_Disks (1) = 4 and then Plan.Data_Disks (4) = 7);
   end Test_Enterprise_Server_Topology;

   procedure Test_Non_Blank_Safety_Refusal is
      Pol  : Disk_Policy.Disk_Policy_Spec;
      Inv  : Disk_Policy.Disk_Inventory;
      Plan : Disk_Policy.Resolved_Plan;
      Verd : Disk_Policy.Resolve_Verdict;
   begin
      Inv.Count := 1;
      Inv.Disks (1) := Make_Disk (0, Disk_Policy.Bus_NVMe, Disk_Policy.State_Other_Data, False, 4096, 512,
                                  "Existing Windows NVMe", "WIN-9999");

      --  Even with Allow_Reprovisionable => True, State_Other_Data MUST trigger Needs_Confirmation
      Pol.Allow_Reprovisionable := True;
      Disk_Policy.Resolve (Pol, Inv, Plan, Verd);
      pragma Assert (Verd = Disk_Policy.Needs_Confirmation and then not Plan.Has_System_Disk);

      --  CuBit reprovisionable disk: blocked when False, allowed when True
      Inv.Disks (1).State := Disk_Policy.State_CuBit_Reprovisionable;
      Pol.Allow_Reprovisionable := False;
      Disk_Policy.Resolve (Pol, Inv, Plan, Verd);
      pragma Assert (Verd = Disk_Policy.Needs_Confirmation);

      Pol.Allow_Reprovisionable := True;
      Disk_Policy.Resolve (Pol, Inv, Plan, Verd);
      pragma Assert (Verd = Disk_Policy.Resolved and then Plan.System_Disk = 1);
   end Test_Non_Blank_Safety_Refusal;

   procedure Test_Parser_Rejections is
      Pol : Disk_Policy.Disk_Policy_Spec;
      St  : Disk_Policy.Parse_Status;
   begin
      Disk_Policy.Parse_Policy ("(disk-policy v2)", Pol, St);
      pragma Assert (St = Disk_Policy.Parse_Bad_Header);

      Disk_Policy.Parse_Policy ("(disk-policy v1 (system (min-gib 500) (max-gib 100)))", Pol, St);
      pragma Assert (St = Disk_Policy.Parse_Invalid_Policy);

      Disk_Policy.Parse_Policy ("(disk-policy v1 (system (esp-mib 64)))", Pol, St);
      pragma Assert (St = Disk_Policy.Parse_Invalid_Policy);

      Disk_Policy.Parse_Policy ("(disk-policy v1 (system (bogus 1)))", Pol, St);
      pragma Assert (St = Disk_Policy.Parse_Unknown_Key);
   end Test_Parser_Rejections;

   procedure Test_Unified_Enrollment_And_Claim_Gate is
      Homelab_Policy : constant Node_Enrollment.Enrollment_Policy :=
        (Allow_Pairing_SAS => True, Require_TPM2_Quote => False,
         Require_Secure_Boot => False, Allow_Manual_Queue => True);
      Enterprise_Policy : constant Node_Enrollment.Enrollment_Policy :=
        (Allow_Pairing_SAS => False, Require_TPM2_Quote => True,
         Require_Secure_Boot => True, Allow_Manual_Queue => True);

      Allow : Node_Enrollment.EK_Allowlist;
      Node  : Node_Enrollment.Node_Identity :=
        (Hardware_ID         => Node_A_HW,
         Has_TPM2_EK         => True,
         TPM2_EK_SHA256      => EK_Known,
         TPM2_Quote_Verified => True,
         Secure_Boot_Enabled => True);
      EV    : Node_Enrollment.Enrollment_Verdict;

      Inv   : Disk_Policy.Disk_Inventory;
      Claim : Node_Enrollment.Machine_Claim;
      NextE : Unsigned_64;
      Plan  : Disk_Policy.Resolved_Plan;
      PV    : Disk_Policy.Resolve_Verdict;
      CV    : Node_Enrollment.Claim_Verdict;
   begin
      Allow.Count := 1;
      Allow.Entries (1) := EK_Known;

      --  1. Homelab SAS pairing
      Node_Enrollment.Evaluate_Enrollment
        (Node, Node_Enrollment.Channel_Pairing_SAS, True, Homelab_Policy, Allow, EV);
      pragma Assert (EV = Node_Enrollment.Auto_Approved);

      Node_Enrollment.Evaluate_Enrollment
        (Node, Node_Enrollment.Channel_Pairing_SAS, False, Homelab_Policy, Allow, EV);
      pragma Assert (EV = Node_Enrollment.Awaiting_Operator_Approval);

      --  2. Enterprise zero-touch TPM2 EK allowlist + Secure Boot
      Node_Enrollment.Evaluate_Enrollment
        (Node, Node_Enrollment.Channel_Fleet_CA_mTLS, False, Enterprise_Policy, Allow, EV);
      pragma Assert (EV = Node_Enrollment.Auto_Approved);

      --  Unknown EK queues for operator approval
      Node.TPM2_EK_SHA256 := EK_Other;
      Node_Enrollment.Evaluate_Enrollment
        (Node, Node_Enrollment.Channel_Fleet_CA_mTLS, False, Enterprise_Policy, Allow, EV);
      pragma Assert (EV = Node_Enrollment.Awaiting_Operator_Approval);

      --  Disabled Secure Boot refused under Enterprise policy
      Node.TPM2_EK_SHA256 := EK_Known;
      Node.Secure_Boot_Enabled := False;
      Node_Enrollment.Evaluate_Enrollment
        (Node, Node_Enrollment.Channel_Fleet_CA_mTLS, False, Enterprise_Policy, Allow, EV);
      pragma Assert (EV = Node_Enrollment.Refused_Insecure_Boot);
      Node.Secure_Boot_Enabled := True;

      --  3. Node-side Machine_Claim admission gate
      Inv.Count := 1;
      Inv.Disks (1) := Make_Disk (0, Disk_Policy.Bus_VirtIO, Disk_Policy.State_Blank, False, 512, 64,
                                  "VirtIO Block", "QEMU-DISK-1");

      Claim :=
        (Hardware_ID           => Node_A_HW,
         Provision_Epoch       => 5,
         Signature_Verified    => True,
         Require_Secure_Boot   => True,
         Target_Generation     => 1,
         Storehouse_URL        => Disk_Policy.Make_Text ("https://storehouse.internal/cubit"),
         Use_Explicit_Disk_Pin => False,
         Pinned_System_Disk    => (others => <>),
         Allow_Wipe_Other_Data => False,
         Policy                => (others => <>));

      --  Valid claim admitted and epoch advances 4 -> 5
      Node_Enrollment.Admit_Claim (Claim, Node, Inv, 4, NextE, Plan, PV, CV);
      pragma Assert (CV = Node_Enrollment.Claim_Admitted and then NextE = 5 and then Plan.System_Disk = 1);

      --  Replay of epoch 5 refused
      Node_Enrollment.Admit_Claim (Claim, Node, Inv, 5, NextE, Plan, PV, CV);
      pragma Assert (CV = Node_Enrollment.Claim_Refused_Epoch_Replay and then NextE = 5 and then not Plan.Has_System_Disk);

      --  Unsigned claim refused
      Claim.Signature_Verified := False;
      Node_Enrollment.Admit_Claim (Claim, Node, Inv, 4, NextE, Plan, PV, CV);
      pragma Assert (CV = Node_Enrollment.Claim_Refused_Unsigned);
      Claim.Signature_Verified := True;

      --  Wrong hardware ID refused
      Claim.Hardware_ID := Node_B_HW;
      Node_Enrollment.Admit_Claim (Claim, Node, Inv, 4, NextE, Plan, PV, CV);
      pragma Assert (CV = Node_Enrollment.Claim_Refused_Wrong_Hardware);
      Claim.Hardware_ID := Node_A_HW;

      --  Explicit disk pin over State_Other_Data requires exact identity + explicit Allow_Wipe_Other_Data
      Inv.Disks (1).State := Disk_Policy.State_Other_Data;
      Claim.Use_Explicit_Disk_Pin := True;
      Claim.Pinned_System_Disk    := Inv.Disks (1);
      Claim.Allow_Wipe_Other_Data := False;
      Node_Enrollment.Admit_Claim (Claim, Node, Inv, 4, NextE, Plan, PV, CV);
      pragma Assert (CV = Node_Enrollment.Claim_Refused_Other_Data_Unconfirmed);

      Claim.Allow_Wipe_Other_Data := True;
      Node_Enrollment.Admit_Claim (Claim, Node, Inv, 4, NextE, Plan, PV, CV);
      pragma Assert (CV = Node_Enrollment.Claim_Admitted and then Plan.System_Disk = 1);

      --  1-char serial mismatch refuses pinned install!
      Claim.Pinned_System_Disk.Serial := Disk_Policy.Make_Text ("QEMU-DISK-2");
      Node_Enrollment.Admit_Claim (Claim, Node, Inv, 4, NextE, Plan, PV, CV);
      pragma Assert (CV = Node_Enrollment.Claim_Refused_Pinned_Disk_Mismatch and then not Plan.Has_System_Disk);
   end Test_Unified_Enrollment_And_Claim_Gate;

   procedure Test_Provisioning_Codec_Roundtrip is
      Hello_CCL : constant String :=
        "(node-hello v1" & ASCII.LF &
        "  (hardware-id """ & Node_A_HW & """)" & ASCII.LF &
        "  (tpm2-ek """ & EK_Known & """)" & ASCII.LF &
        "  (tpm2-quote true)" & ASCII.LF &
        "  (secure-boot true)" & ASCII.LF &
        "  (disk (number 0) (bus ufs) (state blank) (removable false) (block-bytes 4096) (blocks 33554432) (model ""WD UFS"") (serial ""UFS-1"")))" & ASCII.LF;
      Hello  : Provisioning_Codec.Node_Hello;
      St     : Provisioning_Codec.Codec_Status;
      Claim  : Node_Enrollment.Machine_Claim;
      Parsed : Node_Enrollment.Machine_Claim;
      Buf    : String (1 .. 4096);
      Len    : Natural;
      OK     : Boolean;
      SAS    : constant Provisioning_Codec.SAS_Code :=
        Provisioning_Codec.Format_SAS ([for I in 0 .. 31 => Unsigned_8 (I)]);
   begin
      Provisioning_Codec.Parse_Node_Hello (Hello_CCL, Hello, St);
      pragma Assert (St = Provisioning_Codec.Codec_Valid);
      pragma Assert (Hello.Identity.Hardware_ID = Node_A_HW);
      pragma Assert (Hello.Identity.Has_TPM2_EK and then Hello.Identity.Secure_Boot_Enabled);
      pragma Assert (Hello.Inventory.Count = 1 and then Hello.Inventory.Disks (1).Bus = Disk_Policy.Bus_UFS);

      Claim :=
        (Hardware_ID           => Node_A_HW,
         Provision_Epoch       => 7,
         Signature_Verified    => True,
         Require_Secure_Boot   => True,
         Target_Generation     => 1,
         Storehouse_URL        => Disk_Policy.Make_Text ("https://storehouse.lan/cubit"),
         Use_Explicit_Disk_Pin => True,
         Pinned_System_Disk    => Hello.Inventory.Disks (1),
         Allow_Wipe_Other_Data => False,
         Policy                => (others => <>));
      Provisioning_Codec.Format_Machine_Claim (Claim, Buf, Len, OK);
      pragma Assert (OK and then Len > 0);
      Provisioning_Codec.Parse_Machine_Claim (Buf (1 .. Len), Parsed, St);
      pragma Assert (St = Provisioning_Codec.Codec_Valid);
      pragma Assert (not Parsed.Signature_Verified);
      pragma Assert (Parsed.Provision_Epoch = 7 and then Parsed.Use_Explicit_Disk_Pin);
      pragma Assert (Disk_Policy.Identity_Matches (Parsed.Pinned_System_Disk, Hello.Inventory.Disks (1)));
      pragma Assert (SAS (5) = '-');
      --  Every 5-bit value 0 .. 31 must map to a distinct SAS symbol (no collisions).
      declare
         Seen : array (Character) of Boolean := [others => False];
         D    : Provisioning_Codec.Digest_32 := [others => 0];
         C    : Character;
      begin
         for V in Unsigned_8 range 0 .. 31 loop
            D (0) := V;
            C := Provisioning_Codec.Format_SAS (D) (1);
            pragma Assert (not Seen (C));
            Seen (C) := True;
         end loop;
      end;
   end Test_Provisioning_Codec_Roundtrip;

begin
   Test_IdeaPad_Topology;
   Test_Enterprise_Server_Topology;
   Test_Non_Blank_Safety_Refusal;
   Test_Parser_Rejections;
   Test_Unified_Enrollment_And_Claim_Gate;
   Test_Provisioning_Codec_Roundtrip;
   Ada.Text_IO.Put_Line ("BOOT-001.4 provisioning hosted unit tests: PASS");
end Test_Provisioning;
