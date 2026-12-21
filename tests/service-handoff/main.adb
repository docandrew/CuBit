------------------------------------------------------------------------------
--  Hosted unit tests for Service_Handoff_ABI & FS_Handoff_ABI (HOTSWAP-001.3)
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with Service_Handoff_ABI;
with FS_Handoff_ABI;
with Desktop_Handoff_ABI;
with Secrets_Handoff_ABI;
with Net_Handoff_ABI;
with Root_Handoff_ABI;
with Wifi_Handoff_ABI;

procedure Main is
   package SHA renames Service_Handoff_ABI;
   package FHA renames FS_Handoff_ABI;
   package DHA renames Desktop_Handoff_ABI;

   use type SHA.Decode_Status, SHA.Handoff_Phase;
   use type FHA.Volume_Meta, FHA.Handle_Meta, FHA.Handle_Record,
            FHA.Gone_Record, FHA.Orphan_Record, FHA.Lock_Record;
   use type DHA.Display_Meta, DHA.Window_Record;

   Failures : Natural := 0;

   procedure Check (Cond : Boolean; Label : String) is
   begin
      if Cond then
         Ada.Text_IO.Put_Line ("  PASS: " & Label);
      else
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("  FAIL: " & Label);
      end if;
   end Check;

   Buf : SHA.Byte_Buffer (0 .. 4095) := [others => 0];
   Hdr_In, Hdr_Out : SHA.Capsule_Header;
   Dir_Out : SHA.Section_Directory;
   Status : SHA.Decode_Status;
begin
   Ada.Text_IO.Put_Line ("Running HOTSWAP-001.3 Service_Handoff_ABI & FS_Handoff_ABI tests...");

   --  1. Header & Directory encode/decode round-trip
   declare
      Sec_Vol_Off : constant Unsigned_64 := 256;
      Sec_Hdl_Off : constant Unsigned_64 := 512;
      Sec_Lck_Off : constant Unsigned_64 := 768;
      Total       : constant Unsigned_64 := 1024;
   begin
      Hdr_In :=
        (Magic         => SHA.Capsule_Magic,
         ABI_Major_Ver => SHA.ABI_Major,
         ABI_Minor_Ver => SHA.ABI_Minor,
         Service_Kind  => SHA.Service_Filesystem,
         Digest_Alg    => SHA.Digest_Alg_SHA384,
         Flags         => 0,
         Generation    => 42,
         Total_Bytes   => Total,
         Section_Count => 3,
         Dir_Offset    => SHA.Header_Bytes,
         Source_PID    => 7,
         Timestamp_Ms  => 123_456,
         Digest        => [for I in SHA.Digest_Index => Unsigned_8 (I + 1)]);
      SHA.Encode_Header (Buf, Hdr_In);
      SHA.Encode_Section_Entry
        (Buf, 0,
         (Kind => FHA.Sec_FS_Volumes, Version => FHA.Section_Version_V1,
          Flags => SHA.Section_Flag_Mandatory, Offset => Sec_Vol_Off, Length => 96));
      SHA.Encode_Section_Entry
        (Buf, 1,
         (Kind => FHA.Sec_FS_Handles, Version => FHA.Section_Version_V1,
          Flags => SHA.Section_Flag_Mandatory, Offset => Sec_Hdl_Off, Length => 80));
      SHA.Encode_Section_Entry
        (Buf, 2,
         (Kind => FHA.Sec_FS_Locks, Version => FHA.Section_Version_V1,
          Flags => SHA.Section_Flag_Mandatory, Offset => Sec_Lck_Off, Length => 48));

      SHA.Decode_Header (Buf, Hdr_Out, Status);
      Check (Status = SHA.Status_OK and then Hdr_Out.Generation = 42
             and then Hdr_Out.Section_Count = 3
             and then SHA.Digests_Equal (Hdr_In.Digest, Hdr_Out.Digest),
             "header round-trip & constant-time digest equality");

      SHA.Decode_And_Validate_Directory (Buf, Hdr_Out, Dir_Out, Status);
      Check (Status = SHA.Status_OK
             and then Dir_Out (0).Kind = FHA.Sec_FS_Volumes
             and then Dir_Out (1).Kind = FHA.Sec_FS_Handles
             and then Dir_Out (2).Kind = FHA.Sec_FS_Locks,
             "non-overlapping 8-byte-aligned section directory accepted");

      --  Tamper 1 bit in digest -> Digests_Equal returns False
      Hdr_Out.Digest (47) := Hdr_Out.Digest (47) xor 1;
      Check (not SHA.Digests_Equal (Hdr_In.Digest, Hdr_Out.Digest),
             "1-bit digest tamper rejected");

      --  Non-zero reserved byte -> refused
      Buf (120) := 16#FF#;
      SHA.Decode_Header (Buf, Hdr_Out, Status);
      Check (Status = SHA.Status_Nonzero_Reserved,
             "non-zero reserved header byte refused");
      Buf (120) := 0;

      --  Overlapping sections -> refused
      SHA.Encode_Section_Entry
        (Buf, 1,
         (Kind => FHA.Sec_FS_Handles, Version => FHA.Section_Version_V1,
          Flags => SHA.Section_Flag_Mandatory, Offset => Sec_Vol_Off + 16, Length => 80));
      SHA.Decode_Header (Buf, Hdr_Out, Status);
      SHA.Decode_And_Validate_Directory (Buf, Hdr_Out, Dir_Out, Status);
      Check (Status = SHA.Status_Section_Overlap,
             "overlapping sections refused");

      --  Unaligned section -> refused
      SHA.Encode_Section_Entry
        (Buf, 1,
         (Kind => FHA.Sec_FS_Handles, Version => FHA.Section_Version_V1,
          Flags => SHA.Section_Flag_Mandatory, Offset => Sec_Hdl_Off + 4, Length => 80));
      SHA.Decode_And_Validate_Directory (Buf, Hdr_Out, Dir_Out, Status);
      Check (Status = SHA.Status_Section_Unaligned,
             "unaligned section offset refused");
   end;

   --  2. Volume, Handle, Gone, Orphan, and Lock codecs
   declare
      VM_In, VM_Out : FHA.Volume_Meta;
      VR_In, VR_Out : FHA.Volume_Record;
      HM_In, HM_Out : FHA.Handle_Meta;
      HR_In, HR_Out : FHA.Handle_Record;
      GR_In, GR_Out : FHA.Gone_Record;
      OR_In, OR_Out : FHA.Orphan_Record;
      LR_In, LR_Out : FHA.Lock_Record;
      OK : Boolean;
   begin
      VM_In := (Volume_Count => 2, System_Volume => 1, System_Rank => 3,
                Default_Write_Volume => 1, Endpoint_Count => 2);
      FHA.Encode_Volume_Meta (Buf, 256, VM_In);
      FHA.Decode_Volume_Meta (Buf, 256, VM_Out, OK);
      Check (OK and then VM_Out = VM_In, "Volume_Meta round-trip");

      VR_In.Volume_Index := 1;
      VR_In.Name_Length := 6;
      VR_In.Name (1 .. 6) := "nvme:0";
      VR_In.Transfer_Pages := 128;
      VR_In.Ready_Role := 2;
      VR_In.Flags := FHA.Vol_Flag_Has_Endpoint or FHA.Vol_Flag_Admitted;
      VR_In.Endpoint_Slot := 1;
      FHA.Encode_Volume_Record (Buf, 272, VR_In);
      FHA.Decode_Volume_Record (Buf, 272, VR_Out, OK);
      Check (OK and then VR_Out.Volume_Index = 1
             and then VR_Out.Name (1 .. VR_Out.Name_Length) = "nvme:0"
             and then VR_Out.Endpoint_Slot = 1,
             "Volume_Record round-trip");

      HM_In := (Handle_Count => 1, Plain_Cursor => 65, Version_Clock => 999);
      FHA.Encode_Handle_Meta (Buf, 512, HM_In);
      FHA.Decode_Handle_Meta (Buf, 512, HM_Out, OK);
      Check (OK and then HM_Out = HM_In, "Handle_Meta round-trip");

      HR_In :=
        (Slot => 64, Generation => 3, Filesystem_Kind => FHA.FS_Kind_EXT2,
         Object_Kind => FHA.Obj_Kind_File, Open_Rights => 3,
         Flags => FHA.Handle_Flag_Active, Volume_Index => 1,
         Inode_Num => 42, CPIO_File_Idx => 0, Offset => 8192, Owner_PID => 19);
      FHA.Encode_Handle_Record (Buf, 536, HR_In);
      FHA.Decode_Handle_Record (Buf, 536, HR_Out, OK);
      Check (OK and then HR_Out = HR_In, "Handle_Record round-trip");

      GR_In := (Slot => 65, Generation => 2, Owner_PID => 19, Reason => 1);
      FHA.Encode_Gone_Record (Buf, 600, GR_In);
      FHA.Decode_Gone_Record (Buf, 600, GR_Out, OK);
      Check (OK and then GR_Out = GR_In, "Gone_Record round-trip");

      OR_In := (Volume_Index => 1, Inode_Num => 77);
      FHA.Encode_Orphan_Record (Buf, 632, OR_In);
      FHA.Decode_Orphan_Record (Buf, 632, OR_Out, OK);
      Check (OK and then OR_Out = OR_In, "Orphan_Record round-trip");

      LR_In := (Slot => 64, Object_Key => 16#0001_0000_002A#, Mode => FHA.Lock_Mode_Exclusive);
      FHA.Encode_Lock_Record (Buf, 768, LR_In);
      FHA.Decode_Lock_Record (Buf, 768, LR_Out, OK);
      Check (OK and then LR_Out = LR_In, "Lock_Record round-trip");
   end;

   --  3. flock(2) consistency verifier
   declare
      Good_Shared : constant FHA.Lock_Record_Array (1 .. 2) :=
        [1 => (Slot => 64, Object_Key => 100, Mode => FHA.Lock_Mode_Shared),
         2 => (Slot => 65, Object_Key => 100, Mode => FHA.Lock_Mode_Shared)];
      Bad_Conflict : constant FHA.Lock_Record_Array (1 .. 2) :=
        [1 => (Slot => 64, Object_Key => 100, Mode => FHA.Lock_Mode_Shared),
         2 => (Slot => 65, Object_Key => 100, Mode => FHA.Lock_Mode_Exclusive)];
      Bad_Dup_Slot : constant FHA.Lock_Record_Array (1 .. 2) :=
        [1 => (Slot => 64, Object_Key => 100, Mode => FHA.Lock_Mode_Shared),
         2 => (Slot => 64, Object_Key => 200, Mode => FHA.Lock_Mode_Shared)];
   begin
      Check (FHA.Locks_Consistent (Good_Shared), "two shared locks on same file allowed");
      Check (not FHA.Locks_Consistent (Bad_Conflict), "shared + exclusive on same file rejected");
      Check (not FHA.Locks_Consistent (Bad_Dup_Slot), "duplicate lock slot rejected");
   end;

   --  4. NVMe state codec & hardware identity matching
   declare
      NV_In, NV_Out, NV_Other : FHA.NVMe_State_Record;
      OK : Boolean;
   begin
      NV_In.BAR0_Phys := 16#FEBF_0000#;
      NV_In.DMA_Phys := 16#0200_0000#;
      NV_In.NS_Block_Count := 262_144;
      NV_In.NS_Sector_Size := 4096;
      NV_In.Max_Transfer_Bytes := 524_288;
      NV_In.Flags := FHA.NVMe_Flag_Use_Interrupts or FHA.NVMe_Flag_IOMMU_Bound;
      NV_In.PCI_Bus := 0;
      NV_In.PCI_Device := 4;
      NV_In.PCI_Function := 0;
      NV_In.Controller_Generation := 3;
      NV_In.Model_Length := 14;
      NV_In.Model (1 .. 14) := "QEMU NVMe Ctrl";
      NV_In.Serial_Length := 10;
      NV_In.Serial (1 .. 10) := "CUBITNVME0";

      FHA.Encode_NVMe_State (Buf, 1024, NV_In);
      FHA.Decode_NVMe_State (Buf, 1024, NV_Out, OK);
      Check (OK and then FHA.NVMe_Identity_Matches (NV_In, NV_Out)
             and then NV_Out.Model (1 .. NV_Out.Model_Length) = "QEMU NVMe Ctrl"
             and then NV_Out.Serial (1 .. NV_Out.Serial_Length) = "CUBITNVME0",
             "NVMe_State_Record round-trip & identity match");

      NV_Other := NV_Out;
      NV_Other.NS_Block_Count := 131_072;
      Check (not FHA.NVMe_Identity_Matches (NV_In, NV_Other),
             "mismatched NVMe namespace geometry refused");
   end;

   --  5. Handoff Lifecycle FSM (Quiesce -> Rollback -> Quiesce -> Commit terminal)
   declare
      Phase : SHA.Handoff_Phase := SHA.Phase_Running;
      OK : Boolean;
   begin
      Check (SHA.Admits_Mutations (Phase), "Running admits mutations");
      SHA.Enter_Quiesced_Standby (Phase, OK);
      Check (OK and then Phase = SHA.Phase_Quiesced_Standby
             and then not SHA.Admits_Mutations (Phase),
             "Quiesced_Standby blocks mutations");
      SHA.Resume_From_Standby (Phase, OK);
      Check (OK and then Phase = SHA.Phase_Running
             and then SHA.Admits_Mutations (Phase),
             "Rollback resumes Running cleanly");
      SHA.Enter_Quiesced_Standby (Phase, OK);
      Check (OK, "second quiesce succeeds");
      SHA.Commit_Cutover (Phase, OK);
      Check (OK and then Phase = SHA.Phase_Committed
             and then not SHA.Admits_Mutations (Phase),
             "Commit enters terminal Committed state");
      SHA.Resume_From_Standby (Phase, OK);
      Check (not OK and then Phase = SHA.Phase_Committed,
             "Committed cannot be resumed");
   end;

   --  6. HOTSWAP-001.4 Desktop_Handoff_ABI codecs & Window_Tree_Consistent
   declare
      DM_In, DM_Out : DHA.Display_Meta;
      W1, W2, W_Out : DHA.Window_Record;
      OK : Boolean;
   begin
      DM_In :=
        (Next_Surface_Id  => 10,
         Focus_Surface_Id => 2,
         Shell_Surface_Id => 1,
         Screen_Width     => 1920,
         Screen_Height    => 1080,
         Scale_Percent    => 125,
         Theme_Mode       => 0,
         Pointer_X        => 640,
         Pointer_Y        => 480,
         Window_Count     => 2,
         ZOrder_Count     => 2,
         Security_Flags   => DHA.Sec_Flag_Domain_Borders or DHA.Sec_Flag_Capture_Redaction);
      DHA.Encode_Display_Meta (Buf, 2048, DM_In);
      DHA.Decode_Display_Meta (Buf, 2048, DM_Out, OK);
      Check (OK and then DM_Out = DM_In, "Desktop Display_Meta round-trip");

      W1.Surface_Id := 1;
      W1.Owner_PID := 11;
      W1.Owner_Domain := 0;
      W1.X := 40;
      W1.Y := 60;
      W1.W := 900;
      W1.H := 600;
      W1.State_Flags := DHA.Win_Flag_Publication or DHA.Win_Flag_Buffer_Attached;
      W1.Title_Length := 11;
      W1.Title (1 .. 11) := "CCL Console";
      W1.Identity_Length := 21;
      W1.App_Identity (1 .. 21) := "com.cubit.ccl-console";

      W2 := W1;
      W2.Surface_Id := 2;
      W2.Owner_PID := 12;
      W2.Owner_Domain := 7;
      W2.Title_Length := 8;
      W2.Title (1 .. 8) := "Settings";

      DHA.Encode_Window_Record (Buf, 2112, W1);
      DHA.Decode_Window_Record (Buf, 2112, W_Out, OK);
      Check (OK and then W_Out = W1, "Desktop Window_Record round-trip");

      declare
         Wins    : constant DHA.Window_Array (1 .. 2) := [1 => W1, 2 => W2];
         Good_Z  : constant DHA.ZOrder_Array (1 .. 2) := [1 => 1, 2 => 2];
         Bad_Dup : constant DHA.ZOrder_Array (1 .. 2) := [1 => 2, 2 => 2];
         Bad_Ref : constant DHA.ZOrder_Array (1 .. 2) := [1 => 1, 2 => 99];
         Min_W2  : DHA.Window_Record := W2;
      begin
         Check (DHA.Window_Tree_Consistent (DM_In, Wins, Good_Z),
                "consistent window tree + Z-order + focus accepted");
         Check (not DHA.Window_Tree_Consistent (DM_In, Wins, Bad_Dup),
                "duplicate Z-order entry rejected");
         Check (not DHA.Window_Tree_Consistent (DM_In, Wins, Bad_Ref),
                "dangling Z-order window ID rejected");
         Min_W2.State_Flags := Min_W2.State_Flags or DHA.Win_Flag_Minimized;
         Check (not DHA.Window_Tree_Consistent (DM_In, [1 => W1, 2 => Min_W2], Good_Z),
                "minimized focused window rejected");
      end;
   end;

   --  7. HOTSWAP-001.5 Secrets_Handoff_ABI codecs & encrypted-at-rest-only invariants
   declare
      package SECA renames Secrets_Handoff_ABI;
      use type SECA.Vault_Meta;
      Buf   : SHA.Byte_Buffer (0 .. 511) := [others => 0];
      VM_In : constant SECA.Vault_Meta :=
        (Flags            => SECA.Vault_Flag_At_Rest_Only or SECA.Vault_Flag_TPM2_Policy,
         Cipher_Alg       => SECA.Cipher_AES_256_GCM,
         KDF_Alg          => SECA.KDF_PBKDF2_HMAC_SHA384,
         Entry_Count      => 12,
         Grant_Count      => 1,
         Session_Epoch    => 7,
         Vault_Generation => 42,
         Flush_Time_Ms    => 12345,
         Vault_Digest_Lo  => 16#CAFE_BABE_1234_5678#);
      VM_Out : SECA.Vault_Meta;
      G_In   : SECA.Grant_Record := (Holder_Role => 42, Flags => 1, Name_Length => 17, others => <>);
      G_Out  : SECA.Grant_Record;
      OK     : Boolean;
   begin
      G_In.Name (1 .. 17) := "anthropic-api-key";
      SECA.Encode_Vault_Meta (Buf, 0, VM_In);
      SECA.Decode_Vault_Meta (Buf, 0, VM_Out, OK);
      Check (OK and then VM_Out = VM_In, "Secrets Vault_Meta encrypted-at-rest round-trip");

      SECA.Encode_Grant_Record (Buf, 160, G_In);
      SECA.Decode_Grant_Record (Buf, 160, G_Out, OK);
      Check (OK and then G_Out.Holder_Role = 42 and then G_Out.Name (1 .. 17) = "anthropic-api-key",
             "Secrets Grant_Record round-trip");

      Check (SECA.Vault_Handoff_Safe (VM_In, [1 => G_In]),
             "encrypted-at-rest-only secrets handoff accepted");
      Check (not SECA.Is_Allowed_Section_Kind (16#0402#),
             "key-material section kind 0x0402 permanently disallowed");
      declare
         Bad_Unlocked : SECA.Vault_Meta := VM_In;
         Bad_No_AtRest : SECA.Vault_Meta := VM_In;
      begin
         Bad_Unlocked.Flags := SECA.Vault_Flag_At_Rest_Only or SECA.Vault_Flag_Forbidden_Unlocked;
         Check (not SECA.Vault_Handoff_Safe (Bad_Unlocked, [1 => G_In]),
                "unlocked flag in secrets handoff rejected fail-closed");
         SECA.Encode_Vault_Meta (Buf, 0, Bad_Unlocked);
         SECA.Decode_Vault_Meta (Buf, 0, VM_Out, OK);
         Check (not OK, "Decode_Vault_Meta rejects unlocked flag fail-closed");

         Bad_No_AtRest.Flags := SECA.Vault_Flag_TPM2_Policy;
         Check (not SECA.Vault_Handoff_Safe (Bad_No_AtRest, [1 => G_In]),
                "missing At_Rest_Only flag rejected fail-closed");
      end;
   end;

   --  8. HOTSWAP-001.5 Net_Handoff_ABI codecs & network invariants
   declare
      package NA renames Net_Handoff_ABI;
      use type NA.Route_Record, NA.TLS_Policy_State;
      Buf    : SHA.Byte_Buffer (0 .. 511) := [others => 0];
      If_In  : NA.Interface_Record :=
        (If_Id => 1, Flags => NA.If_Flag_Link_Up or NA.If_Flag_DHCP,
         MTU => 1500, Prefix_Len => 24, MAC => [16#52#, 16#54#, 0, 16#12#, 16#34#, 16#56#],
         IPv4_Addr => 16#0A00_020F#, Gateway_IPv4 => 16#0A00_0202#,
         DNS_Primary => 16#0A00_0203#, DNS_Secondary => 16#0101_0101#,
         Lease_Expiry_S => 3600, Name_Length => 4, others => <>);
      If_Out : NA.Interface_Record;
      Rt_In  : constant NA.Route_Record :=
        (Dest_IPv4 => 0, Prefix_Len => 0, Metric => 10, Next_Hop => 16#0A00_0202#, If_Id => 1, Flags => 1);
      Rt_Out : NA.Route_Record;
      TLS_In : constant NA.TLS_Policy_State :=
        (Policy_Flags => NA.TLS_Flag_FIPS_Only or NA.TLS_Flag_MLKEM_Hybrid,
         Root_CA_Count => 142, Active_Scope_Count => 3, Active_Conn_Count => 2,
         Bundle_Epoch => 5, Bundle_SHA256 => [others => 16#AB#]);
      TLS_Out : NA.TLS_Policy_State;
      OK      : Boolean;
   begin
      If_In.Name (1 .. 4) := "eth0";
      NA.Encode_Interface (Buf, 0, If_In);
      NA.Decode_Interface (Buf, 0, If_Out, OK);
      Check (OK and then If_Out.If_Id = 1 and then If_Out.Name (1 .. 4) = "eth0",
             "Net Interface_Record round-trip");

      NA.Encode_Route (Buf, 96, Rt_In);
      NA.Decode_Route (Buf, 96, Rt_Out, OK);
      Check (OK and then Rt_Out = Rt_In, "Net Route_Record round-trip");

      NA.Encode_TLS_Policy (Buf, 160, TLS_In);
      NA.Decode_TLS_Policy (Buf, 160, TLS_Out, OK);
      Check (OK and then TLS_Out = TLS_In, "Net TLS_Policy_State round-trip");

      Check (NA.Network_State_Consistent ([1 => If_In], [1 => Rt_In]),
             "consistent interface + default route accepted");
      declare
         Bad_Rt : NA.Route_Record := Rt_In;
      begin
         Bad_Rt.If_Id := 99;
         Check (not NA.Network_State_Consistent ([1 => If_In], [1 => Bad_Rt]),
                "route referencing unknown interface rejected");
      end;
   end;

   --  9. HOTSWAP-001.6 Root_Handoff_ABI codecs & procmgr/devmgr invariants
   declare
      package RA renames Root_Handoff_ABI;
      use type RA.Procmgr_Meta, RA.Role_Record;
      Buf  : SHA.Byte_Buffer (0 .. 511) := [others => 0];
      PM_I : constant RA.Procmgr_Meta :=
        (Active_Generation => 3, Process_Count => 2, Role_Count => 1,
         Plan_Entry_Count => 8, Policy_Flags => RA.Policy_Flag_Secure_Boot_On,
         Domain_Count => 2, Uptime_Ms => 99999);
      PM_O : RA.Procmgr_Meta;
      P1   : RA.Process_Record := (PID => 100, Domain_Id => 1, Plan_Index => 1, Flags => 1, Identity_Length => 15, others => <>);
      P2   : RA.Process_Record := (PID => 101, Domain_Id => 1, Plan_Index => 2, Flags => 1, Identity_Length => 17, others => <>);
      P_O  : RA.Process_Record;
      R1   : constant RA.Role_Record := (Role_Id => 5, Flags => 0, PID => 100);
      R_O  : RA.Role_Record;
      B1   : RA.Device_Binding_Record :=
        (PCI_Bus => 0, PCI_Slot => 4, PCI_Func => 0, Interrupt_Mode => 2,
         Ordinal => 0, Flags => 1, Driver_PID => 101, BAR0_Phys => 16#FE00_0000#,
         Name_Length => 8, others => <>);
      B_O  : RA.Device_Binding_Record;
      OK   : Boolean;
   begin
      P1.Identity (1 .. 15) := "com.cubit.clock";
      P2.Identity (1 .. 17) := "com.cubit.desktop";
      B1.Driver_Name (1 .. 8) := "nvme.drv";
      RA.Encode_Procmgr_Meta (Buf, 0, PM_I);
      RA.Decode_Procmgr_Meta (Buf, 0, PM_O, OK);
      Check (OK and then PM_O = PM_I, "Root Procmgr_Meta round-trip");
      RA.Encode_Process_Record (Buf, 64, P1);
      RA.Decode_Process_Record (Buf, 64, P_O, OK);
      Check (OK and then P_O.PID = 100 and then P_O.Identity (1 .. 15) = "com.cubit.clock",
             "Root Process_Record round-trip");
      RA.Encode_Role_Record (Buf, 192, R1);
      RA.Decode_Role_Record (Buf, 192, R_O, OK);
      Check (OK and then R_O = R1, "Root Role_Record round-trip");
      RA.Encode_Device_Binding (Buf, 224, B1);
      RA.Decode_Device_Binding (Buf, 224, B_O, OK);
      Check (OK and then B_O.Driver_PID = 101 and then B_O.Driver_Name (1 .. 8) = "nvme.drv",
             "Root Device_Binding_Record round-trip");

      Check (RA.Procmgr_State_Consistent (PM_I, [1 => P1, 2 => P2], [1 => R1]),
             "consistent procmgr process + role table accepted");
      Check (not RA.Procmgr_State_Consistent (PM_I, [1 => P1, 2 => P1], [1 => R1]),
             "duplicate PID in procmgr handoff rejected");
      Check (RA.Devmgr_Bindings_Consistent ([1 => B1]),
             "unique PCI BDF binding accepted");
      Check (not RA.Devmgr_Bindings_Consistent ([1 => B1, 2 => B1]),
             "duplicate PCI BDF binding rejected");
   end;

   --  10. Wifi_Handoff_ABI codecs & invariants (wifi.svc live hot-swap)
   declare
      package WHA renames Wifi_Handoff_ABI;
      use type WHA.Wifi_State_Record, WHA.Penalty_Record;
      Buf   : SHA.Byte_Buffer (0 .. 255) := [others => 0];
      St_In : WHA.Wifi_State_Record :=
        (Desired => True, Was_Connected => True, Backoffs => 2, SSID_Len => 7, others => <>);
      St_O  : WHA.Wifi_State_Record;
      P_In  : constant WHA.Penalty_Record :=
        (BSSID => [16#AA#, 16#BB#, 16#CC#, 16#11#, 16#22#, 16#33#], Remaining_Ms => 15_000);
      P_O   : WHA.Penalty_Record;
      OK    : Boolean;
   begin
      St_In.SSID (1 .. 7) := [116, 97, 116, 111, 110, 107, 97];
      WHA.Encode_State (Buf, 0, St_In);
      WHA.Decode_State (Buf, 0, St_O, OK);
      Check (OK and then St_O = St_In, "Wifi_Handoff_ABI state round-trip");

      WHA.Encode_Penalty (Buf, 64, P_In);
      WHA.Decode_Penalty (Buf, 64, P_O, OK);
      Check (OK and then P_O = P_In, "Wifi_Handoff_ABI penalty round-trip");

      --  Unknown flags or Was_Connected without Desired rejected fail-closed.
      Buf (0) := 16#FF#;
      WHA.Decode_State (Buf, 0, St_O, OK);
      Check (not OK, "Wifi_Handoff_ABI unknown flags rejected");

      WHA.Encode_State (Buf, 0, (Desired => False, Was_Connected => True, others => <>));
      WHA.Decode_State (Buf, 0, St_O, OK);
      Check (not OK, "Wifi_Handoff_ABI Was_Connected without Desired rejected");

      --  Zero or excessive cooldown rejected fail-closed.
      WHA.Encode_Penalty (Buf, 64, (BSSID => P_In.BSSID, Remaining_Ms => 0));
      WHA.Decode_Penalty (Buf, 64, P_O, OK);
      Check (not OK, "Wifi_Handoff_ABI zero penalty cooldown rejected");
   end;

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("ALL HOTSWAP-001.3 SERVICE HANDOFF ABI TESTS PASSED.");
   else
      Ada.Text_IO.Put_Line ("HOTSWAP-001.3 SERVICE HANDOFF ABI TESTS FAILED:" & Failures'Image);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Main;
