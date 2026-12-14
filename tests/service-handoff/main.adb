------------------------------------------------------------------------------
--  Hosted unit tests for Service_Handoff_ABI & FS_Handoff_ABI (HOTSWAP-001.3)
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with Service_Handoff_ABI;
with FS_Handoff_ABI;

procedure Main is
   package SHA renames Service_Handoff_ABI;
   package FHA renames FS_Handoff_ABI;

   use type SHA.Decode_Status, SHA.Handoff_Phase;
   use type FHA.Volume_Meta, FHA.Handle_Meta, FHA.Handle_Record,
            FHA.Gone_Record, FHA.Orphan_Record, FHA.Lock_Record;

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

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("ALL HOTSWAP-001.3 SERVICE HANDOFF ABI TESTS PASSED.");
   else
      Ada.Text_IO.Put_Line ("HOTSWAP-001.3 SERVICE HANDOFF ABI TESTS FAILED:" & Failures'Image);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Main;
