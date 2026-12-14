------------------------------------------------------------------------------
--  CuBit Hosted Tests: Kernel Handoff ABI & Upgrade Lifecycle State Machine
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit_Kernel_State_ABI;
with Kernel_Identity_ABI;
with Kernel_Signature_ABI;
with Kernel_Upgrade_State;

procedure Main is
   package ABI renames CuBit_Kernel_State_ABI;
   package KIA renames Kernel_Identity_ABI;
   package KSG renames Kernel_Signature_ABI;
   package KUS renames Kernel_Upgrade_State;
   use type ABI.Admission_Verdict;
   use type ABI.Continuation_Kind;
   use type ABI.Buddy_Run_V1;
   use type ABI.Cap_Slot_Wire;
   use type KIA.Kernel_Identity;
   use type KIA.Kernel_Version;
   use type KSG.Envelope_Verdict;
   use type KSG.Envelope_Header;
   use type KUS.Upgrade_Phase;
   use type KUS.Transition_Outcome;

   procedure Expect (Cond : Boolean; Label : String) is
   begin
      if not Cond then
         Put_Line ("kernel-handoff: FAIL " & Label);
         raise Program_Error with Label;
      end if;
      Put_Line ("kernel-handoff: " & Label & " PASS");
   end Expect;

   procedure Test_Header_And_Directory_Round_Trip is
      Buf : ABI.Byte_Buffer (0 .. 4095) := [others => 0];
      H_In, H_Out : ABI.Capsule_Header;
      Dir_Out : ABI.Section_Directory (1 .. ABI.Max_Sections);
      Sec_Total : Natural := 0;
      Verdict : ABI.Admission_Verdict;
      Found : Boolean;
      Found_Item : ABI.Section_Entry;
      S1 : constant ABI.Section_Entry :=
        (Kind         => ABI.Sec_Platform_Boot,
         Version      => ABI.Section_Version_V1,
         Flags        => ABI.Section_Flag_Mandatory,
         Byte_Offset  => ABI.Header_Bytes + 3 * ABI.Section_Entry_Bytes,
         Byte_Length  => 128,
         Record_Count => 1);
      S2 : constant ABI.Section_Entry :=
        (Kind         => ABI.Sec_Phys_Buddy,
         Version      => ABI.Section_Version_V1,
         Flags        => ABI.Section_Flag_Mandatory,
         Byte_Offset  => ABI.Header_Bytes + 3 * ABI.Section_Entry_Bytes + 128,
         Byte_Length  => 64,
         Record_Count => 2);
      --  Unknown OPTIONAL section must be accepted for forward compatibility.
      S3 : constant ABI.Section_Entry :=
        (Kind         => 16#7777#,
         Version      => 9,
         Flags        => 0,
         Byte_Offset  => ABI.Header_Bytes + 3 * ABI.Section_Entry_Bytes + 192,
         Byte_Length  => 32,
         Record_Count => 4);
   begin
      H_In.Mode                  := ABI.Mode_Hot_Swap;
      H_In.Digest_Alg            := ABI.Digest_Alg_SHA384;
      H_In.Section_Count         := 3;
      H_In.Dir_Offset            := ABI.Header_Bytes;
      H_In.Total_Bytes           := ABI.Header_Bytes + 3 * ABI.Section_Entry_Bytes + 224;
      H_In.Swap_Generation       := 42;
      H_In.Old_Kernel_Phys_Base  := 16#0010_0000#;
      H_In.Old_Kernel_Bytes      := 16#0080_0000#;
      H_In.New_Kernel_Phys_Base  := 16#0400_0000#;
      H_In.New_Kernel_Bytes      := 16#0080_0000#;
      H_In.New_Kernel_Phys_Delta := 16#03F0_0000#;
      H_In.Trampoline_Code_Phys  := 16#0200_0000#;
      H_In.Trampoline_Data_Phys  := 16#0200_1000#;
      H_In.Abort_Back_Entry_Virt := 16#FFFF_FFFF_8012_3456#;
      H_In.Abort_Back_CR3        := 16#0020_0000#;
      H_In.Abort_Back_RSP        := 16#FFFF_8000_00FF_FFE0#;
      H_In.Capsule_Dir_Phys      := 16#0300_0000#;
      H_In.Capsule_Page_Count    := 8;
      for I in ABI.Digest_Index loop
         H_In.Digest (I) := Unsigned_8 ((I * 7 + 3) mod 256);
      end loop;

      ABI.Encode_Header (H_In, Buf);
      ABI.Encode_Section_Entry (S1, Buf, ABI.Header_Bytes);
      ABI.Encode_Section_Entry (S2, Buf, ABI.Header_Bytes + ABI.Section_Entry_Bytes);
      ABI.Encode_Section_Entry (S3, Buf, ABI.Header_Bytes + 2 * ABI.Section_Entry_Bytes);

      ABI.Admit_Capsule_Structure (Buf, H_Out, Dir_Out, Sec_Total, Verdict);
      Expect (Verdict = ABI.Admitted and then Sec_Total = 3,
              "capsule header + directory + optional unknown section admitted");
      Expect (H_Out.Swap_Generation = 42
              and then H_Out.New_Kernel_Phys_Delta = 16#03F0_0000#
              and then H_Out.Abort_Back_Entry_Virt = 16#FFFF_FFFF_8012_3456#
              and then ABI.Digests_Equal (H_In.Digest, H_Out.Digest),
              "header fields and digest round-trip exact");

      ABI.Find_Section (Dir_Out, Sec_Total, ABI.Sec_Phys_Buddy, Found, Found_Item);
      Expect (Found and then Found_Item.Byte_Length = 64 and then Found_Item.Record_Count = 2,
              "Find_Section locates SEC_PHYS_BUDDY");

      ABI.Find_Section (Dir_Out, Sec_Total, ABI.Sec_VM_Objects, Found, Found_Item);
      Expect (not Found, "Find_Section reports absent section");

      --  Constant-time digest mismatch check
      H_Out.Digest (47) := H_Out.Digest (47) xor 1;
      Expect (not ABI.Digests_Equal (H_In.Digest, H_Out.Digest),
              "Digests_Equal detects single-bit flip");
   end Test_Header_And_Directory_Round_Trip;

   procedure Test_Adversarial_Capsule_Admissions is
      Short_Buf : constant ABI.Byte_Buffer (0 .. 63) := [others => 0];
      Buf       : ABI.Byte_Buffer (0 .. 1023) := [others => 0];
      H         : ABI.Capsule_Header;
      H_Out     : ABI.Capsule_Header;
      Dir_Out   : ABI.Section_Directory (1 .. ABI.Max_Sections);
      Sec_Total : Natural;
      Verdict   : ABI.Admission_Verdict;
   begin
      ABI.Admit_Capsule_Structure (Short_Buf, H_Out, Dir_Out, Sec_Total, Verdict);
      Expect (Verdict = ABI.Buffer_Too_Short, "reject truncated buffer");

      --  Bad magic
      H := (others => <>);
      H.Magic := 16#DEAD_BEEF#;
      ABI.Encode_Header (H, Buf);
      ABI.Admit_Capsule_Structure (Buf, H_Out, Dir_Out, Sec_Total, Verdict);
      Expect (Verdict = ABI.Bad_Magic, "reject bad magic");

      --  Unsupported ABI major
      H := (others => <>);
      H.ABI_Major_Ver := 99;
      ABI.Encode_Header (H, Buf);
      ABI.Admit_Capsule_Structure (Buf, H_Out, Dir_Out, Sec_Total, Verdict);
      Expect (Verdict = ABI.Unsupported_ABI_Major, "reject unsupported ABI major");

      --  Unsupported mode
      H := (others => <>);
      H.Mode := 7;
      ABI.Encode_Header (H, Buf);
      ABI.Admit_Capsule_Structure (Buf, H_Out, Dir_Out, Sec_Total, Verdict);
      Expect (Verdict = ABI.Unsupported_Mode, "reject unsupported mode");

      --  Total_Bytes exceeding buffer
      H := (others => <>);
      H.Total_Bytes := 2048;
      ABI.Encode_Header (H, Buf);
      ABI.Admit_Capsule_Structure (Buf, H_Out, Dir_Out, Sec_Total, Verdict);
      Expect (Verdict = ABI.Invalid_Total_Size, "reject Total_Bytes > buffer");

      --  Too many sections
      H := (others => <>);
      H.Section_Count := ABI.Max_Sections + 1;
      H.Total_Bytes   := 1024;
      ABI.Encode_Header (H, Buf);
      ABI.Admit_Capsule_Structure (Buf, H_Out, Dir_Out, Sec_Total, Verdict);
      Expect (Verdict = ABI.Too_Many_Sections, "reject too many sections");

      --  Section overlapping header/directory
      H := (others => <>);
      H.Section_Count := 1;
      H.Total_Bytes   := 512;
      ABI.Encode_Header (H, Buf);
      ABI.Encode_Section_Entry
        ((Kind         => ABI.Sec_Platform_Boot,
          Version      => ABI.Section_Version_V1,
          Flags        => ABI.Section_Flag_Mandatory,
          Byte_Offset  => 128,
          Byte_Length  => 64,
          Record_Count => 1),
         Buf, ABI.Header_Bytes);
      ABI.Admit_Capsule_Structure (Buf, H_Out, Dir_Out, Sec_Total, Verdict);
      Expect (Verdict = ABI.Section_Overlaps_Header, "reject section overlapping header/directory");

      --  Unaligned section offset
      ABI.Encode_Section_Entry
        ((Kind         => ABI.Sec_Platform_Boot,
          Version      => ABI.Section_Version_V1,
          Flags        => ABI.Section_Flag_Mandatory,
          Byte_Offset  => ABI.Header_Bytes + ABI.Section_Entry_Bytes + 3,
          Byte_Length  => 16,
          Record_Count => 1),
         Buf, ABI.Header_Bytes);
      ABI.Admit_Capsule_Structure (Buf, H_Out, Dir_Out, Sec_Total, Verdict);
      Expect (Verdict = ABI.Invalid_Alignment, "reject unaligned section offset");

      --  Unknown mandatory section
      ABI.Encode_Section_Entry
        ((Kind         => 16#9999#,
          Version      => 1,
          Flags        => ABI.Section_Flag_Mandatory,
          Byte_Offset  => ABI.Header_Bytes + ABI.Section_Entry_Bytes,
          Byte_Length  => 32,
          Record_Count => 1),
         Buf, ABI.Header_Bytes);
      ABI.Admit_Capsule_Structure (Buf, H_Out, Dir_Out, Sec_Total, Verdict);
      Expect (Verdict = ABI.Unsupported_Mandatory_Section, "reject unknown mandatory section");

      --  Overlapping sibling sections
      H.Section_Count := 2;
      H.Total_Bytes   := 768;
      ABI.Encode_Header (H, Buf);
      ABI.Encode_Section_Entry
        ((Kind         => ABI.Sec_Platform_Boot,
          Version      => ABI.Section_Version_V1,
          Flags        => ABI.Section_Flag_Mandatory,
          Byte_Offset  => ABI.Header_Bytes + 2 * ABI.Section_Entry_Bytes,
          Byte_Length  => 64,
          Record_Count => 1),
         Buf, ABI.Header_Bytes);
      ABI.Encode_Section_Entry
        ((Kind         => ABI.Sec_Phys_Buddy,
          Version      => ABI.Section_Version_V1,
          Flags        => ABI.Section_Flag_Mandatory,
          Byte_Offset  => ABI.Header_Bytes + 2 * ABI.Section_Entry_Bytes + 32,
          Byte_Length  => 64,
          Record_Count => 1),
         Buf, ABI.Header_Bytes + ABI.Section_Entry_Bytes);
      ABI.Admit_Capsule_Structure (Buf, H_Out, Dir_Out, Sec_Total, Verdict);
      Expect (Verdict = ABI.Section_Overlaps_Sibling, "reject overlapping sibling sections");

      --  Duplicate section kind
      ABI.Encode_Section_Entry
        ((Kind         => ABI.Sec_Platform_Boot,
          Version      => ABI.Section_Version_V1,
          Flags        => ABI.Section_Flag_Mandatory,
          Byte_Offset  => ABI.Header_Bytes + 2 * ABI.Section_Entry_Bytes + 64,
          Byte_Length  => 64,
          Record_Count => 1),
         Buf, ABI.Header_Bytes + ABI.Section_Entry_Bytes);
      ABI.Admit_Capsule_Structure (Buf, H_Out, Dir_Out, Sec_Total, Verdict);
      Expect (Verdict = ABI.Duplicate_Section_Kind, "reject duplicate section kind");
   end Test_Adversarial_Capsule_Admissions;

   procedure Test_RLE_Buddy_And_Cap_Codecs is
      Buf : ABI.Byte_Buffer (0 .. 255) := [others => 0];
      B_In : constant ABI.Buddy_Run_V1 :=
        (First_PFN   => 16#12345#,
         Frame_Count => 512,
         Owner_PID   => 42,
         Charge_Tag  => 16#0001_0000_0000_0007#,
         Block_State => ABI.Frame_State_Pool,
         Block_Order => 9,
         Pin_Count   => 3,
         Flags       => ABI.Buddy_Run_Flag_Pending_Free,
         Reserved    => 0);
      B_Out : ABI.Buddy_Run_V1;
      C_Skip : constant ABI.Cap_Slot_Wire :=
        (Op => ABI.Cap_Op_Skip_Pristine, Count_Or_Next => 128, others => <>);
      C_Slot : constant ABI.Cap_Slot_Wire :=
        (Op            => ABI.Cap_Op_Slot_Entry,
         Slot_State    => 2,  --  Retired (must keep Gen + Cause!)
         Close_Cause   => 1,  --  Revoked
         Bound         => 0,
         Cap_Type      => 14,
         Cap_Rights    => 16#0007#,
         Count_Or_Next => 55,
         Slot_Gen      => 16#00AB_CDEF#,
         Cap_Target_Id => 16#1122_3344_5566_7788#,
         Cap_Tag       => 16#CAFE_BABE#,
         Cap_Aux_0     => 16#1000#,
         Cap_Aux_1     => 16#2000#);
      C_Out : ABI.Cap_Slot_Wire;
      OK : Boolean;
   begin
      ABI.Encode_Buddy_Run (B_In, Buf, 0);
      ABI.Decode_Buddy_Run (Buf, 0, B_Out, OK);
      Expect (OK and then B_Out = B_In, "Buddy_Run_V1 round-trip exact");

      --  Corrupt PFN overflow
      ABI.Put_U64 (Buf, 0, ABI.Max_PFN);
      ABI.Put_U32 (Buf, 8, 2);
      ABI.Decode_Buddy_Run (Buf, 0, B_Out, OK);
      Expect (not OK, "Buddy_Run_V1 rejects PFN overflow");

      --  Corrupt Pin_Count > 127
      ABI.Encode_Buddy_Run (B_In, Buf, 0);
      Buf (26) := 128;
      ABI.Decode_Buddy_Run (Buf, 0, B_Out, OK);
      Expect (not OK, "Buddy_Run_V1 rejects pin count > 127");

      --  Cap slot codecs
      ABI.Encode_Cap_Slot (C_Skip, Buf, 64);
      ABI.Decode_Cap_Slot (Buf, 64, C_Out, OK);
      Expect (OK and then C_Out = C_Skip, "Cap_Slot_Wire pristine skip round-trip");

      ABI.Encode_Cap_Slot (C_Slot, Buf, 112);
      ABI.Decode_Cap_Slot (Buf, 112, C_Out, OK);
      Expect (OK and then C_Out = C_Slot, "Cap_Slot_Wire retired slot gen/cause round-trip");

      --  Reject invalid skip count 0
      ABI.Put_U32 (Buf, 64 + 8, 0);
      ABI.Decode_Cap_Slot (Buf, 64, C_Out, OK);
      Expect (not OK, "Cap_Slot_Wire rejects skip count 0");
   end Test_RLE_Buddy_And_Cap_Codecs;

   procedure Test_Continuation_Classifier is
   begin
      Expect (ABI.Classify_Continuation (ABI.State_Ready, ABI.Wait_None, False)
                = ABI.Cont_User_Interrupt_Return,
              "classify READY -> User_Interrupt_Return");
      Expect (ABI.Classify_Continuation (ABI.State_Suspended_Unstarted, ABI.Wait_None, False)
                = ABI.Cont_Initial_Start,
              "classify unstarted SUSPENDED -> Initial_Start");
      Expect (ABI.Classify_Continuation (ABI.State_Sending, ABI.Wait_Call, False)
                = ABI.Cont_Finish_Call,
              "classify SENDING -> Finish_Call");
      Expect (ABI.Classify_Continuation (ABI.State_Waiting_For_Reply, ABI.Wait_Call, False)
                = ABI.Cont_Finish_Call,
              "classify WAITINGFORREPLY -> Finish_Call");
      Expect (ABI.Classify_Continuation (ABI.State_Receiving, ABI.Wait_Recv, False)
                = ABI.Cont_Finish_Receive,
              "classify RECEIVING -> Finish_Receive");
      Expect (ABI.Classify_Continuation (ABI.State_Receiving, ABI.Wait_Recv, True)
                = ABI.Cont_Finish_Wait_Activity,
              "classify RECEIVING(activity) -> Finish_Wait_Activity");
      Expect (ABI.Classify_Continuation (ABI.State_Futex_Waiting, ABI.Wait_Notification, False)
                = ABI.Cont_Finish_Wait_One,
              "classify FUTEXWAITING(notif) -> Finish_Wait_One");
      Expect (ABI.Classify_Continuation (ABI.State_Sleeping, ABI.Wait_Sleep, False)
                = ABI.Cont_Finish_Sleep,
              "classify SLEEPING -> Finish_Sleep");
      Expect (ABI.Classify_Continuation
                (ABI.State_Suspended_Frozen, ABI.Wait_None, False, ABI.Cont_Finish_Call)
                = ABI.Cont_Finish_Call,
              "classify frozen-from-syscall preserves origin continuation");
      Expect (ABI.Classify_Continuation (ABI.State_Invalid_For_Freeze, ABI.Wait_None, False)
                = ABI.Cont_Invalid,
              "classify invalid state -> Cont_Invalid");
   end Test_Continuation_Classifier;

   procedure Test_Upgrade_Lifecycle_Machine is
      M : KUS.Machine := KUS.Initial_Machine;
      O : KUS.Transition_Outcome;
      Rel_Base, Rel_Size : Unsigned_64;
      Reclaim_Old : Boolean;
      Reclaim_Base, Reclaim_Bytes : Unsigned_64;
   begin
      --  Commit without Stage must fail
      KUS.Begin_Quiesce (M, O);
      Expect (O = KUS.Invalid_Phase and then M.Phase = KUS.Idle,
              "refuse Begin_Quiesce from Idle");

      --  Stage rejects unaligned span
      KUS.Stage (M, 16#0400_0001#, 16#0080_0000#, 16#FFFF_FFFF_8010_0000#, O);
      Expect (O = KUS.Invalid_Layout and then M.Phase = KUS.Idle,
              "Stage rejects unaligned Phys_Base");

      --  Valid Stage -> Begin_Quiesce -> Begin_Cutover -> Layer-1 Abort_Pre_Resume -> Abort_Stage
      KUS.Stage (M, 16#0400_0000#, 16#0080_0000#, 16#FFFF_FFFF_8010_0000#, O);
      Expect (O = KUS.OK and then M.Phase = KUS.Staged
              and then M.Staged_Phys_Delta = 16#03F0_0000#,
              "Stage computes exact Kernel_Phys_Delta");

      KUS.Begin_Quiesce (M, O);
      Expect (O = KUS.OK and then M.Phase = KUS.Quiescing, "Staged -> Quiescing");

      KUS.Begin_Cutover (M, O);
      Expect (O = KUS.OK and then M.Phase = KUS.Committing, "Quiescing -> Committing");

      KUS.Abort_Pre_Resume (M, O);
      Expect (O = KUS.OK and then M.Phase = KUS.Staged,
              "Layer-1 Abort_Pre_Resume returns Committing -> Staged");

      KUS.Abort_Stage (M, Rel_Base, Rel_Size, O);
      Expect (O = KUS.OK and then M.Phase = KUS.Idle
              and then Rel_Base = 16#0400_0000# and then Rel_Size = 16#0080_0000#,
              "Abort_Stage returns staged span and Idle");

      --  Enter new kernel -> Layer-2 forward-rollback Stage + Abort_Stage returns Awaiting_Confirm
      KUS.Enter_New_Kernel (M, 0, 16#0010_0000#, 16#0080_0000#, O);
      Expect (O = KUS.OK and then M.Phase = KUS.Awaiting_Confirm
              and then M.Swap_Generation = 1 and then M.Old_Kernel_Retained,
              "Enter_New_Kernel advances generation and retains old kernel");

      KUS.Stage (M, 16#0600_0000#, 16#0080_0000#, 16#FFFF_FFFF_8010_0000#, O);
      Expect (O = KUS.OK and then M.Phase = KUS.Staged and then M.Old_Kernel_Retained,
              "Layer-2 forward rollback Stage allowed from Awaiting_Confirm");

      KUS.Abort_Stage (M, Rel_Base, Rel_Size, O);
      Expect (O = KUS.OK and then M.Phase = KUS.Awaiting_Confirm and then M.Old_Kernel_Retained,
              "Abort_Stage after Layer-2 Stage restores Awaiting_Confirm");

      --  Wrong generation Confirm_Healthy refused
      KUS.Confirm_Healthy (M, 99, Reclaim_Old, Reclaim_Base, Reclaim_Bytes, O);
      Expect (O = KUS.Generation_Mismatch and then not Reclaim_Old and then M.Old_Kernel_Retained,
              "Confirm_Healthy rejects wrong generation");

      --  Correct Confirm_Healthy reclaims old kernel exactly once
      KUS.Confirm_Healthy (M, 1, Reclaim_Old, Reclaim_Base, Reclaim_Bytes, O);
      Expect (O = KUS.OK and then Reclaim_Old
              and then Reclaim_Base = 16#0010_0000#
              and then Reclaim_Bytes = 16#0080_0000#
              and then M.Phase = KUS.Idle and then not M.Old_Kernel_Retained,
              "Confirm_Healthy releases retained old kernel span");

      --  Second Confirm_Healthy refused (at-most-once reclamation)
      KUS.Confirm_Healthy (M, 1, Reclaim_Old, Reclaim_Base, Reclaim_Bytes, O);
      Expect (O = KUS.Invalid_Phase and then not Reclaim_Old,
              "double Confirm_Healthy refused (at-most-once reclaim)");
   end Test_Upgrade_Lifecycle_Machine;

   procedure Test_Kernel_Identity_ABI is
      Id_A : constant KIA.Kernel_Identity :=
        KIA.Make_Identity
          (Major              => 0,
           Minor              => 1,
           Patch              => 0,
           ABI_Major          => 1,
           ABI_Minor          => 0,
           Min_From_ABI_Major => 1,
           Commit_Str         => "e2edb1cc5eedc49b",
           Source_Hash_Str    => "0123456789abcdef0123456789abcdef");
      Id_B : constant KIA.Kernel_Identity :=
        KIA.Make_Identity
          (Major              => 0,
           Minor              => 2,
           Patch              => 3,
           ABI_Major          => 1,
           ABI_Minor          => 2,
           Min_From_ABI_Major => 1,
           Commit_Str         => "cafebabedeadbeef",
           Source_Hash_Str    => "fedcba9876543210fedcba9876543210");
      Id_Bad_ABI : constant KIA.Kernel_Identity :=
        KIA.Make_Identity
          (Major              => 2,
           Minor              => 0,
           Patch              => 0,
           ABI_Major          => 2,
           ABI_Minor          => 0,
           Min_From_ABI_Major => 2,
           Commit_Str         => "1111222233334444",
           Source_Hash_Str    => "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa");
      Id_Bad_Pkg : KIA.Kernel_Identity := Id_B;
      Pay : KIA.Payload_Bytes;
      Note : KIA.Note_Bytes;
      Blob : KIA.Byte_Array (0 .. 1023) := [others => 0];
      Dec  : KIA.Kernel_Identity;
      OK   : Boolean;
      Packed_Ver : Unsigned_64;
   begin
      Expect (KIA.Is_Canonical_Kernel (Id_A), "canonical com.cubit-os.kernel identity");
      Expect (KIA.Compatible_For_Upgrade (Running => Id_A, Candidate => Id_B),
              "0.1.0 (ABI 1.0) -> 0.2.3 (ABI 1.2) compatible");
      Expect (not KIA.Compatible_For_Upgrade (Running => Id_A, Candidate => Id_Bad_ABI),
              "reject incompatible major ABI 2.0");

      Id_Bad_Pkg.Package_ID_Text (1 .. 18) := "com.evil-os.kernel";
      Expect (not KIA.Is_Canonical_Kernel (Id_Bad_Pkg),
              "reject non-canonical package id");
      Expect (not KIA.Compatible_For_Upgrade (Running => Id_A, Candidate => Id_Bad_Pkg),
              "reject non-canonical candidate for upgrade");

      Packed_Ver := KIA.Pack_Version (Id_B.Version);
      Expect (KIA.Unpack_Version (Packed_Ver) = Id_B.Version,
              "Pack_Version / Unpack_Version round-trip");

      declare
         Id_SVN : KIA.Kernel_Identity := Id_B;
      begin
         Id_SVN.Security_Version := 2;
         KIA.Encode_Payload (Id_SVN, Pay);
         KIA.Decode_Payload (Pay, Dec, OK);
         Expect (OK and then Dec = Id_SVN and then Dec.Security_Version = 2,
                 "Kernel_Identity_ABI payload round-trip (with SVN)");
         Expect (KIA.Compatible_For_Upgrade (Running => Id_A, Candidate => Id_SVN, Min_SVN => 2),
                 "SVN=2 meets floor Min_SVN=2");
         Expect (not KIA.Compatible_For_Upgrade (Running => Id_SVN, Candidate => Id_A, Min_SVN => 2),
                 "SVN=0 rejected below floor Min_SVN=2");
      end;

      --  Corrupt magic -> rejected
      Pay (0) := Pay (0) xor 16#FF#;
      KIA.Decode_Payload (Pay, Dec, OK);
      Expect (not OK, "corrupt note magic rejected");

      --  Build minimal valid ELF64 header with 1 PT_LOAD covering bytes 0..1023
      Blob (0) := 16#7F#;
      Blob (1) := Character'Pos ('E');
      Blob (2) := Character'Pos ('L');
      Blob (3) := Character'Pos ('F');
      Blob (4) := 2;  --  ELFCLASS64
      Blob (5) := 1;  --  ELFDATA2LSB
      --  e_phoff = 64
      Blob (32) := 64;
      --  e_phentsize = 56
      Blob (54) := 56;
      --  e_phnum = 1
      Blob (56) := 1;
      --  Phdr[0]: p_type = PT_LOAD (1), p_offset = 0, p_filesz = 1024
      Blob (64) := 1;
      Blob (64 + 32) := 0;
      Blob (64 + 33) := 4;  --  1024 = 0x0400

      --  Embed ELF note at 4-byte-aligned offset 316 inside the ELF blob
      KIA.Encode_ELF_Note (Id_B, Note);
      for I in Note'Range loop
         Blob (316 + I) := Note (I);
      end loop;
      KIA.Find_In_ELF (Blob, Dec, OK);
      Expect (OK and then Dec = Id_B,
              "Find_In_ELF locates embedded .note.cubit.hotswap");

      --  Corrupt note name -> not found
      Blob (316 + 12) := Character'Pos ('X');
      KIA.Find_In_ELF (Blob, Dec, OK);
      Expect (not OK, "corrupt ELF note name ignored");
   end Test_Kernel_Identity_ABI;

   procedure Test_Kernel_Signature_ABI is
      Hdr_Ed : constant KSG.Envelope_Header :=
        (Format_Version   => KSG.Format_Version_V1,
         Algorithm        => KSG.Alg_Ed25519,
         Pubkey_Len       => KSG.Ed25519_Pubkey_Bytes,
         Sig_Len          => KSG.Ed25519_Sig_Bytes,
         Signed_ELF_Bytes => 2_500_000,
         Key_ID           => 16#CAFE_BABE_DEAD_BEEF#,
         ELF_SHA384       => [for I in 0 .. 47 => Unsigned_8 ((I * 7 + 3) mod 256)],
         Signed_At_Unix   => 1_776_200_000);
      Hdr_P384 : constant KSG.Envelope_Header :=
        (Format_Version   => KSG.Format_Version_V1,
         Algorithm        => KSG.Alg_ECDSA_P384_SHA384,
         Pubkey_Len       => KSG.P384_Pubkey_Bytes,
         Sig_Len          => KSG.P384_Sig_Bytes,
         Signed_ELF_Bytes => 3_100_000,
         Key_ID           => 16#1234_5678_9ABC_DEF0#,
         ELF_SHA384       => [for I in 0 .. 47 => Unsigned_8 ((I * 11 + 5) mod 256)],
         Signed_At_Unix   => 1_776_201_234);
      Sig_Ed   : constant KSG.Byte_Array (0 .. 63) := [for I in 0 .. 63 => Unsigned_8 (I + 1)];
      Sig_P384 : constant KSG.Byte_Array (0 .. 95) := [for I in 0 .. 95 => Unsigned_8 (I + 2)];
      Buf      : KSG.Byte_Array (0 .. 511) := [others => 0];
      Dec      : KSG.Envelope_Header;
      Total    : Natural;
      Sig_Off  : Natural;
      Sig_Len  : Natural;
      OK       : Boolean;
      V        : KSG.Envelope_Verdict;
      Alt_Hash : KSG.SHA384_Digest := Hdr_Ed.ELF_SHA384;
   begin
      --  Ed25519 envelope round-trip
      KSG.Encode_Envelope (Hdr_Ed, Sig_Ed, Buf, Total, OK);
      Expect (OK and then Total = KSG.Header_Bytes + 64, "Ed25519 envelope encode");
      KSG.Decode_Envelope (Buf (0 .. Total - 1), Dec, Sig_Off, Sig_Len, V);
      Expect (V = KSG.Env_Valid and then Dec = Hdr_Ed and then Sig_Off = 128 and then Sig_Len = 64,
              "Ed25519 envelope decode round-trip");

      --  ECDSA P-384 envelope round-trip
      KSG.Encode_Envelope (Hdr_P384, Sig_P384, Buf, Total, OK);
      Expect (OK and then Total = KSG.Header_Bytes + 96, "ECDSA P-384 envelope encode");
      KSG.Decode_Envelope (Buf (0 .. Total - 1), Dec, Sig_Off, Sig_Len, V);
      Expect (V = KSG.Env_Valid and then Dec = Hdr_P384 and then Sig_Len = 96,
              "ECDSA P-384 envelope decode round-trip");

      --  Reserved non-zero rejected
      Buf (90) := 1;
      KSG.Decode_Envelope (Buf (0 .. Total - 1), Dec, Sig_Off, Sig_Len, V);
      Expect (V = KSG.Env_Reserved_Nonzero, "non-zero reserved bytes rejected");
      Buf (90) := 0;

      --  Unsupported future PQC alg cleanly classified (not crashing)
      Buf (10) := Unsigned_8 (KSG.Alg_ML_DSA_65);
      Buf (11) := 0;
      KSG.Decode_Envelope (Buf (0 .. Total - 1), Dec, Sig_Off, Sig_Len, V);
      Expect (V = KSG.Env_Unsupported_Alg, "reserved ML-DSA-65 classified Env_Unsupported_Alg");

      --  Constant-time SHA-384 comparison
      Expect (KSG.Digests_Equal (Hdr_Ed.ELF_SHA384, Alt_Hash), "SHA-384 digest match");
      Alt_Hash (47) := Alt_Hash (47) xor 1;
      Expect (not KSG.Digests_Equal (Hdr_Ed.ELF_SHA384, Alt_Hash),
              "SHA-384 digest detects 1-bit flip");
   end Test_Kernel_Signature_ABI;

begin
   Test_Header_And_Directory_Round_Trip;
   Test_Adversarial_Capsule_Admissions;
   Test_RLE_Buddy_And_Cap_Codecs;
   Test_Continuation_Classifier;
   Test_Upgrade_Lifecycle_Machine;
   Test_Kernel_Identity_ABI;
   Test_Kernel_Signature_ABI;
   Put_Line ("kernel-handoff: PASS");
end Main;
