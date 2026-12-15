------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  converger.app (BOOT-001.4): Zero-touch declarative provisioning agent.
--
--  @description
--  Runs inside CuBitOS (headless or live bootstrap capsule) with zero
--  interactive clicks or sendkeys:
--    1. Queries live installable block devices via installer.svc
--       (CuBit.Installer_Protocol.Disk_Info) and builds Disk_Policy.Disk_Inventory.
--    2. Derives the node's hardware identity and Homelab SAS pairing code
--       via SPARKTLSCrypto.Hashing.SHA256 + Provisioning_Codec.Format_SAS.
--    3. Reads @nvme:0/install/PROVISION.{PUB,CCL,SIG} via filesystem.svc and
--       verifies the RFC 8032 Ed25519 signature via SPARKTLSCrypto.Ed25519.Open
--       BEFORE parsing or acting on the provisioning document.
--    4. Evaluates the signed (disk-policy v1 ...) or (machine-claim v1 ...)
--       through SPARK-proved Node_Enrollment.Admit_Claim + Disk_Policy.Resolve.
--    5. Translates the proved Resolved_Plan into a concrete pinned
--       CuBit.Installer_Protocol.Install_Request, invokes installer.svc, and
--       polls Install_Status until Generation 1 + cubit-boot are installed.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.Filesystems; use CuBit.Filesystems;
with CuBit.Handles;
with CuBit.Installer_Protocol;
with CuBit.Logging;
with CuBit.Log_Records;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Waits;
with Disk_Policy;
with Node_Enrollment;
with Provisioning_Codec;
with SPARKNaCl;
with SPARKTLSCrypto.Ed25519;
with Storehouse;
with Storehouse.Hashing;
with Storehouse.Hex;
with Startup;

procedure Main is
   package IP renames CuBit.Installer_Protocol;
   use type IP.Install_State;
   use type IP.Install_Step;
   use type IP.Install_Outcome;
   use type IP.Start_Result;
   use type Disk_Policy.Disk_Bus;
   use type Disk_Policy.Parse_Status;
   use type Node_Enrollment.Claim_Verdict;
   use type Provisioning_Codec.Codec_Status;

   Source_Root  : constant String := "@nvme:0/install";
   Pub_Path     : constant String := Source_Root & "/PROVISION.PUB";
   Claim_Path   : constant String := Source_Root & "/PROVISION.CCL";
   Sig_Path     : constant String := Source_Root & "/PROVISION.SIG";

   Answer_Deadline_Ms : constant := 45_000;
   Wait_Ready_Ms      : constant := 20_000;
   Poll_Ms            : constant := 400;
   FS_Loan_Pages      : constant := 4;
   FS_Loan_Bytes      : constant := FS_Loan_Pages * CuBit.Memory_Loans.Page_Bytes;

   Logger   : CuBit.Logging.Publisher := CuBit.Logging.Bound_To (Startup.Logstore);
   IP_Loan  : CuBit.Memory_Loans.Buffer;
   FS_Loan  : CuBit.Memory_Loans.Buffer;
   IP_Ready : Boolean := False;
   FS_Ready : Boolean := False;

   procedure Emit (Text : String) is
      Line      : constant String := "converger: " & Text;
      Made      : constant CuBit.Log_Records.Decoded :=
        CuBit.Log_Records.Make (Line, CuBit.Log_Records.Information);
      Submitted : Boolean;
   begin
      if CuBit.Console_Route.Routed then
         if Made.Success then
            CuBit.Console_Route.Emit
              (Made.Value, Console => True, Accepted => Submitted);
         end if;
      else
         debugPrint (Line & ASCII.LF);
         if Made.Success then
            CuBit.Logging.Emit (Logger, Made.Value, Submitted);
         end if;
      end if;
   end Emit;

   ---------------------------------------------------------------------------
   --  Filesystem helpers (read bounded file through Startup.Filesystem)
   ---------------------------------------------------------------------------

   function FS_Call (Item : in out Message) return Boolean is
   begin
      Item.tag := capCall (Startup.Filesystem, Item, Deadline_After (Answer_Deadline_Ms));
      return Item.tag.label = REPLY_OK;
   end FS_Call;

   function FS_Call_Lent (Item : in out Message; Writable : Boolean) return Boolean is
   begin
      Item.tag := CuBit.Memory_Loans.Call_Lending
        (Startup.Filesystem, Item, FS_Loan, Writable => Writable,
         Deadline => Deadline_After (Answer_Deadline_Ms));
      return Item.tag.label = REPLY_OK;
   end FS_Call_Lent;

   procedure Read_FS_File
     (Path   : String;
      Output : out String;
      Length : out Natural;
      OK     : out Boolean)
   is
      Req    : Message;
      Handle : File_Handle;
      Offset : Unsigned_64 := 0;
   begin
      Output := [others => ' '];
      Length := 0;
      OK     := False;
      if not FS_Ready or else Path'Length = 0 or else Path'Length > FS_Loan_Bytes then
         return;
      end if;

      declare
         P : String (1 .. Path'Length) with Import, Address => FS_Loan.Base;
      begin
         P := Path;
      end;
      Req := Open_Request (Path'Length);
      if not FS_Call_Lent (Req, Writable => False) then
         return;
      end if;
      Handle := File_Handle (Req.words (0));

      loop
         declare
            Remaining : constant Natural := Output'Length - Length;
            Ask       : constant Natural := Natural'Min (Remaining, FS_Loan_Bytes);
         begin
            exit when Ask = 0;
            Req := Read_At_Request (Handle, Unsigned_64 (Ask), Offset);
            exit when not FS_Call_Lent (Req, Writable => True) or else Req.words (0) = 0;
            declare
               Got  : constant Natural := Natural (Unsigned_64'Min (Req.words (0), Unsigned_64 (Ask)));
               Data : String (1 .. Got) with Import, Address => FS_Loan.Base;
            begin
               Output (Output'First + Length .. Output'First + Length + Got - 1) := Data;
               Length := Length + Got;
               Offset := Offset + Unsigned_64 (Got);
            end;
         end;
      end loop;

      Req := Close_Request (Handle);
      if not FS_Call (Req) then
         null;
      end if;
      OK := Length > 0;
   end Read_FS_File;

   ---------------------------------------------------------------------------
   --  Installer IPC helpers (CuBit.Installer_Protocol)
   ---------------------------------------------------------------------------

   function IP_Call (Label : Unsigned_32; Words : MessageWords) return Message is
      Msg : Message :=
        (tag          => (label => Label, length => IP.Request_Words, protocol => 0,
                          ipc => <>, reserved => 0),
         authorityTag => 0,
         words        => Words,
         senderDomain => <>);
   begin
      Msg.tag := capCall (Startup.Installer, Msg, Deadline_After (Answer_Deadline_Ms));
      return Msg;
   end IP_Call;

   function IP_Call_Lent (Label : Unsigned_32; Words : MessageWords; Writable : Boolean) return Message is
      Msg : Message :=
        (tag          => (label => Label, length => IP.Request_Words, protocol => 0,
                          ipc => <>, reserved => 0),
         authorityTag => 0,
         words        => Words,
         senderDomain => <>);
   begin
      Msg.tag := CuBit.Memory_Loans.Call_Lending
        (Startup.Installer, Msg, IP_Loan, Writable => Writable,
         Deadline => Deadline_After (Answer_Deadline_Ms));
      return Msg;
   end IP_Call_Lent;

   procedure Query_Disk
     (Number  : IP.Disk_Ordinal;
      Item    : out IP.Disk_Record;
      Present : out Boolean)
   is
      Reply : Message;
      Valid : Boolean;
   begin
      Item    := (others => <>);
      Present := False;
      Reply := IP_Call_Lent (IP.Disk_Info, [Unsigned_64 (Number), 0, 0, 0], Writable => True);
      if Reply.tag.label /= IP.Reply_OK then
         return;
      end if;
      declare
         Shared : constant IP.Page with Import, Address => IP_Loan.Base;
         Copy   : constant IP.Page := Shared;
      begin
         IP.Decode_Disk (Copy, Item, Valid);
      end;
      Present := Valid;
   end Query_Disk;

   ---------------------------------------------------------------------------
   --  Crypto & string helpers (Storehouse.Hashing/Hex + SPARKTLSCrypto.Ed25519)
   ---------------------------------------------------------------------------

   function Trim_Trailing (S : String) return String is
      Last : Natural := S'Last;
   begin
      while Last >= S'First
        and then (S (Last) = ' ' or else S (Last) = ASCII.HT
                  or else S (Last) = ASCII.CR or else S (Last) = ASCII.LF)
      loop
         Last := Last - 1;
      end loop;
      return S (S'First .. Last);
   end Trim_Trailing;

   function Parse_Hex_Nibble (C : Character; OK : in out Boolean) return Unsigned_8 is
      Low : constant Character :=
        (if C in 'A' .. 'F' then Character'Val (Character'Pos (C) + 32) else C);
   begin
      if Storehouse.Hex.Is_Digit (Low) then
         return Storehouse.Hex.Value (Low);
      else
         OK := False;
         return 0;
      end if;
   end Parse_Hex_Nibble;

   procedure Decode_Hex
     (Text   : String;
      Output : out SPARKNaCl.Byte_Seq;
      OK     : out Boolean)
   is
      Clean  : constant String := Trim_Trailing (Text);
      Hi, Lo : Unsigned_8;
   begin
      Output := [others => 0];
      OK     := True;
      if Clean'Length /= Output'Length * 2 then
         OK := False;
         return;
      end if;
      for I in 0 .. Output'Length - 1 loop
         Hi := Parse_Hex_Nibble (Clean (Clean'First + 2 * I), OK);
         Lo := Parse_Hex_Nibble (Clean (Clean'First + 2 * I + 1), OK);
         if not OK then
            Output := [others => 0];
            return;
         end if;
         Output (Output'First + SPARKNaCl.N32 (I)) := Shift_Left (Hi, 4) or Lo;
      end loop;
   end Decode_Hex;

   function Contains_CI (Haystack, Needle : String) return Boolean is
      function Up (C : Character) return Character is
        (if C in 'a' .. 'z' then Character'Val (Character'Pos (C) - 32) else C);
      Match : Boolean;
   begin
      if Needle'Length = 0 or else Haystack'Length < Needle'Length then
         return False;
      end if;
      for I in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         Match := True;
         for J in 0 .. Needle'Length - 1 loop
            if Up (Haystack (I + J)) /= Up (Needle (Needle'First + J)) then
               Match := False;
               exit;
            end if;
         end loop;
         if Match then
            return True;
         end if;
      end loop;
      return False;
   end Contains_CI;

   function Classify_Bus (Rec : IP.Disk_Record) return Disk_Policy.Disk_Bus is
      Model : constant String := Rec.Identity.Model.Value (1 .. Rec.Identity.Model.Length);
   begin
      if Contains_CI (Model, "NVME") then
         return Disk_Policy.Bus_NVMe;
      elsif Contains_CI (Model, "UFS") then
         return Disk_Policy.Bus_UFS;
      elsif Contains_CI (Model, "USB") then
         return Disk_Policy.Bus_USB;
      elsif Contains_CI (Model, "VIRTIO") then
         return Disk_Policy.Bus_VirtIO;
      elsif Rec.Block_Size = 4096 then
         return Disk_Policy.Bus_UFS;
      else
         return Disk_Policy.Bus_SATA;
      end if;
   end Classify_Bus;

   function Verify_Ed25519
     (PK      : SPARKNaCl.Bytes_32;
      Payload : String;
      Sig     : SPARKNaCl.Bytes_64) return Boolean
   is
      SM      : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Payload'Length + 63));
      Plain   : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Payload'Length + 63));
      Valid   : Boolean;
      Msg_Len : SPARKNaCl.I32;
   begin
      for I in SPARKNaCl.Index_64 loop
         SM (I) := Sig (I);
      end loop;
      for I in 0 .. Payload'Length - 1 loop
         SM (SPARKNaCl.N32 (64 + I)) :=
           Unsigned_8 (Character'Pos (Payload (Payload'First + I)));
      end loop;
      SPARKTLSCrypto.Ed25519.Open (Plain, Valid, Msg_Len, SM, PK);
      return Valid and then Msg_Len = SPARKNaCl.I32 (Payload'Length);
   end Verify_Ed25519;

   function Starts_With_Tag (Source : String; Tag : String) return Boolean is
      I : Positive := Source'First;
   begin
      while I <= Source'Last
        and then (Source (I) = ' ' or else Source (I) = ASCII.HT
                  or else Source (I) = ASCII.CR or else Source (I) = ASCII.LF
                  or else Source (I) = '#')
      loop
         if Source (I) = '#' then
            while I <= Source'Last and then Source (I) /= ASCII.LF loop
               I := I + 1;
            end loop;
         else
            I := I + 1;
         end if;
      end loop;
      return I + Tag'Length - 1 <= Source'Last
        and then Source (I .. I + Tag'Length - 1) = Tag;
   end Starts_With_Tag;

   ---------------------------------------------------------------------------
   --  Main zero-touch convergence workflow
   ---------------------------------------------------------------------------

   type Raw_Disk_Array is array (Disk_Policy.Disk_Index) of IP.Disk_Record;

   Raw_Disks  : Raw_Disk_Array := [others => <>];
   Inventory  : Disk_Policy.Disk_Inventory;
   Node       : Node_Enrollment.Node_Identity;
   Pub_Buf    : String (1 .. 256) := [others => ' '];
   Sig_Buf    : String (1 .. 256) := [others => ' '];
   Claim_Buf  : String (1 .. Provisioning_Codec.Max_Message_Bytes) := [others => ' '];
   Pub_Len    : Natural := 0;
   Sig_Len    : Natural := 0;
   Claim_Len  : Natural := 0;
   Pub_OK     : Boolean := False;
   Sig_OK     : Boolean := False;
   Claim_OK   : Boolean := False;
   PK         : SPARKNaCl.Bytes_32;
   Sig        : SPARKNaCl.Bytes_64;
   Started_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   Ignore_U64 : Unsigned_64;

   Claim      : Node_Enrollment.Machine_Claim;
   Next_Epoch : Unsigned_64;
   Plan       : Disk_Policy.Resolved_Plan;
   Pol_Verd   : Disk_Policy.Resolve_Verdict;
   Claim_Verd : Node_Enrollment.Claim_Verdict;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   Emit ("CuBit Converger v0.1 starting (BOOT-001.4 zero-touch provisioning)");

   if not CuBit.Handles.Valid (Startup.Installer) or else not CuBit.Handles.Valid (Startup.Filesystem) then
      Emit ("ERROR: missing installer or filesystem capability");
      return;
   end if;

   CuBit.Memory_Loans.Create_Mapped (1, IP_Loan, IP_Ready);
   CuBit.Memory_Loans.Create_Mapped (FS_Loan_Pages, FS_Loan, FS_Ready);
   if not IP_Ready or else not FS_Ready then
      Emit ("ERROR: failed to create IPC memory loans");
      return;
   end if;

   --  Step 1: Wait for live target disk(s) via installer.svc
   loop
      Inventory := (others => <>);
      for Ord in 0 .. Disk_Policy.Max_Disks - 1 loop
         declare
            Rec     : IP.Disk_Record;
            Present : Boolean;
            Bus     : Disk_Policy.Disk_Bus;
            Blk     : Disk_Policy.Block_Size_Bytes;
         begin
            Query_Disk (IP.Disk_Ordinal (Ord), Rec, Present);
            if Present and then (Rec.Block_Size = 512 or else Rec.Block_Size = 4096) then
               Inventory.Count := Inventory.Count + 1;
               Raw_Disks (Inventory.Count) := Rec;
               Bus := Classify_Bus (Rec);
               Blk := Disk_Policy.Block_Size_Bytes (Rec.Block_Size);
               Inventory.Disks (Inventory.Count) :=
                 (Number      => Unsigned_32 (Ord),
                  Bus         => Bus,
                  State       => Disk_Policy.State_Blank,
                  Removable   => Bus = Disk_Policy.Bus_USB,
                  Block_Bytes => Blk,
                  Blocks      => Rec.Blocks,
                  Model       => Disk_Policy.Make_Text
                    (Rec.Identity.Model.Value (1 .. Rec.Identity.Model.Length)),
                  Serial      => Disk_Policy.Make_Text
                    (Rec.Identity.Serial.Value (1 .. Rec.Identity.Serial.Length)));
            end if;
         end;
      end loop;
      exit when Inventory.Count > 0
        or else CuBit.Monotonic.Milliseconds - Started_Ms > Wait_Ready_Ms;
      Ignore_U64 := CuBit.Waits.Sleep_For (Poll_Ms);
   end loop;

   if Inventory.Count = 0 then
      Emit ("ERROR: no installable disks discovered within timeout");
      return;
   end if;

   --  Compute deterministic node hardware ID from live disk inventory (Storehouse.Hashing/Hex)
   declare
      Hash : Storehouse.Hashing.Context;
      Dig  : Storehouse.Digest;
   begin
      Storehouse.Hashing.Start (Hash);
      for I in 1 .. Inventory.Count loop
         declare
            D : Disk_Policy.Inventory_Disk renames Inventory.Disks (I);
            M : constant String := D.Model.Data (1 .. D.Model.Length);
            S : constant String := D.Serial.Data (1 .. D.Serial.Length);
            Line : constant String :=
              Provisioning_Codec.Bus_Image (D.Bus) & ":" & M & ":" & S;
            B : Storehouse.Byte_Array (1 .. Line'Length);
         begin
            for K in 1 .. Line'Length loop
               B (K) := Unsigned_8 (Character'Pos (Line (Line'First + K - 1)));
            end loop;
            Storehouse.Hashing.Add (Hash, B);
            Emit ("discovered disk #" & Unsigned_32'Image (D.Number)
                  & " bus=" & Provisioning_Codec.Bus_Image (D.Bus)
                  & " size=" & Unsigned_64'Image (Disk_Policy.Size_GiB (D)) & " GiB"
                  & " model=""" & M & """ serial=""" & S & """");
         end;
      end loop;
      Storehouse.Hashing.Finish (Hash, Dig);
      Node.Hardware_ID := Storehouse.Hex.Image (Dig);
   end;
   Emit ("node-hello hardware-id=" & Node.Hardware_ID);

   --  Step 2: Wait for and read signed provisioning seed from @nvme:0/install/
   loop
      Read_FS_File (Pub_Path, Pub_Buf, Pub_Len, Pub_OK);
      Read_FS_File (Sig_Path, Sig_Buf, Sig_Len, Sig_OK);
      Read_FS_File (Claim_Path, Claim_Buf, Claim_Len, Claim_OK);
      exit when (Pub_OK and then Sig_OK and then Claim_OK)
        or else CuBit.Monotonic.Milliseconds - Started_Ms > Wait_Ready_Ms;
      Ignore_U64 := CuBit.Waits.Sleep_For (Poll_Ms);
   end loop;

   if not (Pub_OK and then Sig_OK and then Claim_OK) then
      Emit ("SECURITY REFUSAL: missing PROVISION.PUB, PROVISION.CCL, or PROVISION.SIG");
      return;
   end if;

   Decode_Hex (Pub_Buf (1 .. Pub_Len), PK, Pub_OK);
   Decode_Hex (Sig_Buf (1 .. Sig_Len), Sig, Sig_OK);
   if not Pub_OK or else not Sig_OK then
      Emit ("SECURITY REFUSAL: malformed Ed25519 key or signature");
      return;
   end if;

   --  Log deterministic Homelab SAS pairing code (Hardware_ID + Controller PK)
   declare
      Hash : Storehouse.Hashing.Context;
      Dig  : Storehouse.Digest;
      HW_B : Storehouse.Byte_Array (1 .. 64);
      PK_B : Storehouse.Byte_Array (1 .. 32);
      D32  : Provisioning_Codec.Digest_32;
   begin
      for I in 1 .. 64 loop
         HW_B (I) := Unsigned_8 (Character'Pos (Node.Hardware_ID (I)));
      end loop;
      for I in 1 .. 32 loop
         PK_B (I) := PK (SPARKNaCl.Index_32 (I - 1));
      end loop;
      Storehouse.Hashing.Start (Hash);
      Storehouse.Hashing.Add (Hash, HW_B);
      Storehouse.Hashing.Add (Hash, PK_B);
      Storehouse.Hashing.Finish (Hash, Dig);
      for I in 0 .. 31 loop
         D32 (I) := Dig (I + 1);
      end loop;
      Emit ("SAS pairing code: " & Provisioning_Codec.Format_SAS (D32));
   end;

   --  Step 3: Verify Ed25519 signature BEFORE parsing PROVISION.CCL
   if not Verify_Ed25519 (PK, Claim_Buf (1 .. Claim_Len), Sig) then
      Emit ("SECURITY REFUSAL: PROVISION.CCL Ed25519 signature invalid");
      return;
   end if;
   Emit ("PROVISION.CCL Ed25519 signature verified OK (SPARKTLSCrypto.Ed25519)");

   --  Step 4: Parse signed document ((disk-policy v1 ...) or (machine-claim v1 ...))
   if Starts_With_Tag (Claim_Buf (1 .. Claim_Len), "(disk-policy") then
      declare
         Pol : Disk_Policy.Disk_Policy_Spec;
         PSt : Disk_Policy.Parse_Status;
      begin
         if Claim_Len > Disk_Policy.Max_Source_Bytes then
            Emit ("ERROR: disk-policy exceeds maximum size");
            return;
         end if;
         Disk_Policy.Parse_Policy (Claim_Buf (1 .. Claim_Len), Pol, PSt);
         if PSt /= Disk_Policy.Parse_Valid then
            Emit ("ERROR: invalid disk-policy: " & Disk_Policy.Parse_Status_Image (PSt));
            return;
         end if;
         Claim :=
           (Hardware_ID           => Node.Hardware_ID,
            Provision_Epoch       => 1,
            Signature_Verified    => True,
            Require_Secure_Boot   => False,
            Target_Generation     => 1,
            Storehouse_URL        => Disk_Policy.Make_Text (Source_Root),
            Use_Explicit_Disk_Pin => False,
            Pinned_System_Disk    => (others => <>),
            Allow_Wipe_Other_Data => False,
            Policy                => Pol);
      end;
   else
      declare
         CSt : Provisioning_Codec.Codec_Status;
      begin
         Provisioning_Codec.Parse_Machine_Claim (Claim_Buf (1 .. Claim_Len), Claim, CSt);
         if CSt /= Provisioning_Codec.Codec_Valid then
            Emit ("ERROR: invalid machine-claim: " & Provisioning_Codec.Codec_Status_Image (CSt));
            return;
         end if;
         Claim.Signature_Verified := True;
      end;
   end if;

   --  Step 5: Run SPARK-proved Node_Enrollment.Admit_Claim + Disk_Policy.Resolve
   Node_Enrollment.Admit_Claim
     (Claim              => Claim,
      Local_Node         => Node,
      Local_Inventory    => Inventory,
      Last_Applied_Epoch => 0,
      Next_Epoch         => Next_Epoch,
      Plan               => Plan,
      Policy_Verdict     => Pol_Verd,
      Verdict            => Claim_Verd);

   Emit ("admission verdict=" & Node_Enrollment.Claim_Verdict_Image (Claim_Verd)
         & " policy=" & Disk_Policy.Verdict_Image (Pol_Verd)
         & " next-epoch=" & Unsigned_64'Image (Next_Epoch));

   if Claim_Verd /= Node_Enrollment.Claim_Admitted then
      Emit ("SECURITY REFUSAL: provisioning claim rejected by SPARK admission gate");
      return;
   end if;

   --  Step 6: Invoke installer.svc with the SPARK-proved resolved target disk
   declare
      Target_Idx  : constant Disk_Policy.Disk_Index := Plan.System_Disk;
      Target_Disk : Disk_Policy.Inventory_Disk renames Inventory.Disks (Target_Idx);
      Raw_Rec     : IP.Disk_Record renames Raw_Disks (Target_Idx);
      Req         : IP.Install_Request;
      Reply       : Message;
      Start_Res   : IP.Start_Result;
      Progress    : IP.Install_Progress;
      Last_Step   : IP.Install_Step := IP.Checking;
      Valid       : Boolean;
   begin
      Req :=
        (Disk               => IP.Disk_Ordinal (Target_Disk.Number),
         Confirmation       => Raw_Rec.Identity,
         Confirm_Blocks     => Raw_Rec.Blocks,
         Confirm_Block_Size => Raw_Rec.Block_Size,
         Ratio              => IP.Inode_Ratio (Plan.Inode_Ratio),
         ESP_Size           => IP.ESP_MiB (Plan.ESP_MiB),
         Next_Boot          => IP.Normal_Boot,
         Length             => Source_Root'Length,
         Source             => [others => ' '],
         others             => <>);
      Req.Source (1 .. Source_Root'Length) := Source_Root;

      Emit ("starting install onto disk #" & Unsigned_32'Image (Target_Disk.Number)
            & " (ESP=" & Unsigned_64'Image (Plan.ESP_MiB) & " MiB, serial="""
            & Target_Disk.Serial.Data (1 .. Target_Disk.Serial.Length) & """)");

      declare
         Shared : IP.Page with Import, Address => IP_Loan.Base;
      begin
         Shared := IP.Encode_Install (Req);
      end;

      Reply := IP_Call_Lent (IP.Install, [0, 0, 0, 0], Writable => False);
      if Reply.tag.label /= IP.Reply_OK
        or else Reply.words (0) > IP.Start_Result'Enum_Rep (IP.Start_Result'Last)
      then
         Emit ("ERROR: installer.svc did not accept install request");
         return;
      end if;

      Start_Res := IP.Start_Result'Enum_Val (Reply.words (0));
      if Start_Res /= IP.Started then
         Emit ("ERROR: installer.svc refused install start (" & IP.Start_Result'Image (Start_Res) & ")");
         return;
      end if;

      loop
         Reply := IP_Call (IP.Install_Status, [0, 0, 0, 0]);
         if Reply.tag.label = IP.Reply_OK and then Reply.tag.length = IP.Status_Words'Length then
            declare
               SW : constant IP.Status_Words :=
                 [Reply.words (0), Reply.words (1), Reply.words (2), Reply.words (3)];
            begin
               IP.Decode_Status (SW, Progress, Valid);
            end;
            if Valid then
               if Progress.Step /= Last_Step then
                  Last_Step := Progress.Step;
                  Emit ("install step: " & IP.Install_Step'Image (Progress.Step)
                        & " (" & Unsigned_64'Image (Progress.Files_Done)
                        & " /" & Unsigned_64'Image (Progress.Files) & " files)");
               end if;
               if Progress.State = IP.Finished then
                  Emit ("install finished: outcome=" & IP.Install_Outcome'Image (Progress.Outcome)
                        & " proof=" & IP.Identity_Proof'Image (Progress.Proof));
                  if Progress.Outcome = IP.Installed then
                     Emit ("CONVERGER: PROVISION PASS");
                  end if;
                  exit;
               end if;
            end if;
         end if;
         Ignore_U64 := CuBit.Waits.Sleep_For (Poll_Ms);
      end loop;
   end;
end Main;
