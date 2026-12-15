------------------------------------------------------------------------------
--  CuBit Full-System Rebootless Upgrade & Rollback E2E Driver
--  Copyright (C) 2026 Jon Andrew
--
--  Drives an entire multi-component system upgrade & atomic rollback strictly
--  from userspace via snapshots.svc -> procmgr -> CAP_KERNEL_UPGRADE +
--  Service_Switches (ZERO kernel test probes, ZERO reboots):
--    1. Negative check: unsigned/tampered kernel REFUSED by boot-locked kernel
--    2. Live kernel hot-swap 0.1.0 -> 0.2.0 (Ed25519 verified against
--       Authenticode-bound Secure Boot anchor, i6300esb armed & disarmed)
--    3. Live userspace service replacement (clock.svc) on top of Kernel 0.2.0
--    4. Atomic multi-component rollback (Switch_To 0): reverts BOTH clock.svc
--       AND com.cubit-os.kernel (0.2.0 -> 0.1.0, gen=2) in one transaction!
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.Filesystems; use CuBit.Filesystems;
with CuBit.Handles;
with CuBit.Handles.Services;
with CuBit.Handles.Test_Consoles;
with CuBit.Log;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Secrets_Protocol;
with CuBit.Service_Replacement;
with CuBit.Snapshot_Client;
with CuBit.Snapshot_Protocol;
with CuBit.System_Facts;
with CuBit.TLS_Protocol;
with CuBit.Waits;
with Startup;

procedure Upgrade_Driver is
   package SC renames CuBit.Snapshot_Client;
   package SP renames CuBit.Snapshot_Protocol;
   package SF renames CuBit.System_Facts;

   LF : constant Character := ASCII.LF;

   --  System_Snapshots.Store.Switch_Outcome'Pos values
   Outcome_Activated : constant Unsigned_64 := 0;

   --  System_Publications.Boot_Sec_* flags
   Sec_SB_On     : constant Unsigned_64 := 16#01#;
   Sec_Enrolled  : constant Unsigned_64 := 16#02#;
   Sec_Embedded  : constant Unsigned_64 := 16#04#;
   Sec_Locked    : constant Unsigned_64 := 16#10#;
   Sec_Full_SB   : constant Unsigned_64 := Sec_SB_On or Sec_Enrolled or Sec_Embedded or Sec_Locked;

   procedure Write_Console (Text : String) is
      TC : constant CuBit.Handles.Test_Console := Startup.Test_Console;
      Res : CuBit.Handles.Test_Consoles.Outcome;
      pragma Unreferenced (Res);
   begin
      if CuBit.Handles.Valid (TC) then
         Res := CuBit.Handles.Test_Consoles.Write (TC, Text);
      end if;
   end Write_Console;

   procedure Say (Line : String) is
   begin
      CuBit.Log.Info ("full-upgrade: " & Line);
      Write_Console ("full-upgrade: " & Line & LF);
   end Say;

   procedure Fail (Line : String) is
   begin
      CuBit.Log.Warning ("full-upgrade: FAIL: " & Line);
      Write_Console ("full-upgrade: FAIL: " & Line & LF);
   end Fail;

   function Hex_U64 (V : Unsigned_64) return String is
      Digits_Hex : constant String := "0123456789abcdef";
      Out_S : String (1 .. 16);
      X : Unsigned_64 := V;
   begin
      for I in reverse 1 .. 16 loop
         Out_S (I) := Digits_Hex (Natural (X and 16#F#) + 1);
         X := Shift_Right (X, 4);
      end loop;
      return "0x" & Out_S;
   end Hex_U64;

   function Ver_Text (Packed : Unsigned_64) return String is
      Maj : constant String := Unsigned_64'Image (Shift_Right (Packed, 32) and 16#FFFF#);
      Min : constant String := Unsigned_64'Image (Shift_Right (Packed, 16) and 16#FFFF#);
      Pat : constant String := Unsigned_64'Image (Packed and 16#FFFF#);
   begin
      return Maj (Maj'First + 1 .. Maj'Last) & "." &
             Min (Min'First + 1 .. Min'Last) & "." &
             Pat (Pat'First + 1 .. Pat'Last);
   end Ver_Text;

   function Read_Plan_File (Text : out String; Length : out Natural) return Boolean is
      Path : constant String := "@system/upgrade-plan.txt";
      Loan : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      OK   : Boolean := False;
      Req  : Message;
      Tag  : MessageTag;
      H    : Unsigned_64;
   begin
      Length := 0;
      Text := [others => ' '];
      CuBit.Memory_Loans.Create_Mapped (1, Loan, OK);
      if not OK then
         return False;
      end if;

      declare
         Dst : String (1 .. Path'Length) with Import, Address => Loan.Base;
      begin
         Dst := Path;
      end;
      Req := (tag => (label => OP_OPEN, length => 4, protocol => 0, ipc => <>, reserved => 0),
              authorityTag => 0,
              words => [0 => 0, 1 => Unsigned_64 (Path'Length), 2 => Unsigned_64 (OPEN_READ_ONLY), 3 => 0],
              senderDomain => <>);
      Tag := CuBit.Memory_Loans.Call_Lending (Startup.Filesystem, Req, Loan, Writable => False);
      if Tag.label /= REPLY_OK then
         CuBit.Memory_Loans.Close (Loan);
         return False;
      end if;
      H := Req.words (0);

      Req := (tag => (label => OP_READ_AT, length => 4, protocol => 0, ipc => <>, reserved => 0),
              authorityTag => 0,
              words => [0 => H, 1 => 0, 2 => Unsigned_64 (Natural'Min (Text'Length, 4096)), 3 => 0],
              senderDomain => <>);
      Tag := CuBit.Memory_Loans.Call_Lending (Startup.Filesystem, Req, Loan, Writable => True);
      if Tag.label = REPLY_OK then
         Length := Natural'Min (Text'Length, Natural (Req.words (0)));
         if Length > 0 then
            declare
               Src : String (1 .. Length) with Import, Address => Loan.Base;
            begin
               Text (Text'First .. Text'First + Length - 1) := Src;
            end;
         end if;
      end if;

      Req := (tag => (label => OP_CLOSE, length => 1, protocol => 0, ipc => <>, reserved => 0),
              authorityTag => 0, words => [0 => H, others => 0], senderDomain => <>);
      Tag := capCall (Startup.Filesystem, Req, Wait_Forever);
      CuBit.Memory_Loans.Close (Loan);
      return Length >= 192;
   end Read_Plan_File;

   procedure Extract_Line
     (Buf : String; Len : Natural; Line_No : Positive;
      Out_Hex : out String; OK : out Boolean)
   is
      Cur_Line : Positive := 1;
      Pos      : Natural := Buf'First;
      Start    : Natural := Buf'First;
      Stop     : Natural := 0;
   begin
      Out_Hex := [others => '0'];
      OK := False;
      while Pos <= Buf'First + Len - 1 loop
         if Buf (Pos) = LF then
            if Cur_Line = Line_No then
               Stop := Pos - 1;
               exit;
            end if;
            Cur_Line := Cur_Line + 1;
            Start := Pos + 1;
         end if;
         Pos := Pos + 1;
      end loop;
      if Stop = 0 and then Cur_Line = Line_No and then Start <= Buf'First + Len - 1 then
         Stop := Buf'First + Len - 1;
      end if;
      if Stop >= Start and then Stop - Start + 1 = 64 then
         Out_Hex := Buf (Start .. Stop);
         OK := True;
      end if;
   end Extract_Line;

   Plan_Text : String (1 .. 512) := [others => ' '];
   Plan_Len  : Natural := 0;
   Bad_K_Hex, Good_K_Hex, Clock_Hex, Sec_K_Hex, Secrets_Hex : String (1 .. 64) := [others => '0'];
   L1_OK, L2_OK, L3_OK, L4_OK, L5_OK : Boolean := False;

   Cur, Lat, Rem_S : Unsigned_64 := 0;
   Try_On, OK      : Boolean := False;
   Ignore_U        : Unsigned_64;
   pragma Unreferenced (Ignore_U);

   PM_PID_0, Snap_PID_0, Clock_PID_0 : Unsigned_64 := 0;
   Clock_PID_1, Clock_PID_2          : Unsigned_64 := 0;
   KeyID_0, Sec_0                    : Unsigned_64 := 0;
   SB_Enforced                       : Boolean := False;

   Outcome, Detail, New_Cur : Unsigned_64 := 0;
   Msg_Buf : String (1 .. 512) := [others => ' '];
   Msg_Len : Natural := 0;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Messages.Exit_On_Stop;

   --  Wait briefly for snapshots.svc and clock.svc to finish startup registration.
   for Attempt in 1 .. 40 loop
      if SF.Registered (SP.Service_Role) /= 0
        and then SF.Registered (DRIVER_CLOCK) /= 0
        and then SF.Registered (DRIVER_PROCMGR) /= 0
      then
         exit;
      end if;
      Ignore_U := CuBit.Waits.Sleep_For (100);
   end loop;

   SC.Bind (Observer => Startup.Snapshots_Observer, Control => Startup.Snapshots_Control);
   if not SC.Has_Control then
      Fail ("missing snapshots-control endpoint");
      return;
   end if;

   SC.Status (Cur, Lat, Try_On, Rem_S, OK);
   if not OK then
      Fail ("snapshots.svc Status failed");
      return;
   end if;

   if not Read_Plan_File (Plan_Text, Plan_Len) then
      Fail ("could not read @system/upgrade-plan.txt");
      return;
   end if;
   Extract_Line (Plan_Text, Plan_Len, 1, Bad_K_Hex, L1_OK);
   Extract_Line (Plan_Text, Plan_Len, 2, Good_K_Hex, L2_OK);
   Extract_Line (Plan_Text, Plan_Len, 3, Clock_Hex, L3_OK);
   Extract_Line (Plan_Text, Plan_Len, 4, Sec_K_Hex, L4_OK);
   Extract_Line (Plan_Text, Plan_Len, 5, Secrets_Hex, L5_OK);
   if not (L1_OK and then L2_OK and then L3_OK and then L4_OK and then L5_OK) then
      Fail ("malformed @system/upgrade-plan.txt");
      return;
   end if;

   PM_PID_0    := SF.Registered (DRIVER_PROCMGR);
   Snap_PID_0  := SF.Registered (SP.Service_Role);
   Clock_PID_0 := SF.Registered (DRIVER_CLOCK);
   Sec_0       := SF.Kernel_Boot_Security_Flags;
   KeyID_0     := SF.Kernel_Trust_Anchor_Key_ID;
   SB_Enforced := (Sec_0 and Sec_Full_SB) = Sec_Full_SB;

   Say ("BEFORE: com.cubit-os.kernel " & Ver_Text (SF.Kernel_Version_Packed) &
        " gen=" & Unsigned_64'Image (SF.Kernel_Swap_Generation) &
        " phys=" & Hex_U64 (SF.Kernel_Phys_Base) &
        " sec=" & Hex_U64 (Sec_0) &
        " key_id=" & Hex_U64 (KeyID_0) &
        " procmgr_pid=" & Unsigned_64'Image (PM_PID_0) &
        " snapshots_pid=" & Unsigned_64'Image (Snap_PID_0) &
        " clock_pid=" & Unsigned_64'Image (Clock_PID_0));

   if Ver_Text (SF.Kernel_Version_Packed) /= "0.1.0" or else SF.Kernel_Swap_Generation /= 0 then
      Fail ("unexpected initial kernel version or generation");
      return;
   end if;

   --  Check 1: When boot-locked (SecureBoot=on / embedded anchor), an unsigned
   --  or wrong-key kernel candidate MUST be refused fail-closed!
   if SB_Enforced then
      Say ("Check 1: submitting unsigned kernel candidate under boot-locked SecureBoot=on (MUST REFUSE)...");
      SC.Activate_Digest
        (Service => "com.cubit-os.kernel", Hex_Digest => Bad_K_Hex,
         Try_Seconds => 0, Label => "Bad Unsigned Kernel",
         Outcome => Outcome, Detail => Detail, Current => New_Cur,
         Message => Msg_Buf, Msg_Length => Msg_Len, OK => OK);
      if OK and then Outcome = Outcome_Activated then
         Fail ("unsigned kernel was ACCEPTED under boot-locked SecureBoot=on!");
         return;
      end if;
      if SF.Kernel_Swap_Generation /= 0 then
         Fail ("swap generation changed after refused unsigned kernel");
         return;
      end if;
      Say ("Check 1 PASS: unsigned kernel REFUSED fail-closed (" & Msg_Buf (1 .. Msg_Len) & ")");
   end if;

   --  Check 2: Live userspace-driven 4-CPU SMP kernel hot-swap 0.1.0 -> 0.2.0
   Say ("Check 2: activating com.cubit-os.kernel 0.2.0 via snapshots.svc -> procmgr -> CAP_KERNEL_UPGRADE...");
   SC.Activate_Digest
     (Service => "com.cubit-os.kernel", Hex_Digest => Good_K_Hex,
      Try_Seconds => 0, Label => "Kernel 0.2.0 Live Upgrade",
      Outcome => Outcome, Detail => Detail, Current => New_Cur,
      Message => Msg_Buf, Msg_Length => Msg_Len, OK => OK);
   if not OK or else Outcome /= Outcome_Activated then
      Fail ("kernel 0.2.0 upgrade failed: outcome=" & Unsigned_64'Image (Outcome) &
            " msg=" & Msg_Buf (1 .. Msg_Len));
      return;
   end if;

   Say ("AFTER KERNEL UPGRADE: com.cubit-os.kernel " & Ver_Text (SF.Kernel_Version_Packed) &
        " gen=" & Unsigned_64'Image (SF.Kernel_Swap_Generation) &
        " phys=" & Hex_U64 (SF.Kernel_Phys_Base) &
        " sec=" & Hex_U64 (SF.Kernel_Boot_Security_Flags) &
        " key_id=" & Hex_U64 (SF.Kernel_Trust_Anchor_Key_ID));

   if Ver_Text (SF.Kernel_Version_Packed) /= "0.2.0"
     or else SF.Kernel_Swap_Generation /= 1
     or else SF.Kernel_Phys_Base < 16#1000_0000#
   then
      Fail ("Facts_Page did not reflect live Kernel 0.2.0 gen=1");
      return;
   end if;
   if SB_Enforced and then
     ((SF.Kernel_Boot_Security_Flags and Sec_Full_SB) /= Sec_Full_SB
      or else SF.Kernel_Trust_Anchor_Key_ID /= KeyID_0)
   then
      Fail ("Kernel 0.2.0 lost boot-locked Secure Boot trust anchor!");
      return;
   end if;
   if SF.Registered (DRIVER_PROCMGR) /= PM_PID_0
     or else SF.Registered (SP.Service_Role) /= Snap_PID_0
   then
      Fail ("procmgr or snapshots.svc PID changed across kernel hot-swap!");
      return;
   end if;
   Say ("Check 2 PASS: live userspace-driven kernel hot-swap 0.1.0 -> 0.2.0 (gen=1, same PIDs, anchor preserved)!");

   --  Check 3: Live userspace service replacement (clock.svc) on Kernel 0.2.0
   Say ("Check 3: live-replacing clock.svc on top of hot-swapped Kernel 0.2.0...");
   SC.Activate_Digest
     (Service => "clock.svc", Hex_Digest => Clock_Hex,
      Try_Seconds => 0, Label => "Clock v2 Live Upgrade",
      Outcome => Outcome, Detail => Detail, Current => New_Cur,
      Message => Msg_Buf, Msg_Length => Msg_Len, OK => OK);
   if not OK or else Outcome /= Outcome_Activated then
      Fail ("clock.svc live replacement failed: outcome=" & Unsigned_64'Image (Outcome) &
            " msg=" & Msg_Buf (1 .. Msg_Len));
      return;
   end if;
   Clock_PID_1 := SF.Registered (DRIVER_CLOCK);
   if Clock_PID_1 = 0 or else Clock_PID_1 = Clock_PID_0 then
      Fail ("clock.svc PID did not change after live replacement");
      return;
   end if;
   Say ("Check 3 PASS: clock.svc live-replaced (pid" & Unsigned_64'Image (Clock_PID_0) &
        " ->" & Unsigned_64'Image (Clock_PID_1) & ") on Kernel 0.2.0!");

   --  Check 4: Atomic multi-component rollback (Switch_To 0): reverts BOTH
   --  clock.svc AND com.cubit-os.kernel (0.2.0 -> 0.1.0, gen=2) in ONE switch!
   Say ("Check 4: atomic multi-component rollback Switch_To(0) -> reverting clock.svc + Kernel 0.2.0 -> 0.1.0...");
   SC.Switch_To
     (Target => 0, Try_Seconds => 0,
      Outcome => Outcome, Detail => Detail, Current => New_Cur,
      Message => Msg_Buf, Msg_Length => Msg_Len, OK => OK);
   if not OK or else Outcome /= Outcome_Activated or else New_Cur /= 0 then
      Fail ("atomic rollback Switch_To(0) failed: outcome=" & Unsigned_64'Image (Outcome) &
            " cur=" & Unsigned_64'Image (New_Cur) & " msg=" & Msg_Buf (1 .. Msg_Len));
      return;
   end if;

   Clock_PID_2 := SF.Registered (DRIVER_CLOCK);
   Say ("AFTER ROLLBACK: com.cubit-os.kernel " & Ver_Text (SF.Kernel_Version_Packed) &
        " gen=" & Unsigned_64'Image (SF.Kernel_Swap_Generation) &
        " phys=" & Hex_U64 (SF.Kernel_Phys_Base) &
        " sec=" & Hex_U64 (SF.Kernel_Boot_Security_Flags) &
        " key_id=" & Hex_U64 (SF.Kernel_Trust_Anchor_Key_ID) &
        " clock_pid=" & Unsigned_64'Image (Clock_PID_2));

   if Ver_Text (SF.Kernel_Version_Packed) /= "0.1.0"
     or else SF.Kernel_Swap_Generation /= 2
     or else Clock_PID_2 = 0
     or else Clock_PID_2 = Clock_PID_1
   then
      Fail ("atomic rollback did not revert both kernel and clock.svc!");
      return;
   end if;
   if SB_Enforced and then
     ((SF.Kernel_Boot_Security_Flags and Sec_Full_SB) /= Sec_Full_SB
      or else SF.Kernel_Trust_Anchor_Key_ID /= KeyID_0)
   then
      Fail ("Kernel 0.1.0 lost boot-locked Secure Boot trust anchor after rollback!");
      return;
   end if;
   if SF.Registered (DRIVER_PROCMGR) /= PM_PID_0
     or else SF.Registered (SP.Service_Role) /= Snap_PID_0
   then
      Fail ("procmgr or snapshots.svc PID changed across atomic rollback!");
      return;
   end if;

   Say ("Check 4 PASS: atomic multi-component rollback (clock.svc + Kernel 0.2.0 -> 0.1.0, gen=2)!");

   --  Check 5 (BOOT-001.9): Security-bump live hot-swap 0.1.0 (SVN=1) ->
   --  0.2.1 (SVN=2), Confirm_Healthy raises active kernel SVN floor to 2, then
   --  verify Switch_To(0) downgrade to validly signed SVN=1 is REFUSED!
   if SB_Enforced then
      Say ("Check 5: activating security-bump com.cubit-os.kernel 0.2.1 (SVN=2)...");
      SC.Activate_Digest
        (Service => "com.cubit-os.kernel", Hex_Digest => Sec_K_Hex,
         Try_Seconds => 0, Label => "Kernel 0.2.1 SVN=2 Security Release",
         Outcome => Outcome, Detail => Detail, Current => New_Cur,
         Message => Msg_Buf, Msg_Length => Msg_Len, OK => OK);
      if not OK or else Outcome /= Outcome_Activated
        or else Ver_Text (SF.Kernel_Version_Packed) /= "0.2.1"
        or else SF.Kernel_Swap_Generation /= 3
      then
         Fail ("SVN=2 security-bump upgrade failed: ver=" & Ver_Text (SF.Kernel_Version_Packed) &
               " gen=" & Unsigned_64'Image (SF.Kernel_Swap_Generation) &
               " msg=" & Msg_Buf (1 .. Msg_Len));
         return;
      end if;

      Say ("Check 5b: attempting Switch_To(0) downgrade to validly signed SVN=1 (MUST REFUSE)...");
      SC.Switch_To
        (Target => 0, Try_Seconds => 0,
         Outcome => Outcome, Detail => Detail, Current => New_Cur,
         Message => Msg_Buf, Msg_Length => Msg_Len, OK => OK);
      if OK and then Outcome = Outcome_Activated then
         Fail ("validly signed SVN=1 downgrade was ACCEPTED after SVN=2 Confirm_Healthy!");
         return;
      end if;
      if Ver_Text (SF.Kernel_Version_Packed) /= "0.2.1" or else SF.Kernel_Swap_Generation /= 3 then
         Fail ("kernel state changed after refused SVN=1 downgrade!");
         return;
      end if;
      Say ("Check 5 PASS: live SVN=2 floor enforced (validly signed SVN=1 downgrade REFUSED: " &
           Msg_Buf (1 .. Msg_Len) & ")!");
   end if;

   --  Check 6 (HOTSWAP-001.3): Live stateful filesystem.svc handoff
   --  verification while holding an active open file descriptor on @system:
   --    1. Open @system/upgrade-plan.txt and read bytes 1..16 (keeping handle OPEN)
   --    2. Invoke procmgr Handoff_Verify_FS_Operation (quiesce -> flush ->
   --       SHA-384 sealed capsule export -> adopt/verify -> block endpoint
   --       transfer -> atomic Op_Handoff_Resume rollback)
   --    3. Read bytes 17..32 from the EXACT SAME open handle & verify byte-for-byte
   --       continuity against the earlier Plan snapshot with ZERO EIO!
   Say ("Check 6: verifying live filesystem.svc SHA-384 stateful handoff + open-handle continuity...");
   declare
      Path     : constant String := "@system/upgrade-plan.txt";
      Loan     : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Loan_OK  : Boolean := False;
      Req      : Message;
      Tag      : MessageTag;
      H        : Unsigned_64 := 0;
      Chunk1   : String (1 .. 16) := [others => ' '];
      Chunk2   : String (1 .. 16) := [others => ' '];
      PM_Req   : Message := NULL_MESSAGE;
      PM_Tag   : MessageTag;
      Vols     : Unsigned_64 := 0;
      Hdls     : Unsigned_64 := 0;
      Eps      : Unsigned_64 := 0;
   begin
      CuBit.Memory_Loans.Create_Mapped (1, Loan, Loan_OK);
      if not Loan_OK then
         Fail ("Check 6: failed to allocate loan buffer");
         return;
      end if;

      declare
         Dst : String (1 .. Path'Length) with Import, Address => Loan.Base;
      begin
         Dst := Path;
      end;
      Req := (tag => (label => OP_OPEN, length => 4, protocol => 0, ipc => <>, reserved => 0),
              authorityTag => 0,
              words => [0 => 0, 1 => Unsigned_64 (Path'Length), 2 => Unsigned_64 (OPEN_READ_ONLY), 3 => 0],
              senderDomain => <>);
      Tag := CuBit.Memory_Loans.Call_Lending (Startup.Filesystem, Req, Loan, Writable => False);
      if Tag.label /= REPLY_OK then
         CuBit.Memory_Loans.Close (Loan);
         Fail ("Check 6: failed to open @system/upgrade-plan.txt");
         return;
      end if;
      H := Req.words (0);

      --  Read first 16 bytes (advancing handle offset to 16)
      Req := (tag => (label => OP_READ, length => 4, protocol => 0, ipc => <>, reserved => 0),
              authorityTag => 0,
              words => [0 => H, 1 => 0, 2 => 16, 3 => 0],
              senderDomain => <>);
      Tag := CuBit.Memory_Loans.Call_Lending (Startup.Filesystem, Req, Loan, Writable => True);
      if Tag.label /= REPLY_OK or else Req.words (0) /= 16 then
         CuBit.Memory_Loans.Close (Loan);
         Fail ("Check 6: pre-handoff OP_READ failed");
         return;
      end if;
      declare
         Src : String (1 .. 16) with Import, Address => Loan.Base;
      begin
         Chunk1 := Src;
      end;

      --  Trigger procmgr live SHA-384 handoff export + endpoint transfer + resume
      PM_Req.tag := (label => CuBit.Service_Replacement.Handoff_Verify_FS_Operation,
                     length => 1, protocol => 0, ipc => <>, reserved => 0);
      PM_Req.words (0) := 1;
      PM_Tag := capCall
        (CuBit.Handles.Services.Process_Manager.Handle (Startup.Process_Manager),
         PM_Req, Wait_Forever);
      Vols := PM_Req.words (0);
      Hdls := PM_Req.words (1);
      Eps  := PM_Req.words (2);
      if PM_Tag.label /= REPLY_OK or else Vols = 0 or else Hdls = 0 or else Eps = 0 then
         CuBit.Memory_Loans.Close (Loan);
         Fail ("Check 6: procmgr FS handoff verify failed (vols=" & Unsigned_64'Image (Vols) &
               " hdls=" & Unsigned_64'Image (Hdls) & " eps=" & Unsigned_64'Image (Eps) & ")");
         return;
      end if;

      --  Continue reading bytes 17..32 from the EXACT SAME OPEN HANDLE!
      Req := (tag => (label => OP_READ, length => 4, protocol => 0, ipc => <>, reserved => 0),
              authorityTag => 0,
              words => [0 => H, 1 => 0, 2 => 16, 3 => 0],
              senderDomain => <>);
      Tag := CuBit.Memory_Loans.Call_Lending (Startup.Filesystem, Req, Loan, Writable => True);
      if Tag.label /= REPLY_OK or else Req.words (0) /= 16 then
         CuBit.Memory_Loans.Close (Loan);
         Fail ("Check 6: post-handoff OP_READ on open handle failed!");
         return;
      end if;
      declare
         Src : String (1 .. 16) with Import, Address => Loan.Base;
      begin
         Chunk2 := Src;
      end;

      Req := (tag => (label => OP_CLOSE, length => 1, protocol => 0, ipc => <>, reserved => 0),
              authorityTag => 0, words => [0 => H, others => 0], senderDomain => <>);
      Tag := capCall (Startup.Filesystem, Req, Wait_Forever);
      CuBit.Memory_Loans.Close (Loan);

      if Chunk1 /= Plan_Text (1 .. 16) or else Chunk2 /= Plan_Text (17 .. 32) then
         Fail ("Check 6: open-handle byte continuity mismatch across FS handoff!");
         return;
      end if;
      Say ("Check 6 PASS: live filesystem.svc SHA-384 handoff verified (vols=" &
           Unsigned_64'Image (Vols) & ", handles=" & Unsigned_64'Image (Hdls) &
           ", endpoints=" & Unsigned_64'Image (Eps) &
           ", open-handle offset=16 continuity OK)!");
   end;

   --  Check 7 (HOTSWAP-001.3): TRUE LIVE nvme.drv HOT-SWAP + ZERO-HANDLE-LOSS
   --  filesystem.svc REBIND!
   --    1. Open @system/upgrade-plan.txt & read bytes 1..16 (cursor=16, handle OPEN)
   --    2. Trigger procmgr -> devmgr Handoff_Swap_NVMe_Operation (old nvme.drv
   --       exports SHA-384 controller capsule & retires; fresh nvme.drv spawns,
   --       verifies SHA-384 + BAR0/geometry/BDF, registers DRIVER_NVME;
   --       filesystem.svc rebinds @nvme:0 without closing any open handles!)
   --    3. Verify DRIVER_NVME PID changed (New_PID /= Old_PID)
   --    4. Read bytes 17..32 from the EXACT SAME OPEN HANDLE now served through
   --       the BRAND-NEW nvme.drv process with ZERO EIO!
   Say ("Check 7: executing LIVE nvme.drv hot-swap + zero-handle-loss filesystem.svc rebind...");
   declare
      Path       : constant String := "@system/upgrade-plan.txt";
      Loan       : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Loan_OK    : Boolean := False;
      Req        : Message;
      Tag        : MessageTag;
      H          : Unsigned_64 := 0;
      Chunk1     : String (1 .. 16) := [others => ' '];
      Chunk2     : String (1 .. 16) := [others => ' '];
      NVMe_PID_0 : constant Unsigned_64 := SF.Registered (DRIVER_NVME);
      PM_Req     : Message := NULL_MESSAGE;
      PM_Tag     : MessageTag;
      Old_NVMe   : Unsigned_64 := 0;
      New_NVMe   : Unsigned_64 := 0;
      Live_NVMe  : Unsigned_64 := 0;
   begin
      CuBit.Memory_Loans.Create_Mapped (1, Loan, Loan_OK);
      if not Loan_OK then
         Fail ("Check 7: failed to allocate loan buffer");
         return;
      end if;

      declare
         Dst : String (1 .. Path'Length) with Import, Address => Loan.Base;
      begin
         Dst := Path;
      end;
      Req := (tag => (label => OP_OPEN, length => 4, protocol => 0, ipc => <>, reserved => 0),
              authorityTag => 0,
              words => [0 => 0, 1 => Unsigned_64 (Path'Length), 2 => Unsigned_64 (OPEN_READ_ONLY), 3 => 0],
              senderDomain => <>);
      Tag := CuBit.Memory_Loans.Call_Lending (Startup.Filesystem, Req, Loan, Writable => False);
      if Tag.label /= REPLY_OK then
         CuBit.Memory_Loans.Close (Loan);
         Fail ("Check 7: failed to open @system/upgrade-plan.txt");
         return;
      end if;
      H := Req.words (0);

      Req := (tag => (label => OP_READ, length => 4, protocol => 0, ipc => <>, reserved => 0),
              authorityTag => 0,
              words => [0 => H, 1 => 0, 2 => 16, 3 => 0],
              senderDomain => <>);
      Tag := CuBit.Memory_Loans.Call_Lending (Startup.Filesystem, Req, Loan, Writable => True);
      if Tag.label /= REPLY_OK or else Req.words (0) /= 16 then
         CuBit.Memory_Loans.Close (Loan);
         Fail ("Check 7: pre-swap OP_READ failed");
         return;
      end if;
      declare
         Src : String (1 .. 16) with Import, Address => Loan.Base;
      begin
         Chunk1 := Src;
      end;

      --  Execute live nvme.drv replacement while H stays OPEN!
      PM_Req.tag := (label => CuBit.Service_Replacement.Handoff_Swap_NVMe_Operation,
                     length => 1, protocol => 0, ipc => <>, reserved => 0);
      PM_Req.words (0) := 0;
      PM_Tag := capCall
        (CuBit.Handles.Services.Process_Manager.Handle (Startup.Process_Manager),
         PM_Req, Wait_Forever);
      Old_NVMe := PM_Req.words (0);
      New_NVMe := PM_Req.words (1);
      Live_NVMe := SF.Registered (DRIVER_NVME);
      if PM_Tag.label /= REPLY_OK
        or else Old_NVMe = 0
        or else New_NVMe = 0
        or else New_NVMe = Old_NVMe
        or else Live_NVMe /= New_NVMe
        or else (NVMe_PID_0 /= 0 and then Old_NVMe /= NVMe_PID_0)
      then
         CuBit.Memory_Loans.Close (Loan);
         Fail ("Check 7: live nvme.drv hot-swap failed (old=" & Unsigned_64'Image (Old_NVMe) &
               " new=" & Unsigned_64'Image (New_NVMe) & " live=" & Unsigned_64'Image (Live_NVMe) &
               " stage=" & Unsigned_64'Image (PM_Req.words (2)) & ")");
         return;
      end if;

      --  Read bytes 17..32 from the EXACT SAME OPEN HANDLE via NEW nvme.drv!
      Req := (tag => (label => OP_READ, length => 4, protocol => 0, ipc => <>, reserved => 0),
              authorityTag => 0,
              words => [0 => H, 1 => 0, 2 => 16, 3 => 0],
              senderDomain => <>);
      Tag := CuBit.Memory_Loans.Call_Lending (Startup.Filesystem, Req, Loan, Writable => True);
      if Tag.label /= REPLY_OK or else Req.words (0) /= 16 then
         CuBit.Memory_Loans.Close (Loan);
         Fail ("Check 7: post-swap OP_READ on open handle failed!");
         return;
      end if;
      declare
         Src : String (1 .. 16) with Import, Address => Loan.Base;
      begin
         Chunk2 := Src;
      end;

      Req := (tag => (label => OP_CLOSE, length => 1, protocol => 0, ipc => <>, reserved => 0),
              authorityTag => 0, words => [0 => H, others => 0], senderDomain => <>);
      Tag := capCall (Startup.Filesystem, Req, Wait_Forever);
      CuBit.Memory_Loans.Close (Loan);

      if Chunk1 /= Plan_Text (1 .. 16) or else Chunk2 /= Plan_Text (17 .. 32) then
         Fail ("Check 7: open-handle byte continuity mismatch after LIVE nvme.drv hot-swap!");
         return;
      end if;
      Say ("Check 7 PASS: LIVE nvme.drv hot-swap complete (old_pid=" &
           Unsigned_64'Image (Old_NVMe) & " -> new_pid=" & Unsigned_64'Image (New_NVMe) &
           ", filesystem.svc rebound with zero dropped handles, offset=16 continuity OK)!");
   end;

   --  Check 8 (HOTSWAP-001.4): LIVE desktop.svc SHA-384 STATEFUL COMPOSITOR
   --  HANDOFF (Op_Handoff_Export -> procmgr SHA-384 + SPARK Window_Tree_Consistent
   --  -> Op_Handoff_Resume -> live Op_Handoff_Adopt round-trip + redraw)!
   Say ("Check 8: verifying LIVE desktop.svc SHA-384 stateful compositor handoff...");
   declare
      PM_Req   : Message := NULL_MESSAGE;
      PM_Tag   : MessageTag;
      Desk_PID : Unsigned_64 := 0;
      Ign_Slp  : Unsigned_64;
      pragma Unreferenced (Ign_Slp);
   begin
      for Wait_Try in 1 .. 100 loop
         Desk_PID := SF.Registered (DRIVER_DESKTOP);
         exit when Desk_PID /= 0;
         Ign_Slp := CuBit.Waits.Sleep_For (50);
      end loop;
      if Desk_PID = 0 then
         Fail ("Check 8: desktop.svc did not register DRIVER_DESKTOP");
         return;
      end if;

      PM_Req.tag := (label => CuBit.Service_Replacement.Handoff_Verify_Desktop_Operation,
                     length => 1, protocol => 0, ipc => <>, reserved => 0);
      PM_Req.words (0) := 1;
      PM_Tag := capCall
        (CuBit.Handles.Services.Process_Manager.Handle (Startup.Process_Manager),
         PM_Req, Wait_Forever);
      if PM_Tag.label /= REPLY_OK then
         Fail ("Check 8: live desktop.svc SHA-384 handoff verify/adopt failed (stage=" &
               Unsigned_64'Image (PM_Req.words (2)) & ")!");
         return;
      end if;
      Say ("Check 8 PASS: live desktop.svc SHA-384 stateful handoff + adopt verified (pid=" &
           Unsigned_64'Image (Desk_PID) & ", windows=" & Unsigned_64'Image (PM_Req.words (0)) &
           ", z=" & Unsigned_64'Image (PM_Req.words (1)) & ", focus=" & Unsigned_64'Image (PM_Req.words (2)) & ")!");
   end;

   --  Check 9 (HOTSWAP-001.5): LIVE secrets.svc ZERO-PLAINTEXT SHA-384 +
   --  AES-256-GCM HANDOFF + TRUE LIVE PID REPLACEMENT via procmgr Service_Switches!
   Say ("Check 9: verifying LIVE secrets.svc SHA-384 + AES-256-GCM handoff & live replacement...");
   declare
      PM_Req    : Message := NULL_MESSAGE;
      PM_Tag    : MessageTag;
      Sec_PID_0 : Unsigned_64 := 0;
      Sec_PID_1 : Unsigned_64 := 0;
      Grants_0  : Unsigned_64 := 0;
      Grants_1  : Unsigned_64 := 0;
      Ign_Slp   : Unsigned_64;
   begin
      for Wait_Try in 1 .. 100 loop
         Sec_PID_0 := SF.Registered (CuBit.Secrets_Protocol.Service_Role);
         exit when Sec_PID_0 /= 0;
         Ign_Slp := CuBit.Waits.Sleep_For (50);
      end loop;
      if Sec_PID_0 = 0 then
         Fail ("Check 9: secrets.svc did not register Secrets_Protocol.Service_Role");
         return;
      end if;

      PM_Req.tag := (label => CuBit.Service_Replacement.Handoff_Verify_Secrets_Operation,
                     length => 1, protocol => 0, ipc => <>, reserved => 0);
      PM_Req.words (0) := 1;
      PM_Tag := capCall
        (CuBit.Handles.Services.Process_Manager.Handle (Startup.Process_Manager),
         PM_Req, Wait_Forever);
      if PM_Tag.label /= REPLY_OK or else PM_Req.words (1) = 0 then
         Fail ("Check 9: pre-swap secrets.svc handoff verify failed (grants=" &
               Unsigned_64'Image (PM_Req.words (1)) & " stage=" &
               Unsigned_64'Image (PM_Req.words (2)) & ")");
         return;
      end if;
      Grants_0 := PM_Req.words (1);

      --  Now execute a TRUE LIVE secrets.svc replacement via snapshots.svc -> procmgr!
      SC.Activate_Digest
        (Service => "secrets.svc", Hex_Digest => Secrets_Hex,
         Try_Seconds => 0, Label => "Secrets v2 Live Upgrade",
         Outcome => Outcome, Detail => Detail, Current => New_Cur,
         Message => Msg_Buf, Msg_Length => Msg_Len, OK => OK);
      if not OK or else Outcome /= Outcome_Activated then
         Fail ("Check 9: live secrets.svc replacement failed: outcome=" & Unsigned_64'Image (Outcome) &
               " msg=" & Msg_Buf (1 .. Msg_Len));
         return;
      end if;
      Sec_PID_1 := SF.Registered (CuBit.Secrets_Protocol.Service_Role);
      if Sec_PID_1 = 0 or else Sec_PID_1 = Sec_PID_0 then
         Fail ("Check 9: secrets.svc PID did not change after live replacement!");
         return;
      end if;

      --  Re-verify encrypted-at-rest-only SHA-384 handoff on the brand-new secrets.svc!
      --  Confirm Vault_Flag_At_Rest_Only (0x10) is set and Vault_Flag_Forbidden_Unlocked (0x01) = 0!
      PM_Req := NULL_MESSAGE;
      PM_Req.tag := (label => CuBit.Service_Replacement.Handoff_Verify_Secrets_Operation,
                     length => 1, protocol => 0, ipc => <>, reserved => 0);
      PM_Req.words (0) := 1;
      PM_Tag := capCall
        (CuBit.Handles.Services.Process_Manager.Handle (Startup.Process_Manager),
         PM_Req, Wait_Forever);
      if PM_Tag.label /= REPLY_OK
        or else PM_Req.words (1) /= Grants_0
        or else (PM_Req.words (2) and 16#0010#) = 0
        or else (PM_Req.words (2) and 16#0001#) /= 0
      then
         Fail ("Check 9: post-swap secrets.svc encrypted-at-rest handoff verify failed (grants=" &
               Unsigned_64'Image (PM_Req.words (1)) & " flags/stage=" &
               Unsigned_64'Image (PM_Req.words (2)) & ")");
         return;
      end if;
      Grants_1 := PM_Req.words (1);
      Say ("Check 9 PASS: LIVE secrets.svc encrypted-at-rest-only SHA-384 handoff & live PID replacement verified (old_pid=" &
           Unsigned_64'Image (Sec_PID_0) & " -> new_pid=" & Unsigned_64'Image (Sec_PID_1) &
           ", grants=" & Unsigned_64'Image (Grants_1) & ", flags=" & Hex_U64 (PM_Req.words (2)) & ")!");
   end;

   --  Check 10 (HOTSWAP-001.5): LIVE tls.svc SHA-384 FIPS POLICY HANDOFF
   Say ("Check 10: verifying LIVE tls.svc SHA-384 FIPS policy handoff...");
   declare
      PM_Req  : Message := NULL_MESSAGE;
      PM_Tag  : MessageTag;
      TLS_PID : Unsigned_64 := 0;
      Ign_Slp : Unsigned_64;
   begin
      for Wait_Try in 1 .. 100 loop
         TLS_PID := SF.Registered (CuBit.TLS_Protocol.Service_Role);
         exit when TLS_PID /= 0;
         Ign_Slp := CuBit.Waits.Sleep_For (50);
      end loop;
      if TLS_PID = 0 then
         Fail ("Check 10: tls.svc did not register TLS_Protocol.Service_Role");
         return;
      end if;

      PM_Req.tag := (label => CuBit.Service_Replacement.Handoff_Verify_TLS_Operation,
                     length => 1, protocol => 0, ipc => <>, reserved => 0);
      PM_Req.words (0) := 1;
      PM_Tag := capCall
        (CuBit.Handles.Services.Process_Manager.Handle (Startup.Process_Manager),
         PM_Req, Wait_Forever);
      if PM_Tag.label /= REPLY_OK or else PM_Req.words (0) = 0 then
         Fail ("Check 10: live tls.svc handoff verify/adopt failed (cas=" &
               Unsigned_64'Image (PM_Req.words (0)) & " stage=" &
               Unsigned_64'Image (PM_Req.words (2)) & ")");
         return;
      end if;
      Say ("Check 10 PASS: live tls.svc SHA-384 FIPS policy handoff + adopt verified (pid=" &
           Unsigned_64'Image (TLS_PID) & ", root_cas=" & Unsigned_64'Image (PM_Req.words (0)) &
           ", flags=" & Hex_U64 (PM_Req.words (2)) & ")!");
   end;

   --  Check 11 (HOTSWAP-001.5): LIVE netmgr.svc HOT-SWAP + SHA-384 Net_Handoff_ABI!
   Say ("Check 11: executing LIVE netmgr.svc hot-swap + SHA-384 Net_Handoff_ABI verification...");
   declare
      PM_Req    : Message := NULL_MESSAGE;
      PM_Tag    : MessageTag;
      Net_PID_0 : Unsigned_64 := 0;
      Old_Net   : Unsigned_64 := 0;
      New_Net   : Unsigned_64 := 0;
      Live_Net  : Unsigned_64 := 0;
      Ifs_Post  : Unsigned_64 := 0;
      Ign_Slp   : Unsigned_64;
   begin
      for Wait_Try in 1 .. 100 loop
         Net_PID_0 := SF.Registered (DRIVER_NETMGR);
         exit when Net_PID_0 /= 0;
         Ign_Slp := CuBit.Waits.Sleep_For (50);
      end loop;
      if Net_PID_0 = 0 then
         Fail ("Check 11: netmgr.svc did not register DRIVER_NETMGR");
         return;
      end if;

      --  Verify live netmgr.svc SHA-384 Net_Handoff_ABI export + adopt round-trip
      PM_Req.tag := (label => CuBit.Service_Replacement.Handoff_Verify_Netmgr_Operation,
                     length => 1, protocol => 0, ipc => <>, reserved => 0);
      PM_Req.words (0) := 1;
      PM_Tag := capCall
        (CuBit.Handles.Services.Process_Manager.Handle (Startup.Process_Manager),
         PM_Req, Wait_Forever);
      if PM_Tag.label /= REPLY_OK then
         Fail ("Check 11: pre-swap netmgr.svc verify failed (stage=" &
               Unsigned_64'Image (PM_Req.words (2)) & ")");
         return;
      end if;

      --  Execute TRUE LIVE netmgr.svc hot-swap via procmgr -> devmgr (Target_Id = 2)!
      PM_Req := NULL_MESSAGE;
      PM_Req.tag := (label => CuBit.Service_Replacement.Handoff_Swap_Devmgr_Service_Operation,
                     length => 2, protocol => 0, ipc => <>, reserved => 0);
      PM_Req.words (0) := 2;
      PM_Req.words (1) := 0;
      PM_Tag := capCall
        (CuBit.Handles.Services.Process_Manager.Handle (Startup.Process_Manager),
         PM_Req, Wait_Forever);
      Old_Net  := PM_Req.words (0);
      New_Net  := PM_Req.words (1);
      Live_Net := SF.Registered (DRIVER_NETMGR);
      if PM_Tag.label /= REPLY_OK
        or else Old_Net = 0 or else New_Net = 0
        or else New_Net = Old_Net
        or else Live_Net /= New_Net
      then
         Fail ("Check 11: live netmgr.svc hot-swap failed (old=" & Unsigned_64'Image (Old_Net) &
               " new=" & Unsigned_64'Image (New_Net) & " live=" & Unsigned_64'Image (Live_Net) &
               " stage=" & Unsigned_64'Image (PM_Req.words (2)) & ")");
         return;
      end if;

      --  Re-verify brand-new netmgr.svc SHA-384 Net_Handoff_ABI export + adopt!
      PM_Req := NULL_MESSAGE;
      PM_Req.tag := (label => CuBit.Service_Replacement.Handoff_Verify_Netmgr_Operation,
                     length => 1, protocol => 0, ipc => <>, reserved => 0);
      PM_Req.words (0) := 1;
      PM_Tag := capCall
        (CuBit.Handles.Services.Process_Manager.Handle (Startup.Process_Manager),
         PM_Req, Wait_Forever);
      if PM_Tag.label /= REPLY_OK then
         Fail ("Check 11: post-swap netmgr.svc verify failed (stage=" &
               Unsigned_64'Image (PM_Req.words (2)) & ")");
         return;
      end if;
      Ifs_Post := PM_Req.words (0);
      Say ("Check 11 PASS: LIVE netmgr.svc hot-swap + SHA-384 Net_Handoff_ABI verified (old_pid=" &
           Unsigned_64'Image (Old_Net) & " -> new_pid=" & Unsigned_64'Image (New_Net) &
           ", ifs=" & Unsigned_64'Image (Ifs_Post) & ")!");
   end;

   --  Check 12 (HOTSWAP-001.6): LIVE procmgr.svc + devmgr.svc Root_Handoff_ABI
   --  SHA-384 self-export & SPARK consistency verification!
   Say ("Check 12: verifying LIVE procmgr.svc + devmgr.svc Root_Handoff_ABI SHA-384 self-export...");
   declare
      PM_Req   : Message := NULL_MESSAGE;
      PM_Tag   : MessageTag;
      Procs_N  : Unsigned_64 := 0;
      Roles_N  : Unsigned_64 := 0;
      Binds_N  : Unsigned_64 := 0;
      Dev_B    : Unsigned_64 := 0;
   begin
      PM_Req.tag := (label => CuBit.Service_Replacement.Handoff_Verify_Procmgr_Operation,
                     length => 1, protocol => 0, ipc => <>, reserved => 0);
      PM_Req.words (0) := 1;
      PM_Tag := capCall
        (CuBit.Handles.Services.Process_Manager.Handle (Startup.Process_Manager),
         PM_Req, Wait_Forever);
      if PM_Tag.label /= REPLY_OK or else PM_Req.words (0) = 0 or else PM_Req.words (1) = 0 then
         Fail ("Check 12: procmgr.svc Root_Handoff_ABI self-export failed (procs=" &
               Unsigned_64'Image (PM_Req.words (0)) & " roles=" & Unsigned_64'Image (PM_Req.words (1)) &
               " stage=" & Unsigned_64'Image (PM_Req.words (2)) & ")");
         return;
      end if;
      Procs_N := PM_Req.words (0);
      Roles_N := PM_Req.words (1);

      PM_Req := NULL_MESSAGE;
      PM_Req.tag := (label => CuBit.Service_Replacement.Handoff_Swap_Devmgr_Service_Operation,
                     length => 2, protocol => 0, ipc => <>, reserved => 0);
      PM_Req.words (0) := 3;
      PM_Req.words (1) := 0;
      PM_Tag := capCall
        (CuBit.Handles.Services.Process_Manager.Handle (Startup.Process_Manager),
         PM_Req, Wait_Forever);
      if PM_Tag.label /= REPLY_OK or else PM_Req.words (0) = 0 then
         Fail ("Check 12: devmgr.svc Root_Handoff_ABI self-export failed (bindings=" &
               Unsigned_64'Image (PM_Req.words (0)) & " stage=" & Unsigned_64'Image (PM_Req.words (2)) & ")");
         return;
      end if;
      Binds_N := PM_Req.words (0);
      Dev_B   := PM_Req.words (1);
      Say ("Check 12 PASS: live procmgr.svc + devmgr.svc Root_Handoff_ABI SHA-384 verified (procs=" &
           Unsigned_64'Image (Procs_N) & ", roles=" & Unsigned_64'Image (Roles_N) &
           ", devmgr_bindings=" & Unsigned_64'Image (Binds_N) & ", devmgr_bytes=" &
           Unsigned_64'Image (Dev_B) & ")!");
   end;

   Say ("FULL-SYSTEM REBOOTLESS UPGRADE + ROLLBACK (USERSPACE-DRIVEN): PASS");
end Upgrade_Driver;
