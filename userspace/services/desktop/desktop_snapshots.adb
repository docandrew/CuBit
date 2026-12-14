------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Handles;
with CuBit.Messages;
with CuBit.Memory_Loans;
with CuBit.Secrets_Protocol;
with CuBit.Snapshot_Client;
with CuBit.System_Facts;
with CuBit.UI.Trust_Chain_View;

package body Desktop_Snapshots is

   package SC renames CuBit.Snapshot_Client;
   package SP renames CuBit.Secrets_Protocol;
   package DS renames Desktop_Settings;

   Secrets_Endpoint : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Last_Tick_Ms     : Unsigned_64 := 0;

   --  Static scratch buffer for snapshot list/diff/export IPC replies
   --  (keeps Desktop_Snapshots stack frames small).
   Text_Buf : String (1 .. 4_096) := [others => ' '];

   function Img (Value : Natural) return String is
      S : constant String := Value'Image;
   begin
      return S (S'First + 1 .. S'Last);
   end Img;

   function Img64 (Value : Unsigned_64) return String is
      S : constant String := Value'Image;
   begin
      return S (S'First + 1 .. S'Last);
   end Img64;

   function Suite_Label (Code : Unsigned_64) return String is
   begin
      for S in SP.Signature_Suite loop
         if Unsigned_64 (SP.Signature_Suite'Enum_Rep (S)) = Code then
            return SP.Suite_Name (S);
         end if;
      end loop;
      return "suite-" & Img64 (Code);
   end Suite_Label;

   function Digest_Label (Code : Unsigned_64) return String is
   begin
      if Code = Unsigned_64 (SP.Digest_Algorithm'Enum_Rep (SP.SHA_512)) then
         return "SHA-512";
      else
         return "SHA-384";
      end if;
   end Digest_Label;

   procedure Initialize
     (Observer : CuBit.Handles.Startup.Optional_Endpoint;
      Control  : CuBit.Handles.Startup.Optional_Endpoint;
      Secrets  : CuBit.Handles.Startup.Optional_Endpoint)
   is
      Obs : constant CuBit.Handles.Endpoint :=
        (if Observer.Present then Observer.Value else CuBit.Handles.No_Endpoint);
      Ctl : constant CuBit.Handles.Endpoint :=
        (if Control.Present then Control.Value else CuBit.Handles.No_Endpoint);
   begin
      SC.Bind (Obs, Ctl);
      Secrets_Endpoint :=
        (if Secrets.Present then Secrets.Value else CuBit.Handles.No_Endpoint);
   end Initialize;

   procedure Load_Selected_Diff (View : in out DS.State) is
      Sel : constant Natural := DS.Selected_Snapshot_Number (View);
      Cur : constant Natural := View.Snap_Current;
      Len : Natural := 0;
      OK  : Boolean := False;
   begin
      if not SC.Has_Observer or else View.Snap_Count = 0 then
         DS.Set_Snapshot_Detail (View, "Snapshot details", "");
         return;
      end if;
      if Sel = Cur then
         SC.Show (Unsigned_64 (Sel), Text_Buf, Len, OK);
         if OK and then Len > 0 then
            DS.Set_Snapshot_Detail
              (View, "Active snapshot #" & Img (Sel) & " (record)",
               Text_Buf (1 .. Len));
         else
            DS.Set_Snapshot_Detail
              (View, "Active snapshot #" & Img (Sel),
               "Currently running snapshot.");
         end if;
      else
         SC.Diff (Unsigned_64 (Cur), Unsigned_64 (Sel), Text_Buf, Len, OK);
         if OK and then Len > 0 then
            DS.Set_Snapshot_Detail
              (View, "Diff #" & Img (Cur) & " -> #" & Img (Sel),
               Text_Buf (1 .. Len));
         else
            DS.Set_Snapshot_Detail
              (View, "Diff #" & Img (Cur) & " -> #" & Img (Sel),
               "No differences.");
         end if;
      end if;
   end Load_Selected_Diff;

   procedure Refresh (View : in out DS.State) is
      Cur, Lat, Try_Rem : Unsigned_64 := 0;
      Try_On : Boolean := False;
      OK : Boolean := False;
      Len : Natural := 0;
      List_Cur : Unsigned_64 := 0;
   begin
      View.Snap_Available := SC.Has_Observer;
      View.Snap_Control_Available := SC.Has_Control;
      if not SC.Has_Observer then
         View.Snap_Count := 0;
         View.Snap_Selected := 0;
         View.Snap_Try_Active := False;
         View.Snap_Try_Seconds := 0;
         DS.Set_Snapshot_Detail (View, "System Snapshots",
                                 "snapshots.svc is not running on this boot profile.");
         return;
      end if;
      SC.Status (Cur, Lat, Try_On, Try_Rem, OK);
      if OK then
         View.Snap_Try_Active := Try_On;
         View.Snap_Try_Seconds :=
           (if Try_Rem > Unsigned_64 (Natural'Last) then Natural'Last else Natural (Try_Rem));
      end if;
      SC.List (Text_Buf, Len, List_Cur, OK);
      if OK then
         DS.Set_Snapshots_List
           (View, Text_Buf (1 .. Len),
            (if List_Cur > Unsigned_64 (Natural'Last) then Natural'Last else Natural (List_Cur)));
         Load_Selected_Diff (View);
      else
         View.Snap_Feedback := DS.Line_Of ("Could not read snapshots from snapshots.svc");
      end if;
   end Refresh;

   function Format_Key_ID (KID : Unsigned_64) return String is
      Hex : constant String (1 .. 16) := "0123456789abcdef";
      H16 : String (1 .. 16);
      X   : Unsigned_64 := KID;
   begin
      for I in reverse 1 .. 16 loop
         H16 (I) := Hex (Natural (X and 16#F#) + 1);
         X := Shift_Right (X, 4);
      end loop;
      return "0x" & H16 (1 .. 4) & "-" & H16 (5 .. 8) & "-" & H16 (9 .. 12) & "-" & H16 (13 .. 16);
   end Format_Key_ID;

   procedure Refresh_System_Trust_Chain (View : in out DS.State) is
      package TCV renames CuBit.UI.Trust_Chain_View;
      Ver        : constant Unsigned_64 := CuBit.System_Facts.Kernel_Version_Packed;
      Abi        : constant Unsigned_64 := CuBit.System_Facts.Kernel_ABI_Packed;
      Gen        : constant Unsigned_64 := CuBit.System_Facts.Kernel_Swap_Generation;
      Sec        : constant Unsigned_64 := CuBit.System_Facts.Kernel_Boot_Security_Flags;
      KID        : constant Unsigned_64 := CuBit.System_Facts.Kernel_Trust_Anchor_Key_ID;
      Maj        : constant Unsigned_64 := Shift_Right (Ver, 32) and 16#FFFF#;
      Min        : constant Unsigned_64 := Shift_Right (Ver, 16) and 16#FFFF#;
      Pat        : constant Unsigned_64 := Ver and 16#FFFF#;
      AMaj       : constant Unsigned_64 := Shift_Right (Abi, 16) and 16#FFFF#;
      AMin       : constant Unsigned_64 := Abi and 16#FFFF#;
      SB_On      : constant Boolean := (Sec and 16#01#) /= 0;
      Has_Anchor : constant Boolean := (Sec and 16#02#) /= 0;
      Embedded   : constant Boolean := (Sec and 16#04#) /= 0;
      Man_Signed : constant Boolean := (Sec and 16#08#) /= 0;
      Locked     : constant Boolean := (Sec and 16#10#) /= 0;
      Top_St     : constant TCV.Card_Status :=
        (if SB_On and then Has_Anchor and then Embedded and then Man_Signed
         then TCV.Trusted
         else TCV.Dev_Build);
   begin
      View.Trust_Chain := (others => <>);
      TCV.Set_Card
        (View.Trust_Chain, 1,
         Subject     => "CuBitOS Kernel " & Img64 (Maj) & "." & Img64 (Min) & "."
                        & Img64 (Pat) & " (live swap #" & Img64 (Gen) & ")",
         Relation    => "",
         Summary     => "Currently running in memory",
         Technical   => "com.cubit-os.kernel | ABI " & Img64 (AMaj) & "." & Img64 (AMin),
         Status      => Top_St);

      if Has_Anchor then
         TCV.Set_Card
           (View.Trust_Chain, 2,
            Subject     => "CuBitOS Official Release Key",
            Relation    => "Signed by",
            Summary     => (if Embedded
                            then "Built into your CuBitOS startup software (cannot be changed by apps)"
                            else "Loaded from development startup disk"),
            Fingerprint => "Key ID: " & Format_Key_ID (KID),
            Technical   => (if Locked then "Pinned read-only in kernel memory"
                            else "Unlocked development anchor"),
            Status      => (if Embedded and then Locked then TCV.Trusted else TCV.Dev_Build));
      else
         TCV.Set_Card
           (View.Trust_Chain, 2,
            Subject     => "No Signing Key Found",
            Relation    => "Signed by",
            Summary     => (if Locked then "Live kernel upgrades are blocked without a verified key"
                            else "Running in local developer mode"),
            Technical   => "Kernel_Trust_Anchor_Key_ID = 0",
            Status      => (if Locked then TCV.Blocked else TCV.Dev_Build));
      end if;

      TCV.Set_Card
        (View.Trust_Chain, 3,
         Subject     => (if SB_On then "Your Computer's Secure Boot" else "Secure Boot is Turned Off"),
         Relation    => "Protected by",
         Summary     => (if SB_On and then Man_Signed
                         then "Active on this computer - untrusted startup software is blocked"
                         else "Development mode - startup files are not checked by Secure Boot"),
         Technical   => (if SB_On then "UEFI SecureBoot=on (User Mode) + signed BOOT.CCL"
                         else "UEFI SecureBoot=off"),
         Status      => (if SB_On and then Man_Signed then TCV.Trusted else TCV.Dev_Build));
   end Refresh_System_Trust_Chain;

   procedure Refresh_Builder_Key (View : in out DS.State) is
      Buf : CuBit.Memory_Loans.Buffer;
      Lent : Boolean := False;
      M : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Tag : CuBit.Messages.MessageTag;
   begin
      Refresh_System_Trust_Chain (View);
      if not CuBit.Handles.Valid (Secrets_Endpoint) then
         View.Builder_Key_Status :=
           DS.Line_Of ("secrets.svc unavailable on this profile", Available => False);
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
      if not Lent then
         View.Builder_Key_Status :=
           DS.Line_Of ("Could not allocate IPC buffer for secrets.svc", Available => False);
         return;
      end if;
      M.tag := (label => SP.Get_Builder_Certs_Operation, length => 4, protocol => 0,
                ipc => <>, reserved => 0);
      M.words := [0, 0, 0, 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Secrets_Endpoint, M, Buf, Writable => True,
         Deadline => CuBit.Messages.Deadline_After (2_000));
      CuBit.Memory_Loans.Close (Buf);
      if Tag.label = SP.Reply_OK then
         View.Builder_Key_Status :=
           DS.Line_Of ("Active local builder key: " & Suite_Label (M.words (2)) &
                       " (" & Digest_Label (M.words (3)) & ", sealed in secrets.svc)",
                       Available => True);
      elsif Tag.label = SP.Reply_Error
        and then M.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Stored))
      then
         View.Builder_Key_Status :=
           DS.Line_Of ("No local builder key yet (click Init Local Builder Key to create)",
                       Available => False);
      elsif Tag.label = SP.Reply_Error
        and then M.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Vault_Locked))
      then
         View.Builder_Key_Status :=
           DS.Line_Of ("Vault locked: unlock secrets.svc before signing", Available => False);
      else
         View.Builder_Key_Status :=
           DS.Line_Of ("Local builder key status unavailable", Available => False);
      end if;
   end Refresh_Builder_Key;

   procedure Init_Builder_Key (View : in out DS.State) is
      Buf : CuBit.Memory_Loans.Buffer;
      Lent : Boolean := False;
      M : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Tag : CuBit.Messages.MessageTag;
      Name : constant String := "local-builder";
   begin
      if not CuBit.Handles.Valid (Secrets_Endpoint) then
         View.Builder_Key_Status :=
           DS.Line_Of ("secrets.svc unavailable on this profile", Available => False);
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
      if not Lent then
         View.Builder_Key_Status :=
           DS.Line_Of ("Could not allocate IPC buffer for secrets.svc", Available => False);
         return;
      end if;
      declare
         Loan_Page : String (1 .. SP.Builder_Page_Bytes) with Import, Address => Buf.Base;
      begin
         Loan_Page (1 .. Name'Length) := Name;
         M.tag := (label => SP.Init_Builder_Key_Operation, length => 4, protocol => 0,
                   ipc => <>, reserved => 0);
         M.words := [Unsigned_64 (SP.Signature_Suite'Enum_Rep (SP.Suite_Default)),
                     0, Unsigned_64 (Name'Length), 0];
         Tag := CuBit.Memory_Loans.Call_Lending
           (Secrets_Endpoint, M, Buf, Writable => True,
            Deadline => CuBit.Messages.Deadline_After (5_000));
      end;
      CuBit.Memory_Loans.Close (Buf);
      if Tag.label = SP.Reply_OK then
         View.Builder_Key_Status :=
           DS.Line_Of ("Initialized local builder key: " & Suite_Label (M.words (2)) &
                       " (" & Digest_Label (M.words (3)) & ", sealed in secrets.svc)",
                       Available => True);
      else
         View.Builder_Key_Status :=
           DS.Line_Of ("Builder key init failed (code" & Img64 (M.words (0)) & ")",
                       Available => False);
      end if;
   end Init_Builder_Key;

   procedure Enroll_Scoped_Signer
     (Prefix   : String;
      CA_DER   : String;
      Enrolled : out Boolean;
      Status   : out Desktop_Settings.Monitor_Line)
   is
      Buf  : CuBit.Memory_Loans.Buffer;
      Lent : Boolean := False;
      M    : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Tag  : CuBit.Messages.MessageTag;
   begin
      Enrolled := False;
      if not CuBit.Handles.Valid (Secrets_Endpoint) then
         Status := DS.Line_Of ("secrets.svc unavailable on this profile");
         return;
      end if;
      if Prefix'Length = 0 or else CA_DER'Length = 0
        or else Prefix'Length + CA_DER'Length > SP.Builder_Page_Bytes
      then
         Status := DS.Line_Of ("Invalid signer prefix or certificate length");
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
      if not Lent then
         Status := DS.Line_Of ("Could not allocate IPC buffer for secrets.svc");
         return;
      end if;
      declare
         Loan_Page : String (1 .. SP.Builder_Page_Bytes) with Import, Address => Buf.Base;
      begin
         Loan_Page (1 .. Prefix'Length) := Prefix;
         Loan_Page (Prefix'Length + 1 .. Prefix'Length + CA_DER'Length) := CA_DER;
         M.tag := (label => SP.Enroll_Scoped_Signer_Operation, length => 4, protocol => 0,
                   ipc => <>, reserved => 0);
         M.words := [Unsigned_64 (Prefix'Length), Unsigned_64 (CA_DER'Length), 0, 0];
         Tag := CuBit.Memory_Loans.Call_Lending
           (Secrets_Endpoint, M, Buf, Writable => False,
            Deadline => CuBit.Messages.Deadline_After (5_000));
      end;
      CuBit.Memory_Loans.Close (Buf);
      if Tag.label = SP.Reply_OK then
         Enrolled := True;
         Status := DS.Line_Of ("Enrolled scoped app signer for " & Prefix &
                               " (" & Img64 (M.words (0)) & " trusted anchor(s))",
                               Available => True);
      else
         Status := DS.Line_Of ("Scoped signer enrollment refused (code" & Img64 (M.words (0)) & ")");
      end if;
   end Enroll_Scoped_Signer;

   procedure Handle_Action
     (View    : in out DS.State;
      Changed : out Boolean)
   is
      Action : constant DS.Snapshot_Action := View.Pending_Snap_Action;
      Sel    : constant Natural := DS.Selected_Snapshot_Number (View);
      New_N, Outc, Det, Cur, Removed, Kept : Unsigned_64 := 0;
      pragma Unreferenced (Outc, Det);
      Msg_Len : Natural := 0;
      Starred, OK : Boolean := False;
   begin
      View.Pending_Snap_Action := DS.Snap_No_Action;
      Changed := False;
      case Action is
         when DS.Snap_No_Action =>
            return;
         when DS.Snap_Action_Refresh =>
            Refresh (View);
            Changed := True;
         when DS.Snap_Action_Select =>
            Load_Selected_Diff (View);
            Changed := True;
         when DS.Snap_Action_Record =>
            if not SC.Has_Control then
               View.Snap_Feedback := DS.Line_Of ("Snapshots control role not granted");
            else
               SC.Record_Snapshot ("desktop-recorded", New_N, OK);
               if OK then
                  View.Snap_Feedback :=
                    DS.Line_Of ("Recorded snapshot #" & Img64 (New_N));
                  Refresh (View);
               else
                  View.Snap_Feedback := DS.Line_Of ("Failed to record snapshot");
               end if;
            end if;
            Changed := True;
         when DS.Snap_Action_Rollback =>
            if not SC.Has_Control then
               View.Snap_Feedback := DS.Line_Of ("Snapshots control role not granted");
            else
               SC.Rollback (0, Outc, Det, Cur, Text_Buf, Msg_Len, OK);
               if OK then
                  View.Snap_Feedback :=
                    DS.Line_Of ("Rolled back to snapshot #" & Img64 (Cur));
                  Refresh (View);
               else
                  View.Snap_Feedback :=
                    DS.Line_Of ((if Msg_Len > 0 then Text_Buf (1 .. Msg_Len)
                                 else "Rollback refused (no previous snapshot)"));
               end if;
            end if;
            Changed := True;
         when DS.Snap_Action_Try =>
            if not SC.Has_Control then
               View.Snap_Feedback := DS.Line_Of ("Snapshots control role not granted");
            else
               SC.Switch_To (Unsigned_64 (Sel), 60, Outc, Det, Cur, Text_Buf, Msg_Len, OK);
               if OK then
                  View.Snap_Feedback :=
                    DS.Line_Of ("Trying snapshot #" & Img (Sel) & " (60s auto-revert)");
                  Refresh (View);
               else
                  View.Snap_Feedback :=
                    DS.Line_Of ((if Msg_Len > 0 then Text_Buf (1 .. Msg_Len)
                                 else "Try-It switch refused"));
               end if;
            end if;
            Changed := True;
         when DS.Snap_Action_Switch =>
            if not SC.Has_Control then
               View.Snap_Feedback := DS.Line_Of ("Snapshots control role not granted");
            else
               SC.Switch_To (Unsigned_64 (Sel), 0, Outc, Det, Cur, Text_Buf, Msg_Len, OK);
               if OK then
                  View.Snap_Feedback :=
                    DS.Line_Of ("Switched to snapshot #" & Img64 (Cur));
                  Refresh (View);
               else
                  View.Snap_Feedback :=
                    DS.Line_Of ((if Msg_Len > 0 then Text_Buf (1 .. Msg_Len)
                                 else "Switch refused"));
               end if;
            end if;
            Changed := True;
         when DS.Snap_Action_Keep =>
            if SC.Has_Control then
               SC.Confirm_Try (Cur, OK);
               if OK then
                  View.Snap_Feedback :=
                    DS.Line_Of ("Kept snapshot #" & Img64 (Cur) & " permanently");
                  Refresh (View);
               else
                  View.Snap_Feedback := DS.Line_Of ("Could not confirm Try-It");
               end if;
            end if;
            Changed := True;
         when DS.Snap_Action_Revert_Try =>
            if SC.Has_Control then
               SC.Rollback (0, Outc, Det, Cur, Text_Buf, Msg_Len, OK);
               if OK then
                  View.Snap_Feedback :=
                    DS.Line_Of ("Reverted to snapshot #" & Img64 (Cur));
                  Refresh (View);
               else
                  View.Snap_Feedback := DS.Line_Of ("Revert failed");
               end if;
            end if;
            Changed := True;
         when DS.Snap_Action_Star =>
            if SC.Has_Control then
               SC.Toggle_Star (Unsigned_64 (Sel), Starred, OK);
               if OK then
                  View.Snap_Feedback :=
                    DS.Line_Of ("Snapshot #" & Img (Sel) &
                                (if Starred then " starred (protected from GC)"
                                 else " unstarred"));
                  Refresh (View);
               else
                  View.Snap_Feedback := DS.Line_Of ("Failed to toggle star");
               end if;
            end if;
            Changed := True;
         when DS.Snap_Action_Export =>
            if SC.Has_Observer then
               SC.Export_Declarative (Unsigned_64 (Sel), Text_Buf, Msg_Len, OK);
               if OK and then Msg_Len > 0 then
                  DS.Set_Snapshot_Detail
                    (View, "Exported CCL #" & Img (Sel) & " (secret-free)",
                     Text_Buf (1 .. Msg_Len));
                  View.Snap_Feedback :=
                    DS.Line_Of ("Exported declarative CCL for #" & Img (Sel) & " (0 secrets)");
               else
                  View.Snap_Feedback := DS.Line_Of ("Export failed");
               end if;
            end if;
            Changed := True;
         when DS.Snap_Action_GC =>
            if SC.Has_Control then
               SC.GC_Storehouse (5, Removed, Kept, OK);
               if OK then
                  View.Snap_Feedback :=
                    DS.Line_Of ("Storehouse GC: removed " & Img64 (Removed) &
                                ", kept " & Img64 (Kept));
               else
                  View.Snap_Feedback := DS.Line_Of ("Storehouse GC failed");
               end if;
            end if;
            Changed := True;
      end case;
   end Handle_Action;

   procedure Tick_Try_Countdown
     (View    : in out DS.State;
      Now_Ms  : Unsigned_64;
      Changed : out Boolean)
   is
      Cur, Lat, Try_Rem : Unsigned_64 := 0;
      Try_On, OK : Boolean := False;
      Prev_Sec : constant Natural := View.Snap_Try_Seconds;
      Prev_On  : constant Boolean := View.Snap_Try_Active;
   begin
      Changed := False;
      if not View.Snap_Try_Active or else not SC.Has_Observer then
         return;
      end if;
      if Last_Tick_Ms /= 0 and then Now_Ms >= Last_Tick_Ms
        and then Now_Ms - Last_Tick_Ms < 1_000
      then
         return;
      end if;
      Last_Tick_Ms := Now_Ms;
      SC.Status (Cur, Lat, Try_On, Try_Rem, OK);
      if OK then
         View.Snap_Try_Active := Try_On;
         View.Snap_Try_Seconds :=
           (if Try_Rem > Unsigned_64 (Natural'Last) then Natural'Last else Natural (Try_Rem));
         if Prev_On and then not Try_On then
            View.Snap_Feedback := DS.Line_Of ("Try-It expired: reverted automatically");
            Refresh (View);
            Changed := True;
         elsif View.Snap_Try_Seconds /= Prev_Sec then
            Changed := True;
         end if;
      end if;
   end Tick_Try_Countdown;

end Desktop_Snapshots;
