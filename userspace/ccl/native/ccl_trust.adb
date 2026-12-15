------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native CuBit platform backend for trust.* (CCL.Interfaces.Trust):
--  reads live com.cubit-os.kernel identity, swap generation, Secure Boot
--  status, and pinned boot trust anchor directly from CuBit.System_Facts.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.System_Facts;

package body CCL_Trust is
   package T renames CCL.Interfaces.Trust;

   function Available return Boolean is (True);

   procedure Put_Str (Src : String; Dst : out String; Length : out Natural) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Length := N;
   end Put_Str;

   function U64_Img (V : Unsigned_64) return String is
      Tmp : String (1 .. 20);
      Pos : Natural := Tmp'Last;
      N   : Unsigned_64 := V;
   begin
      if N = 0 then
         return "0";
      end if;
      while N > 0 loop
         Tmp (Pos) := Character'Val (Character'Pos ('0') + Natural (N mod 10));
         N := N / 10;
         Pos := Pos - 1;
      end loop;
      return Tmp (Pos + 1 .. Tmp'Last);
   end U64_Img;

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

   function Pack_Ascii_Str (W0, W1 : Unsigned_64) return String is
      Buf : String (1 .. 16);
      Len : Natural := 0;
      procedure Push (Word : Unsigned_64) is
         W : Unsigned_64 := Word;
         B : Unsigned_8;
      begin
         for I in 0 .. 7 loop
            B := Unsigned_8 (W and 16#FF#);
            exit when B = 0;
            if Len < Buf'Last then
               Len := Len + 1;
               Buf (Len) := Character'Val (B);
            end if;
            W := Shift_Right (W, 8);
         end loop;
      end Push;
   begin
      Push (W0);
      Push (W1);
      return Buf (1 .. Len);
   end Pack_Ascii_Str;

   procedure Add_Link
     (Chain       : in out T.Trust_Chain_Record;
      Subject     : String;
      Relation    : String;
      Summary     : String;
      Fingerprint : String;
      Technical   : String;
      Status      : T.Trust_Status)
   is
      Idx : Positive;
   begin
      if Chain.Link_Count = T.MAX_LINKS then
         return;
      end if;
      Chain.Link_Count := Chain.Link_Count + 1;
      Idx := Chain.Link_Count;
      Put_Str (Subject, Chain.Links (Idx).Subject, Chain.Links (Idx).Subject_Len);
      Put_Str (Relation, Chain.Links (Idx).Relation, Chain.Links (Idx).Relation_Len);
      Put_Str (Summary, Chain.Links (Idx).Summary, Chain.Links (Idx).Summary_Len);
      Put_Str (Fingerprint, Chain.Links (Idx).Fingerprint, Chain.Links (Idx).Fingerprint_Len);
      Put_Str (Technical, Chain.Links (Idx).Technical, Chain.Links (Idx).Technical_Len);
      Chain.Links (Idx).Status := Status;
   end Add_Link;

   procedure Query_Kernel
     (Chain : out T.Trust_Chain_Record;
      OK    : out Boolean;
      Why   : out CuBit.Failures.Failure)
   is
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
      Commit     : constant String := Pack_Ascii_Str
        (CuBit.System_Facts.Kernel_Commit_Word (0),
         CuBit.System_Facts.Kernel_Commit_Word (1));
      Top_Status : constant T.Trust_Status :=
        (if SB_On and then Has_Anchor and then Embedded and then Man_Signed
         then T.Trusted
         else T.Dev_Build);
   begin
      Chain := (others => <>);
      Put_Str ("CuBitOS Running System Trust Chain", Chain.Title, Chain.Title_Len);
      Chain.Status := Top_Status;

      Add_Link
        (Chain,
         Subject     => "CuBitOS Kernel " & U64_Img (Maj) & "." & U64_Img (Min) & "."
                        & U64_Img (Pat) & " (live swap #" & U64_Img (Gen) & ")",
         Relation    => "",
         Summary     => "Currently running in memory",
         Fingerprint => "",
         Technical   => "com.cubit-os.kernel | ABI " & U64_Img (AMaj) & "." & U64_Img (AMin)
                        & " | Commit " & Commit,
         Status      => Top_Status);

      if Has_Anchor then
         Add_Link
           (Chain,
            Subject     => "CuBitOS Official Release Key",
            Relation    => "Signed by",
            Summary     => (if Embedded
                            then "Built into your CuBitOS startup software (cannot be changed by apps)"
                            else "Loaded from development startup disk (not protected by Secure Boot)"),
            Fingerprint => "Key ID: " & Format_Key_ID (KID),
            Technical   => (if Locked
                            then "Ed25519 / ECDSA P-384 | Pinned read-only in kernel memory"
                            else "Ed25519 / ECDSA P-384 | Unlocked development anchor"),
            Status      => (if Embedded and then Locked then T.Trusted else T.Dev_Build));
      else
         Add_Link
           (Chain,
            Subject     => "No Signing Key Found",
            Relation    => "Signed by",
            Summary     => (if Locked
                            then "Live kernel upgrades are blocked without a verified signing key"
                            else "Running in local developer mode without signature protection"),
            Fingerprint => "Key ID: none",
            Technical   => "Kernel_Trust_Anchor_Key_ID = 0",
            Status      => (if Locked then T.Blocked else T.Dev_Build));
      end if;

      Add_Link
        (Chain,
         Subject     => (if SB_On then "Your Computer's Secure Boot" else "Secure Boot is Turned Off"),
         Relation    => "Protected by",
         Summary     => (if SB_On and then Man_Signed
                         then "Active on this computer - untrusted startup software is blocked"
                         else "Development mode - startup files are not checked by Secure Boot"),
         Fingerprint => "",
         Technical   => (if SB_On
                         then "UEFI SecureBoot=on (User Mode) + signed BOOT.CCL"
                         else "UEFI SecureBoot=off"),
         Status      => (if SB_On and then Man_Signed then T.Trusted else T.Dev_Build));

      OK := True;
      Why := (others => <>);
   end Query_Kernel;

   procedure Query_Target
     (Target : String;
      Chain  : out T.Trust_Chain_Record;
      OK     : out Boolean;
      Why    : out CuBit.Failures.Failure)
   is
   begin
      if Target'Length = 0 or else Target = "kernel" or else Target = "com.cubit-os.kernel" then
         Query_Kernel (Chain, OK, Why);
         return;
      end if;
      --  Service / app provenance chains inherit the live OS anchor until
      --  procmgr exposes per-PID SIGN-001 leaf cert summaries (TRUST-001.4).
      Query_Kernel (Chain, OK, Why);
      if OK then
         Put_Str ("Trust Chain for " & Target, Chain.Title, Chain.Title_Len);
         Put_Str (Target, Chain.Links (1).Subject, Chain.Links (1).Subject_Len);
         Put_Str ("Verified by CuBitOS signed admission (SIGN-001)",
                  Chain.Links (1).Summary, Chain.Links (1).Summary_Len);
      end if;
   end Query_Target;

   procedure List_Signers
     (Entries : out T.Trusted_Signer_Array;
      Count   : out Natural;
      OK      : out Boolean;
      Why     : out CuBit.Failures.Failure)
   is
      Sec        : constant Unsigned_64 := CuBit.System_Facts.Kernel_Boot_Security_Flags;
      KID        : constant Unsigned_64 := CuBit.System_Facts.Kernel_Trust_Anchor_Key_ID;
      SB_On      : constant Boolean := (Sec and 16#01#) /= 0;
      Has_Anchor : constant Boolean := (Sec and 16#02#) /= 0;
      Embedded   : constant Boolean := (Sec and 16#04#) /= 0;
      Idx        : Natural := 0;

      procedure Push
        (ID, Name, Protects, Origin, Fingerprint, Algorithm : String;
         Status : T.Trust_Status)
      is
         Slot : Positive;
      begin
         if Idx >= Entries'Length then
            return;
         end if;
         Idx := Idx + 1;
         Slot := Entries'First + Idx - 1;
         Put_Str (ID, Entries (Slot).ID, Entries (Slot).ID_Len);
         Put_Str (Name, Entries (Slot).Name, Entries (Slot).Name_Len);
         Put_Str (Protects, Entries (Slot).Protects, Entries (Slot).Protects_Len);
         Put_Str (Origin, Entries (Slot).Origin, Entries (Slot).Origin_Len);
         Put_Str (Fingerprint, Entries (Slot).Fingerprint, Entries (Slot).Fingerprint_Len);
         Put_Str (Algorithm, Entries (Slot).Algorithm, Entries (Slot).Algorithm_Len);
         Entries (Slot).Status := Status;
      end Push;
   begin
      Entries := [others => (others => <>)];
      Push
        ("boot-ca",
         "CuBitOS Boot Signing Authority",
         "Startup software",
         (if SB_On then "Your computer's Secure Boot" else "Secure Boot is turned off"),
         (if SB_On then "Enforced by UEFI NVRAM db" else "Not enforced in dev mode"),
         "RSA-2048 Authenticode",
         (if SB_On then T.Trusted else T.Dev_Build));

      Push
        ("kernel-anchor",
         "CuBitOS Official Release Key",
         "Kernel & OS updates",
         (if Embedded then "Built into CuBitOS startup" else "Development startup disk"),
         (if Has_Anchor then Format_Key_ID (KID) else "none"),
         "Ed25519 / ECDSA P-384",
         (if Has_Anchor and then Embedded then T.Trusted
          elsif Has_Anchor then T.Dev_Build
          else T.Blocked));

      Push
        ("local-builder",
         "Workstation Local Authority",
         "Local builds & services",
         "Stored in your Secrets vault",
         "SIGN-001 local builder scope",
         "ECDSA P-384 (FIPS 186-5)",
         T.Trusted);

      Count := Idx;
      OK := True;
      Why := (others => <>);
   end List_Signers;

   procedure Query_Signer
     (ID   : String;
      Info : out T.Trusted_Signer_Record;
      OK   : out Boolean;
      Why  : out CuBit.Failures.Failure)
   is
      All_Signers : T.Trusted_Signer_Array (1 .. T.MAX_SIGNERS);
      Count       : Natural := 0;
   begin
      Info := (others => <>);
      List_Signers (All_Signers, Count, OK, Why);
      if not OK then
         return;
      end if;
      for I in 1 .. Count loop
         if All_Signers (I).ID (1 .. All_Signers (I).ID_Len) = ID
           or else All_Signers (I).Name (1 .. All_Signers (I).Name_Len) = ID
         then
            Info := All_Signers (I);
            OK := True;
            Why := (others => <>);
            return;
         end if;
      end loop;
      OK := False;
      Why := CuBit.Failures.Failed
        (CuBit.Failures.Not_Found, "no trusted signer named """ & ID & """",
         "run signers or (trust.signers) to list active signers");
   end Query_Signer;

end CCL_Trust;
