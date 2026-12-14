------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Linux host preview / unit-test backend for trust.* (CCL.Interfaces.Trust).
------------------------------------------------------------------------------
pragma Ada_2022;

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
   begin
      Chain := (others => <>);
      Put_Str ("CuBitOS Running System Trust Chain", Chain.Title, Chain.Title_Len);
      Chain.Status := T.Trusted;
      Add_Link
        (Chain,
         Subject     => "CuBitOS Kernel 0.2.0 (live swap #1)",
         Relation    => "",
         Summary     => "Signed Dec 14, 2026 17:40 UTC - Currently running in memory",
         Fingerprint => "",
         Technical   => "com.cubit-os.kernel 0.2.0 | ABI 1.0 | SVN 2",
         Status      => T.Trusted);
      Add_Link
        (Chain,
         Subject     => "CuBitOS Official Release Key",
         Relation    => "Signed by",
         Summary     => "Built into your CuBitOS startup software (cannot be changed by apps)",
         Fingerprint => "Key ID: 0x523c-b7ae-a943-df46",
         Technical   => "Ed25519 / ECDSA P-384 | Embedded in BOOTX64.EFI (.rodata)",
         Status      => T.Trusted);
      Add_Link
        (Chain,
         Subject     => "Your Computer's Secure Boot",
         Relation    => "Protected by",
         Summary     => "Active on this computer - untrusted startup software is blocked",
         Fingerprint => "",
         Technical   => "UEFI SecureBoot=on (User Mode) + signed BOOT.CCL",
         Status      => T.Trusted);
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
      Query_Kernel (Chain, OK, Why);
      Put_Str ("Trust Chain for " & Target, Chain.Title, Chain.Title_Len);
      Put_Str (Target, Chain.Links (1).Subject, Chain.Links (1).Subject_Len);
      Put_Str ("Verified by CuBitOS signed admission (SIGN-001)",
               Chain.Links (1).Summary, Chain.Links (1).Summary_Len);
   end Query_Target;

   procedure List_Signers
     (Entries : out T.Trusted_Signer_Array;
      Count   : out Natural;
      OK      : out Boolean;
      Why     : out CuBit.Failures.Failure)
   is
      Idx : Natural := 0;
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
      Push ("boot-ca", "CuBitOS Boot Signing Authority", "Startup software",
            "Your computer's Secure Boot", "f529-4b53-a6d9-88b6-...", "RSA-2048 Authenticode", T.Trusted);
      Push ("kernel-anchor", "CuBitOS Official Release Key", "Kernel & OS updates",
            "Built into CuBitOS startup", "0x523c-b7ae-a943-df46", "Ed25519 / ECDSA P-384", T.Trusted);
      Push ("local-builder", "Workstation Local Authority", "Local builds & services",
            "Stored in your Secrets vault", "SIGN-001 local builder scope", "ECDSA P-384", T.Trusted);
      Push ("yubikey-piv", "Hardware Key (PIV)", "Admin & SSH signing",
            "Hardware key (touch required)", "Slot 9c (ECDSA P-384)", "ECDSA P-384", T.Trusted);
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
