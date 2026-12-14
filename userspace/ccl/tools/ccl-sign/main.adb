-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
-- SPDX-License-Identifier: GPL-3.0-or-later
--
-- ccl-sign, the host signer and verifier (SIGN-001, docs/signed-binaries.md
-- section 7), over the proved units in userspace/lib/signing:
--
--   ccl-sign init   --signing DIR --name NAME
--        Makes DIR (mode 0700, empty or absent) with a "built by" CA
--        (NAME builder CA, ten years, pathLen 0) and a code-signing leaf
--        under it (NAME builder, two years); the key files are 0600.
--   ccl-sign sign   --signing DIR [--purpose program|shared-image] INPUT OUTPUT
--        OUTPUT is INPUT with the envelope appended. A file this key already
--        signed is copied unchanged; one signed by another key is refused.
--   ccl-sign verify --anchor CA.der... [--purpose P] [--identity ID
--                   --authority application|service|hardware] FILE
--        Exit 0 when admitted, 1 when refused.
--   ccl-sign digest FILE
--        SHA-384 of the payload (the whole file when it is unsigned), to
--        compare builds signed by different keys.
--
-- Exit 2 for a usage error or a refusal to sign. No key is printed.
-------------------------------------------------------------------------------
with Ada.Command_Line;
with Ada.Containers.Indefinite_Vectors;
with Ada.Directories;
with Ada.Environment_Variables;
with Ada.Exceptions;
with Ada.Text_IO;
with Interfaces;
with SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA384;
with X509;
with CuBit.Certificate_Encoder;
with CuBit.Signed_Admission;
with CuBit.Signed_Admission.Certificates;
with CuBit.Signed_Admission.Decisions;
with CuBit.Signed_Admission.Envelopes;
with CuBit.Signed_Admission.Trust_Lists;
with CuBit.Signing_Keys;
with CuBit_Gatekeeper_Policy;
with CuBit_Trust_Chains;
with Host_Signing;

procedure Main is
   use Ada.Command_Line;
   use Ada.Text_IO;
   use type SPARKNaCl.Byte_Seq;
   use type SPARKNaCl.N32;
   use type X509.N32;
   use type CuBit.Certificate_Encoder.Issue_Result;
   use type CuBit.Signed_Admission.Envelopes.Parse_Status;
   use type CuBit.Signed_Admission.Refusal_Reason;
   use type CuBit.Signed_Admission.Trust_Lists.Decode_Status;
   package Admission renames CuBit.Signed_Admission;
   package Trust_Lists renames CuBit.Signed_Admission.Trust_Lists;
   package Encoder renames CuBit.Certificate_Encoder;
   package Keys renames CuBit.Signing_Keys;
   package Text_Vectors is new Ada.Containers.Indefinite_Vectors (Positive, String);

   Usage_Error : exception;

   --  Certificate lifetimes for host development keys (named, not
   --  defaults a caller must know): the CA outlives many leaves.
   CA_Years   : constant := 10;
   Leaf_Years : constant := 2;
   CA_Path_Length : constant := 0;   --  the host CA signs leaves directly

   Exit_Refused : constant Exit_Status := 1;
   Exit_Usage   : constant Exit_Status := 2;

   function "/" (Directory, Name : String) return String is (Directory & "/" & Name);

   --  Options and operands.
   Command : constant String := (if Argument_Count >= 1 then Argument (1) else "");
   type Text_Access is access String;
   Signing_Directory, Name_Option, Purpose_Option, Identity_Option, Authority_Option : Text_Access := null;
   Namespace_Option, Output_Option, Trust_List_Option : Text_Access := null;
   Anchor_Paths : Text_Vectors.Vector;
   Operands : Text_Vectors.Vector;

   procedure Parse is
      I : Positive := 2;
      procedure Value (Target : in out Text_Access) is
      begin
         if Target /= null then
            raise Usage_Error with Argument (I) & " is given twice";
         elsif I = Argument_Count then
            raise Usage_Error with Argument (I) & " needs a value";
         end if;
         Target := new String'(Argument (I + 1));
         I := I + 1;
      end Value;
   begin
      while I <= Argument_Count loop
         declare
            A : constant String := Argument (I);
         begin
            if A = "--signing" then Value (Signing_Directory);
            elsif A = "--name" then Value (Name_Option);
            elsif A = "--purpose" then Value (Purpose_Option);
            elsif A = "--identity" then Value (Identity_Option);
            elsif A = "--authority" then Value (Authority_Option);
            elsif A = "--namespace" then Value (Namespace_Option);
            elsif A = "--output" then Value (Output_Option);
            elsif A = "--trust-list" then Value (Trust_List_Option);
            elsif A = "--anchor" then
               if I = Argument_Count then
                  raise Usage_Error with "--anchor needs a value";
               end if;
               Anchor_Paths.Append (Argument (I + 1));
               I := I + 1;
            elsif A'Length > 2 and then A (A'First .. A'First + 1) = "--" then
               raise Usage_Error with "unknown option " & A;
            else
               Operands.Append (A);
            end if;
         end;
         I := I + 1;
      end loop;
   end Parse;

   function Required (Option : Text_Access; Name : String) return String is
   begin
      if Option = null then
         raise Usage_Error with Command & " needs " & Name;
      end if;
      return Option.all;
   end Required;

   --  Resolve signing directory without forcing boilerplate --signing flags:
   --  1. Explicit --signing DIR
   --  2. CUBIT_SIGNING environment variable
   --  3. $HOME/.config/cubit/signing
   function Resolve_Signing_Dir return String is
   begin
      if Signing_Directory /= null then
         return Signing_Directory.all;
      elsif Ada.Environment_Variables.Exists ("CUBIT_SIGNING")
        and then Ada.Environment_Variables.Value ("CUBIT_SIGNING")'Length > 0
      then
         return Ada.Environment_Variables.Value ("CUBIT_SIGNING");
      elsif Ada.Environment_Variables.Exists ("HOME")
        and then Ada.Environment_Variables.Value ("HOME")'Length > 0
      then
         return Ada.Environment_Variables.Value ("HOME") & "/.config/cubit/signing";
      end if;
      raise Usage_Error with Command & " needs --signing DIR (or CUBIT_SIGNING / HOME)";
   end Resolve_Signing_Dir;

   function Base64_Encode (Data : SPARKNaCl.Byte_Seq) return String is
      use Interfaces;
      Alpha : constant String (1 .. 64) :=
        "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
      N     : constant Natural := Data'Length;
      Out_L : constant Natural := ((N + 2) / 3) * 4;
      Buf   : String (1 .. Out_L);
      I     : Natural := 0;
      P     : Positive := 1;
   begin
      while I < N loop
         declare
            B0 : constant Unsigned_32 := Unsigned_32 (Data (Data'First + SPARKNaCl.N32 (I)));
            Has1 : constant Boolean := I + 1 < N;
            Has2 : constant Boolean := I + 2 < N;
            B1 : constant Unsigned_32 :=
              (if Has1 then Unsigned_32 (Data (Data'First + SPARKNaCl.N32 (I + 1))) else 0);
            B2 : constant Unsigned_32 :=
              (if Has2 then Unsigned_32 (Data (Data'First + SPARKNaCl.N32 (I + 2))) else 0);
            T  : constant Unsigned_32 := Shift_Left (B0, 16) or Shift_Left (B1, 8) or B2;
         begin
            Buf (P)     := Alpha (Natural (Shift_Right (T, 18) and 63) + 1);
            Buf (P + 1) := Alpha (Natural (Shift_Right (T, 12) and 63) + 1);
            Buf (P + 2) := (if Has1 then Alpha (Natural (Shift_Right (T, 6) and 63) + 1) else '=');
            Buf (P + 3) := (if Has2 then Alpha (Natural (T and 63) + 1) else '=');
            I := I + 3;
            P := P + 4;
         end;
      end loop;
      return Buf;
   end Base64_Encode;

   procedure Operand_Count (Count : Natural) is
   begin
      if Natural (Operands.Length) /= Count then
         raise Usage_Error with Command & " takes" & Count'Image & " operand" & (if Count = 1 then "" else "s");
      end if;
   end Operand_Count;

   function Purpose_Of return Admission.Purpose is
   begin
      if Purpose_Option = null or else Purpose_Option.all = "program" then
         return Admission.Program;
      elsif Purpose_Option.all = "shared-image" then
         return Admission.Shared_Image;
      elsif Purpose_Option.all = "generation-record" then
         return Admission.Generation_Record;
      elsif Purpose_Option.all = "boot-image" then
         return Admission.Boot_Image;
      elsif Purpose_Option.all = "trust-list" then
         return Admission.Trust_List;
      end if;
      raise Usage_Error with "--purpose is program, shared-image, generation-record, boot-image, or trust-list";
   end Purpose_Of;

   ---------------------------------------------------------------------------
   --  init
   ---------------------------------------------------------------------------

   function Plus_Years (T : X509.Date_Time; Years : Natural) return X509.Date_Time is
      Result : X509.Date_Time := T;
      February : constant := 2;
      Last_Common_Day : constant := 28;
   begin
      Result.Year := T.Year + Years;
      if T.Month = February and then T.Day > Last_Common_Day then
         Result.Day := Last_Common_Day;
      end if;
      return Result;
   end Plus_Years;

   procedure New_Key (D : out Keys.Scalar; Q : out Keys.Point) is
      OK : Boolean;
   begin
      loop
         Host_Signing.Random (D);
         exit when Keys.Strong (D);
      end loop;
      Keys.Public_Of (D, Host_Signing.Mask, Q);
      Keys.Check_Pair (D, Q, Host_Signing.Mask, OK);
      if not OK then
         D := [others => 0];
         raise Host_Signing.Signing_Error with "a new key failed the pairwise consistency test";
      end if;
   end New_Key;

   function Issue
     (Kind : Encoder.Certificate_Kind; Subject : String; Subject_Key : Keys.Point;
      Issuer : X509.Byte_Seq; Issuer_Key : Keys.Scalar; From, Until_Date : X509.Date_Time;
      Path : Encoder.Path_Length) return X509.Byte_Seq
   is
      R : Encoder.Request;
      Out_DER : Encoder.Encoded_Certificate;
      Length : X509.N32;
      Result : Encoder.Issue_Result;
   begin
      if Subject'Length > Encoder.Max_Name_Length then
         raise Usage_Error with "--name is too long for a certificate name";
      end if;
      R.Kind := Kind;
      R.Subject.Length := Subject'Length;
      R.Subject.Data (1 .. Subject'Length) := Subject;
      Host_Signing.Random (R.Serial);
      R.Not_Before := From;
      R.Not_After := Until_Date;
      R.Subject_Key := Subject_Key;
      R.Path := Path;
      Encoder.Issue (R, Issuer, Issuer_Key, From, Host_Signing.Mask, Out_DER, Length, Result);
      if Result /= Encoder.Issued then
         raise Host_Signing.Signing_Error with "cannot issue " & Subject & ": " & Result'Image;
      end if;
      return Out_DER (0 .. Length - 1);
   end Issue;

   function To_Bytes (B : X509.Byte_Seq) return SPARKNaCl.Byte_Seq is
      Result : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (B'Length) - 1);
   begin
      for I in Result'Range loop
         Result (I) := B (B'First + X509.N32 (I));
      end loop;
      return Result;
   end To_Bytes;

   Development_CA_Label   : constant String := " development builder CA (not for production)";
   Development_Leaf_Label : constant String := " development builder (not for production)";
   Development_Name_Room  : constant Natural :=
     Encoder.Max_Name_Length - Development_CA_Label'Length;

   procedure Init is
      Directory : constant String := Required (Signing_Directory, "--signing DIR");
      Given : constant String := Required (Name_Option, "--name NAME");
      --  A host key is a development key, and its certificates say so, so a
      --  program signed with it is never mistaken for a production build:
      --  "<name> development builder CA (not for production)". X.520 bounds
      --  a common name at 64 characters, so the given name is cut to leave
      --  room for the label.
      Name : constant String :=
        Given (Given'First .. Given'First - 1 + Natural'Min (Given'Length, Development_Name_Room));
      CA_D, Leaf_D : Keys.Scalar;
      CA_Q, Leaf_Q : Keys.Point;
      Key_File : Keys.Key_File;
      From : constant X509.Date_Time := Host_Signing.Now;
   begin
      Operand_Count (0);
      Host_Signing.Make_Private_Directory (Directory);
      New_Key (CA_D, CA_Q);
      New_Key (Leaf_D, Leaf_Q);
      declare
         No_Issuer : constant X509.Byte_Seq (0 .. 0) := [0];
         CA : constant X509.Byte_Seq :=
           Issue (Encoder.Root_CA, Name & Development_CA_Label, CA_Q, No_Issuer, CA_D,
                  From, Plus_Years (From, CA_Years), CA_Path_Length);
         Leaf : constant X509.Byte_Seq :=
           Issue (Encoder.Code_Signing_Leaf, Name & Development_Leaf_Label, Leaf_Q, CA, CA_D,
                  From, Plus_Years (From, Leaf_Years), 0);
      begin
         Keys.Encode_Key (CA_D, CA_Q, Key_File);
         Host_Signing.Write_File (Directory / Host_Signing.CA_Key_Name, Key_File, Host_Signing.Private_File);
         Keys.Encode_Key (Leaf_D, Leaf_Q, Key_File);
         Host_Signing.Write_File (Directory / Host_Signing.Leaf_Key_Name, Key_File, Host_Signing.Private_File);
         Key_File := [others => 0];
         CA_D := [others => 0];
         Leaf_D := [others => 0];
         Host_Signing.Write_File
           (Directory / Host_Signing.CA_Certificate_Name, To_Bytes (CA), Host_Signing.Public_File);
         Host_Signing.Write_File
           (Directory / Host_Signing.Leaf_Certificate_Name, To_Bytes (Leaf), Host_Signing.Public_File);
         Put_Line ("ccl-sign: made a host development signing key in " & Directory);
         Put_Line ("  CA     " & Name & Development_CA_Label & ", SHA-384 "
                   & Host_Signing.Hex (Admission.Certificates.Certificate_Digest (CA)));
         Put_Line ("  leaf   " & Name & Development_Leaf_Label & ", valid until" & Plus_Years (From, Leaf_Years).Year'Image);
         Put_Line ("  images name the CA with --import cubit-signing-ca=" & (Directory / Host_Signing.CA_Certificate_Name));
      end;
   end Init;

   ---------------------------------------------------------------------------
   --  sign
   ---------------------------------------------------------------------------

   procedure Sign is
      Directory : constant String := Resolve_Signing_Dir;
      Signer : Host_Signing.Signer;
   begin
      Operand_Count (2);
      Host_Signing.Load (Signer, Directory);
      declare
         Input : constant String := Operands (1);
         Output : constant String := Operands (2);
         Data : Host_Signing.Bytes_Access := Host_Signing.Read_File (Input);
         Mode : constant Natural := Host_Signing.Mode_Of (Input);
      begin
         if Host_Signing.Has_Footer (Data.all) then
            declare
               Anchors : Host_Signing.Anchor_List :=
                 [1 => new SPARKNaCl.Byte_Seq'(To_Bytes (Host_Signing.Anchor_DER (Signer)))];
               V : constant Admission.Verification := Host_Signing.Verify (Data.all, Anchors, Purpose_Of);
            begin
               Host_Signing.Free (Anchors (1));
               if V.Verified
                 and then V.Signer.Leaf_Digest =
                   Admission.Certificates.Certificate_Digest (Host_Signing.Leaf_DER (Signer))
               then
                  if Input /= Output then
                     Host_Signing.Write_File (Output, Data.all, Mode);
                  end if;
                  Put_Line ("ccl-sign: " & Input & " is already signed by this key");
                  Host_Signing.Free (Data);
                  return;
               end if;
               Host_Signing.Free (Data);
               raise Host_Signing.Signing_Error with Input & " already carries a signature by another key or"
                 & " a damaged one; sign the unsigned program instead";
            end;
         end if;
         Host_Signing.Write_File (Output, Data.all, Mode, Host_Signing.Sign (Signer, Data.all, Purpose_Of));
         Host_Signing.Free (Data);
      end;
   end Sign;

   ---------------------------------------------------------------------------
   --  verify
   ---------------------------------------------------------------------------

   function Authority_Of (Text : String) return Admission.Requested_Authority is
   begin
      if Text = "application" then
         return Admission.Application_Authority;
      elsif Text = "service" then
         return Admission.Service_Authority;
      elsif Text = "hardware" then
         return Admission.Hardware_Or_System_Authority;
      end if;
      raise Usage_Error with "--authority is application, service or hardware";
   end Authority_Of;

   procedure Verify is
   begin
      Operand_Count (1);
      if Trust_List_Option /= null then
         if not Anchor_Paths.Is_Empty then
            raise Usage_Error with "use either --trust-list or --anchor, not both";
         end if;
         declare
            Blob   : Host_Signing.Bytes_Access :=
              Host_Signing.Read_File (Trust_List_Option.all, Trust_Lists.Max_Trust_List_Bytes);
            Data   : Host_Signing.Bytes_Access := Host_Signing.Read_File (Operands (1));
            Store  : Trust_Lists.Trust_Store;
            Status : Trust_Lists.Decode_Status;
         begin
            Trust_Lists.Decode (Blob.all, Store, Status);
            Host_Signing.Free (Blob);
            if Status /= Trust_Lists.Decoded then
               Host_Signing.Free (Data);
               raise Host_Signing.Signing_Error with "invalid trust-list (" & Status'Image & ")";
            end if;
            if Store.Anchor_Count = 0 then
               Host_Signing.Free (Data);
               Put_Line ("refused: UNTRUSTED_BUILDER (NO_ANCHOR)");
               Set_Exit_Status (Exit_Refused);
               return;
            end if;
            declare
               Rev : constant Admission.Revocation_Set (0, 0, 0) :=
                 (Keys => 0, Certificates => 0, Programs => 0, others => <>);
               V : constant Admission.Verification :=
                 Admission.Decisions.Verify
                   (File        => Data.all,
                    Expected    => Purpose_Of,
                    Anchors     => Store.Anchors (1 .. Store.Anchor_Count),
                    Revoked_Set => Rev);
               Identity : Admission.Identity_Text;
            begin
               Host_Signing.Free (Data);
               if not V.Verified then
                  Put_Line ("refused: " & V.Reason'Image & " (" & V.Detail'Image & ")");
                  Set_Exit_Status (Exit_Refused);
                  return;
               end if;
               if Identity_Option /= null then
                  if Identity_Option'Length > Admission.Max_Identity_Length then
                     raise Usage_Error with "--identity is longer than" & Admission.Max_Identity_Length'Image;
                  end if;
                  Identity.Length := Identity_Option'Length;
                  Identity.Data (1 .. Identity.Length) := Identity_Option.all;
                  declare
                     A : constant Admission.Admission :=
                       Admission.Decisions.Admit
                         (V         => V,
                          Anchors   => Store.Anchors (1 .. Store.Anchor_Count),
                          Prefixes  => Store.Prefixes (1 .. Store.Prefix_Count),
                          Identity  => Identity,
                          Requested => (if Authority_Option = null then Admission.Application_Authority
                                        else Authority_Of (Authority_Option.all)));
                  begin
                     if not A.Admitted then
                        Put_Line ("refused: " & A.Reason'Image & " (" & A.Detail'Image & ")");
                        Set_Exit_Status (Exit_Refused);
                        return;
                     end if;
                  end;
               end if;
               Put_Line ("admitted: signed by """ & V.Signer.Name.Data (1 .. V.Signer.Name.Length)
                         & """, SHA-384 " & Host_Signing.Hex (V.Signer.Payload_Digest));
            end;
            return;
         end;
      end if;
      if Anchor_Paths.Is_Empty then
         raise Usage_Error with "verify needs at least one --anchor CA.der or --trust-list FILE";
      end if;
      declare
         Anchors : Host_Signing.Anchor_List (1 .. Natural (Anchor_Paths.Length));
         Data : Host_Signing.Bytes_Access := Host_Signing.Read_File (Operands (1));
      begin
         for I in Anchors'Range loop
            Anchors (I) := Host_Signing.Read_File (Anchor_Paths (I), Admission.Max_Certificate_Length);
         end loop;
         declare
            V : constant Admission.Verification := Host_Signing.Verify (Data.all, Anchors, Purpose_Of);
            Everything : constant Admission.Prefix_Array := [1 => (Length => 1, Data => [others => '*'])];
            Trust : Admission.Anchor_Array (Anchors'Range);
            Identity : Admission.Identity_Text;
         begin
            Host_Signing.Free (Data);
            if not V.Verified then
               Put_Line ("refused: " & V.Reason'Image & " (" & V.Detail'Image & ")");
               Set_Exit_Status (Exit_Refused);
               return;
            end if;
            if Identity_Option /= null then
               if Identity_Option'Length > Admission.Max_Identity_Length then
                  raise Usage_Error with "--identity is longer than" & Admission.Max_Identity_Length'Image;
               end if;
               Identity.Length := Identity_Option'Length;
               Identity.Data (1 .. Identity.Length) := Identity_Option.all;
               for I in Trust'Range loop
                  Trust (I).Ceiling := Admission.Hardware_And_System;
                  Trust (I).Last_Prefix := 1;
               end loop;
               declare
                  A : constant Admission.Admission :=
                    Admission.Decisions.Admit
                      (V, Trust, Everything, Identity,
                       Authority_Of (Required (Authority_Option, "--authority")));
               begin
                  if not A.Admitted then
                     Put_Line ("refused: " & A.Reason'Image & " (" & A.Detail'Image & ")");
                     Set_Exit_Status (Exit_Refused);
                     return;
                  end if;
               end;
            end if;
            Put_Line ("admitted: signed by '" & V.Signer.Name.Data (1 .. V.Signer.Name.Length)
                      & "' under anchor" & V.Signer.Anchor'Image & " ("
                      & Anchor_Paths (V.Signer.Anchor) & ")");
            Put_Line ("  payload " & Host_Signing.Hex (V.Signer.Payload_Digest) & "  "
                      & V.Signer.Payload_Length'Image & " bytes");
            for A of Anchors loop
               Host_Signing.Free (A);
            end loop;
         end;
      end;
   end Verify;

   ---------------------------------------------------------------------------
   --  digest
   ---------------------------------------------------------------------------

   procedure Digest is
   begin
      Operand_Count (1);
      declare
         Data : Host_Signing.Bytes_Access := Host_Signing.Read_File (Operands (1));
         E : constant Admission.Envelopes.Envelope := Admission.Envelopes.Parse (Data.all);
         Length : constant SPARKNaCl.N32 :=
           (if E.Status = Admission.Envelopes.Parsed then E.Payload_Length else Data'Length);
      begin
         Put_Line (Host_Signing.Hex (SPARKTLSCrypto.Hashing.SHA384.Hash (Data (0 .. Length - 1)))
                   & "  " & Operands (1)
                   & (if E.Status = Admission.Envelopes.Parsed then " (signed payload)"
                      elsif E.Status = Admission.Envelopes.Malformed then " (damaged envelope; whole file)"
                      else " (unsigned)"));
         Host_Signing.Free (Data);
      end;
   end Digest;

   ---------------------------------------------------------------------------
   --  dev-init (TRUST-001.5): idempotent zero-config local developer signing
   ---------------------------------------------------------------------------

   procedure Dev_Init is
      Directory : constant String := Resolve_Signing_Dir;
      CA_Path   : constant String := Directory / Host_Signing.CA_Certificate_Name;
   begin
      Operand_Count (0);
      if Ada.Directories.Exists (CA_Path) then
         declare
            Signer : Host_Signing.Signer;
         begin
            Host_Signing.Load (Signer, Directory);
            declare
               Hex : constant String :=
                 Host_Signing.Hex (Admission.Certificates.Certificate_Digest (Host_Signing.Anchor_DER (Signer)));
            begin
               Put_Line ("ccl-sign: developer signing key already active in " & Directory);
               Put_Line ("  CA SHA-384  " & CuBit_Trust_Chains.Text_Slice
                           (CuBit_Trust_Chains.Format_Grouped_Hex (Hex, 12)));
               Put_Line ("  export CUBIT_SIGNING=" & Directory);
            end;
            return;
         end;
      end if;

      if Signing_Directory = null then
         Signing_Directory := new String'(Directory);
      end if;
      if Name_Option = null then
         if Ada.Environment_Variables.Exists ("USER")
           and then Ada.Environment_Variables.Value ("USER")'Length > 0
         then
            Name_Option := new String'(Ada.Environment_Variables.Value ("USER"));
         else
            Name_Option := new String'("local");
         end if;
      end if;
      Init;
      Put_Line ("  export CUBIT_SIGNING=" & Directory);
   end Dev_Init;

   ---------------------------------------------------------------------------
   --  publish-init (TRUST-001.5): generate ECDSA P-384 publisher CA + ready-
   --  to-host typed CCL Trusted_Signer record for .well-known/cubit-ca.ccl
   ---------------------------------------------------------------------------

   procedure Publish_Init is
      package GK renames CuBit_Gatekeeper_Policy;
      package TC renames CuBit_Trust_Chains;
      NS        : constant String := Required (Namespace_Option, "--namespace com.example");
      Given     : constant String := Required (Name_Option, "--name ""Publisher Name""");
      Directory : constant String := Resolve_Signing_Dir;
      Out_Path  : constant String := (if Output_Option /= null then Output_Option.all else Directory / "cubit-ca.ccl");
      URL_Buf   : String (1 .. GK.Max_URL_Length);
      URL_Len   : GK.URL_Length;
      URL_OK    : Boolean;
      CA_Path   : constant String := Directory / Host_Signing.CA_Certificate_Name;
      From      : constant X509.Date_Time := Host_Signing.Now;
      CA_Suffix : constant String := " Publisher CA";
      LF_Suffix : constant String := " Release Signer";
      Max_Base  : constant Natural := Encoder.Max_Name_Length - LF_Suffix'Length;
      Base_Name : constant String :=
        Given (Given'First .. Given'First - 1 + Natural'Min (Given'Length, Max_Base));
   begin
      Operand_Count (0);
      GK.Derive_Publisher_URL (NS, URL_Buf, URL_Len, URL_OK);
      if not URL_OK then
         raise Usage_Error with "invalid or reserved --namespace """ & NS
           & """ (must be lowercase reverse-DNS like com.acme, never com.cubit-os or *)";
      end if;

      if not Ada.Directories.Exists (CA_Path) then
         declare
            CA_D, Leaf_D : Keys.Scalar;
            CA_Q, Leaf_Q : Keys.Point;
            Key_File     : Keys.Key_File;
            No_Issuer    : constant X509.Byte_Seq (0 .. 0) := [0];
         begin
            Host_Signing.Make_Private_Directory (Directory);
            New_Key (CA_D, CA_Q);
            New_Key (Leaf_D, Leaf_Q);
            declare
               CA : constant X509.Byte_Seq :=
                 Issue (Encoder.Root_CA, Base_Name & CA_Suffix, CA_Q, No_Issuer, CA_D,
                        From, Plus_Years (From, CA_Years), CA_Path_Length);
               Leaf : constant X509.Byte_Seq :=
                 Issue (Encoder.Code_Signing_Leaf, Base_Name & LF_Suffix, Leaf_Q, CA, CA_D,
                        From, Plus_Years (From, Leaf_Years), 0);
            begin
               Keys.Encode_Key (CA_D, CA_Q, Key_File);
               Host_Signing.Write_File (Directory / Host_Signing.CA_Key_Name, Key_File, Host_Signing.Private_File);
               Keys.Encode_Key (Leaf_D, Leaf_Q, Key_File);
               Host_Signing.Write_File (Directory / Host_Signing.Leaf_Key_Name, Key_File, Host_Signing.Private_File);
               Key_File := [others => 0];
               CA_D := [others => 0];
               Leaf_D := [others => 0];
               Host_Signing.Write_File (CA_Path, To_Bytes (CA), Host_Signing.Public_File);
               Host_Signing.Write_File
                 (Directory / Host_Signing.Leaf_Certificate_Name, To_Bytes (Leaf), Host_Signing.Public_File);
            end;
         end;
      end if;

      declare
         Signer  : Host_Signing.Signer;
         CA_DER  : Host_Signing.Bytes_Access;
         Hex_FP  : String (1 .. 96);
         F       : File_Type;
      begin
         Host_Signing.Load (Signer, Directory);
         Hex_FP := Host_Signing.Hex (Admission.Certificates.Certificate_Digest (Host_Signing.Anchor_DER (Signer)));
         CA_DER := Host_Signing.Read_File (CA_Path, Admission.Max_Certificate_Length);
         Create (F, Out_File, Out_Path);
         Put_Line (F, "# CuBitOS Publisher Trust Declaration (SIGN-001 / TRUST-001.5)");
         Put_Line (F, "# Host at: " & URL_Buf (1 .. URL_Len));
         Put_Line (F, "(Trusted_Signer");
         Put_Line (F, "  id => """ & NS & """");
         Put_Line (F, "  name => """ & Base_Name & """");
         Put_Line (F, "  namespace => """ & NS & """");
         Put_Line (F, "  protects => ""Apps from " & NS & ".*""");
         Put_Line (F, "  ceiling => ""Application_Authority""");
         Put_Line (F, "  origin => """ & URL_Buf (1 .. URL_Len) & """");
         Put_Line (F, "  algorithm => ""ECDSA P-384 / SHA-384""");
         Put_Line (F, "  fingerprint => """ & TC.Text_Slice (TC.Format_Grouped_Hex (Hex_FP, 12)) & """");
         Put_Line (F, "  ca_der_base64 => """ & Base64_Encode (CA_DER.all) & """)");
         Close (F);
         Host_Signing.Free (CA_DER);

         Put_Line ("ccl-sign: publisher signing CA ready in " & Directory);
         Put_Line ("  namespace    " & NS & ".* (Application_Authority ceiling)");
         Put_Line ("  fingerprint  " & TC.Text_Slice (TC.Format_Grouped_Hex (Hex_FP, 12)));
         Put_Line ("  declaration  " & Out_Path);
         Put_Line ("  host at      " & URL_Buf (1 .. URL_Len));
      end;
   end Publish_Init;

   ---------------------------------------------------------------------------
   --  inspect (TRUST-001.1 / TRUST-001.5): plain-English Trust Chain diagram
   ---------------------------------------------------------------------------

   procedure Inspect is
      package TC renames CuBit_Trust_Chains;
      Data  : Host_Signing.Bytes_Access;
      Chain : TC.Trust_Chain := TC.Empty_Chain;
      OK    : Boolean := False;
      Buf   : String (1 .. 2048);
      Len   : Natural := 0;
   begin
      Operand_Count (1);
      Data := Host_Signing.Read_File (Operands (1));
      Chain.Title := TC.Make_Text ("Software Trust Chain: " & Operands (1));

      declare
         E : constant Admission.Envelopes.Envelope := Admission.Envelopes.Parse (Data.all);
      begin
         if E.Status = Admission.Envelopes.Unsigned then
            declare
               Hex : constant String := Host_Signing.Hex (SPARKTLSCrypto.Hashing.SHA384.Hash (Data.all));
            begin
               TC.Append_Link
                 (Chain,
                  (Role            => TC.Role_Artifact,
                   Relation        => TC.Rel_None,
                   Relation_Detail => TC.Empty_Text,
                   Subject         => TC.Make_Text (Operands (1)),
                   Detail_Line     => TC.Make_Text ("This file has no developer signature"),
                   Origin_Line     => TC.Make_Text ("SHA-384: " & TC.Text_Slice (TC.Format_Grouped_Hex (Hex, 8))),
                   Technical_Line  => TC.Make_Text ("SIGN-001 envelope: absent (unsigned)"),
                   Verdict         => TC.Verdict_Dev_Build),
                  OK);
            end;
         elsif E.Status = Admission.Envelopes.Malformed then
            TC.Append_Link
              (Chain,
               (Role            => TC.Role_Artifact,
                Relation        => TC.Rel_None,
                Relation_Detail => TC.Empty_Text,
                Subject         => TC.Make_Text (Operands (1)),
                Detail_Line     => TC.Make_Text ("Blocked: signature envelope is damaged or tampered"),
                Origin_Line     => TC.Empty_Text,
                Technical_Line  => TC.Make_Text ("SIGN-001 parse status: Malformed"),
                Verdict         => TC.Verdict_Blocked),
               OK);
         else
            --  Try verifying against explicit --anchor paths or default signing CA if present
            declare
               Has_Anchors : Boolean := not Anchor_Paths.Is_Empty;
               Default_CA  : constant String :=
                 (if not Has_Anchors
                    and then (Signing_Directory /= null
                              or else Ada.Environment_Variables.Exists ("CUBIT_SIGNING")
                              or else Ada.Environment_Variables.Exists ("HOME"))
                  then Resolve_Signing_Dir / Host_Signing.CA_Certificate_Name
                  else "");
               Anchor_Count : Natural := Natural (Anchor_Paths.Length);
            begin
               if not Has_Anchors and then Default_CA'Length > 0
                 and then Ada.Directories.Exists (Default_CA)
               then
                  Anchor_Count := 1;
                  Has_Anchors := True;
               end if;

               if Has_Anchors then
                  declare
                     Anchors : Host_Signing.Anchor_List (1 .. Anchor_Count);
                     V       : Admission.Verification;
                     Pay_Hex : constant String := Host_Signing.Hex (E.Payload_Digest);
                  begin
                     if not Anchor_Paths.Is_Empty then
                        for I in Anchors'Range loop
                           Anchors (I) := Host_Signing.Read_File (Anchor_Paths (I), Admission.Max_Certificate_Length);
                        end loop;
                     else
                        Anchors (1) := Host_Signing.Read_File (Default_CA, Admission.Max_Certificate_Length);
                     end if;
                     V := Host_Signing.Verify (Data.all, Anchors, Purpose_Of);
                     for A of Anchors loop
                        Host_Signing.Free (A);
                     end loop;

                     if V.Verified then
                        TC.Append_Link
                          (Chain,
                           (Role            => TC.Role_Artifact,
                            Relation        => TC.Rel_None,
                            Relation_Detail => TC.Empty_Text,
                            Subject         => TC.Make_Text (Operands (1)),
                            Detail_Line     => TC.Make_Text ("Signature and file contents verified cleanly"),
                            Origin_Line     => TC.Make_Text ("SHA-384: " & TC.Text_Slice (TC.Format_Grouped_Hex (Pay_Hex, 8))),
                            Technical_Line  => TC.Make_Text ("Payload bytes:" & V.Signer.Payload_Length'Image),
                            Verdict         => TC.Verdict_Trusted),
                           OK);
                        TC.Append_Link
                          (Chain,
                           (Role            => TC.Role_Authority,
                            Relation        => TC.Rel_Signed_By,
                            Relation_Detail => TC.Make_Text ("ECDSA P-384 / SHA-384"),
                            Subject         => TC.Make_Text (V.Signer.Name.Data (1 .. V.Signer.Name.Length)),
                            Detail_Line     => TC.Make_Text ("Matches a trusted signing authority on this computer"),
                            Origin_Line     => TC.Make_Text
                              ("Anchor: " & (if not Anchor_Paths.Is_Empty
                                             then Anchor_Paths (V.Signer.Anchor)
                                             else Default_CA)),
                            Technical_Line  => TC.Make_Text
                              ("Leaf SHA-384: " & TC.Text_Slice
                                 (TC.Format_Grouped_Hex (Host_Signing.Hex (V.Signer.Leaf_Digest), 8))),
                            Verdict         => TC.Verdict_Trusted),
                           OK);
                     else
                        declare
                           Is_Unknown : constant Boolean :=
                             V.Reason = Admission.Untrusted_Builder;
                        begin
                           TC.Append_Link
                             (Chain,
                              (Role            => TC.Role_Artifact,
                               Relation        => TC.Rel_None,
                               Relation_Detail => TC.Empty_Text,
                               Subject         => TC.Make_Text (Operands (1)),
                               Detail_Line     => TC.Make_Text
                                 (if Is_Unknown
                                  then "Signed by an authority not yet in your trusted signers"
                                  else "Blocked: signature verification failed (" & V.Reason'Image & ")"),
                               Origin_Line     => TC.Make_Text ("SHA-384: " & TC.Text_Slice (TC.Format_Grouped_Hex (Pay_Hex, 8))),
                               Technical_Line  => TC.Make_Text ("Reason: " & V.Reason'Image & " / " & V.Detail'Image),
                               Verdict         => (if Is_Unknown then TC.Verdict_Needs_Approval else TC.Verdict_Blocked)),
                              OK);
                        end;
                     end if;
                  end;
               else
                  declare
                     Pay_Hex : constant String := Host_Signing.Hex (E.Payload_Digest);
                  begin
                     TC.Append_Link
                       (Chain,
                        (Role            => TC.Role_Artifact,
                         Relation        => TC.Rel_None,
                         Relation_Detail => TC.Empty_Text,
                         Subject         => TC.Make_Text (Operands (1)),
                         Detail_Line     => TC.Make_Text ("Signed binary (pass --anchor CA.der to verify against a signer)"),
                         Origin_Line     => TC.Make_Text ("SHA-384: " & TC.Text_Slice (TC.Format_Grouped_Hex (Pay_Hex, 8))),
                         Technical_Line  => TC.Make_Text ("SIGN-001 envelope intact"),
                         Verdict         => TC.Verdict_Needs_Approval),
                        OK);
                  end;
               end if;
            end;
         end if;
      end;

      pragma Unreferenced (OK);
      Host_Signing.Free (Data);
      TC.Format_Text (Chain, Buf, Len, Show_Details => True);
      if Len > 0 then
         Put (Buf (1 .. Len));
      end if;
   end Inspect;

   ---------------------------------------------------------------------------
   --  trust-add (TRUST-001.4 / TRUST-001.5): parse a typed cubit-ca.ccl
   --  Trusted_Signer declaration, validate namespace via SPARK-proved
   --  CuBit_Gatekeeper_Policy and CA profile via SIGN-001, and enroll into
   --  a CBTRUST1 trust-list strictly with Applications_Only ceiling.
   ---------------------------------------------------------------------------

   function Base64_Value (C : Character) return Integer is
   begin
      if C in 'A' .. 'Z' then return Character'Pos (C) - Character'Pos ('A');
      elsif C in 'a' .. 'z' then return Character'Pos (C) - Character'Pos ('a') + 26;
      elsif C in '0' .. '9' then return Character'Pos (C) - Character'Pos ('0') + 52;
      elsif C = '+' then return 62;
      elsif C = '/' then return 63;
      else return -1;
      end if;
   end Base64_Value;

   function Base64_Decode (Text : String) return X509.Byte_Seq is
      use Interfaces;
      Buf : X509.Byte_Seq (0 .. X509.N32 ((Text'Length * 3) / 4 + 4)) := [others => 0];
      Out_N : X509.N32 := 0;
      Q : array (0 .. 3) of Integer := [others => 0];
      Q_Len : Natural := 0;
      Pad : Natural := 0;
   begin
      for C of Text loop
         if C in ' ' | ASCII.HT | ASCII.LF | ASCII.CR then
            null;
         elsif C = '=' then
            Q (Q_Len) := 0;
            Q_Len := Q_Len + 1;
            Pad := Pad + 1;
         else
            declare
               V : constant Integer := Base64_Value (C);
            begin
               if V < 0 then
                  raise Host_Signing.Signing_Error with "invalid base64 character in ca_der_base64";
               end if;
               Q (Q_Len) := V;
               Q_Len := Q_Len + 1;
            end;
         end if;
         if Q_Len = 4 then
            declare
               T : constant Unsigned_32 :=
                 Shift_Left (Unsigned_32 (Q (0)), 18) or
                 Shift_Left (Unsigned_32 (Q (1)), 12) or
                 Shift_Left (Unsigned_32 (Q (2)), 6) or
                 Unsigned_32 (Q (3));
            begin
               Buf (Out_N) := X509.Byte (Shift_Right (T, 16) and 16#FF#);
               Out_N := Out_N + 1;
               if Pad < 2 then
                  Buf (Out_N) := X509.Byte (Shift_Right (T, 8) and 16#FF#);
                  Out_N := Out_N + 1;
               end if;
               if Pad = 0 then
                  Buf (Out_N) := X509.Byte (T and 16#FF#);
                  Out_N := Out_N + 1;
               end if;
            end;
            Q_Len := 0;
            Pad := 0;
         end if;
      end loop;
      if Q_Len /= 0 or else Out_N = 0 then
         raise Host_Signing.Signing_Error with "truncated base64 in ca_der_base64";
      end if;
      return Buf (0 .. Out_N - 1);
   end Base64_Decode;

   function Extract_CCL_String (Source, Key : String) return String is
      Needle : constant String := Key & " => """;
   begin
      if Source'Length < Needle'Length + 1 then
         return "";
      end if;
      for I in Source'First .. Source'Last - Needle'Length loop
         if Source (I .. I + Needle'Length - 1) = Needle then
            declare
               Start : constant Positive := I + Needle'Length;
            begin
               for J in Start .. Source'Last loop
                  if Source (J) = '"' then
                     return Source (Start .. J - 1);
                  end if;
               end loop;
            end;
         end if;
      end loop;
      return "";
   end Extract_CCL_String;

   procedure Trust_Add is
      package GK renames CuBit_Gatekeeper_Policy;
      TL_Path : constant String := Required (Trust_List_Option, "--trust-list FILE");
      CCL_Raw : Host_Signing.Bytes_Access;
   begin
      Operand_Count (1);
      CCL_Raw := Host_Signing.Read_File (Operands (1), 32_768);
      declare
         Src : String (1 .. Natural (CCL_Raw'Length));
      begin
         for I in Src'Range loop
            Src (I) := Character'Val (Natural (CCL_Raw (SPARKNaCl.N32 (I - 1))));
         end loop;
         Host_Signing.Free (CCL_Raw);
         declare
            NS      : constant String := Extract_CCL_String (Src, "namespace");
            B64     : constant String := Extract_CCL_String (Src, "ca_der_base64");
            URL_Buf : String (1 .. GK.Max_URL_Length);
            URL_Len : GK.URL_Length := 0;
            URL_OK  : Boolean := False;
         begin
            if NS'Length = 0 or else NS'Length > Admission.Max_Identity_Length then
               raise Host_Signing.Signing_Error with "missing or invalid namespace in cubit-ca.ccl";
            end if;
            GK.Derive_Publisher_URL (NS, URL_Buf, URL_Len, URL_OK);
            if not URL_OK or else GK.Is_Reserved_OS_Namespace (NS) then
               raise Host_Signing.Signing_Error with
                 "refused reserved or invalid namespace """ & NS & """ (cannot enroll OS or wildcard scope)";
            end if;
            if B64'Length = 0 then
               raise Host_Signing.Signing_Error with "missing ca_der_base64 in cubit-ca.ccl";
            end if;
            declare
               CA_DER : constant X509.Byte_Seq := Base64_Decode (B64);
               Store  : Trust_Lists.Trust_Store;
               Status : Trust_Lists.Decode_Status;
               Pfx    : Admission.Identity_Text := (Length => NS'Length, Data => [others => ' ']);
               Added, Enc_OK : Boolean := False;
               Out_Buf : Admission.Bytes (0 .. Trust_Lists.Max_Trust_List_Bytes - 1) := [others => 0];
               Out_Len : Admission.File_Index := 0;
            begin
               if CA_DER'Length not in Admission.Certificate_Length
                 or else not Admission.Certificates.Profile_Holds (CA_DER, Admission.Certificates.Anchor_Role)
               then
                  raise Host_Signing.Signing_Error with "ca_der_base64 is not a valid SIGN-001 CA certificate";
               end if;
               if Ada.Directories.Exists (TL_Path) then
                  declare
                     Prev : Host_Signing.Bytes_Access :=
                       Host_Signing.Read_File (TL_Path, Trust_Lists.Max_Trust_List_Bytes);
                  begin
                     Trust_Lists.Decode (Prev.all, Store, Status);
                     Host_Signing.Free (Prev);
                     if Status /= Trust_Lists.Decoded then
                        raise Host_Signing.Signing_Error with "existing trust-list invalid (" & Status'Image & ")";
                     end if;
                  end;
               end if;
               Pfx.Data (1 .. NS'Length) := NS;
               Trust_Lists.Add_Anchor
                 (Store   => Store,
                  Kind    => Admission.Organisation,
                  Ceiling => Admission.Applications_Only,
                  DER     => CA_DER,
                  Prefix  => Pfx,
                  Added   => Added);
               if not Added then
                  raise Host_Signing.Signing_Error with "trust-list is full";
               end if;
               Trust_Lists.Encode (Store, Out_Buf, Out_Len, Enc_OK);
               if not Enc_OK or else Out_Len = 0 then
                  raise Host_Signing.Signing_Error with "could not encode trust-list";
               end if;
               Host_Signing.Write_File (TL_Path, Out_Buf (0 .. Out_Len - 1), Host_Signing.Public_File);
               Put_Line ("ccl-sign: enrolled scoped publisher signer into " & TL_Path);
               Put_Line ("  namespace  " & NS & ".* (Applications_Only ceiling)");
               Put_Line ("  anchors   " & Store.Anchor_Count'Image);
            end;
         end;
      end;
   end Trust_Add;

begin
   Parse;
   if Command = "init" then
      Init;
   elsif Command = "dev-init" then
      Dev_Init;
   elsif Command = "publish-init" then
      Publish_Init;
   elsif Command = "trust-add" then
      Trust_Add;
   elsif Command = "inspect" then
      Inspect;
   elsif Command = "sign" then
      Sign;
   elsif Command = "verify" then
      Verify;
   elsif Command = "digest" then
      Digest;
   else
      raise Usage_Error with (if Command = "" then "no command" else "unknown command " & Command);
   end if;
exception
   when E : Usage_Error =>
      Put_Line (Standard_Error, "ccl-sign: " & Ada.Exceptions.Exception_Message (E));
      Put_Line (Standard_Error, "usage: ccl-sign init|dev-init|publish-init|trust-add|sign|verify|inspect|digest ...");
      Set_Exit_Status (Exit_Usage);
   when E : Host_Signing.Signing_Error =>
      Put_Line (Standard_Error, "ccl-sign: " & Ada.Exceptions.Exception_Message (E));
      Set_Exit_Status (Exit_Usage);
end Main;
