------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  cubit-enroll: Declarative provisioning & Stage-1 boot signing CLI built
--  directly on CuBit's SPARK-proved Disk_Policy, Node_Enrollment,
--  Provisioning_Codec, and SPARKTLSCrypto (Ed25519 + SHA-256).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Command_Line;
with Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with Disk_Policy;
with Node_Enrollment;
with Provisioning_Codec;
with SPARKNaCl;
with SPARKTLSCrypto.Ed25519;
with Storehouse;
with Storehouse.Hashing;
with Storehouse.Hex;

procedure Main is
   use Ada.Command_Line;
   use Ada.Text_IO;
   use type Disk_Policy.Parse_Status;
   use type Disk_Policy.Resolve_Verdict;
   use type Node_Enrollment.Claim_Verdict;
   use type Provisioning_Codec.Codec_Status;

   function Bytes_To_Hex (B : SPARKNaCl.Byte_Seq) return String is
      Out_S : String (1 .. B'Length * 2);
      Pos   : Positive := 1;
   begin
      for I in B'Range loop
         Out_S (Pos)     := Storehouse.Hex.Digit (Storehouse.Hex.High (B (I)));
         Out_S (Pos + 1) := Storehouse.Hex.Digit (Storehouse.Hex.Low (B (I)));
         Pos := Pos + 2;
      end loop;
      return Out_S;
   end Bytes_To_Hex;

   function Hex_Nibble (C : Character; OK : in out Boolean) return Unsigned_8 is
      Low : constant Character :=
        (if C in 'A' .. 'F' then Character'Val (Character'Pos (C) + 32) else C);
   begin
      if Storehouse.Hex.Is_Digit (Low) then
         return Storehouse.Hex.Value (Low);
      else
         OK := False;
         return 0;
      end if;
   end Hex_Nibble;

   function Trim_Line (S : String) return String is
      Last : Natural := S'Last;
   begin
      while Last >= S'First
        and then (S (Last) = ' ' or else S (Last) = ASCII.HT
                  or else S (Last) = ASCII.CR or else S (Last) = ASCII.LF)
      loop
         Last := Last - 1;
      end loop;
      return S (S'First .. Last);
   end Trim_Line;

   procedure Read_File_All
     (Path   : String;
      Buffer : out String;
      Length : out Natural;
      OK     : out Boolean)
   is
      use Ada.Streams;
      use Ada.Streams.Stream_IO;
      F    : Ada.Streams.Stream_IO.File_Type;
      Raw  : Stream_Element_Array (1 .. Stream_Element_Offset (Buffer'Length));
      Last : Stream_Element_Offset;
   begin
      Buffer := [others => ' '];
      Length := 0;
      OK     := False;
      Open (F, In_File, Path);
      Read (F, Raw, Last);
      Close (F);
      Length := Natural (Last);
      for I in 1 .. Length loop
         Buffer (Buffer'First + I - 1) := Character'Val (Natural (Raw (Stream_Element_Offset (I))));
      end loop;
      OK := True;
   exception
      when others =>
         if Is_Open (F) then
            Close (F);
         end if;
         OK := False;
   end Read_File_All;

   procedure Write_Text_File (Path : String; Content : String) is
      use Ada.Streams;
      use Ada.Streams.Stream_IO;
      F   : Ada.Streams.Stream_IO.File_Type;
      Raw : Stream_Element_Array (1 .. Stream_Element_Offset (Content'Length));
   begin
      for I in 0 .. Content'Length - 1 loop
         Raw (Stream_Element_Offset (I + 1)) :=
           Stream_Element (Character'Pos (Content (Content'First + I)));
      end loop;
      Create (F, Out_File, Path);
      Write (F, Raw);
      Close (F);
   end Write_Text_File;

   procedure Read_Hex_Bytes
     (Path   : String;
      Output : out SPARKNaCl.Byte_Seq;
      OK     : out Boolean)
   is
      Buf : String (1 .. 512);
      Len : Natural;
   begin
      Output := [others => 0];
      Read_File_All (Path, Buf, Len, OK);
      if not OK then
         return;
      end if;
      declare
         Clean : constant String := Trim_Line (Buf (1 .. Len));
         Hi, Lo : Unsigned_8;
      begin
         if Clean'Length /= Output'Length * 2 then
            OK := False;
            return;
         end if;
         for I in 0 .. Output'Length - 1 loop
            Hi := Hex_Nibble (Clean (Clean'First + 2 * I), OK);
            Lo := Hex_Nibble (Clean (Clean'First + 2 * I + 1), OK);
            if not OK then
               return;
            end if;
            Output (Output'First + SPARKNaCl.N32 (I)) := Shift_Left (Hi, 4) or Lo;
         end loop;
      end;
   end Read_Hex_Bytes;

   procedure Sign_Payload
     (SK      : SPARKNaCl.Bytes_64;
      Payload : String;
      Sig     : out SPARKNaCl.Bytes_64)
   is
      M_B : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Payload'Length - 1));
      SM  : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Payload'Length + 63));
   begin
      for I in 0 .. Payload'Length - 1 loop
         M_B (SPARKNaCl.N32 (I)) := Unsigned_8 (Character'Pos (Payload (Payload'First + I)));
      end loop;
      SPARKTLSCrypto.Ed25519.Sign (SM, M_B, SK);
      for I in SPARKNaCl.Index_64 loop
         Sig (I) := SM (I);
      end loop;
   end Sign_Payload;

   function Verify_Payload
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
         SM (SPARKNaCl.N32 (64 + I)) := Unsigned_8 (Character'Pos (Payload (Payload'First + I)));
      end loop;
      SPARKTLSCrypto.Ed25519.Open (Plain, Valid, Msg_Len, SM, PK);
      return Valid and then Msg_Len = SPARKNaCl.I32 (Payload'Length);
   end Verify_Payload;

   procedure Cmd_Keygen (Prefix : String) is
      use Ada.Streams;
      use Ada.Streams.Stream_IO;
      F    : Ada.Streams.Stream_IO.File_Type;
      Raw  : Stream_Element_Array (1 .. 32);
      Last : Stream_Element_Offset;
      Seed : SPARKNaCl.Bytes_32 := [others => 0];
      PK   : SPARKNaCl.Bytes_32;
      SK   : SPARKNaCl.Bytes_64;
   begin
      Open (F, In_File, "/dev/urandom");
      Read (F, Raw, Last);
      Close (F);
      if Last /= 32 then
         Put_Line (Standard_Error, "cubit-enroll: failed to read 32 bytes from /dev/urandom");
         Set_Exit_Status (Failure);
         return;
      end if;
      for I in SPARKNaCl.Index_32 loop
         Seed (I) := Unsigned_8 (Raw (Stream_Element_Offset (I + 1)));
      end loop;
      SPARKTLSCrypto.Ed25519.Keypair (Seed, PK, SK);
      Write_Text_File (Prefix & ".pub", Bytes_To_Hex (PK) & ASCII.LF);
      Write_Text_File (Prefix & ".key", Bytes_To_Hex (SK) & ASCII.LF);
      Put_Line ("cubit-enroll: wrote " & Prefix & ".pub and " & Prefix & ".key");
   end Cmd_Keygen;

   procedure Cmd_Sign_Boot (Key_Path, Boot_Path, Sig_Path : String) is
      SK  : SPARKNaCl.Bytes_64;
      Buf : String (1 .. Provisioning_Codec.Max_Message_Bytes);
      Len : Natural;
      OK  : Boolean;
      Sig : SPARKNaCl.Bytes_64;
   begin
      Read_Hex_Bytes (Key_Path, SK, OK);
      if not OK then
         Put_Line (Standard_Error, "cubit-enroll: invalid Ed25519 key file: " & Key_Path);
         Set_Exit_Status (Failure);
         return;
      end if;
      Read_File_All (Boot_Path, Buf, Len, OK);
      if not OK or else Len = 0 then
         Put_Line (Standard_Error, "cubit-enroll: failed to read " & Boot_Path);
         Set_Exit_Status (Failure);
         return;
      end if;
      Sign_Payload (SK, Buf (1 .. Len), Sig);
      Write_Text_File (Sig_Path, Bytes_To_Hex (Sig) & ASCII.LF);
      Put_Line ("cubit-enroll: signed " & Boot_Path & " -> " & Sig_Path);
   end Cmd_Sign_Boot;

   procedure Cmd_SAS (HW_Hex : String; Pub_Path : String) is
      PK   : SPARKNaCl.Bytes_32;
      OK   : Boolean;
      Hash : Storehouse.Hashing.Context;
      Dig  : Storehouse.Digest;
      D32  : Provisioning_Codec.Digest_32;
   begin
      Read_Hex_Bytes (Pub_Path, PK, OK);
      if not OK or else HW_Hex'Length /= 64 then
         Put_Line (Standard_Error, "cubit-enroll: sas requires 64-char hardware-id hex and .pub file");
         Set_Exit_Status (Failure);
         return;
      end if;
      declare
         HW_B : Storehouse.Byte_Array (1 .. 64);
         PK_B : Storehouse.Byte_Array (1 .. 32);
      begin
         for I in 1 .. 64 loop
            HW_B (I) := Unsigned_8 (Character'Pos (HW_Hex (HW_Hex'First + I - 1)));
         end loop;
         for I in 1 .. 32 loop
            PK_B (I) := PK (SPARKNaCl.Index_32 (I - 1));
         end loop;
         Storehouse.Hashing.Start (Hash);
         Storehouse.Hashing.Add (Hash, HW_B);
         Storehouse.Hashing.Add (Hash, PK_B);
         Storehouse.Hashing.Finish (Hash, Dig);
      end;
      for I in 0 .. 31 loop
         D32 (I) := Dig (I + 1);
      end loop;
      Put_Line ("SAS Pairing Code: " & Provisioning_Codec.Format_SAS (D32));
   end Cmd_SAS;

   procedure Cmd_Resolve (Policy_Path, Hello_Path : String) is
      Pol_Raw, Hel_Raw : String (1 .. Provisioning_Codec.Max_Message_Bytes);
      Pol_Len, Hel_Len : Natural;
      OK               : Boolean;
      Pol              : Disk_Policy.Disk_Policy_Spec;
      PSt              : Disk_Policy.Parse_Status;
      Hello            : Provisioning_Codec.Node_Hello;
      HSt              : Provisioning_Codec.Codec_Status;
      Plan             : Disk_Policy.Resolved_Plan;
      Verdict          : Disk_Policy.Resolve_Verdict;
   begin
      Read_File_All (Policy_Path, Pol_Raw, Pol_Len, OK);
      if not OK or else Pol_Len > Disk_Policy.Max_Source_Bytes then
         Put_Line (Standard_Error, "cubit-enroll: failed to read policy " & Policy_Path);
         Set_Exit_Status (Failure);
         return;
      end if;
      Disk_Policy.Parse_Policy (Pol_Raw (1 .. Pol_Len), Pol, PSt);
      if PSt /= Disk_Policy.Parse_Valid then
         Put_Line (Standard_Error, "cubit-enroll: policy parse error: " & Disk_Policy.Parse_Status_Image (PSt));
         Set_Exit_Status (Failure);
         return;
      end if;

      Read_File_All (Hello_Path, Hel_Raw, Hel_Len, OK);
      if not OK then
         Put_Line (Standard_Error, "cubit-enroll: failed to read node-hello " & Hello_Path);
         Set_Exit_Status (Failure);
         return;
      end if;
      Provisioning_Codec.Parse_Node_Hello (Hel_Raw (1 .. Hel_Len), Hello, HSt);
      if HSt /= Provisioning_Codec.Codec_Valid then
         Put_Line (Standard_Error, "cubit-enroll: node-hello parse error: " & Provisioning_Codec.Codec_Status_Image (HSt));
         Set_Exit_Status (Failure);
         return;
      end if;

      Disk_Policy.Resolve (Pol, Hello.Inventory, Plan, Verdict);
      Put_Line ("verdict=" & Disk_Policy.Verdict_Image (Verdict));
      if Verdict /= Disk_Policy.Resolved then
         Set_Exit_Status (Failure);
         return;
      end if;

      declare
         D : Disk_Policy.Inventory_Disk renames Hello.Inventory.Disks (Plan.System_Disk);
      begin
         Put_Line ("system-disk: #" & Unsigned_32'Image (D.Number)
                   & " bus=" & Provisioning_Codec.Bus_Image (D.Bus)
                   & " size=" & Unsigned_64'Image (Disk_Policy.Size_GiB (D)) & " GiB"
                   & " model=""" & D.Model.Data (1 .. D.Model.Length) & """"
                   & " serial=""" & D.Serial.Data (1 .. D.Serial.Length) & """");
         for I in 1 .. Plan.Data_Count loop
            declare
               DD : Disk_Policy.Inventory_Disk renames Hello.Inventory.Disks (Plan.Data_Disks (I));
            begin
               Put_Line ("data-disk:   #" & Unsigned_32'Image (DD.Number)
                         & " bus=" & Provisioning_Codec.Bus_Image (DD.Bus)
                         & " size=" & Unsigned_64'Image (Disk_Policy.Size_GiB (DD)) & " GiB"
                         & " serial=""" & DD.Serial.Data (1 .. DD.Serial.Length) & """");
            end;
         end loop;
      end;
   end Cmd_Resolve;

   procedure Cmd_Issue_Claim
     (Key_Path, Policy_Path, Hello_Path, Epoch_Str, URL_Str, Out_Claim, Out_Sig : String)
   is
      SK               : SPARKNaCl.Bytes_64;
      Pol_Raw, Hel_Raw : String (1 .. Provisioning_Codec.Max_Message_Bytes);
      Pol_Len, Hel_Len : Natural;
      OK               : Boolean;
      Pol              : Disk_Policy.Disk_Policy_Spec;
      PSt              : Disk_Policy.Parse_Status;
      Hello            : Provisioning_Codec.Node_Hello;
      HSt              : Provisioning_Codec.Codec_Status;
      Plan             : Disk_Policy.Resolved_Plan;
      Verdict          : Disk_Policy.Resolve_Verdict;
      Claim            : Node_Enrollment.Machine_Claim;
      Claim_Buf        : String (1 .. Provisioning_Codec.Max_Message_Bytes);
      Claim_Len        : Natural;
      Sig              : SPARKNaCl.Bytes_64;
   begin
      Read_Hex_Bytes (Key_Path, SK, OK);
      if not OK then
         Put_Line (Standard_Error, "cubit-enroll: invalid signing key " & Key_Path);
         Set_Exit_Status (Failure);
         return;
      end if;
      Read_File_All (Policy_Path, Pol_Raw, Pol_Len, OK);
      if not OK or else Pol_Len > Disk_Policy.Max_Source_Bytes then
         Put_Line (Standard_Error, "cubit-enroll: failed to read policy");
         Set_Exit_Status (Failure);
         return;
      end if;
      Disk_Policy.Parse_Policy (Pol_Raw (1 .. Pol_Len), Pol, PSt);
      if PSt /= Disk_Policy.Parse_Valid then
         Put_Line (Standard_Error, "cubit-enroll: invalid policy: " & Disk_Policy.Parse_Status_Image (PSt));
         Set_Exit_Status (Failure);
         return;
      end if;

      Read_File_All (Hello_Path, Hel_Raw, Hel_Len, OK);
      if not OK then
         Put_Line (Standard_Error, "cubit-enroll: failed to read node-hello");
         Set_Exit_Status (Failure);
         return;
      end if;
      Provisioning_Codec.Parse_Node_Hello (Hel_Raw (1 .. Hel_Len), Hello, HSt);
      if HSt /= Provisioning_Codec.Codec_Valid then
         Put_Line (Standard_Error, "cubit-enroll: invalid node-hello: " & Provisioning_Codec.Codec_Status_Image (HSt));
         Set_Exit_Status (Failure);
         return;
      end if;

      Disk_Policy.Resolve (Pol, Hello.Inventory, Plan, Verdict);
      if Verdict /= Disk_Policy.Resolved then
         Put_Line (Standard_Error, "cubit-enroll: REFUSED to issue claim: disk policy verdict="
                   & Disk_Policy.Verdict_Image (Verdict));
         Set_Exit_Status (Failure);
         return;
      end if;

      if URL_Str'Length = 0 or else URL_Str'Length > Disk_Policy.Max_Text_Length then
         Put_Line (Standard_Error, "cubit-enroll: invalid storehouse URL length");
         Set_Exit_Status (Failure);
         return;
      end if;

      Claim :=
        (Hardware_ID           => Hello.Identity.Hardware_ID,
         Provision_Epoch       => Unsigned_64'Value (Epoch_Str),
         Signature_Verified    => False,
         Require_Secure_Boot   => Hello.Identity.Secure_Boot_Enabled,
         Target_Generation     => 1,
         Storehouse_URL        => Disk_Policy.Make_Text (URL_Str),
         Use_Explicit_Disk_Pin => True,
         Pinned_System_Disk    => Hello.Inventory.Disks (Plan.System_Disk),
         Allow_Wipe_Other_Data => False,
         Policy                => Pol);

      Provisioning_Codec.Format_Machine_Claim (Claim, Claim_Buf, Claim_Len, OK);
      if not OK or else Claim_Len = 0 then
         Put_Line (Standard_Error, "cubit-enroll: failed to format machine-claim");
         Set_Exit_Status (Failure);
         return;
      end if;

      Sign_Payload (SK, Claim_Buf (1 .. Claim_Len), Sig);
      Write_Text_File (Out_Claim, Claim_Buf (1 .. Claim_Len));
      Write_Text_File (Out_Sig, Bytes_To_Hex (Sig) & ASCII.LF);
      Put_Line ("cubit-enroll: issued signed claim " & Out_Claim & " + " & Out_Sig);
   end Cmd_Issue_Claim;

   procedure Cmd_Verify_Claim
     (Pub_Path, Claim_Path, Sig_Path, Hello_Path, Last_Epoch_Str : String)
   is
      PK                 : SPARKNaCl.Bytes_32;
      Sig                : SPARKNaCl.Bytes_64;
      Claim_Raw, Hel_Raw : String (1 .. Provisioning_Codec.Max_Message_Bytes);
      Claim_Len, Hel_Len : Natural;
      OK                 : Boolean;
      Hello              : Provisioning_Codec.Node_Hello;
      HSt, CSt           : Provisioning_Codec.Codec_Status;
      Claim              : Node_Enrollment.Machine_Claim;
      Next_Epoch         : Unsigned_64;
      Plan               : Disk_Policy.Resolved_Plan;
      PV                 : Disk_Policy.Resolve_Verdict;
      CV                 : Node_Enrollment.Claim_Verdict;
   begin
      Read_Hex_Bytes (Pub_Path, PK, OK);
      if not OK then
         Put_Line (Standard_Error, "cubit-enroll: invalid public key " & Pub_Path);
         Set_Exit_Status (Failure);
         return;
      end if;
      Read_Hex_Bytes (Sig_Path, Sig, OK);
      if not OK then
         Put_Line (Standard_Error, "cubit-enroll: invalid signature " & Sig_Path);
         Set_Exit_Status (Failure);
         return;
      end if;
      Read_File_All (Claim_Path, Claim_Raw, Claim_Len, OK);
      if not OK or else Claim_Len = 0 then
         Put_Line (Standard_Error, "cubit-enroll: failed to read claim " & Claim_Path);
         Set_Exit_Status (Failure);
         return;
      end if;
      Read_File_All (Hello_Path, Hel_Raw, Hel_Len, OK);
      if not OK then
         Put_Line (Standard_Error, "cubit-enroll: failed to read node-hello " & Hello_Path);
         Set_Exit_Status (Failure);
         return;
      end if;

      Provisioning_Codec.Parse_Node_Hello (Hel_Raw (1 .. Hel_Len), Hello, HSt);
      if HSt /= Provisioning_Codec.Codec_Valid then
         Put_Line (Standard_Error, "cubit-enroll: invalid node-hello");
         Set_Exit_Status (Failure);
         return;
      end if;

      Provisioning_Codec.Parse_Machine_Claim (Claim_Raw (1 .. Claim_Len), Claim, CSt);
      if CSt /= Provisioning_Codec.Codec_Valid then
         Put_Line (Standard_Error, "cubit-enroll: invalid machine-claim: "
                   & Provisioning_Codec.Codec_Status_Image (CSt));
         Set_Exit_Status (Failure);
         return;
      end if;

      --  Verify Ed25519 signature BEFORE flipping Signature_Verified
      Claim.Signature_Verified := Verify_Payload (PK, Claim_Raw (1 .. Claim_Len), Sig);

      Node_Enrollment.Admit_Claim
        (Claim              => Claim,
         Local_Node         => Hello.Identity,
         Local_Inventory    => Hello.Inventory,
         Last_Applied_Epoch => Unsigned_64'Value (Last_Epoch_Str),
         Next_Epoch         => Next_Epoch,
         Plan               => Plan,
         Policy_Verdict     => PV,
         Verdict            => CV);

      Put_Line ("claim-verdict=" & Node_Enrollment.Claim_Verdict_Image (CV)
                & " next-epoch=" & Unsigned_64'Image (Next_Epoch));
      if CV /= Node_Enrollment.Claim_Admitted then
         Set_Exit_Status (Failure);
         return;
      end if;
   end Cmd_Verify_Claim;

begin
   if Argument_Count < 1 then
      Put_Line ("Usage:");
      Put_Line ("  cubit-enroll keygen <out-prefix>");
      Put_Line ("  cubit-enroll sign-boot <key-file> <boot.ccl> <out.sig>");
      Put_Line ("  cubit-enroll sas <hardware-id-64hex> <pub-file>");
      Put_Line ("  cubit-enroll resolve <policy.ccl> <node-hello.ccl>");
      Put_Line ("  cubit-enroll issue-claim <key> <policy.ccl> <hello.ccl> <epoch> <url> <out.ccl> <out.sig>");
      Put_Line ("  cubit-enroll verify-claim <pub> <claim.ccl> <claim.sig> <hello.ccl> <last-epoch>");
      Set_Exit_Status (Failure);
      return;
   end if;

   if Argument (1) = "keygen" and then Argument_Count = 2 then
      Cmd_Keygen (Argument (2));
   elsif Argument (1) = "sign-boot" and then Argument_Count = 4 then
      Cmd_Sign_Boot (Argument (2), Argument (3), Argument (4));
   elsif Argument (1) = "sas" and then Argument_Count = 3 then
      Cmd_SAS (Argument (2), Argument (3));
   elsif Argument (1) = "resolve" and then Argument_Count = 3 then
      Cmd_Resolve (Argument (2), Argument (3));
   elsif Argument (1) = "issue-claim" and then Argument_Count = 8 then
      Cmd_Issue_Claim (Argument (2), Argument (3), Argument (4), Argument (5),
                       Argument (6), Argument (7), Argument (8));
   elsif Argument (1) = "verify-claim" and then Argument_Count = 6 then
      Cmd_Verify_Claim (Argument (2), Argument (3), Argument (4), Argument (5), Argument (6));
   else
      Put_Line (Standard_Error, "cubit-enroll: unrecognized arguments");
      Set_Exit_Status (Failure);
   end if;
end Main;
