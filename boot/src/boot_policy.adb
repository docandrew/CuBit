------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body Boot_Policy with SPARK_Mode => On is

   Lead_Magic  : constant String (1 .. 8) := "CBANCH01";
   Trail_Magic : constant String (1 .. 8) := "ENDANCH1";

   function Read_U16 (Raw : Embedded_Slot_Bytes_Array; Off : Natural) return Unsigned_16
   with Pre => Off <= Embedded_Slot_Bytes - 2
   is
   begin
      return Unsigned_16 (Raw (Off))
        or Shift_Left (Unsigned_16 (Raw (Off + 1)), 8);
   end Read_U16;

   function Read_U64 (Raw : Embedded_Slot_Bytes_Array; Off : Natural) return Unsigned_64
   with Pre => Off <= Embedded_Slot_Bytes - 8
   is
      V : Unsigned_64 := 0;
   begin
      for I in 0 .. 7 loop
         V := V or Shift_Left (Unsigned_64 (Raw (Off + I)), I * 8);
      end loop;
      return V;
   end Read_U64;

   function Matches_Tag
     (Raw : Embedded_Slot_Bytes_Array;
      Off : Natural;
      Tag : String) return Boolean
   with Pre => Tag'First = 1 and then Tag'Length = 8 and then Off <= Embedded_Slot_Bytes - 8
   is
   begin
      for I in 0 .. 7 loop
         if Raw (Off + I) /= Unsigned_8 (Character'Pos (Tag (1 + I))) then
            return False;
         end if;
      end loop;
      return True;
   end Matches_Tag;

   procedure Decode_Embedded_Anchor
     (Raw    : Embedded_Slot_Bytes_Array;
      Anchor : out Decoded_Embedded_Anchor)
   is
      Version   : Unsigned_16;
      Algorithm : Unsigned_16;
      Key_Bytes : Unsigned_16;
      Flags     : Unsigned_16;
      Key_ID    : Unsigned_64;
      Non_Zero  : Unsigned_8 := 0;
   begin
      Anchor := (others => <>);

      if not Matches_Tag (Raw, 0, Lead_Magic)
        or else not Matches_Tag (Raw, 56, Trail_Magic)
      then
         Anchor.Status := Anchor_Malformed;
         return;
      end if;

      Version   := Read_U16 (Raw, 8);
      Algorithm := Read_U16 (Raw, 10);
      Key_Bytes := Read_U16 (Raw, 12);
      Flags     := Read_U16 (Raw, 14);
      Key_ID    := Read_U64 (Raw, 16);

      if Version /= Slot_Version_Current then
         Anchor.Status := Anchor_Malformed;
         return;
      end if;

      if Flags = 0 then
         --  Unanchored slot: all payload fields must be zero.
         for I in 0 .. 31 loop
            Non_Zero := Non_Zero or Raw (24 + I);
         end loop;
         if Algorithm = 0 and then Key_Bytes = 0
           and then Key_ID = 0 and then Non_Zero = 0
         then
            Anchor.Status := Anchor_Absent;
         else
            Anchor.Status := Anchor_Malformed;
         end if;
         return;
      end if;

      if Flags /= Slot_Flag_Enrolled
        or else Algorithm /= CuBit_Boot_Info.Trust_Alg_Ed25519
        or else Key_Bytes /= 32
        or else Key_ID = 0
      then
         Anchor.Status := Anchor_Malformed;
         return;
      end if;

      for I in 0 .. 31 loop
         Anchor.Ed25519 (SPARKNaCl.Index_32 (I)) := Raw (24 + I);
         Non_Zero := Non_Zero or Raw (24 + I);
      end loop;

      if Non_Zero = 0 then
         Anchor.Status := Anchor_Malformed;
         Anchor.Ed25519 := [others => 0];
         return;
      end if;

      Anchor.Status    := Anchor_Present;
      Anchor.Algorithm := Algorithm;
      Anchor.Key_Bytes := Key_Bytes;
      Anchor.Key_ID    := Key_ID;
   end Decode_Embedded_Anchor;

   function Keys_Equal (A, B : SPARKNaCl.Bytes_32) return Boolean is
      Diff : Unsigned_8 := 0;
   begin
      for I in SPARKNaCl.Index_32 loop
         Diff := Diff or (A (I) xor B (I));
      end loop;
      return Diff = 0;
   end Keys_Equal;

   function Evaluate
     (Secure_Boot_On       : Boolean;
      Embedded_Status      : Embedded_Decode_Status;
      Embedded_Key_ID_OK   : Boolean;
      Manifest_Present     : Boolean;
      ESP_Pub_Exists       : Boolean;
      ESP_Sig_Exists       : Boolean;
      ESP_Pub_Parsed_OK    : Boolean;
      ESP_Sig_Parsed_OK    : Boolean;
      ESP_Pub_Matches_Emb  : Boolean;
      Signature_Valid      : Boolean) return Policy_Decision
   is
      Refuse : constant Policy_Decision :=
        (Verdict               => Refuse_Invalid_Signature,
         Source                => No_Anchor,
         Force_Require_Digests => True,
         Embedded_Origin       => False,
         Manifest_Signed       => False);
   begin
      --  A corrupt embedded anchor slot is ALWAYS fatal (even with SecureBoot=off).
      if Embedded_Status = Anchor_Malformed then
         return (Refuse with delta Verdict => Refuse_Malformed_Embedded_Anchor);
      end if;

      if Embedded_Status = Anchor_Present then
         if not Embedded_Key_ID_OK then
            return (Refuse with delta Verdict => Refuse_Malformed_Embedded_Anchor);
         end if;
         if not Manifest_Present then
            return (Refuse with delta Verdict => Refuse_Missing_Manifest);
         end if;
         if not ESP_Sig_Exists then
            return (Refuse with delta Verdict => Refuse_Missing_Pub_Or_Sig);
         end if;
         if not ESP_Sig_Parsed_OK then
            return (Refuse with delta Verdict => Refuse_Malformed_Pub_Or_Sig);
         end if;
         --  If an ESP BOOT.PUB file is also present, it MUST match the
         --  Authenticode-bound embedded key (catch substitution attempts).
         if ESP_Pub_Exists then
            if not ESP_Pub_Parsed_OK then
               return (Refuse with delta Verdict => Refuse_Malformed_Pub_Or_Sig);
            end if;
            if not ESP_Pub_Matches_Emb then
               return (Refuse with delta Verdict => Refuse_Key_Substitution);
            end if;
         end if;
         if not Signature_Valid then
            return (Refuse with delta Verdict => Refuse_Invalid_Signature);
         end if;
         return
           (Verdict               => Allow_Signed_Boot,
            Source                => Embedded_Anchor,
            Force_Require_Digests => True,
            Embedded_Origin       => True,
            Manifest_Signed       => True);
      end if;

      --  Embedded_Status = Anchor_Absent from here on.
      --  Under UEFI Secure Boot ON, an unanchored BOOTX64.EFI MUST fail closed.
      if Secure_Boot_On then
         return (Refuse with delta Verdict => Refuse_Secure_Boot_Unanchored);
      end if;

      --  SecureBoot=off and no embedded anchor: preserve optional ESP signing.
      if ESP_Pub_Exists or else ESP_Sig_Exists then
         if not Manifest_Present then
            return (Refuse with delta Verdict => Refuse_Missing_Manifest);
         end if;
         if not ESP_Pub_Exists or else not ESP_Sig_Exists then
            return (Refuse with delta Verdict => Refuse_Missing_Pub_Or_Sig);
         end if;
         if not ESP_Pub_Parsed_OK or else not ESP_Sig_Parsed_OK then
            return (Refuse with delta Verdict => Refuse_Malformed_Pub_Or_Sig);
         end if;
         if not Signature_Valid then
            return (Refuse with delta Verdict => Refuse_Invalid_Signature);
         end if;
         return
           (Verdict               => Allow_Signed_Boot,
            Source                => ESP_Pub_Key,
            Force_Require_Digests => False,
            Embedded_Origin       => False,
            Manifest_Signed       => True);
      end if;

      return
        (Verdict               => Allow_Unsigned_Dev,
         Source                => No_Anchor,
         Force_Require_Digests => False,
         Embedded_Origin       => False,
         Manifest_Signed       => False);
   end Evaluate;

end Boot_Policy;
