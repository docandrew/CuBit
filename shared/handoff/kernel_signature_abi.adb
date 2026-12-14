------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK implementation of Kernel_Signature_ABI.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Kernel_Signature_ABI with SPARK_Mode is

   function Get_U16 (Buf : Byte_Array; Off : Natural) return Unsigned_16
   with Pre => Buf'First = 0 and then Off <= Buf'Length - 2
   is
   begin
      return Unsigned_16 (Buf (Off))
        or Shift_Left (Unsigned_16 (Buf (Off + 1)), 8);
   end Get_U16;

   function Get_U64 (Buf : Byte_Array; Off : Natural) return Unsigned_64
   with Pre => Buf'First = 0 and then Off <= Buf'Length - 8
   is
      V : Unsigned_64 := 0;
   begin
      for I in 0 .. 7 loop
         V := V or Shift_Left (Unsigned_64 (Buf (Off + I)), I * 8);
      end loop;
      return V;
   end Get_U64;

   procedure Put_U16 (Buf : in out Byte_Array; Off : Natural; V : Unsigned_16)
   with Pre => Buf'First = 0 and then Off <= Buf'Length - 2
   is
   begin
      Buf (Off)     := Unsigned_8 (V and 16#FF#);
      Buf (Off + 1) := Unsigned_8 (Shift_Right (V, 8) and 16#FF#);
   end Put_U16;

   procedure Put_U64 (Buf : in out Byte_Array; Off : Natural; V : Unsigned_64)
   with Pre => Buf'First = 0 and then Off <= Buf'Length - 8
   is
   begin
      for I in 0 .. 7 loop
         Buf (Off + I) := Unsigned_8 (Shift_Right (V, I * 8) and 16#FF#);
      end loop;
   end Put_U64;

   function Digests_Equal (A, B : SHA384_Digest) return Boolean is
      Diff : Unsigned_8 := 0;
   begin
      for I in SHA384_Digest'Range loop
         Diff := Diff or (A (I) xor B (I));
      end loop;
      return Diff = 0;
   end Digests_Equal;

   procedure Encode_Envelope
     (Hdr     : Envelope_Header;
      Sig     : Byte_Array;
      Out_Buf : out Byte_Array;
      Total   : out Natural;
      OK      : out Boolean)
   is
      Exp_PK  : constant Unsigned_16 := Expected_Pubkey_Len (Hdr.Algorithm);
      Exp_Sig : constant Unsigned_16 := Expected_Sig_Len (Hdr.Algorithm);
   begin
      Out_Buf := [others => 0];
      Total   := 0;
      OK      := False;

      if Hdr.Format_Version /= Format_Version_V1
        or else not Is_Implemented_Algorithm (Hdr.Algorithm)
        or else Hdr.Pubkey_Len /= Exp_PK
        or else Hdr.Sig_Len /= Exp_Sig
        or else Sig'Length /= Natural (Exp_Sig)
        or else Natural (Exp_Sig) > Out_Buf'Length - Header_Bytes
      then
         return;
      end if;

      Put_U64 (Out_Buf, 0, Signature_Magic);
      Put_U16 (Out_Buf, 8, Hdr.Format_Version);
      Put_U16 (Out_Buf, 10, Hdr.Algorithm);
      Put_U16 (Out_Buf, 12, Hdr.Pubkey_Len);
      Put_U16 (Out_Buf, 14, Hdr.Sig_Len);
      Put_U64 (Out_Buf, 16, Hdr.Signed_ELF_Bytes);
      Put_U64 (Out_Buf, 24, Hdr.Key_ID);

      for I in 0 .. Digest_Bytes - 1 loop
         Out_Buf (32 + I) := Hdr.ELF_SHA384 (I);
      end loop;

      --  Header bytes 80..119 remain zero-reserved; 120..127 hold Signed_At_Unix.
      Put_U64 (Out_Buf, 120, Hdr.Signed_At_Unix);

      for I in 0 .. Natural (Exp_Sig) - 1 loop
         Out_Buf (Header_Bytes + I) := Sig (I);
      end loop;

      Total := Header_Bytes + Natural (Exp_Sig);
      OK    := True;
   end Encode_Envelope;

   procedure Decode_Envelope
     (Buf       : Byte_Array;
      Hdr       : out Envelope_Header;
      Sig_Start : out Natural;
      Sig_Len   : out Natural;
      Verdict   : out Envelope_Verdict)
   is
      Magic   : Unsigned_64;
      Exp_PK  : Unsigned_16;
      Exp_Sig : Unsigned_16;
   begin
      Hdr       := (others => <>);
      Sig_Start := 0;
      Sig_Len   := 0;
      Verdict   := Env_Truncated;

      if Buf'Length < Header_Bytes then
         return;
      end if;

      Magic := Get_U64 (Buf, 0);
      if Magic /= Signature_Magic then
         Verdict := Env_Bad_Magic;
         return;
      end if;

      Hdr.Format_Version   := Get_U16 (Buf, 8);
      Hdr.Algorithm        := Get_U16 (Buf, 10);
      Hdr.Pubkey_Len       := Get_U16 (Buf, 12);
      Hdr.Sig_Len          := Get_U16 (Buf, 14);
      Hdr.Signed_ELF_Bytes := Get_U64 (Buf, 16);
      Hdr.Key_ID           := Get_U64 (Buf, 24);

      if Hdr.Format_Version /= Format_Version_V1 then
         Verdict := Env_Bad_Version;
         return;
      end if;

      if not Is_Implemented_Algorithm (Hdr.Algorithm) then
         Verdict := Env_Unsupported_Alg;
         return;
      end if;

      Exp_PK  := Expected_Pubkey_Len (Hdr.Algorithm);
      Exp_Sig := Expected_Sig_Len (Hdr.Algorithm);

      if Hdr.Pubkey_Len /= Exp_PK
        or else Hdr.Sig_Len /= Exp_Sig
        or else Hdr.Signed_ELF_Bytes = 0
      then
         Verdict := Env_Bad_Lengths;
         return;
      end if;

      if Natural (Exp_Sig) > Buf'Length - Header_Bytes then
         Verdict := Env_Truncated;
         return;
      end if;

      for I in 80 .. 119 loop
         if Buf (I) /= 0 then
            Verdict := Env_Reserved_Nonzero;
            return;
         end if;
      end loop;

      for I in 0 .. Digest_Bytes - 1 loop
         Hdr.ELF_SHA384 (I) := Buf (32 + I);
      end loop;
      Hdr.Signed_At_Unix := Get_U64 (Buf, 120);

      Sig_Start := Header_Bytes;
      Sig_Len   := Natural (Exp_Sig);
      Verdict   := Env_Valid;
   end Decode_Envelope;

end Kernel_Signature_ABI;
