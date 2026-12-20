------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body Secrets_Wire_Codec with
   SPARK_Mode => On
is
   function Get_U16_LE (Buf : Byte_Seq; Pos : N32) return Unsigned_16 is
     (Unsigned_16 (Buf (Pos)) or Shift_Left (Unsigned_16 (Buf (Pos + 1)), 8))
   with Pre => Buf'Last >= 1 and then Pos >= Buf'First and then Pos <= Buf'Last - 1;

   function Get_U32_LE (Buf : Byte_Seq; Pos : N32) return Unsigned_32 is
     (Unsigned_32 (Buf (Pos))
      or Shift_Left (Unsigned_32 (Buf (Pos + 1)), 8)
      or Shift_Left (Unsigned_32 (Buf (Pos + 2)), 16)
      or Shift_Left (Unsigned_32 (Buf (Pos + 3)), 24))
   with Pre => Buf'Last >= 3 and then Pos >= Buf'First and then Pos <= Buf'Last - 3;

   procedure Put_U16_LE (Buf : in out Byte_Seq; Pos : N32; V : Unsigned_16)
   with Pre => Buf'Last >= 1 and then Pos >= Buf'First and then Pos <= Buf'Last - 1
   is
   begin
      Buf (Pos)     := Byte (V and 16#FF#);
      Buf (Pos + 1) := Byte (Shift_Right (V, 8) and 16#FF#);
   end Put_U16_LE;

   procedure Decode_One_Target
     (Raw  : in  Byte_Seq;
      Base : in  N32;
      Tgt  : out SIP.Egress_Target;
      OK   : out Boolean)
   with Pre  => Raw'Last >= N32 (S_P.Target_Wire_Entry_Bytes) - 1
                and then Base >= Raw'First
                and then Base <= Raw'Last - (N32 (S_P.Target_Wire_Entry_Bytes) - 1),
        Post => (if OK then SIP.Is_Valid_Target (Tgt))
   is
      Role_V : constant Unsigned_32 := Get_U32_LE (Raw, Base);
      Port_V : constant Unsigned_16 := Get_U16_LE (Raw, Base + 4);
      PLen   : constant Natural     := Natural (Raw (Base + 6));
      Res_B  : constant Unsigned_8  := Unsigned_8 (Raw (Base + 7));
   begin
      Tgt := SIP.Empty_Target;
      OK  := False;
      if Role_V = 0 or else Port_V = 0 or else Res_B /= 0
        or else PLen not in 1 .. S_P.Maximum_Peer_Bytes
      then
         return;
      end if;
      Tgt.Active         := True;
      Tgt.Transport_Role := Role_V;
      Tgt.Port           := Port_V;
      Tgt.Peer_Len       := PLen;
      for J in 1 .. PLen loop
         Tgt.Peer (J) := Character'Val (Raw (Base + 8 + N32 (J - 1)));
      end loop;
      if not SIP.Is_Valid_Target (Tgt) then
         Tgt := SIP.Empty_Target;
         return;
      end if;
      OK := True;
   end Decode_One_Target;

   ---------------------------------------------------------------------------
   --  1. Decode_Delegate_Request
   ---------------------------------------------------------------------------
   procedure Decode_Delegate_Request
     (Raw : in  Byte_Seq;
      Req : out Decoded_Delegate_Request;
      OK  : out Boolean)
   is
      Port_V    : constant Unsigned_16 := Get_U16_LE (Raw, 0);
      Mode_Raw  : constant Unsigned_8  := Unsigned_8 (Raw (2));
      NLen      : constant Natural     := Natural (Raw (3));
      PLen      : constant Natural     := Natural (Raw (4));
      SLen      : constant Natural     := Natural (Raw (5));
      Pref_Len  : constant Natural     := Natural (Get_U16_LE (Raw, 6));
      IPref_Len : constant Natural     := Natural (Get_U16_LE (Raw, 8));
   begin
      Req := Empty_Delegate_Request;
      OK  := False;

      for K in N32 range 10 .. 15 loop
         if Raw (K) /= 0 then
            return;
         end if;
      end loop;

      if Port_V = 0
        or else not SEP.Valid_Mode_Byte (Mode_Raw)
        or else NLen not in 1 .. S_P.Maximum_Name_Bytes
        or else PLen not in 1 .. S_P.Maximum_Peer_Bytes
        or else SLen > SEP.Maximum_Suffix_Bytes
        or else Pref_Len > SEP.Maximum_Prefix_Bytes
        or else IPref_Len > SEP.Maximum_Inner_Prefix_Bytes
      then
         return;
      end if;

      Req.Port             := Port_V;
      Req.Mode             := SEP.To_Framing_Mode (Mode_Raw);
      Req.Name_Len         := NLen;
      Req.Peer_Len         := PLen;
      Req.Prefix_Len       := Pref_Len;
      Req.Inner_Prefix_Len := IPref_Len;
      Req.Suffix_Len       := SLen;

      for I in 1 .. NLen loop
         Req.Name (I) := Character'Val (Raw (N32 (S_P.Del_Off_Name) + N32 (I - 1)));
      end loop;
      for I in 1 .. PLen loop
         Req.Peer (I) := Character'Val (Raw (N32 (S_P.Del_Off_Peer) + N32 (I - 1)));
      end loop;
      for I in 0 .. Pref_Len - 1 loop
         Req.Prefix (I) := Unsigned_8 (Raw (N32 (S_P.Del_Off_Prefix) + N32 (I)));
      end loop;
      for I in 0 .. IPref_Len - 1 loop
         Req.Inner_Prefix (I) := Unsigned_8 (Raw (N32 (S_P.Del_Off_Inner_Prefix) + N32 (I)));
      end loop;
      for I in 0 .. SLen - 1 loop
         Req.Suffix (I) := Unsigned_8 (Raw (N32 (S_P.Del_Off_Suffix) + N32 (I)));
      end loop;

      if not S_P.Valid_Name (Req.Name (1 .. NLen))
        or else not S_P.Valid_Peer (Req.Peer (1 .. PLen))
        or else not SES.Valid_Prefix (Req.Mode, Req.Prefix, Pref_Len)
        or else not SES.Valid_Inner_Prefix (Req.Mode, Req.Inner_Prefix, IPref_Len)
        or else not SES.Valid_Suffix (Req.Suffix, SLen)
      then
         Req := Empty_Delegate_Request;
         return;
      end if;

      OK := True;
   end Decode_Delegate_Request;

   ---------------------------------------------------------------------------
   --  2. Decode_Target_List
   ---------------------------------------------------------------------------
   procedure Decode_Target_List
     (Raw          : in  Byte_Seq;
      Name_Len_In  : in  Natural;
      Target_Count : in  Natural;
      Name         : out String;
      Targets      : out SIP.Target_List;
      OK           : out Boolean)
   is
      Tgt_OK : Boolean;
   begin
      Name    := [others => ' '];
      Targets := [others => SIP.Empty_Target];
      OK      := False;

      for I in 1 .. Name_Len_In loop
         Name (I) := Character'Val (Raw (N32 (I - 1)));
      end loop;
      if not S_P.Valid_Name (Name (1 .. Name_Len_In)) then
         return;
      end if;

      for K in 1 .. Target_Count loop
         pragma Loop_Invariant
           (for all J in 1 .. K - 1 => SIP.Is_Valid_Target (Targets (J)));
         declare
            Base : constant N32 :=
              N32 (S_P.Target_List_Name_Bytes)
              + N32 (K - 1) * N32 (S_P.Target_Wire_Entry_Bytes);
         begin
            Decode_One_Target (Raw, Base, Targets (K), Tgt_OK);
            if not Tgt_OK then
               Targets := [others => SIP.Empty_Target];
               return;
            end if;
         end;
      end loop;

      OK := True;
   end Decode_Target_List;

   ---------------------------------------------------------------------------
   --  3. Decode_Process_Identity
   ---------------------------------------------------------------------------
   procedure Decode_Process_Identity
     (Raw         : in  Byte_Seq;
      Id_Len_In   : in  Natural;
      Scope_Count : in  Natural;
      Pkg_ID      : out SIP.Identity_String;
      Scopes      : out SIP.Scope_Array;
      OK          : out Boolean)
   is
   begin
      Pkg_ID := SIP.Empty_Identity;
      Scopes := [others => SIP.Empty_Scope];
      OK     := False;

      Pkg_ID.Len := Id_Len_In;
      for I in 1 .. Id_Len_In loop
         Pkg_ID.Data (I) := Character'Val (Raw (N32 (I - 1)));
      end loop;
      if not SIP.Is_Valid_Identity (Pkg_ID) then
         Pkg_ID := SIP.Empty_Identity;
         return;
      end if;

      for S in 1 .. Scope_Count loop
         pragma Loop_Invariant
           (for all J in 1 .. S - 1 => SIP.Is_Valid_Rule (Scopes (J)));
         declare
            Base   : constant N32 :=
              N32 (S_P.Policy_Identity_Bytes)
              + N32 (S - 1) * N32 (S_P.Policy_Scope_Entry_Bytes);
            Rights : constant Unsigned_8 := Unsigned_8 (Raw (Base));
            PLen   : constant Natural    := Natural (Raw (Base + 1));
         begin
            if Rights = 0
              or else (Rights and not S_P.Valid_Rights_Mask) /= 0
              or else PLen not in 1 .. S_P.Maximum_Name_Bytes
            then
               Pkg_ID := SIP.Empty_Identity;
               Scopes := [others => SIP.Empty_Scope];
               return;
            end if;
            Scopes (S).Rights := Rights;
            Scopes (S).Len    := PLen;
            for K in 1 .. PLen loop
               Scopes (S).Pattern (K) := Character'Val (Raw (Base + 8 + N32 (K - 1)));
            end loop;
            if not SIP.Is_Valid_Rule (Scopes (S)) then
               Pkg_ID := SIP.Empty_Identity;
               Scopes := [others => SIP.Empty_Scope];
               return;
            end if;
         end;
      end loop;

      OK := True;
   end Decode_Process_Identity;

   ---------------------------------------------------------------------------
   --  4. Decode_Store_For_App
   ---------------------------------------------------------------------------
   procedure Decode_Store_For_App
     (Raw          : in  Byte_Seq;
      Name_Len_In  : in  Natural;
      Val_Len_In   : in  Natural;
      Target_Count : in  Natural;
      Holder_ID    : out SIP.Identity_String;
      Name         : out String;
      Value        : out String;
      Targets      : out SIP.Target_List;
      OK           : out Boolean)
   is
      HLen   : constant Natural := Natural (Raw (N32 (S_P.Store_App_Off_HLen)));
      Tgt_OK : Boolean;
   begin
      Holder_ID := SIP.Empty_Identity;
      Name      := [others => ' '];
      Value     := [others => Character'Val (0)];
      Targets   := [others => SIP.Empty_Target];
      OK        := False;

      if HLen not in 1 .. S_P.Maximum_Identity_Bytes then
         return;
      end if;

      Holder_ID.Len := HLen;
      for I in 1 .. HLen loop
         Holder_ID.Data (I) := Character'Val (Raw (N32 (S_P.Store_App_Off_Holder) + N32 (I - 1)));
      end loop;
      if not SIP.Is_Valid_Identity (Holder_ID) then
         Holder_ID := SIP.Empty_Identity;
         return;
      end if;

      for I in 1 .. Name_Len_In loop
         Name (I) := Character'Val (Raw (N32 (S_P.Store_App_Off_Name) + N32 (I - 1)));
      end loop;
      if not S_P.Valid_Name (Name (1 .. Name_Len_In)) then
         Holder_ID := SIP.Empty_Identity;
         return;
      end if;

      for I in 1 .. Val_Len_In loop
         Value (I) := Character'Val (Raw (N32 (S_P.Store_App_Off_Value) + N32 (I - 1)));
      end loop;
      if not S_P.Valid_Value (Value (1 .. Val_Len_In)) then
         Holder_ID := SIP.Empty_Identity;
         Value     := [others => Character'Val (0)];
         return;
      end if;

      for K in 1 .. Target_Count loop
         pragma Loop_Invariant
           (for all J in 1 .. K - 1 => SIP.Is_Valid_Target (Targets (J)));
         declare
            Base : constant N32 :=
              N32 (S_P.Store_App_Off_Targets)
              + N32 (K - 1) * N32 (S_P.Target_Wire_Entry_Bytes);
         begin
            Decode_One_Target (Raw, Base, Targets (K), Tgt_OK);
            if not Tgt_OK then
               Holder_ID := SIP.Empty_Identity;
               Value     := [others => Character'Val (0)];
               Targets   := [others => SIP.Empty_Target];
               return;
            end if;
         end;
      end loop;

      OK := True;
   end Decode_Store_For_App;

   ---------------------------------------------------------------------------
   --  5. Encode_HW_Meta / Decode_HW_Meta
   ---------------------------------------------------------------------------
   procedure Encode_HW_Meta
     (Meta : in  HW_Binding_Meta;
      Buf  : out HWMeta_Buffer)
   is
      Flags : constant Unsigned_8 :=
        (if Meta.FIDO2_Active then 1 else 0)
        or (if Meta.PIV_Active then 2 else 0)
        or (if Meta.TPM_Active then 4 else 0)
        or (if Meta.TPM_Use_PCR11 then 8 else 0);
   begin
      Buf := [others => 0];
      for I in 0 .. 31 loop
         Buf (16 + N32 (I)) := Byte (Meta.FIDO2_Salt (I));
      end loop;
      for I in 0 .. HWP.Max_FIDO2_Cred_ID - 1 loop
         Buf (48 + N32 (I)) := Byte (Meta.FIDO2_Cred_ID (I));
      end loop;
      for I in 0 .. 96 loop
         Buf (304 + N32 (I)) := Byte (Meta.PIV_Peer_Pub (I));
      end loop;
      for I in 0 .. TP.Max_Sealed_Blob_Bytes - 1 loop
         Buf (404 + N32 (I)) := Byte (Meta.TPM_Priv (I));
         Buf (916 + N32 (I)) := Byte (Meta.TPM_Pub (I));
      end loop;
      Put_U16_LE (Buf, 6, Unsigned_16 (Meta.FIDO2_Cred_Len));
      Buf (8) := Byte (Meta.PIV_Alg_Code);
      Buf (9) := Byte (Meta.PIV_Peer_Len);
      Put_U16_LE (Buf, 10, Unsigned_16 (Meta.TPM_Priv_Len));
      Put_U16_LE (Buf, 12, Unsigned_16 (Meta.TPM_Pub_Len));
      Buf (5) := Byte (Flags);
      Buf (0) := Byte (Character'Pos ('C'));
      Buf (1) := Byte (Character'Pos ('B'));
      Buf (2) := Byte (Character'Pos ('H'));
      Buf (3) := Byte (Character'Pos ('M'));
      Buf (4) := 1;
   end Encode_HW_Meta;

   procedure Decode_HW_Meta
     (Buf  : in  Byte_Seq;
      Meta : out HW_Binding_Meta;
      OK   : out Boolean)
   is
      Flags : Unsigned_8;
      FL, PL, PrL, PuL : Natural;
   begin
      Meta := Empty_HW_Meta;
      OK   := False;

      if Buf'Last /= HWMeta_Blob_Bytes - 1 then
         return;
      end if;
      if Buf (0) /= Byte (Character'Pos ('C'))
        or else Buf (1) /= Byte (Character'Pos ('B'))
        or else Buf (2) /= Byte (Character'Pos ('H'))
        or else Buf (3) /= Byte (Character'Pos ('M'))
        or else Buf (4) /= 1
      then
         return;
      end if;

      Flags := Unsigned_8 (Buf (5));
      FL    := Natural (Get_U16_LE (Buf, 6));
      PL    := Natural (Buf (9));
      PrL   := Natural (Get_U16_LE (Buf, 10));
      PuL   := Natural (Get_U16_LE (Buf, 12));

      if FL > HWP.Max_FIDO2_Cred_ID
        or else PL > 97
        or else PrL > TP.Max_Sealed_Blob_Bytes
        or else PuL > TP.Max_Sealed_Blob_Bytes
      then
         return;
      end if;

      Meta.FIDO2_Active   := (Flags and 1) /= 0;
      Meta.PIV_Active     := (Flags and 2) /= 0;
      Meta.TPM_Active     := (Flags and 4) /= 0;
      Meta.TPM_Use_PCR11  := (Flags and 8) /= 0;
      Meta.FIDO2_Cred_Len := FL;
      Meta.PIV_Alg_Code   := Unsigned_8 (Buf (8));
      Meta.PIV_Peer_Len   := PL;
      Meta.TPM_Priv_Len   := PrL;
      Meta.TPM_Pub_Len    := PuL;

      for I in 0 .. 31 loop
         Meta.FIDO2_Salt (I) := Unsigned_8 (Buf (16 + N32 (I)));
      end loop;
      for I in 0 .. HWP.Max_FIDO2_Cred_ID - 1 loop
         Meta.FIDO2_Cred_ID (I) := Unsigned_8 (Buf (48 + N32 (I)));
      end loop;
      for I in 0 .. 96 loop
         Meta.PIV_Peer_Pub (I) := Unsigned_8 (Buf (304 + N32 (I)));
      end loop;
      for I in 0 .. TP.Max_Sealed_Blob_Bytes - 1 loop
         Meta.TPM_Priv (I) := Unsigned_8 (Buf (404 + N32 (I)));
         Meta.TPM_Pub (I)  := Unsigned_8 (Buf (916 + N32 (I)));
      end loop;

      OK := True;
   end Decode_HW_Meta;

end Secrets_Wire_Codec;
