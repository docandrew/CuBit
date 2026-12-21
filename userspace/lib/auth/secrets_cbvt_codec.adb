------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK streaming CBVT v2 payload codec implementation (SEC-029.1/6).
------------------------------------------------------------------------------
pragma Ada_2022;

package body Secrets_CBVT_Codec with
   SPARK_Mode => On
is
   procedure Put_U16_LE (Buf : in out Byte_Seq; Pos : N32; V : Unsigned_16)
   with Pre => Buf'First = 0 and then Buf'Length >= 2 and then Pos <= Buf'Last - 1
   is
   begin
      Buf (Pos)     := Byte (V and 16#FF#);
      Buf (Pos + 1) := Byte (Shift_Right (V, 8) and 16#FF#);
   end Put_U16_LE;

   function Get_U16_LE (Buf : Byte_Seq; Pos : N32) return Unsigned_16 is
     (Unsigned_16 (Buf (Pos)) or Shift_Left (Unsigned_16 (Buf (Pos + 1)), 8))
   with Pre => Buf'First = 0 and then Buf'Length >= 2 and then Pos <= Buf'Last - 1;

   procedure Put_U32_LE (Buf : in out Byte_Seq; Pos : N32; V : Unsigned_32)
   with Pre => Buf'First = 0 and then Buf'Length >= 4 and then Pos <= Buf'Last - 3
   is
   begin
      Buf (Pos)     := Byte (V and 16#FF#);
      Buf (Pos + 1) := Byte (Shift_Right (V, 8) and 16#FF#);
      Buf (Pos + 2) := Byte (Shift_Right (V, 16) and 16#FF#);
      Buf (Pos + 3) := Byte (Shift_Right (V, 24) and 16#FF#);
   end Put_U32_LE;

   function Get_U32_LE (Buf : Byte_Seq; Pos : N32) return Unsigned_32 is
     (Unsigned_32 (Buf (Pos))
      or Shift_Left (Unsigned_32 (Buf (Pos + 1)), 8)
      or Shift_Left (Unsigned_32 (Buf (Pos + 2)), 16)
      or Shift_Left (Unsigned_32 (Buf (Pos + 3)), 24))
   with Pre => Buf'First = 0 and then Buf'Length >= 4 and then Pos <= Buf'Last - 3;

   procedure Clear_Plain_Entry (E : out Plain_Entry) is
   begin
      E.Name         := [others => ' '];
      E.Name_Len     := 0;
      E.Holder_ID    := SIP.Empty_Identity;
      E.Use_Revoked  := False;
      E.Value_Len    := 0;
      E.Target_Count := 0;
      E.Targets      := [others => SIP.Empty_Target];
      Secrets_Vault.Zeroize (E.Value);
   end Clear_Plain_Entry;

   procedure Begin_Encode
     (Buf    : out Byte_Seq;
      Pos    : out N32;
      Status : out Codec_Status)
   is
   begin
      Buf := [others => 0];
      if Buf'Length < Header_Bytes then
         Pos := 0;
         Status := Buffer_Too_Small;
         return;
      end if;

      Buf (0) := Payload_Magic_0;
      Buf (1) := Payload_Magic_1;
      Buf (2) := Payload_Magic_2;
      Buf (3) := Payload_Magic_3;
      Put_U16_LE (Buf, 4, Payload_Version);
      Put_U16_LE (Buf, 6, 0);
      Pos := Header_Bytes;
      Status := OK;
   end Begin_Encode;

   procedure Append_Entry
     (Buf    : in out Byte_Seq;
      Pos    : in out N32;
      Item   : in     Plain_Entry;
      Status : out    Codec_Status)
   is
      Base_Need : constant N32 :=
        Entry_Header_Bytes
        + N32 (Item.Name_Len)
        + N32 (Item.Holder_ID.Len)
        + N32 (Item.Value_Len);
      Need : N32 := Base_Need;
      P : N32 := Pos;
   begin
      for T in 1 .. Item.Target_Count loop
         pragma Loop_Invariant
           (Need >= Base_Need
            and then Need <= Entry_Header_Bytes
                             + N32 (SP.Maximum_Name_Bytes)
                             + N32 (SP.Maximum_Identity_Bytes)
                             + N32 (SP.Maximum_Value_Bytes)
                             + N32 (T - 1) * (Target_Header_Bytes + N32 (SP.Maximum_Peer_Bytes)));
         Need := Need + Target_Header_Bytes + N32 (Item.Targets (T).Peer_Len);
      end loop;

      if Need > Buf'Length - Pos then
         Status := Buffer_Too_Small;
         return;
      end if;

      Buf (P) := Byte (Item.Name_Len);
      Put_U16_LE (Buf, P + 1, Unsigned_16 (Item.Value_Len));
      Buf (P + 3) := Byte (Item.Holder_ID.Len);
      Buf (P + 4) := (if Item.Use_Revoked then 1 else 0);
      Buf (P + 5) := Byte (Item.Target_Count);
      P := P + Entry_Header_Bytes;

      for I in 1 .. Item.Name_Len loop
         Buf (P) := Byte (Character'Pos (Item.Name (I)));
         P := P + 1;
         pragma Loop_Invariant (P = Pos + Entry_Header_Bytes + N32 (I));
      end loop;

      for I in 1 .. Item.Holder_ID.Len loop
         Buf (P) := Byte (Character'Pos (Item.Holder_ID.Data (I)));
         P := P + 1;
         pragma Loop_Invariant
           (P = Pos + Entry_Header_Bytes + N32 (Item.Name_Len) + N32 (I));
      end loop;

      for I in N32 range 0 .. N32 (Item.Value_Len) - 1 loop
         Buf (P) := Item.Value (I);
         P := P + 1;
         pragma Loop_Invariant
           (P = Pos + Entry_Header_Bytes + N32 (Item.Name_Len)
                + N32 (Item.Holder_ID.Len) + I + 1);
      end loop;

      for T in 1 .. Item.Target_Count loop
         declare
            Tgt    : SIP.Egress_Target renames Item.Targets (T);
            T_Need : constant N32 := Target_Header_Bytes + N32 (Tgt.Peer_Len);
            P_Base : constant N32 := P;
         begin
            if T_Need > Buf'Length - P then
               Status := Buffer_Too_Small;
               return;
            end if;
            Put_U32_LE (Buf, P, Tgt.Transport_Role);
            Put_U16_LE (Buf, P + 4, Tgt.Port);
            Buf (P + 6) := Byte (Tgt.Peer_Len);
            Buf (P + 7) := Byte (Tgt.Proto_Mask);
            P := P + Target_Header_Bytes;
            for I in 1 .. Tgt.Peer_Len loop
               Buf (P) := Byte (Character'Pos (Tgt.Peer (I)));
               P := P + 1;
               pragma Loop_Invariant
                 (P = P_Base + Target_Header_Bytes + N32 (I) and then P <= Buf'Length);
            end loop;
         end;
         pragma Loop_Invariant (P > Pos and then P <= Buf'Length);
      end loop;

      Pos := P;
      Status := OK;
   end Append_Entry;

   procedure Finish_Encode
     (Buf    : in out Byte_Seq;
      Count  : in     Natural;
      Pos    : in     N32;
      Length : out    N32;
      Status : out    Codec_Status)
   is
   begin
      if Count > Max_Entries then
         Length := 0;
         Status := Too_Many_Entries;
         return;
      end if;
      Put_U16_LE (Buf, 6, Unsigned_16 (Count));
      Length := Pos;
      Status := OK;
   end Finish_Encode;

   procedure Begin_Decode
     (Buf    : in  Byte_Seq;
      Length : in  N32;
      Count  : out Natural;
      Pos    : out N32;
      Status : out Codec_Status)
   is
      Ver : Unsigned_16;
      Cnt : Unsigned_16;
   begin
      Count := 0;
      Pos := 0;
      if Length < Header_Bytes then
         Status := Malformed_Header;
         return;
      end if;

      if Buf (0) /= Payload_Magic_0
        or else Buf (1) /= Payload_Magic_1
        or else Buf (2) /= Payload_Magic_2
        or else Buf (3) /= Payload_Magic_3
      then
         Status := Malformed_Header;
         return;
      end if;

      Ver := Get_U16_LE (Buf, 4);
      if Ver /= Payload_Version then
         Status := Unsupported_Version;
         return;
      end if;

      Cnt := Get_U16_LE (Buf, 6);
      if Natural (Cnt) > Max_Entries then
         Status := Too_Many_Entries;
         return;
      end if;

      Count := Natural (Cnt);
      Pos := Header_Bytes;
      Status := OK;
   end Begin_Decode;

   procedure Read_Next_Entry
     (Buf      : in     Byte_Seq;
      Length   : in     N32;
      Pos      : in out N32;
      Item_Out : out    Plain_Entry;
      Status   : out    Codec_Status)
   is
      P      : N32 := Pos;
      NL     : Natural;
      VL     : Natural;
      HL     : Natural;
      Flags  : Byte;
      TC     : Natural;
      Base_Need : N32;
   begin
      Clear_Plain_Entry (Item_Out);

      if Length - P < Entry_Header_Bytes then
         Status := Truncated_Entry;
         return;
      end if;

      NL    := Natural (Buf (P));
      VL    := Natural (Get_U16_LE (Buf, P + 1));
      HL    := Natural (Buf (P + 3));
      Flags := Buf (P + 4);
      TC    := Natural (Buf (P + 5));
      P     := P + Entry_Header_Bytes;

      if NL not in 1 .. SP.Maximum_Name_Bytes
        or else VL not in 1 .. SP.Maximum_Value_Bytes
        or else HL > SP.Maximum_Identity_Bytes
        or else TC > SIP.Max_Targets
        or else (Flags and 16#FE#) /= 0
      then
         Status := Invalid_Entry;
         return;
      end if;

      Base_Need := N32 (NL) + N32 (HL) + N32 (VL);
      if Base_Need > Length - P then
         Status := Truncated_Entry;
         return;
      end if;

      Item_Out.Name_Len := NL;
      for I in 1 .. NL loop
         Item_Out.Name (I) := Character'Val (Buf (P));
         P := P + 1;
         pragma Loop_Invariant
           (P = Pos + Entry_Header_Bytes + N32 (I)
            and then P <= Length
            and then Item_Out.Name_Len = NL);
      end loop;

      Item_Out.Holder_ID.Len := HL;
      for I in 1 .. HL loop
         Item_Out.Holder_ID.Data (I) := Character'Val (Buf (P));
         P := P + 1;
         pragma Loop_Invariant
           (P = Pos + Entry_Header_Bytes + N32 (NL) + N32 (I)
            and then P <= Length
            and then Item_Out.Name_Len = NL
            and then Item_Out.Holder_ID.Len = HL);
      end loop;

      Item_Out.Value_Len := VL;
      for I in N32 range 0 .. N32 (VL) - 1 loop
         Item_Out.Value (I) := Buf (P);
         P := P + 1;
         pragma Loop_Invariant
           (P = Pos + Entry_Header_Bytes + N32 (NL) + N32 (HL) + I + 1
            and then P <= Length
            and then Item_Out.Name_Len = NL
            and then Item_Out.Holder_ID.Len = HL
            and then Item_Out.Value_Len = VL);
      end loop;

      Item_Out.Use_Revoked := (Flags and 1) /= 0;
      Item_Out.Target_Count := TC;

      for T in 1 .. TC loop
         if Length - P < Target_Header_Bytes then
            Clear_Plain_Entry (Item_Out);
            Status := Truncated_Entry;
            return;
         end if;
         declare
            use type LHP.Protocol_Mask;
            Role    : constant Unsigned_32 := Get_U32_LE (Buf, P);
            Port    : constant Unsigned_16 := Get_U16_LE (Buf, P + 4);
            PL      : constant Natural     := Natural (Buf (P + 6));
            PMask   : constant LHP.Protocol_Mask := LHP.Protocol_Mask (Buf (P + 7));
            P_Start : constant N32         := P + Target_Header_Bytes;
         begin
            P := P_Start;
            if Role = 0 or else Port = 0 or else PL not in 1 .. SIP.Max_Peer_Len
              or else not LHP.Valid_Protocol_Mask (PMask)
            then
               Clear_Plain_Entry (Item_Out);
               Status := Invalid_Entry;
               return;
            end if;
            if N32 (PL) > Length - P then
               Clear_Plain_Entry (Item_Out);
               Status := Truncated_Entry;
               return;
            end if;
            Item_Out.Targets (T) :=
              (Active         => True,
               Transport_Role => Role,
               Port           => Port,
               Proto_Mask     => PMask,
               Peer_Len       => PL,
               Peer           => [others => ' ']);
            for I in 1 .. PL loop
               Item_Out.Targets (T).Peer (I) := Character'Val (Buf (P));
               P := P + 1;
               pragma Loop_Invariant
                 (P = P_Start + N32 (I)
                  and then P <= Length
                  and then Item_Out.Targets (T).Active
                  and then Item_Out.Targets (T).Transport_Role = Role
                  and then Item_Out.Targets (T).Port = Port
                  and then Item_Out.Targets (T).Proto_Mask = PMask
                  and then Item_Out.Targets (T).Peer_Len = PL
                  and then Item_Out.Name_Len = NL
                  and then Item_Out.Holder_ID.Len = HL
                  and then Item_Out.Value_Len = VL
                  and then Item_Out.Target_Count = TC
                  and then (for all Prev in 1 .. T - 1 =>
                              SIP.Is_Valid_Target (Item_Out.Targets (Prev))));
            end loop;
            if not SIP.Is_Valid_Target (Item_Out.Targets (T)) then
               Clear_Plain_Entry (Item_Out);
               Status := Invalid_Entry;
               return;
            end if;
         end;
         pragma Loop_Invariant
           (P > Pos
            and then P <= Length
            and then Item_Out.Name_Len = NL
            and then Item_Out.Holder_ID.Len = HL
            and then Item_Out.Value_Len = VL
            and then Item_Out.Target_Count = TC
            and then (for all Done in 1 .. T =>
                        SIP.Is_Valid_Target (Item_Out.Targets (Done))));
      end loop;

      if not Is_Valid_Plain_Entry (Item_Out) then
         Clear_Plain_Entry (Item_Out);
         Status := Invalid_Entry;
         return;
      end if;

      Pos := P;
      Status := OK;
   end Read_Next_Entry;

end Secrets_CBVT_Codec;
