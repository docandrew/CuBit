------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK streaming CBVT v2 payload codec ("CBPL" v2) for secrets.svc
--  (SEC-029.1 / SEC-029.6).
--
--  @description
--  Serializes and deserializes individual secret entries one at a time so
--  secrets.svc never holds the entire decrypted vault table in RAM at once.
--  Binds every entry to its signed package identity (Holder_ID), revocation
--  state, and up to 4 transport-agnostic egress targets (Transport_Role,
--  Port, Peer). Proves bounds safety, round-trip length exactness, and
--  zero-on-failure at GNATprove level >= 2 with 0 unproved VCs and 0 Assume.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with SPARKNaCl; use SPARKNaCl;
with CuBit.Secrets_Protocol;
with CuBit.Login_Helper_Protocol;
with Secrets_Vault;
with Secrets_Identity_Policy;

package Secrets_CBVT_Codec with
   SPARK_Mode => On
is
   package SP  renames CuBit.Secrets_Protocol;
   package LHP renames CuBit.Login_Helper_Protocol;
   package SIP renames Secrets_Identity_Policy;

   Payload_Magic_0 : constant Byte := Character'Pos ('C');
   Payload_Magic_1 : constant Byte := Character'Pos ('B');
   Payload_Magic_2 : constant Byte := Character'Pos ('P');
   Payload_Magic_3 : constant Byte := Character'Pos ('L');
   Payload_Version : constant Unsigned_16 := 3;

   Header_Bytes        : constant N32 := 8;
   Entry_Header_Bytes  : constant N32 := 6;
   Target_Header_Bytes : constant N32 := 8;
   Max_Payload_Bytes  : constant N32 := Secrets_Vault.Maximum_Payload_Bytes;
   Max_Entries        : constant := 128;

   subtype Value_Buffer is Byte_Seq (0 .. N32 (SP.Maximum_Value_Bytes) - 1);
   subtype Name_Length_Type is Natural range 0 .. SP.Maximum_Name_Bytes;
   subtype Value_Length_Type is Natural range 0 .. SP.Maximum_Value_Bytes;

   type Codec_Status is
     (OK,
      Buffer_Too_Small,
      Malformed_Header,
      Unsupported_Version,
      Too_Many_Entries,
      Truncated_Entry,
      Invalid_Entry);

   type Plain_Entry is record
      Name         : String (1 .. SP.Maximum_Name_Bytes) := [others => ' '];
      Name_Len     : Name_Length_Type                    := 0;
      Holder_ID    : SIP.Identity_String                 := SIP.Empty_Identity;
      Use_Revoked  : Boolean                             := False;
      Value        : Value_Buffer                        := [others => 0];
      Value_Len    : Value_Length_Type                   := 0;
      Target_Count : SIP.Target_Count                    := 0;
      Targets      : SIP.Target_List                     := [others => SIP.Empty_Target];
   end record;

   function All_Zero (Buf : Byte_Seq) return Boolean is
     (for all I in Buf'Range => Buf (I) = 0)
   with Global => null;

   function Entry_Is_Cleared (E : Plain_Entry) return Boolean is
     (E.Name_Len = 0
      and then E.Holder_ID.Len = 0
      and then not E.Use_Revoked
      and then E.Value_Len = 0
      and then E.Target_Count = 0
      and then All_Zero (E.Value))
   with Global => null;

   function Is_Valid_Plain_Entry (E : Plain_Entry) return Boolean is
     (E.Name_Len in 1 .. SP.Maximum_Name_Bytes
      and then SP.Valid_Name (E.Name (1 .. E.Name_Len))
      and then (E.Holder_ID.Len = 0 or else SIP.Is_Valid_Identity (E.Holder_ID))
      and then E.Value_Len in 1 .. SP.Maximum_Value_Bytes
      and then (for all I in N32 range 0 .. N32 (E.Value_Len) - 1 =>
                  E.Value (I) in Character'Pos (' ') .. Character'Pos ('~'))
      and then (for all T in 1 .. E.Target_Count =>
                  SIP.Is_Valid_Target (E.Targets (T))))
   with Global => null;

   procedure Clear_Plain_Entry (E : out Plain_Entry)
   with Global => null,
        Post   => Entry_Is_Cleared (E);

   ---------------------------------------------------------------------------
   --  Streaming Encoder
   ---------------------------------------------------------------------------
   procedure Begin_Encode
     (Buf    : out Byte_Seq;
      Pos    : out N32;
      Status : out Codec_Status)
   with Global => null,
        Pre    => Buf'First = 0 and then Buf'Last < Max_Payload_Bytes,
        Post   => (if Status = OK then
                     Pos = Header_Bytes and then Pos <= Buf'Length
                   else
                     Pos = 0);

   procedure Append_Entry
     (Buf    : in out Byte_Seq;
      Pos    : in out N32;
      Item   : in     Plain_Entry;
      Status : out    Codec_Status)
   with Global => null,
        Pre    => Buf'First = 0
                  and then Buf'Last < Max_Payload_Bytes
                  and then Pos in Header_Bytes .. Buf'Length
                  and then Is_Valid_Plain_Entry (Item),
        Post   => (if Status = OK then
                     Pos > Pos'Old and then Pos <= Buf'Length
                   else
                     Pos = Pos'Old);

   procedure Finish_Encode
     (Buf    : in out Byte_Seq;
      Count  : in     Natural;
      Pos    : in     N32;
      Length : out    N32;
      Status : out    Codec_Status)
   with Global => null,
        Pre    => Buf'First = 0
                  and then Buf'Last < Max_Payload_Bytes
                  and then Pos in Header_Bytes .. Buf'Length,
        Post   => (if Status = OK then
                     Length = Pos and then Count <= Max_Entries
                   else
                     Length = 0);

   ---------------------------------------------------------------------------
   --  Streaming Decoder
   ---------------------------------------------------------------------------
   procedure Begin_Decode
     (Buf    : in  Byte_Seq;
      Length : in  N32;
      Count  : out Natural;
      Pos    : out N32;
      Status : out Codec_Status)
   with Global => null,
        Pre    => Buf'First = 0
                  and then Buf'Last < Max_Payload_Bytes
                  and then Length <= Buf'Length,
        Post   => (if Status = OK then
                     Count <= Max_Entries
                     and then Pos = Header_Bytes
                     and then Pos <= Length
                   else
                     Count = 0 and then Pos = 0);

   procedure Read_Next_Entry
     (Buf      : in     Byte_Seq;
      Length   : in     N32;
      Pos      : in out N32;
      Item_Out : out    Plain_Entry;
      Status   : out    Codec_Status)
   with Global => null,
        Pre    => Buf'First = 0
                  and then Buf'Last < Max_Payload_Bytes
                  and then Length <= Buf'Length
                  and then Pos in Header_Bytes .. Length,
        Post   => (if Status = OK then
                     Pos > Pos'Old
                     and then Pos <= Length
                     and then Is_Valid_Plain_Entry (Item_Out)
                   else
                     Entry_Is_Cleared (Item_Out));

end Secrets_CBVT_Codec;
