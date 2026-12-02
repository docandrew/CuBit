------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  The .cubit.network ELF section: the 16-byte network of each network
--  request a manifest makes (CuBit.Network_Authority), in the order of
--  their .cubit.caps entries. A .cubit.caps entry (16 bytes: kind, rights,
--  a 32-bit and a 64-bit parameter) has no room for a 16-byte address, so
--  a network request's entry carries its ordinal here and its descriptor,
--  and this section carries the address; every other request kind's
--  layout, and every reader of it, stays as it was.
--
--  Layout: "CBNW", version (16 bits), count (16 bits), then count
--  addresses of Entry_Bytes each, in network byte order (CuBit.Net_Address).
--  ccl-manifest writes it with Encode; procmgr reads it with Decode, which
--  treats the bytes as untrusted and accepts exactly what Encode writes.
--
--  Proved (tests/network-authority, level 1): no access outside the
--  buffers; a decoded section's count fits Maximum_Networks and its length
--  is exactly the header and the entries; anything else is refused with
--  nothing decoded. Tested: Decode of Encode returns the networks.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Net_Address;

package CuBit.Network_Sections with Pure, SPARK_Mode is
   Magic : constant := 16#574E_4243#;   --  "CBNW" little-endian
   Version : constant := 1;
   Header_Bytes : constant := 8;
   Version_At : constant := 4;
   Count_At : constant := 6;
   Entry_Bytes : constant := CuBit.Net_Address.Byte_Index'Last + 1;
   --  As many as a manifest may make requests (CuBit.Startup_Tables'
   --  Maximum_Entries; the users check the two agree when compiled).
   Maximum_Networks : constant := 40;
   Maximum_Bytes : constant := Header_Bytes + Maximum_Networks * Entry_Bytes;

   subtype Network_Count is Natural range 0 .. Maximum_Networks;
   subtype Network_Index is Positive range 1 .. Maximum_Networks;
   type Network_List is array (Network_Index) of CuBit.Net_Address.Address;
   subtype Section_Length is Natural range 0 .. Maximum_Bytes;
   type Bytes is array (Positive range <>) of Unsigned_8;
   subtype Section_Bytes is Bytes (1 .. Maximum_Bytes);

   function Length_Of (Count : Network_Count) return Section_Length is
     (Header_Bytes + Count * Entry_Bytes);

   procedure Encode
     (Networks : Network_List; Count : Network_Count;
      Output : out Section_Bytes; Length : out Section_Length)
   with Post => Length = Length_Of (Count);

   type Decode_Status is (Decoded, Too_Short, Bad_Magic, Bad_Version, Too_Many, Bad_Length);

   procedure Decode
     (Section : Bytes; Networks : out Network_List; Count : out Network_Count;
      Status : out Decode_Status)
   with Pre  => Section'First = 1 and then Section'Last <= Maximum_Bytes,
        Post => (if Status = Decoded then Section'Length = Length_Of (Count)
                 else Count = 0);
end CuBit.Network_Sections;
