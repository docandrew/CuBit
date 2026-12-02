------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  The libc's socket addresses (struct sockaddr_in and sockaddr_in6, the
--  Linux x86-64 layouts musl uses) to and from the one 16-byte address type
--  (CuBit.Libc_Net_Addresses: IPv4 held as ::ffff:a.b.c.d). The family is
--  kept only to answer a program in the form it used (getpeername,
--  recvfrom); everything past this edge sees one address.
--
--  @description
--  Proved (tests/libc-ada, level 1): no access outside the buffers; a
--  decoded IPv4 endpoint's address is mapped; Encode writes exactly the
--  family's length. Tested: Decode of Encode returns the endpoint.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Libc_Net_Addresses;
package CuBit.Libc_Socket_Addresses with Pure, SPARK_Mode is
   package NA renames CuBit.Libc_Net_Addresses;
   use type NA.Address;

   --  AF_INET and AF_INET6 (Linux), and the two structures' layouts.
   IPv4_Family_Code : constant := 2;
   IPv6_Family_Code : constant := 10;
   IPv4_Bytes : constant := 16;
   IPv6_Bytes : constant := 28;
   Family_At : constant := 0;     --  16 bits, host order
   Port_At : constant := 2;       --  16 bits, network order
   IPv4_Address_At : constant := 4;
   IPv6_Flow_At : constant := 4;
   IPv6_Address_At : constant := 8;
   IPv6_Scope_At : constant := 24;
   IPv4_Address_Bytes : constant := 4;

   type Family is (IPv4, IPv6);
   type Endpoint is record
      Of_Family : Family := IPv4;
      Address   : NA.Address := [others => 0];
      Port      : Unsigned_16 := 0;
   end record;

   subtype Wire_Length is Natural range 0 .. IPv6_Bytes;
   type Bytes is array (Positive range <>) of Unsigned_8;
   subtype Wire is Bytes (1 .. IPv6_Bytes);

   type Decode_Status is (Decoded, Too_Short, Unknown_Family, Scoped);

   function Length_Of (Of_Family : Family) return Wire_Length is
     (case Of_Family is when IPv4 => IPv4_Bytes, when IPv6 => IPv6_Bytes);

   --  The first Length bytes of a program's sockaddr. An IPv6 address with
   --  a scope (a link-local zone) is not taken yet (Scoped): netstack has
   --  no per-interface routes for IPv6.
   procedure Decode
     (Data : Wire; Length : Wire_Length; Item : out Endpoint; Status : out Decode_Status)
   with Post => (if Status = Decoded and then Item.Of_Family = IPv4
                 then NA.Mapped (NA.IPv4_Of (Item.Address)) = Item.Address);

   --  Item as its family's sockaddr. An IPv4 endpoint's address must be
   --  mapped (it is, when Decode made it).
   procedure Encode (Item : Endpoint; Data : out Wire; Length : out Wire_Length)
   with Post => Length = Length_Of (Item.Of_Family);
end CuBit.Libc_Socket_Addresses;
