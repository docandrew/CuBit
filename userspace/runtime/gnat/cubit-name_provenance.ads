------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Where a name's answer came from (NET-004): every resolution carries a
--  typed provenance record, kept with netstack's name bindings (the record
--  a connect by address is checked against) and returned by RESOLVE
--  beside the addresses, so "why did this name resolve to that address?"
--  always has an answer. getaddrinfo may ignore it; net.dns.lookup shows
--  it; netstack's connect log names it.
--
--  The record's wire form (RESOLVE writes it at Net_Channel_Layout's
--  Provenance_At, little-endian): Fixed_Bytes of fields (below), then the
--  canonical name, then each name of the CNAME chain, each as a 16-bit
--  length and that many octets of DNS wire form.
--
--  Proved (tests/dns-codec, level 1): Encode and Decode stay inside their
--  buffers, and Decode refuses an unknown kind or a name that runs past
--  the record. Tested: Decode of Encode returns the record.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Net_Address;

package CuBit.Name_Provenance with Pure, SPARK_Mode is

   --  A local entry (a typed CCL value: NET-004, later), the cache, or a
   --  query sent upstream for this answer.
   type Source_Kind is (Local_Entry, Cache, Upstream);
   for Source_Kind use (Local_Entry => 1, Cache => 2, Upstream => 3);
   --  Which component answered (and, for the cache, holds it).
   type Answerer is (Netstack, DNS_Service, In_Process);
   for Answerer use (Netstack => 1, DNS_Service => 2, In_Process => 3);
   type Transport_Kind is (UDP, TCP, DoT, DoH);
   for Transport_Kind use (UDP => 1, TCP => 2, DoT => 3, DoH => 4);
   --  DNSSEC (RFC 4033 5): nothing validates yet.
   type DNSSEC_Status is (Not_Checked, Validated, Insecure, Bogus);
   for DNSSEC_Status use (Not_Checked => 0, Validated => 1, Insecure => 2, Bogus => 3);
   --  Which configuration chose the server: the servers netmgr gave
   --  netstack (an interface's, from DHCP or its settings), a per-domain
   --  rule, a security context's, or the one a caller named.
   type Server_Rule is (Interface_Servers, Per_Domain, Context_Servers, Caller_Named);
   for Server_Rule use (Interface_Servers => 1, Per_Domain => 2, Context_Servers => 3,
                        Caller_Named => 4);

   --  Where that server came from: netmgr's DHCP lease (learned), the
   --  interface's saved settings, a session's override (CuBit.Net_
   --  Manager_Report.DNS_Source), or the caller; Unknown before netmgr
   --  says.
   type Server_Origin is (Unknown, Lease, Settings, Override, Caller);
   for Server_Origin use (Unknown => 0, Lease => 1, Settings => 2, Override => 3, Caller => 4);

   Maximum_Chain : constant := 8;            --  CNAME links followed
   subtype Chain_Count is Natural range 0 .. Maximum_Chain;

   type Record_Fields is record
      Source        : Source_Kind := Upstream;
      Answered_By   : Answerer := Netstack;
      Transport     : Transport_Kind := UDP;
      DNSSEC        : DNSSEC_Status := Not_Checked;
      Rule          : Server_Rule := Interface_Servers;
      Origin        : Server_Origin := Unknown;
      Chain_Length  : Chain_Count := 0;
      Server        : CuBit.Net_Address.Address := CuBit.Net_Address.Unspecified;
      Server_Port   : Unsigned_16 := 0;
      Original_TTL  : Unsigned_32 := 0;      --  seconds, as the answer gave it
      Remaining_TTL : Unsigned_32 := 0;      --  seconds left when answered
      Round_Trip_Milliseconds : Unsigned_32 := 0;
      Asked_At      : Unsigned_64 := 0;      --  monotonic milliseconds
   end record;

   --  The fixed part's layout.
   Source_At : constant := 0;
   Answered_By_At : constant := 1;
   Transport_At : constant := 2;
   DNSSEC_At : constant := 3;
   Rule_At : constant := 4;
   Chain_Length_At : constant := 5;
   Origin_At : constant := 6;
   Server_At : constant := 8;
   Server_Port_At : constant := 24;
   Original_TTL_At : constant := 28;
   Remaining_TTL_At : constant := 32;
   Round_Trip_At : constant := 36;
   Asked_At_At : constant := 40;
   Fixed_Bytes : constant := 48;

   type Bytes is array (Natural range <>) of Unsigned_8;
   subtype Fixed is Bytes (0 .. Fixed_Bytes - 1);

   procedure Encode (Item : Record_Fields; Into : out Fixed);
   procedure Decode (From : Fixed; Item : out Record_Fields; OK : out Boolean);
end CuBit.Name_Provenance;
