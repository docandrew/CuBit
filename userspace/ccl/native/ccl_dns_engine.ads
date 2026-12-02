------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  The native side of CCL_DNS: the lookups this program follows, each with
--  the two pages it lends netstack, driven by the completions the desktop
--  platform's event loop delivers here (Deliver).
--
--  @description
--  A lookup is one OP_NET_RESOLVE (CuBit.Net_Channel_Layout), submitted
--  on the console's Resolve scope with capSubmit and never waited for:
--  the name is written at Target_At of the lent pages, and netstack, the
--  one resolver, writes the addresses with their TTLs and the answer's
--  provenance (CuBit.Name_Provenance's wire form, decoded here and refused
--  if it does not decode) back there before it replies. Explain is
--  netstack's Name_Explain on the inspection endpoint, answered at once.
------------------------------------------------------------------------------
with Interfaces;
with CCL_DNS;
with CCL.Interfaces.Net;

package CCL_DNS_Engine is
   use Interfaces;

   procedure Start
     (Name : String; Id : out Unsigned_64; Started : out Boolean;
      Outcome : out CCL.Interfaces.Net.Dns_Outcome; Detail : out CCL_DNS.Text);
   procedure Poll (Id : Unsigned_64; Item : out CCL_DNS.Lookup_Report; Found : out Boolean);
   procedure Forget (Id : Unsigned_64);
   function Running return Boolean;
   procedure Explain (Name : String; Item : out CCL_DNS.Explanation);
end CCL_DNS_Engine;
