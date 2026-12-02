------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  net.dns.*'s work (CCL.Interfaces.Net), one body per platform: native/
--  asks netstack's resolver with a submitted OP_NET_RESOLVE (the name in
--  two lent pages, the answer and its provenance written back there,
--  CuBit.Net_Channel_Layout), whose completion arrives in the console's
--  event loop, never blocking it; explain is netstack's Name_Explain
--  inspection, answered at once. The Linux preview's host/ has no netstack
--  (Unavailable): a stand-in, not CuBit.
------------------------------------------------------------------------------
with Interfaces;
with CCL.Interfaces.Net;

package CCL_DNS is
   use Interfaces;
   package N renames CCL.Interfaces.Net;

   --  Lookups one console follows at once (a named ceiling).
   MAXIMUM_LOOKUPS : constant := 4;
   MAXIMUM_ADDRESSES : constant := 32;     --  Net_Channel_Layout.Resolved_Maximum
   MAXIMUM_CHAIN : constant := 8;          --  CuBit.Name_Provenance.Maximum_Chain
   MAXIMUM_SERVERS : constant := 4;        --  Net_Channel_Layout.Explain_Servers
   MAXIMUM_TEXT : constant := 254;         --  a name's text, or an address's

   type Text is record
      Data : String (1 .. MAXIMUM_TEXT) := [others => ' '];
      Length : Natural range 0 .. MAXIMUM_TEXT := 0;
   end record;
   function To_Text (Item : String) return Text;

   --  The CCL enums' alternatives, in declaration order.
   type Source_Kind is (Local_Entry, Cache, Upstream);
   type Answerer is (Netstack, Dns_Service, In_Process);
   type Transport_Kind is (UDP, TCP, DoT, DoH);
   type DNSSEC_Status is (Not_Checked, Validated, Insecure, Bogus);
   type Server_Rule is (Interface_Servers, Per_Domain, Context_Servers, Caller_Named);
   type Server_Origin is (Unknown, Lease, Settings, Override, Caller);

   type Server is record
      Address : Text;
      Port : Unsigned_16 := 0;
      Transport : Transport_Kind := UDP;
      Rule : Server_Rule := Interface_Servers;
      Origin : Server_Origin := Unknown;
   end record;
   type Chain_Names is array (1 .. MAXIMUM_CHAIN) of Text;
   type Provenance is record
      Source : Source_Kind := Upstream;
      Answered_By : Answerer := Netstack;
      From : Server;
      Asked_At_Ms, Round_Trip_Ms : Unsigned_64 := 0;
      Original_TTL, Remaining_TTL : Unsigned_32 := 0;
      DNSSEC : DNSSEC_Status := Not_Checked;
      Chain_Length : Natural range 0 .. MAXIMUM_CHAIN := 0;
      Chain : Chain_Names;
   end record;
   type Answer_Entry is record
      Address : Text;
      TTL : Unsigned_32 := 0;
   end record;
   type Answer_Entries is array (1 .. MAXIMUM_ADDRESSES) of Answer_Entry;

   type Lookup_Report is record
      Finished : Boolean := False;
      Outcome : N.Dns_Outcome := N.Answered;
      Name, Canonical : Text;
      Count : Natural range 0 .. MAXIMUM_ADDRESSES := 0;
      Answers : Answer_Entries;
      From : Provenance;
      Detail : Text;
   end record;

   type Servers is array (1 .. MAXIMUM_SERVERS) of Server;
   type Explanation is record
      Outcome : N.Dns_Outcome := N.Answered;   --  Answered: explained
      Name : Text;
      Local_Names : Natural := 0;              --  declared local names (none yet: NET-004)
      Cached : Natural range 0 .. MAXIMUM_ADDRESSES := 0;
      Cache : Answer_Entries;
      Cached_From : Provenance;
      Canonical : Text;
      Server_Count : Natural range 0 .. MAXIMUM_SERVERS := 0;
      Server_List : Servers;
      Attempts, First_Wait_Ms, Deadline_Ms : Unsigned_32 := 0;
      Detail : Text;
   end record;

   --  Starts resolving Name. Started False: Outcome and Detail say why
   --  (Not_Granted: no scope may resolve; Busy: MAXIMUM_LOOKUPS running).
   procedure Start
     (Name : String; Id : out Unsigned_64; Started : out Boolean; Outcome : out N.Dns_Outcome;
      Detail : out Text);
   --  Where lookup Id is (Found False: not followed).
   procedure Poll (Id : Unsigned_64; Item : out Lookup_Report; Found : out Boolean);
   --  Let an ended lookup go.
   procedure Forget (Id : Unsigned_64);
   function Running return Boolean;
   --  The decision path for Name, from netstack's state, at once.
   procedure Explain (Name : String; Item : out Explanation);
end CCL_DNS;
