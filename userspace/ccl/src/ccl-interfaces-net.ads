------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  net.*: HTTPS downloads into a granted place (SELF-003 step 1).
--    (net.fetch (Fetch_Request url => "https://example.com/a.tar"
--       into => (Place root => "@system" path => "work") name => "a.tar"
--       pin => (Fetch_Pin.Sha256 "<64 hex digits>") existing => Fetch_Existing.Refuse
--       max_bytes => 104857600 max_redirects => 5 deadline_ms => 600000))
--                     Fetch: the download, started at once. Every limit is
--                     spelled out (no defaults); pin => Fetch_Pin.Unpinned
--                     fetches without a pinned SHA-256.
--    (net.reply f)    Task<Fetch_Reply>: how it ended (a typed outcome), the
--                     HTTP status, the bytes and their SHA-256, the URL that
--                     answered after redirects.
--    (net.status f)   Fetch_Reply now (outcome Running while it runs).
--    (net.cancel f)   stops it (Fetch_Outcome.Cancelled).
--  net.dns.* (NET-003, NET-004): names, through the one resolver.
--    (net.dns.lookup "ladybird.org")
--                     Task<Dns_Answer>: the name as every program resolves
--                     it (netstack's resolver, its cache and the servers
--                     netmgr gave it; A records), with the answer's
--                     provenance: from the cache or upstream, which server
--                     and where it came from, when asked, the round trip,
--                     the TTLs, DNSSEC (not checked yet), the CNAME chain.
--                     The retries are netstack's declared schedule, which
--                     net.dns.explain shows, so the call takes no limit.
--    (net.dns.explain "ladybird.org")
--                     Dns_Explanation now, sending nothing: the decision
--                     path (local names, the cache, the server choice and
--                     why), the servers in the order a query tries them,
--                     and what the cache holds for the name.
--  Where each runs (describe): lookup in netstack, the one resolver,
--  because the cache and the name bindings connects are checked against
--  live there; explain is an inspection of netstack. The types say
--  nothing of placement. lookup needs a network scope that may resolve
--  ((network Network_Action.Resolve ...)); explain, the inspection
--  endpoint (what metrics.* shows of the network).
--  The bytes go to a temporary name beside name and are renamed to it
--  only when the body is whole and its SHA-256 matches the pin, so a fetch
--  that fails leaves nothing. The filesystem service checks the place
--  against the program's filesystem scope on every request, and tls.svc
--  checks every host (redirects included) against its TLS scope. The types
--  are CCL source; the digest and keys are SHA-256 of it (then "#" and the
--  type's name), and tests/ccl-console checks them.
------------------------------------------------------------------------------
with Interfaces;
with CCL.Binding_Blocks;
with CCL.Catalog;
with CCL.Objects;

package CCL.Interfaces.Net with SPARK_Mode is

   PUBLISHED_INTERFACES : constant := 1;
   PUBLISHED_SCHEMAS : constant := 5;
   --  Place is Files' own declaration again, and Milliseconds Processes'
   --  (identical, so not new types); the lists (List String, List
   --  Dns_Record, List Dns_Step, List Dns_Server) are counted.
   PUBLISHED_TYPES : constant := 7 + 21;
   use Standard.Interfaces;

   TYPE_SOURCE : constant String :=
     "(type Place (record (root String) (path String))) (type Fetch_Pin (variant" &
     " (Unpinned) (Sha256 String))) (type Fetch_Existing (enum Refuse Replace))" &
     " (type Fetch_Request (record (url String) (into Place) (name String) (pin" &
     " Fetch_Pin) (existing Fetch_Existing) (max_bytes Integer) (max_redirects" &
     " Integer) (deadline_ms Integer))) (type Fetch (record (id Integer))) (type" &
     " Fetch_Outcome (enum Running Stored Not_Granted Exists Bad_Url" &
     " Too_Many_Redirects Connect_Failed Tls_Failed Http_Status Bad_Response" &
     " Too_Large Truncated Digest_Mismatch Deadline Cancelled Write_Failed)) (type" &
     " Fetch_Expected (variant (Unknown) (Bytes Integer))) (type Fetch_Reply (record" &
     " (outcome Fetch_Outcome) (status Integer) (bytes Integer) (expected" &
     " Fetch_Expected) (redirects Integer) (sha256 String) (url String) (detail" &
     " String))) (type Milliseconds (range 0 9223372036854775807)) (type Port (range" &
     " 0 65535)) (type Dns_Ttl_Seconds (range 0 4294967295)) (type Dns_Type (enum A" &
     " AAAA CNAME MX NS PTR SOA SRV TXT)) (type Dns_Outcome (enum Answered" &
     " No_Such_Name No_Answer Server_Failure Refused Timed_Out Not_Granted Bad_Name" &
     " No_Server Busy Unavailable)) (type Dns_Source (enum Local_Entry Cache" &
     " Upstream)) (type Dns_Answerer (enum Netstack Dns_Service In_Process)) (type" &
     " Dns_Transport (enum UDP TCP DoT DoH)) (type Dnssec_Status (enum Not_Checked" &
     " Validated Insecure Bogus)) (type Dns_Rule (enum Interface_Servers Per_Domain" &
     " Context_Servers Caller_Named)) (type Dns_Origin (enum Unknown Lease Settings" &
     " Override Caller)) (type Dns_Server (record (address String) (port Port)" &
     " (transport Dns_Transport) (rule Dns_Rule) (origin Dns_Origin))) (type" &
     " Dns_Provenance (record (source Dns_Source) (answered_by Dns_Answerer) (server" &
     " Dns_Server) (asked_at_ms Milliseconds) (round_trip_ms Milliseconds)" &
     " (original_ttl Dns_Ttl_Seconds) (remaining_ttl Dns_Ttl_Seconds) (dnssec" &
     " Dnssec_Status) (chain (List String)))) (type Dns_Record (record (name String)" &
     " (kind Dns_Type) (ttl Dns_Ttl_Seconds) (data String))) (type Dns_Answer" &
     " (record (outcome Dns_Outcome) (name String) (canonical String) (records (List" &
     " Dns_Record)) (provenance Dns_Provenance) (detail String))) (type Dns_Stage" &
     " (enum Local_Names Cache Server)) (type Dns_Step (record (stage Dns_Stage)" &
     " (decided Boolean) (why String))) (type Dns_Explanation (record (name String)" &
     " (answer_from Dns_Source) (steps (List Dns_Step)) (servers (List Dns_Server))" &
     " (cached (List Dns_Record)) (cached_from Dns_Provenance)))";
   DIGEST : constant CCL.Catalog.Descriptor_Digest :=
     [16#0731_23DE_A41E_76A6#,
      16#1A22_9345_30C2_DAB4#,
      16#74F6_0D89_5BCA_BB5C#,
      16#91FE_3C96_89EB_8CD0#];
   REQUEST_KEY : constant CCL.Objects.Schema_Key :=
     [16#56AF_7AC8_24BF_4D82#,
      16#0DCF_9EAD_FD07_CA06#,
      16#9188_6194_3170_B055#,
      16#D412_3ED3_F513_9325#];
   FETCH_KEY : constant CCL.Objects.Schema_Key :=
     [16#2998_9DE0_C1A0_4CDD#,
      16#EC68_8729_9A01_65B4#,
      16#2FD2_E5E7_85E1_30D6#,
      16#85F6_91E3_FCC2_44D6#];
   REPLY_KEY : constant CCL.Objects.Schema_Key :=
     [16#41CB_CC1D_CEF0_5B2A#,
      16#3B94_9CA1_AA44_971A#,
      16#7855_CBAC_C07A_15A3#,
      16#7D36_F617_EA09_7E93#];
   EXPLANATION_KEY : constant CCL.Objects.Schema_Key :=
     [16#0041_4168_F587_C21C#,
      16#2B76_4519_2428_8E42#,
      16#F81E_BB53_2214_7613#,
      16#E4AB_6ED8_473F_E39B#];
   ANSWER_KEY : constant CCL.Objects.Schema_Key :=
     [16#CE73_3940_2B79_0C72#,
      16#8064_6EC5_2C12_9503#,
      16#5AC4_6656_D92F_D322#,
      16#EB84_3EC6_D6D5_8719#];

   --  The limits' bounds, checked by the host (plain Integers: the type
   --  registry has no room for three more range types).
   MAXIMUM_BYTES : constant := 1_099_511_627_776;
   MAXIMUM_REDIRECTS : constant := 10;
   MAXIMUM_DEADLINE_MS : constant := 86_400_000;

   --  Fields, in declaration order (1-based, as CCL.Objects.Views numbers them).
   REQUEST_URL : constant := 1;
   REQUEST_INTO : constant := 2;
   REQUEST_NAME : constant := 3;
   REQUEST_PIN : constant := 4;
   REQUEST_EXISTING : constant := 5;
   REQUEST_MAX_BYTES : constant := 6;
   REQUEST_MAX_REDIRECTS : constant := 7;
   REQUEST_DEADLINE : constant := 8;
   PLACE_ROOT : constant := 1;
   PLACE_PATH : constant := 2;
   FETCH_FIELDS : constant := 1;
   REPLY_FIELDS : constant := 8;
   --  Alternatives, numbered from 1.
   PIN_UNPINNED : constant := 1;
   PIN_SHA256 : constant := 2;
   EXISTING_REFUSE : constant := 1;
   EXISTING_REPLACE : constant := 2;
   EXPECTED_UNKNOWN : constant := 1;
   EXPECTED_BYTES : constant := 2;

   --  net.dns.*'s fields and alternatives, in declaration order.
   DNS_SERVER_FIELDS : constant := 5;
   DNS_PROVENANCE_FIELDS : constant := 9;
   DNS_RECORD_FIELDS : constant := 4;
   DNS_ANSWER_FIELDS : constant := 6;
   DNS_STEP_FIELDS : constant := 3;
   DNS_EXPLANATION_FIELDS : constant := 6;
   type Dns_Type is (A, AAAA, CNAME, MX, NS, PTR, SOA, SRV, TXT);
   type Dns_Outcome is
     (Answered, No_Such_Name, No_Answer, Server_Failure, Refused, Timed_Out, Not_Granted, Bad_Name,
      No_Server, Busy, Unavailable);
   type Dns_Stage is (Local_Names, Cache, Server);
   --  A name's text (RFC 1035 2.3.4: 253 characters and the root's dot).
   MAXIMUM_NAME : constant := 254;

   type Operation is (Fetch, Reply, Status, Cancel, Dns_Lookup, Dns_Explain);
   function Name (Item : Operation) return String is
     (case Item is
         when Fetch => "fetch", when Reply => "reply", when Status => "status", when Cancel => "cancel",
         when Dns_Lookup => "dns.lookup", when Dns_Explain => "dns.explain");
   FIRST_BINDING : constant Unsigned_32 := CCL.Binding_Blocks.First (CCL.Binding_Blocks.Net);
   function Binding_Of (Item : Operation) return Unsigned_32 is
     (FIRST_BINDING + Operation'Pos (Item));

   type Contracts is record
      Request, Fetch, Reply, Answer, Explanation : CCL.Objects.Binding;
   end record;

   procedure Publish
     (Item : in out CCL.Catalog.Interface_Catalog; Error : out CCL.Catalog.Catalog_Error);
end CCL.Interfaces.Net;
