------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  DNS messages (RFC 1035 4.1, RFC 6891 EDNS(0), RFC 3596 AAAA, RFC 2782
--  SRV, RFC 4035 AD/CD/DO): a query built from a name and a type, and a
--  response walked record by record, for net.dns.lookup and netstack's
--  resolver. Every byte of a response is untrusted.
--
--  - Names are decoded to their whole wire form (no pointers left), each
--    label 1 .. 63 octets and the name at most 255. Compression pointers
--    (RFC 1035 4.1.4) are followed only to strictly lower offsets than the
--    pointer before, so a chain ends: no loop, and at most one pass.
--  - A record's data is decoded for A, AAAA, NS, CNAME, PTR, MX, SRV, SOA
--    and OPT; any other type (TXT, CAA, HTTPS, DNSSEC types) is given as
--    its offset and length in the message, for its caller to show raw.
--  - The walk goes question, answer, authority, additional, as the header
--    counts them, and each step moves forward; a record that runs past
--    the message ends it as Malformed.
--
--  Proved (tests/dns-codec, level 1 or 2): no run-time error for any
--  bytes; name decoding ends (pointers strictly descend); a decoded name is
--  at most 255 octets and ends with the root; the walk's position only
--  moves forward and stays inside the message; a query's length is what
--  Query_Length says. Checked as decoded (and tested): each label is
--  1 .. 63 octets. Tested: queries
--  against hand-checked bytes, responses with chains of pointers, and
--  random and mutated messages.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package DNS_Message with SPARK_Mode is

   type Bytes is array (Natural range <>) of Unsigned_8;

   Maximum_Message : constant := 65_535;
   subtype Message_Length is Natural range 0 .. Maximum_Message;
   Header_Size : constant := 12;
   Maximum_Name_Wire : constant := 255;          --  RFC 1035 3.1
   Maximum_Label : constant := 63;
   Pointer_Mark : constant := 16#C0#;            --  RFC 1035 4.1.4
   Question_Fixed : constant := 4;               --  QTYPE, QCLASS
   Record_Fixed : constant := 10;                --  TYPE, CLASS, TTL, RDLENGTH

   --  A name in wire form, uncompressed: length-prefixed labels, then the
   --  root's zero. Length 1 is the root.
   subtype Name_Length is Natural range 1 .. Maximum_Name_Wire;
   subtype Name_Wire is Bytes (0 .. Maximum_Name_Wire - 1);
   type Name is record
      Wire   : Name_Wire := [others => 0];
      Length : Name_Length := 1;
   end record;
   Root : constant Name := (others => <>);

   --  Ends with the root's zero at Length - 1. (The decoder and encoder
   --  also refuse any label of 0 or more than 63 octets before the end;
   --  that is checked as they go, and tested, not stated here.)
   function Well_Formed (N : Name) return Boolean is (N.Wire (N.Length - 1) = 0);

   --  Types and classes: the wire value, named where it is known.
   type Type_Code is new Unsigned_16;
   Type_A : constant Type_Code := 1;
   Type_NS : constant Type_Code := 2;
   Type_CNAME : constant Type_Code := 5;
   Type_SOA : constant Type_Code := 6;
   Type_PTR : constant Type_Code := 12;
   Type_MX : constant Type_Code := 15;
   Type_TXT : constant Type_Code := 16;
   Type_AAAA : constant Type_Code := 28;
   Type_SRV : constant Type_Code := 33;
   Type_OPT : constant Type_Code := 41;
   Type_DS : constant Type_Code := 43;
   Type_RRSIG : constant Type_Code := 46;
   Type_NSEC : constant Type_Code := 47;
   Type_DNSKEY : constant Type_Code := 48;
   Type_HTTPS : constant Type_Code := 65;
   Type_ANY : constant Type_Code := 255;
   Type_CAA : constant Type_Code := 257;
   type Class_Code is new Unsigned_16;
   Class_IN : constant Class_Code := 1;
   Class_CH : constant Class_Code := 3;

   --  RFC 1035 4.1.1, RFC 2136, RFC 6891 (the OPT record extends the code).
   subtype Opcode is Unsigned_8 range 0 .. 15;
   subtype Response_Code is Unsigned_8 range 0 .. 15;
   type Header is record
      ID                  : Unsigned_16 := 0;
      Is_Response         : Boolean := False;
      Operation           : Opcode := 0;
      Authoritative       : Boolean := False;
      Truncated           : Boolean := False;
      Recursion_Desired   : Boolean := False;
      Recursion_Available : Boolean := False;
      Authentic_Data      : Boolean := False;
      Checking_Disabled   : Boolean := False;
      Code                : Response_Code := 0;
      Questions, Answers, Authorities, Additionals : Unsigned_16 := 0;
   end record;

   procedure Decode_Header (Message : Bytes; H : out Header; OK : out Boolean)
   with Pre => Message'First = 0 and then Message'Length <= Maximum_Message,
        Post => (if OK then Message'Length >= Header_Size);

   --  Decode the name at Start, following pointers; After is where the name
   --  ends where it is written (after its first pointer, if any).
   procedure Decode_Name
     (Message : Bytes; Start : Natural; N : out Name; After : out Natural; OK : out Boolean)
   with Pre  => Message'First = 0 and then Message'Length <= Maximum_Message,
        Post => (if OK then Well_Formed (N) and then After > Start and then
                            After <= Message'Length);

   --  What a record's data holds.
   type Data_Kind is
     (No_Data,            --  a question
      IPv4_Address, IPv6_Address,
      Domain_Name,        --  NS, CNAME, PTR: Target
      Mail_Exchange,      --  Preference, Target
      Service,            --  Priority, Weight, Port, Target
      Start_Of_Authority, --  Target (mname), Responsible (rname), the five numbers
      EDNS,               --  OPT: UDP_Size, Extended_Code, Version, DNSSEC_OK
      Raw);               --  anything else: Data_At, Data_Length
   type Address_Bytes is array (0 .. 15) of Unsigned_8;

   type Section is (Question, Answer, Authority, Additional);
   type Item is record
      In_Section    : Section := Question;
      Owner         : Name;
      Of_Type       : Type_Code := 0;
      Of_Class      : Class_Code := 0;   --  OPT: the sender's UDP size
      TTL           : Unsigned_32 := 0;  --  OPT: extended code, version, flags
      Data_At       : Message_Length := 0;
      Data_Length   : Message_Length := 0;
      Kind          : Data_Kind := No_Data;
      Address       : Address_Bytes := [others => 0];   --  IPv4 in 0 .. 3
      Target        : Name;
      Responsible   : Name;
      Preference, Priority, Weight, Port : Unsigned_16 := 0;
      Serial, Refresh, Retry, Expire, Minimum : Unsigned_32 := 0;
      UDP_Size      : Unsigned_16 := 0;
      Extended_Code : Unsigned_8 := 0;
      Version       : Unsigned_8 := 0;
      DNSSEC_OK     : Boolean := False;
   end record;

   --  The walk: where the next entry starts, and how many remain of each
   --  section.
   type Cursor is record
      At_Byte : Message_Length := Header_Size;
      Left    : Unsigned_16 := 0;
      In_Section : Section := Question;
      Later   : Unsigned_16 := 0;   --  answers, then authorities, then additionals
      Then_Authorities, Then_Additionals : Unsigned_16 := 0;
      Done    : Boolean := False;
   end record;
   function Start (H : Header) return Cursor;

   type Walk_Status is (Read, Finished, Malformed);
   procedure Next
     (Message : Bytes; C : in out Cursor; Entry_Item : out Item; Status : out Walk_Status)
   with Pre  => Message'First = 0 and then Message'Length <= Maximum_Message,
        Post => (if Status = Read then C.At_Byte > C'Old.At_Byte and then
                                       C.At_Byte <= Message'Length and then
                                       Well_Formed (Entry_Item.Owner));

   --  Queries. A name in text: labels of letters, digits, '-' and '_'
   --  (service labels, RFC 2782), 1 .. 63 each, joined by single dots, an
   --  optional final dot; "." alone is the root.
   procedure Encode_Name (Text : String; N : out Name; OK : out Boolean)
   with Pre  => Text'Length <= Maximum_Name_Wire,
        Post => (if OK then Well_Formed (N));

   --  EDNS(0): the payload size to advertise (RFC 6891 6.2.5; 1232 is the
   --  2020 flag day's value) and the DO bit (RFC 3225).
   Default_EDNS_Size : constant := 1_232;
   --  An OPT record with no options: root, type, class, TTL, RDLENGTH.
   Opt_Record_Bytes : constant := 11;
   Query_Bytes : constant := Header_Size + Maximum_Name_Wire + Question_Fixed + Opt_Record_Bytes;
   subtype Query_Buffer is Bytes (0 .. Query_Bytes - 1);

   function Query_Length (N : Name; With_EDNS : Boolean) return Positive is
     (Header_Size + N.Length + Question_Fixed + (if With_EDNS then Opt_Record_Bytes else 0));

   procedure Encode_Query
     (ID : Unsigned_16; N : Name; Of_Type : Type_Code; Of_Class : Class_Code;
      Recursion_Desired : Boolean; With_EDNS : Boolean; EDNS_Size : Unsigned_16;
      DNSSEC_OK : Boolean; Checking_Disabled : Boolean;
      Query : out Query_Buffer; Length : out Positive)
   with Pre  => Well_Formed (N),
        Post => Length = Query_Length (N, With_EDNS);

   --  A name as text, as dig shows it: labels joined by dots, ending with
   --  a dot; a dot or backslash in a label as "\." and "\\", any byte that
   --  is not a printable character as \DDD (RFC 4343 2.1). Root is ".".
   Maximum_Text : constant := 4 * Maximum_Name_Wire;
   subtype Text_Length is Natural range 1 .. Maximum_Text;
   procedure To_Text (N : Name; Text : out String; Length : out Text_Length)
   with Pre => Text'First = 1 and then Text'Length = Maximum_Text and then Well_Formed (N);

   --  Same names (DNS names compare without case, RFC 4343).
   function Same (A, B : Name) return Boolean;
end DNS_Message;
