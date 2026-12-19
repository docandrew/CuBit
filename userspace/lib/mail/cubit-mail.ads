------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-Ada Email, Anti-Phishing, MIME/HTML Sanitizer, .ics Invite, vCard 4.0
--  Contacts, IMAP/SMTP/JMAP Wire Codec, and FIPS 140-3 Approved AES-256-GCM
--  Cache Vault (userspace/lib/mail, APP-010.16).
--
--  Designed for zero-execution sandboxes: mail.app holds zero may_launch
--  authority and zero arbitrary outbound HTTP authority, so clicking links or
--  viewing hostile HTML/MIME cannot spawn processes or fetch remote trackers.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Mail is

   Max_Addr_Len    : constant := 128;
   Max_Subject_Len : constant := 160;
   Max_Date_Len    : constant := 48;
   Max_Body_Len    : constant := 4096;
   Max_URL_Len     : constant := 256;
   Max_Reason_Len  : constant := 160;
   Max_Links       : constant := 12;
   Max_Attachments : constant := 8;

   subtype Byte_Array is Interfaces.Unsigned_8;
   type Octet_Array is array (Positive range <>) of Unsigned_8;
   subtype Vault_Key is Octet_Array (1 .. 32);
   subtype Vault_Nonce is Octet_Array (1 .. 12);
   subtype Vault_Tag is Octet_Array (1 .. 16);

   type Auth_Status is (Auth_None, Auth_Pass, Auth_Fail);

   type Security_Verdict is
     (Verdict_Verified,
      Verdict_Neutral,
      Verdict_Caution,
      Verdict_Phishing);

   type Link_Risk is
     (Risk_Safe_Match,
      Risk_External,
      Risk_Insecure_HTTP,
      Risk_Punycode_Homograph,
      Risk_Domain_Mismatch,
      Risk_Lookalike_Spoof,
      Risk_Dangerous_Scheme);

   --  Deterministic + Local-LLM extensible triage categories (ML-001 hook).
   type Triage_Category is
     (Cat_Primary,
      Cat_VIP,
      Cat_Action_Required,
      Cat_Receipt,
      Cat_Newsletter,
      Cat_Notification,
      Cat_Phishing_Risk);

   type Inspected_Link is record
      Display     : String (1 .. 96) := [others => ' '];
      Display_Len : Natural range 0 .. 96 := 0;
      Target      : String (1 .. Max_URL_Len) := [others => ' '];
      Target_Len  : Natural range 0 .. Max_URL_Len := 0;
      Host        : String (1 .. 96) := [others => ' '];
      Host_Len    : Natural range 0 .. 96 := 0;
      Risk        : Link_Risk := Risk_External;
      Summary     : String (1 .. 128) := [others => ' '];
      Summary_Len : Natural range 0 .. 128 := 0;
   end record;

   type Link_Array is array (1 .. Max_Links) of Inspected_Link;

   type Attachment_Info is record
      Name      : String (1 .. 80) := [others => ' '];
      Name_Len  : Natural range 0 .. 80 := 0;
      Mime_Type : String (1 .. 48) := [others => ' '];
      Mime_Len  : Natural range 0 .. 48 := 0;
      Size_Bytes : Natural := 0;
      Is_ICS    : Boolean := False;
      Is_PDF    : Boolean := False;
   end record;

   type Attachment_Array is array (1 .. Max_Attachments) of Attachment_Info;

   type ICS_Invite is record
      Present       : Boolean := False;
      Summary       : String (1 .. 96) := [others => ' '];
      Summary_Len   : Natural range 0 .. 96 := 0;
      When_Text     : String (1 .. 64) := [others => ' '];
      When_Len      : Natural range 0 .. 64 := 0;
      Location      : String (1 .. 64) := [others => ' '];
      Location_Len  : Natural range 0 .. 64 := 0;
      Organizer     : String (1 .. 96) := [others => ' '];
      Organizer_Len : Natural range 0 .. 96 := 0;
   end record;

   type Parsed_Message is record
      From_Name        : String (1 .. 64) := [others => ' '];
      From_Name_Len    : Natural range 0 .. 64 := 0;
      From_Addr        : String (1 .. Max_Addr_Len) := [others => ' '];
      From_Addr_Len    : Natural range 0 .. Max_Addr_Len := 0;
      To_Addr          : String (1 .. Max_Addr_Len) := [others => ' '];
      To_Addr_Len      : Natural range 0 .. Max_Addr_Len := 0;
      Reply_To         : String (1 .. Max_Addr_Len) := [others => ' '];
      Reply_To_Len     : Natural range 0 .. Max_Addr_Len := 0;
      Subject          : String (1 .. Max_Subject_Len) := [others => ' '];
      Subject_Len      : Natural range 0 .. Max_Subject_Len := 0;
      Date_Text        : String (1 .. Max_Date_Len) := [others => ' '];
      Date_Len         : Natural range 0 .. Max_Date_Len := 0;
      Body_Text        : String (1 .. Max_Body_Len) := [others => ' '];
      Body_Len         : Natural range 0 .. Max_Body_Len := 0;
      SPF              : Auth_Status := Auth_None;
      DKIM             : Auth_Status := Auth_None;
      DMARC            : Auth_Status := Auth_None;
      SMIME_Signed     : Boolean := False;
      Blocked_Trackers : Natural := 0;
      Stripped_Scripts : Natural := 0;
      Links            : Link_Array;
      Link_Count       : Natural range 0 .. Max_Links := 0;
      Attachments      : Attachment_Array;
      Attachment_Count : Natural range 0 .. Max_Attachments := 0;
      Invite           : ICS_Invite;
      Verdict          : Security_Verdict := Verdict_Neutral;
      Verdict_Reason   : String (1 .. Max_Reason_Len) := [others => ' '];
      Verdict_Len      : Natural range 0 .. Max_Reason_Len := 0;
      Category         : Triage_Category := Cat_Primary;
      LLM_Note         : String (1 .. 128) := [others => ' '];
      LLM_Note_Len     : Natural range 0 .. 128 := 0;
   end record;

   type Contact_Record is record
      Name      : String (1 .. 64) := [others => ' '];
      Name_Len  : Natural range 0 .. 64 := 0;
      Email     : String (1 .. Max_Addr_Len) := [others => ' '];
      Email_Len : Natural range 0 .. Max_Addr_Len := 0;
      Org       : String (1 .. 64) := [others => ' '];
      Org_Len   : Natural range 0 .. 64 := 0;
      Note      : String (1 .. 96) := [others => ' '];
      Note_Len  : Natural range 0 .. 96 := 0;
      Is_VIP    : Boolean := False;
   end record;

   --  RFC 2045 Base64 and Quoted-Printable codecs (bounded, hostile-safe).
   procedure Encode_Base64
     (Input   : String;
      Output  : out String;
      Out_Len : out Natural);

   procedure Decode_Base64
     (Input   : String;
      Output  : out String;
      Out_Len : out Natural);

   procedure Decode_Quoted_Printable
     (Input   : String;
      Output  : out String;
      Out_Len : out Natural);

   --  Hostile-safe HTML sanitizer: strips <script>/<style>/<iframe>, blocks
   --  remote tracking <img> tags, and extracts all <a href> links for the
   --  Phishing Link Guard.
   procedure Sanitize_HTML
     (HTML             : String;
      Sender_Domain    : String;
      Plain_Out        : out String;
      Plain_Len        : out Natural;
      Links            : out Link_Array;
      Link_Count       : out Natural;
      Blocked_Trackers : out Natural;
      Stripped_Scripts : out Natural);

   --  Inspect a single URL against its visible text and sender domain.
   function Inspect_Link
     (Target_URL    : String;
      Display_Text  : String := "";
      Sender_Domain : String := "") return Inspected_Link;

   --  Extract the domain portion after '@' (lowercased).
   function Domain_Of_Address (Addr : String) return String;

   --  Extract RFC 5545 VEVENT invite metadata from a text/calendar payload.
   procedure Extract_ICS_Invite (Source : String; Invite : out ICS_Invite);

   --  Parse a complete RFC 5322 / MIME email, sanitize HTML, extract links &
   --  .ics invites, and compute the phishing/authenticity Security_Verdict.
   procedure Parse_RFC5322 (Raw : String; Msg : out Parsed_Message);

   --  Re-evaluate phishing verdict & deterministic triage category on a message.
   procedure Analyze_Security (Msg : in out Parsed_Message);

   --  RFC 6350 vCard 4.0 parse & format helpers.
   procedure Parse_VCard (Raw : String; Item : out Contact_Record; OK : out Boolean);
   function Format_VCard (Item : Contact_Record) return String;

   --  IMAP4rev1 / SMTP / JMAP wire-frame helpers (ready for tls.svc / SPARKTLS).
   Max_Search_UIDs : constant := 64;
   type UID_Array is array (1 .. Max_Search_UIDs) of Positive;

   function Quote_IMAP_String (Value : String) return String;
   function Format_IMAP_Command (Tag, Verb, Args : String) return String;
   function Format_SMTP_Envelope (From_Addr, To_Addr, Subject, Body_Text : String) return String;
   function Format_JMAP_Query (Account_ID, Mailbox_ID : String; Limit : Positive := 50) return String;
   function Parse_IMAP_Tagged_OK (Line, Tag : String) return Boolean;
   function Parse_IMAP_Tagged_Done (Line, Tag : String) return Boolean;
   function Parse_IMAP_Exists (Response : String) return Natural;

   procedure Parse_IMAP_Search_UIDs
     (Response : String;
      UIDs     : out UID_Array;
      Count    : out Natural);

   --  Extract UID, \Seen flag, and raw RFC 5322 slice from a single IMAP
   --  UID FETCH (UID FLAGS BODY[]) response buffer.
   procedure Parse_IMAP_Fetch_Response
     (Response  : String;
      UID       : out Natural;
      Seen      : out Boolean;
      Raw_Start : out Natural;
      Raw_Last  : out Natural;
      Found     : out Boolean);

   procedure Format_SMTP_Auth_Plain
     (Username : String;
      Password : String;
      Output   : out String;
      Out_Len  : out Natural);

   procedure Format_RFC5322_Outgoing
     (From_Name : String;
      From_Addr : String;
      To_Addr   : String;
      Subject   : String;
      Body_Text : String;
      Output    : out String;
      Out_Len   : out Natural);

   function SMTP_Reply_Code (Line : String) return Natural;
   function SMTP_Reply_Is_Final (Line : String) return Boolean;

   --  FIPS 140-3 approved AES-256-GCM local cache vault (via SPARKTLSCrypto).
   --  Seals Plaintext into Ciphertext (same length) + 16-byte Tag using AAD.
   procedure Seal_Cache
     (Key        : Vault_Key;
      Nonce      : Vault_Nonce;
      AAD        : String;
      Plaintext  : Octet_Array;
      Ciphertext : out Octet_Array;
      Tag        : out Vault_Tag;
      OK         : out Boolean);

   --  Verifies 16-byte GCM Tag and decrypts Ciphertext; zeroes Plaintext on
   --  any authentication failure (fail-closed).
   procedure Open_Cache
     (Key        : Vault_Key;
      Nonce      : Vault_Nonce;
      AAD        : String;
      Ciphertext : Octet_Array;
      Tag        : Vault_Tag;
      Plaintext  : out Octet_Array;
      OK         : out Boolean);

   function Category_Label (Cat : Triage_Category) return String;
   function Verdict_Label (V : Security_Verdict) return String;
   function Risk_Label (R : Link_Risk) return String;

end CuBit.Mail;
