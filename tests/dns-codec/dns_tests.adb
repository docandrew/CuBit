--  Hosted tests of DNS_Message (tests/dns-codec): queries against bytes
--  checked by hand (RFC 1035 4.1, RFC 6891 6.1.2), responses built here
--  with pointer chains, and random and mutated messages that must decode
--  or be refused without a run-time error (contracts checked: -gnata).
--  The messages are built in this file from their fields, so every byte
--  is explained where it is written; nothing comes from a capture.
pragma Ada_2022;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with DNS_Message; use DNS_Message;
with Name_Bindings;
with CuBit.Name_Provenance;
with CuBit.Net_Address;

procedure DNS_Tests is
   Failures, Checks : Natural := 0;
   procedure Check (Condition : Boolean; What : String) is
   begin
      Checks := Checks + 1;
      if not Condition then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & What);
      end if;
   end Check;

   function Name_Of (Text : String) return DNS_Message.Name is
      N : DNS_Message.Name;
      OK : Boolean;
   begin
      Encode_Name (Text, N, OK);
      if not OK then
         raise Program_Error with "bad test name " & Text;
      end if;
      return N;
   end Name_Of;

   function Text_Of (N : DNS_Message.Name) return String is
      T : String (1 .. Maximum_Text);
      L : Text_Length;
   begin
      To_Text (N, T, L);
      return T (1 .. L);
   end Text_Of;

   --  A message being built.
   Buffer : Bytes (0 .. 4095) := [others => 0];
   Used : Natural := 0;
   procedure Put (B : Unsigned_8) is
   begin
      Buffer (Used) := B;
      Used := Used + 1;
   end Put;
   procedure Put_16 (V : Natural) is
   begin
      Put (Unsigned_8 (V / 256));
      Put (Unsigned_8 (V mod 256));
   end Put_16;
   procedure Put_32 (V : Unsigned_32) is
   begin
      Put_16 (Natural (Shift_Right (V, 16)));
      Put_16 (Natural (V and 16#FFFF#));
   end Put_32;
   procedure Put_Name (N : DNS_Message.Name) is
   begin
      for K in 0 .. N.Length - 1 loop
         Put (N.Wire (K));
      end loop;
   end Put_Name;
   procedure Put_Pointer (To : Natural) is
   begin
      Put (Unsigned_8 (Pointer_Mark + To / 256));
      Put (Unsigned_8 (To mod 256));
   end Put_Pointer;

   Seed : Unsigned_32 := 2_463_534_242;
   function Random return Unsigned_32 is
   begin
      Seed := Seed xor Shift_Left (Seed, 13);
      Seed := Seed xor Shift_Right (Seed, 17);
      Seed := Seed xor Shift_Left (Seed, 5);
      return Seed;
   end Random;
begin
   --  Names: text in, wire form and text out.
   declare
      N : DNS_Message.Name;
      OK : Boolean;
   begin
      Encode_Name ("www.Example.com", N, OK);
      Check (OK and then N.Length = 17 and then N.Wire (0) = 3 and then N.Wire (4) = 7
             and then N.Wire (12) = 3 and then N.Wire (16) = 0, "name: labels and root");
      Check (Text_Of (N) = "www.Example.com.", "name: text");
      Check (Same (N, Name_Of ("WWW.example.COM.")), "name: case-insensitive, final dot");
      Check (Text_Of (Name_Of (".")) = "." and then Name_Of (".").Length = 1, "name: root");
      Check (Text_Of (Name_Of ("_sip._tcp.example.org")) = "_sip._tcp.example.org.", "name: service labels");
      for Bad in 1 .. 6 loop
         declare
            Text : constant String :=
              (case Bad is when 1 => "a..b", when 2 => ".a", when 3 => "a b", when 4 => "",
                           when 5 => "a.b..", when others => [1 .. 64 => 'x']);
         begin
            Encode_Name (Text, N, OK);
            Check (not OK, "name refused:" & Bad'Image);
         end;
      end loop;
      Encode_Name ([1 .. 63 => 'x'], N, OK);
      Check (OK and then N.Length = 65, "name: a 63-octet label");
      --  255 octets: 127 labels "a" is 254 + root = 255; one more is refused.
      declare
         Long : String (1 .. 253);
      begin
         for I in Long'Range loop
            Long (I) := (if I mod 2 = 1 then 'a' else '.');
         end loop;
         Encode_Name (Long, N, OK);
         Check (OK and then N.Length = 255, "name: 255 octets");
         Encode_Name (Long & ".b", N, OK);
         Check (not OK, "name: 257 octets refused");
      end;
   end;

   --  A query: header, question, OPT.
   declare
      Q : Query_Buffer;
      L : Positive;
   begin
      Encode_Query (16#BEEF#, Name_Of ("example.com"), Type_AAAA, Class_IN,
                    Recursion_Desired => True, With_EDNS => True, EDNS_Size => Default_EDNS_Size,
                    DNSSEC_OK => True, Checking_Disabled => False, Query => Q, Length => L);
      Check (L = 12 + 13 + 4 + 11, "query: length");
      Check (Q (0 .. 11) = [16#BE#, 16#EF#, 16#01#, 0, 0, 1, 0, 0, 0, 0, 0, 1], "query: header");
      Check (Q (25 .. 28) = [0, 28, 0, 1], "query: AAAA IN");
      Check (Q (29 .. 39) = [0, 0, 41, 16#04#, 16#D0#, 0, 0, 16#80#, 0, 0, 0], "query: OPT with DO");
   end;

   --  A response with pointers: www.example.com CNAME web.example.com,
   --  web A 93.184.216.34, an AAAA, an MX, and an OPT.
   declare
      Q_At : constant := 12;
      H : Header;
      OK : Boolean;
      C : Cursor;
      It : Item;
      Status : Walk_Status;
      Seen : Natural := 0;
   begin
      Used := 0;
      Put_16 (16#1234#); Put (16#81#); Put (16#A0#);   --  QR RD; RA AD
      Put_16 (1); Put_16 (4); Put_16 (0); Put_16 (1);
      Put_Name (Name_Of ("www.example.com"));          --  at 12
      Put_16 (28); Put_16 (1);
      Put_Pointer (Q_At); Put_16 (5); Put_16 (1); Put_32 (300); Put_16 (6);
      Put (3); Put (Character'Pos ('w')); Put (Character'Pos ('e')); Put (Character'Pos ('b'));
      Put_Pointer (Q_At + 4);                          --  "web" + example.com
      declare
         Web_At : constant Natural := Used - 6;
      begin
         Put_Pointer (Web_At); Put_16 (1); Put_16 (1); Put_32 (60); Put_16 (4);
         Put (93); Put (184); Put (216); Put (34);
         Put_Pointer (Web_At); Put_16 (28); Put_16 (1); Put_32 (60); Put_16 (16);
         for K in 1 .. 16 loop Put (Unsigned_8 (K)); end loop;
         Put_Pointer (Q_At + 4); Put_16 (15); Put_16 (1); Put_32 (3600); Put_16 (4);
         Put_16 (10); Put_Pointer (Web_At);
      end;
      Put (0); Put_16 (41); Put_16 (1232); Put_32 (16#0000_8000#); Put_16 (0);
      Decode_Header (Buffer (0 .. Used - 1), H, OK);
      Check (OK and then H.ID = 16#1234# and then H.Is_Response and then H.Recursion_Desired
             and then H.Recursion_Available and then H.Authentic_Data and then H.Code = 0
             and then H.Answers = 4 and then H.Additionals = 1, "response: header");
      C := Start (H);
      loop
         Next (Buffer (0 .. Used - 1), C, It, Status);
         exit when Status /= Read;
         Seen := Seen + 1;
         case Seen is
            when 1 => Check (It.In_Section = Question and then Text_Of (It.Owner) = "www.example.com."
                             and then It.Of_Type = Type_AAAA, "response: question");
            when 2 => Check (It.Kind = Domain_Name and then Text_Of (It.Target) = "web.example.com."
                             and then It.TTL = 300, "response: CNAME through pointers");
            when 3 => Check (It.Kind = IPv4_Address and then It.Address (0 .. 3) = [93, 184, 216, 34]
                             and then Text_Of (It.Owner) = "web.example.com.", "response: A");
            when 4 => Check (It.Kind = IPv6_Address and then It.Address (15) = 16, "response: AAAA");
            when 5 => Check (It.Kind = Mail_Exchange and then It.Preference = 10
                             and then Text_Of (It.Target) = "web.example.com.", "response: MX");
            when 6 => Check (It.In_Section = Additional and then It.Kind = EDNS and then It.UDP_Size = 1232
                             and then It.DNSSEC_OK, "response: OPT");
            when others => Check (False, "response: an extra entry");
         end case;
      end loop;
      Check (Status = Finished and then Seen = 6, "response: walk ends after six");

      --  A pointer to itself, and one pointing forward: refused, no loop.
      declare
         N : DNS_Message.Name;
         After : Natural;
         Loop_Message : Bytes (0 .. 13) := [12 => Pointer_Mark, 13 => 12, others => 0];
      begin
         Decode_Name (Loop_Message, 12, N, After, OK);
         Check (not OK, "name: a pointer to itself refused");
         Loop_Message (13) := 13;
         Decode_Name (Loop_Message, 12, N, After, OK);
         Check (not OK, "name: a forward pointer refused");
      end;
   end;

   --  Random and mutated messages: every one decodes or is refused, with
   --  no run-time error and every contract holding.
   declare
      Walked, Refused_Names : Natural := 0;
      H : Header;
      OK : Boolean;
      C : Cursor;
      It : Item;
      Status : Walk_Status;
      Base : constant Natural := Used;
      Saved : constant Bytes (0 .. Base - 1) := Buffer (0 .. Base - 1);
      Length : Natural;
   begin
      for Round in 1 .. 200_000 loop
         if Round mod 2 = 0 then
            --  The response above with a few bytes changed.
            Buffer (0 .. Base - 1) := Saved;
            for M in 1 .. 1 + Natural (Random mod 4) loop
               Buffer (Natural (Random mod Unsigned_32 (Base))) := Unsigned_8 (Random mod 256);
            end loop;
            Length := Natural (Random mod Unsigned_32 (Base + 1));
         else
            Length := Natural (Random mod 600);
            for K in 0 .. Length - 1 loop
               Buffer (K) := (if Random mod 4 = 0 then Pointer_Mark else Unsigned_8 (Random mod 256));
            end loop;
         end if;
         Decode_Header (Buffer (0 .. Length - 1), H, OK);
         if OK then
            C := Start (H);
            for Steps in 1 .. 70_000 loop
               Next (Buffer (0 .. Length - 1), C, It, Status);
               exit when Status /= Read;
               Walked := Walked + 1;
               Check (Text_Of (It.Owner)'Length >= 1, "fuzz: a name's text");
            end loop;
            if Status = Malformed then
               Refused_Names := Refused_Names + 1;
            end if;
         end if;
      end loop;
      Check (Walked > 10_000 and then Refused_Names > 10_000, "fuzz: both decoded and refused entries");
   end;

   --  Name bindings: lifetimes, the grace, refresh, eviction, and the
   --  addresses no name authorizes.
   declare
      package NB renames Name_Bindings;
      package NA renames CuBit.Net_Address;
      use type NB.Verdict;
      T : NB.Table;
      V : NB.Verdict;
      Found : DNS_Message.Name;
      Evicted : Boolean;
      Site : constant DNS_Message.Name := Name_Of ("ladybird.org");
      Public : constant NA.Address := NA.Mapped (16#5DB8_D822#);   --  93.184.216.34
      Prov : constant CuBit.Name_Provenance.Record_Fields :=
        (Source => CuBit.Name_Provenance.Upstream, Answered_By => CuBit.Name_Provenance.Netstack,
         Transport => CuBit.Name_Provenance.UDP, DNSSEC => CuBit.Name_Provenance.Not_Checked,
         Rule => CuBit.Name_Provenance.Interface_Servers, Origin => CuBit.Name_Provenance.Lease,
         Chain_Length => 1,
         Server => NA.Mapped (16#0A00_0203#), Server_Port => 53, Original_TTL => 60,
         Remaining_TTL => 60, Round_Trip_Milliseconds => 7, Asked_At => 993);
      Slot : NB.Slot;
      Fixed : CuBit.Name_Provenance.Fixed;
      Back : CuBit.Name_Provenance.Record_Fields;
      Decoded : Boolean;
      use type CuBit.Name_Provenance.Record_Fields;
   begin
      --  Provenance's wire form round-trips; an unknown kind is refused.
      CuBit.Name_Provenance.Encode (Prov, Fixed);
      CuBit.Name_Provenance.Decode (Fixed, Back, Decoded);
      Check (Decoded and then Back = Prov, "provenance: round trip");
      Fixed (CuBit.Name_Provenance.Source_At) := 9;
      CuBit.Name_Provenance.Decode (Fixed, Back, Decoded);
      Check (not Decoded, "provenance: an unknown source refused");
      CuBit.Name_Provenance.Encode (Prov, Fixed);
      Fixed (CuBit.Name_Provenance.Origin_At) := 5;
      CuBit.Name_Provenance.Decode (Fixed, Back, Decoded);
      Check (not Decoded, "provenance: an unknown server origin refused");
      NB.Bind (T, Site, Site, Public, 60, Prov, 1_000, Evicted);
      NB.Find (T, Public, 30_000, V, Found, Slot);
      Check (V = NB.Bound and then Same (Found, Site)
             and then NB.Entry_Of (T, Slot).Provenance = Prov, "bindings: live, with their provenance");
      Check (NB.Next_For_Name (T, Site, 0, 30_000) = Slot and then
             NB.Next_For_Name (T, Site, Slot, 30_000) = 0, "bindings: the cache finds the name");
      Check (NB.Next_For_Name (T, Site, 0, 1_000 + 60_000) = 0, "bindings: the cache honours the TTL exactly");
      NB.Find (T, Public, 1_000 + 60_000 + 5_000, V, Found, Slot);
      Check (V = NB.Bound_In_Grace, "bindings: in the grace after the TTL");
      NB.Find (T, Public, 1_000 + 60_000 + NB.Grace_Milliseconds, V, Found, Slot);
      Check (V = NB.Unbound, "bindings: gone after the grace");
      NB.Find (T, NA.Mapped (16#5DB8_D823#), 30_000, V, Found, Slot);
      Check (V = NB.Unbound, "bindings: another address is unbound");
      NB.Bind (T, Site, Site, Public, 999_999_999, Prov, 2_000, Evicted);
      NB.Find (T, Public, 2_000 + NB.Maximum_TTL_Seconds * 1_000 - 1, V, Found, Slot);
      Check (V = NB.Bound, "bindings: refreshed, TTL capped (live just before the cap)");
      NB.Find (T, Public, 2_000 + NB.Maximum_TTL_Seconds * 1_000 + 1, V, Found, Slot);
      Check (V = NB.Bound_In_Grace, "bindings: the cap holds");
      for I in 1 .. NB.Capacity - 1 loop   --  the site's binding holds one slot
         NB.Bind (T, Site, Site, NA.Mapped (16#0800_0000# + Unsigned_32 (I)), 3_600, Prov, 3_000 + Unsigned_64 (I), Evicted);
         Check (not Evicted, "bindings: room");
      end loop;
      NB.Bind (T, Site, Site, NA.Mapped (16#0900_0000#), 3_600, Prov, 900_000, Evicted);
      Check (Evicted and then T.Evictions = 1, "bindings: a full table evicts, counted");
      Check (NB.Never_By_Name (NA.Mapped (16#7F00_0001#)) and then NB.Never_By_Name (NA.Mapped (16#0A00_020F#))
             and then NB.Never_By_Name (NA.Mapped (16#C0A8_0101#)) and then NB.Never_By_Name (NA.Unspecified)
             and then NB.Never_By_Name ([0 => 16#FE#, 1 => 16#80#, 15 => 1, others => 0])
             and then NB.Never_By_Name ([0 => 16#FD#, 15 => 1, others => 0])
             and then not NB.Never_By_Name (Public)
             and then not NB.Never_By_Name ([0 => 16#20#, 1 => 16#01#, 2 => 16#0D#, 3 => 16#B8#, 15 => 1, others => 0]),
             "bindings: loopback, private, link-local, unique-local never by name");
   end;

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("dns-codec:" & Checks'Image & " checks PASS");
   else
      Ada.Text_IO.Put_Line ("dns-codec:" & Failures'Image & " of" & Checks'Image & " checks FAIL");
   end if;
end DNS_Tests;
