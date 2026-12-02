------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  net.dns.* on CuBit (see the spec).
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Messages;
with CuBit.Net_Address;
with CuBit.Net_Channel_Layout;
with CuBit.Net_Management;
with CuBit.Name_Provenance;
with CCL_Native_Bindings;

package body CCL_DNS_Engine is
   use CuBit.Messages;
   use type CCL.Interfaces.Net.Dns_Outcome;
   package Layout renames CuBit.Net_Channel_Layout;
   package NM renames CuBit.Net_Management;
   package NP renames CuBit.Name_Provenance;
   package N renames CCL.Interfaces.Net;
   package MO renames CuBit.Handles.Memory_Objects;
   package HIPC renames CuBit.Handles.IPC;
   use type MO.ABI.Outcome;
   subtype Text is CCL_DNS.Text;
   type Byte_Array is array (Natural range <>) of Unsigned_8;

   --  netstack's answer labels (as every client spells them).
   REPLY_OK  : constant Unsigned_32 := 16#F000#;
   REPLY_ERR : constant Unsigned_32 := 16#F001#;

   PAGE_BYTES : constant := 4_096;
   LENT_PAGES : constant := Layout.Resolve_Page_Bytes / PAGE_BYTES;

   type Slot_Index is range 0 .. CCL_DNS.MAXIMUM_LOOKUPS - 1;
   --  The pages each lookup lends, and one more for explain.
   type Page_Index is range 0 .. CCL_DNS.MAXIMUM_LOOKUPS;
   EXPLAIN_PAGE : constant Page_Index := Page_Index'Last;
   type Window is array (0 .. Layout.Resolve_Page_Bytes - 1) of Unsigned_8
     with Alignment => PAGE_BYTES;
   Windows : array (Page_Index) of Window := [others => [others => 0]]
     with Volatile;

   type Slot is record
      Used : Boolean := False;
      Pending : Boolean := False;
      Id : Unsigned_64 := 0;
      Sequence : Unsigned_64 := 0;
      Report : CCL_DNS.Lookup_Report;
   end record;
   Slots : array (Slot_Index) of Slot;
   Next_Id : Unsigned_64 := 0;

   function Page_Address (P : Page_Index; Offset : Natural := 0) return System.Address is
     (Windows (P)'Address + Storage_Offset (Offset));

   ---------------------------------------------------------------------------
   --  Text: addresses and names as people read them.
   ---------------------------------------------------------------------------
   function Decimal (Value : Unsigned_64) return String is
      Image : constant String := Unsigned_64'Image (Value);
   begin
      return Image (Image'First + 1 .. Image'Last);
   end Decimal;

   HEX : constant String := "0123456789abcdef";

   --  IPv4 dotted (the mapped form), IPv6 in RFC 5952's form: the longest
   --  run of two or more zero groups as "::", lower case, no leading zeros.
   function Address_Text (A : CuBit.Net_Address.Address) return String is
   begin
      if CuBit.Net_Address.Is_Mapped (A) then
         return Decimal (Unsigned_64 (A (12))) & "." & Decimal (Unsigned_64 (A (13))) & "." &
                Decimal (Unsigned_64 (A (14))) & "." & Decimal (Unsigned_64 (A (15)));
      end if;
      declare
         Groups : array (0 .. 7) of Unsigned_16;
         Best_At, Best_Length, Run_At, Run_Length : Integer := -1;
         Result : String (1 .. 40);
         Last : Natural := 0;
         procedure Put (C : Character) is
         begin
            Last := Last + 1;
            Result (Last) := C;
         end Put;
         procedure Put_Group (G : Unsigned_16) is
            Started : Boolean := False;
         begin
            for Shift in reverse 0 .. 3 loop
               declare
                  Digit : constant Natural := Natural (Shift_Right (G, 4 * Shift) and 16#F#);
               begin
                  if Digit /= 0 or else Started or else Shift = 0 then
                     Put (HEX (Digit + 1));
                     Started := True;
                  end if;
               end;
            end loop;
         end Put_Group;
      begin
         for K in Groups'Range loop
            Groups (K) := Shift_Left (Unsigned_16 (A (2 * K)), 8) or Unsigned_16 (A (2 * K + 1));
         end loop;
         Run_Length := 0;
         for K in Groups'Range loop
            if Groups (K) = 0 then
               if Run_Length = 0 then
                  Run_At := K;
               end if;
               Run_Length := Run_Length + 1;
               if Run_Length > Best_Length and then Run_Length >= 2 then
                  Best_At := Run_At;
                  Best_Length := Run_Length;
               end if;
            else
               Run_Length := 0;
            end if;
         end loop;
         declare
            K : Integer := 0;
         begin
            while K <= 7 loop
               if K = Best_At then
                  Put (':');
                  if K = 0 then
                     Put (':');
                  end if;
                  K := K + Best_Length;
               else
                  Put_Group (Groups (K));
                  if K < 7 then
                     Put (':');
                  end if;
                  K := K + 1;
               end if;
            end loop;
         end;
         return Result (1 .. Last);
      end;
   end Address_Text;

   --  A name in DNS wire form (RFC 1035 3.1) as dotted text, the root's dot
   --  last; "" for one that does not decode within Wire.
   function Name_Text (Wire : Byte_Array) return String is
      Result : String (1 .. CCL_DNS.MAXIMUM_TEXT);
      Last : Natural := 0;
      At_Byte : Natural := Wire'First;
   begin
      loop
         if At_Byte > Wire'Last then
            return "";
         end if;
         declare
            Label : constant Natural := Natural (Wire (At_Byte));
         begin
            if Label = 0 then
               exit;
            elsif Label > 63 or else At_Byte + Label > Wire'Last or else Last + Label + 1 > Result'Last then
               return "";
            end if;
            for K in 1 .. Label loop
               Result (Last + K) := Character'Val (Wire (At_Byte + K));
            end loop;
            Last := Last + Label + 1;
            Result (Last) := '.';
            At_Byte := At_Byte + Label + 1;
         end;
      end loop;
      return (if Last = 0 then "." else Result (1 .. Last));
   end Name_Text;

   ---------------------------------------------------------------------------
   --  Reading what netstack wrote into a page (Layout, "RESOLVE").
   ---------------------------------------------------------------------------
   function Word_32 (P : Page_Index; At_Byte : Natural) return Unsigned_32 is
      Value : constant Unsigned_32 with Import, Address => Page_Address (P, At_Byte);
   begin
      return Value;
   end Word_32;

   procedure Read_Answers
     (P : Page_Index; Count : out Natural; Answers : out CCL_DNS.Answer_Entries)
   is
      Stored : constant Unsigned_32 := Word_32 (P, Layout.Resolved_At);
   begin
      Answers := [others => (others => <>)];
      Count := Natural (Unsigned_32'Min (Stored, CCL_DNS.MAXIMUM_ADDRESSES));
      for K in 1 .. Count loop
         declare
            Entry_At : constant Natural :=
              Layout.Resolved_At + Layout.Resolved_Count_Bytes + (K - 1) * Layout.Resolved_Entry_Bytes;
            A : constant CuBit.Net_Address.Address with Import, Address => Page_Address (P, Entry_At);
         begin
            Answers (K) := (Address => CCL_DNS.To_Text (Address_Text (A)),
                            TTL => Word_32 (P, Entry_At + Layout.Resolved_TTL_At));
         end;
      end loop;
   end Read_Answers;

   procedure Read_Provenance
     (P : Page_Index; From : out CCL_DNS.Provenance; Canonical : out Text; Valid : out Boolean)
   is
      Fixed : constant NP.Fixed with Import, Address => Page_Address (P, Layout.Provenance_At);
      Fields : NP.Record_Fields;
      Cursor : Natural := Layout.Provenance_At + NP.Fixed_Bytes;
      --  The next name of the record (a 16-bit length, then its octets).
      procedure Next_Name (Item : out Text; OK : out Boolean) is
         Length_Bytes : constant Natural := 2;
         Size : constant Unsigned_16 with Import, Address => Page_Address (P, Cursor);
      begin
         Item := (others => <>);
         OK := Natural (Size) in 1 .. 255 and then
               Cursor + Length_Bytes + Natural (Size) <= Layout.Resolve_Page_Bytes;
         if OK then
            declare
               Wire : constant Byte_Array (0 .. Natural (Size) - 1)
                 with Import, Address => Page_Address (P, Cursor + Length_Bytes);
               Shown : constant String := Name_Text (Wire);
            begin
               OK := Shown'Length > 0;
               Item := CCL_DNS.To_Text (Shown);
               Cursor := Cursor + Length_Bytes + Natural (Size);
            end;
         end if;
      end Next_Name;
   begin
      From := (others => <>);
      Canonical := (others => <>);
      NP.Decode (Fixed, Fields, Valid);
      if not Valid then
         return;
      end if;
      From :=
        (Source => CCL_DNS.Source_Kind'Val (NP.Source_Kind'Pos (Fields.Source)),
         Answered_By => CCL_DNS.Answerer'Val (NP.Answerer'Pos (Fields.Answered_By)),
         From =>
           (Address => CCL_DNS.To_Text (Address_Text (Fields.Server)),
            Port => Fields.Server_Port,
            Transport => CCL_DNS.Transport_Kind'Val (NP.Transport_Kind'Pos (Fields.Transport)),
            Rule => CCL_DNS.Server_Rule'Val (NP.Server_Rule'Pos (Fields.Rule)),
            Origin => CCL_DNS.Server_Origin'Val (NP.Server_Origin'Pos (Fields.Origin))),
         Asked_At_Ms => Fields.Asked_At,
         Round_Trip_Ms => Unsigned_64 (Fields.Round_Trip_Milliseconds),
         Original_TTL => Fields.Original_TTL,
         Remaining_TTL => Fields.Remaining_TTL,
         DNSSEC => CCL_DNS.DNSSEC_Status'Val (NP.DNSSEC_Status'Pos (Fields.DNSSEC)),
         Chain_Length => Fields.Chain_Length,
         Chain => [others => (others => <>)]);
      Next_Name (Canonical, Valid);
      for K in 1 .. Fields.Chain_Length loop
         exit when not Valid;
         Next_Name (From.Chain (K), Valid);
      end loop;
   end Read_Provenance;

   function Outcome_Of (Why : Unsigned_64) return N.Dns_Outcome is
     (case Why is
         when Layout.Resolve_Bad_Name => N.Bad_Name,
         when Layout.Resolve_No_Such_Name => N.No_Such_Name,
         when Layout.Resolve_No_Answer => N.No_Answer,
         when Layout.Resolve_Server_Failure => N.Server_Failure,
         when Layout.Resolve_Refused_By_Server => N.Refused,
         when Layout.Resolve_Timed_Out => N.Timed_Out,
         when Layout.Resolve_No_Server => N.No_Server,
         when Layout.Resolve_Busy => N.Busy,
         when others => N.Not_Granted);

   function Outcome_Text (Item : N.Dns_Outcome) return String is
     (case Item is
         when N.Answered => "",
         when N.No_Such_Name => "the name does not exist (NXDOMAIN)",
         when N.No_Answer => "the name exists but has no A record",
         when N.Server_Failure => "the server failed (SERVFAIL)",
         when N.Refused => "the server refused the query (REFUSED)",
         when N.Timed_Out => "no answer within the resolver's schedule (3 attempts, 5 s)",
         when N.Not_Granted => "this program holds no network scope that may resolve names",
         when N.Bad_Name => "not a domain name",
         when N.No_Server => "netmgr has given netstack no DNS server",
         when N.Busy => "every lookup slot is in use",
         when N.Unavailable => "netstack did not answer");

   ---------------------------------------------------------------------------
   --  Lookups.
   ---------------------------------------------------------------------------
   procedure Put_Name (P : Page_Index; Name : String) is
      Target : String (1 .. Name'Length) with Import, Address => Page_Address (P, Layout.Target_At);
   begin
      Target := Name;
   end Put_Name;

   function Valid_Name (Name : String) return Boolean is
     (Name'Length in 1 .. N.MAXIMUM_NAME and then Name'Length <= Layout.Target_Maximum and then
      (for all C of Name => C in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '_'));

   procedure Finish (K : Slot_Index; Outcome : N.Dns_Outcome) is
      S : Slot renames Slots (K);
   begin
      S.Pending := False;
      S.Report.Finished := True;
      S.Report.Outcome := Outcome;
      if Outcome /= N.Answered then
         S.Report.Detail := CCL_DNS.To_Text (Outcome_Text (Outcome));
      end if;
   end Finish;

   procedure Start
     (Name : String; Id : out Unsigned_64; Started : out Boolean;
      Outcome : out CCL.Interfaces.Net.Dns_Outcome; Detail : out CCL_DNS.Text)
   is
      Scope : constant CuBit.Handles.Endpoint := CCL_Native_Bindings.Resolver;
      Free : Integer := -1;
   begin
      Id := 0;
      Started := False;
      Outcome := N.Answered;
      Detail := (others => <>);
      if not Valid_Name (Name) then
         Outcome := N.Bad_Name;
      elsif not CuBit.Handles.Valid (Scope) then
         Outcome := N.Not_Granted;
      end if;
      for K in Slot_Index loop
         if not Slots (K).Used then
            Free := Integer (K);
            exit;
         end if;
      end loop;
      if Outcome = N.Answered and then Free < 0 then
         Outcome := N.Busy;
      end if;
      if Outcome /= N.Answered then
         Detail := CCL_DNS.To_Text (Outcome_Text (Outcome));
         return;
      end if;
      declare
         K : constant Slot_Index := Slot_Index (Free);
         P : constant Page_Index := Page_Index (K);
         S : Slot renames Slots (K);
         M : Message := NULL_MESSAGE;
         Loan : MO.Memory := MO.No_Memory;
         Wrap_Res : MO.ABI.Outcome;
         Call_Res : HIPC.Call_Result;
         Closed, Valid : Boolean;
      begin
         Windows (P) := [others => 0];
         Put_Name (P, Name);
         Next_Id := Next_Id + 1;
         S := (Used => True, Id => Next_Id, Sequence => S.Sequence + 1, others => <>);
         S.Report.Name := CCL_DNS.To_Text (Name);
         Wrap_Res := MO.Wrap_Owned (MO.Own_Process, Page_Address (P), LENT_PAGES, True, Loan, Grant => True);
         if Wrap_Res /= MO.ABI.Done or else not MO.Valid (Loan) then
            S := (others => <>);
            Outcome := N.Unavailable;
            Detail := CCL_DNS.To_Text ("could not lend netstack the answer's pages");
            return;
         end if;
         M.tag := (label => Layout.OP_NET_RESOLVE, length => Layout.Resolve_Words, protocol => 0,
                   ipc => <>, reserved => 0);
         M.words (0) := Name'Length;
         M.words (1) := 0;
         Call_Res := HIPC.Call_With
           (Scope, M, Wait_Forever,
            [1 => HIPC.Copied (MO.Copy (Loan, CuBit.Handles.Read_Write))], Capacity => 0);
         Closed := MO.Close (Loan);
         pragma Unreferenced (Closed);
         if Call_Res.Tag.label = REPLY_OK then
            Read_Answers (P, S.Report.Count, S.Report.Answers);
            Read_Provenance (P, S.Report.From, S.Report.Canonical, Valid);
            if Valid and then S.Report.Count > 0 then
               Finish (K, N.Answered);
            else
               Finish (K, N.Unavailable);
               S.Report.Detail := CCL_DNS.To_Text ("netstack's answer did not decode");
            end if;
         elsif Call_Res.Tag.label = REPLY_ERR then
            Finish (K, Outcome_Of (M.words (0)));
         else
            Finish (K, N.Unavailable);
         end if;
         Id := S.Id;
         Started := True;
      end;
   end Start;

   function Find (Id : Unsigned_64) return Integer is
   begin
      for K in Slot_Index loop
         if Slots (K).Used and then Slots (K).Id = Id then
            return Integer (K);
         end if;
      end loop;
      return -1;
   end Find;

   procedure Poll (Id : Unsigned_64; Item : out CCL_DNS.Lookup_Report; Found : out Boolean) is
      K : constant Integer := Find (Id);
   begin
      Found := K >= 0;
      Item := (if Found then Slots (Slot_Index (K)).Report else (others => <>));
   end Poll;

   procedure Forget (Id : Unsigned_64) is
      K : constant Integer := Find (Id);
   begin
      --  A lookup still out keeps its slot (its pages are lent).
      if K >= 0 and then not Slots (Slot_Index (K)).Pending then
         Slots (Slot_Index (K)) := (Sequence => Slots (Slot_Index (K)).Sequence, others => <>);
      end if;
   end Forget;

   function Running return Boolean is (for some S of Slots => S.Used and then S.Pending);

   ---------------------------------------------------------------------------
   --  Explain.
   ---------------------------------------------------------------------------
   procedure Explain (Name : String; Item : out CCL_DNS.Explanation) is
      Netstack : constant CuBit.Handles.Endpoint := CCL_Native_Bindings.Network_Stack;
      P : constant Page_Index := EXPLAIN_PAGE;
      Loan : MO.Memory := MO.No_Memory;
      Wrap_Res : MO.ABI.Outcome;
      Call_Res : HIPC.Call_Result;
      Closed, Valid : Boolean;
      M : Message := NULL_MESSAGE;
      Tag : MessageTag;
      function Fail (Outcome : N.Dns_Outcome; Why : String) return CCL_DNS.Explanation is
        (Outcome => Outcome, Name => CCL_DNS.To_Text (Name), Detail => CCL_DNS.To_Text (Why), others => <>);
   begin
      if not Valid_Name (Name) then
         Item := Fail (N.Bad_Name, Outcome_Text (N.Bad_Name));
         return;
      elsif not CuBit.Handles.Valid (Netstack) then
         Item := Fail (N.Not_Granted, "this program holds no netstack inspection endpoint");
         return;
      end if;
      Windows (P) := [others => 0];
      Put_Name (P, Name);
      Wrap_Res := MO.Wrap_Owned (MO.Own_Process, Page_Address (P), LENT_PAGES, True, Loan, Grant => True);
      if Wrap_Res /= MO.ABI.Done or else not MO.Valid (Loan) then
         Item := Fail (N.Unavailable, "could not lend netstack the explanation's pages");
         return;
      end if;
      M.tag := (label => NM.Label (NM.Name_Explain), length => Unsigned_8 (NM.Request_Words (NM.Name_Explain)),
                protocol => 0, ipc => <>, reserved => 0);
      M.words (0) := Name'Length;
      M.words (1) := 0;
      --  Answered at once from netstack's state (inspection: nothing is
      --  sent), so a call: the console waits no longer than a listing.
      Call_Res := HIPC.Call_With
        (Netstack, M, Wait_Forever,
         [1 => HIPC.Copied (MO.Copy (Loan, CuBit.Handles.Read_Write))], Capacity => 0);
      Tag := Call_Res.Tag;
      Closed := MO.Close (Loan);
      pragma Unreferenced (Closed);
      if Tag.label /= REPLY_OK then
         Item := Fail ((if Tag.label = REPLY_ERR and then M.words (0) = Layout.Resolve_Bad_Name then N.Bad_Name
                        else N.Unavailable),
                       "netstack did not explain the name");
         return;
      end if;
      Item := (Outcome => N.Answered, Name => CCL_DNS.To_Text (Name), others => <>);
      Read_Answers (P, Item.Cached, Item.Cache);
      if Item.Cached > 0 then
         Read_Provenance (P, Item.Cached_From, Item.Canonical, Valid);
         if not Valid then
            Item := Fail (N.Unavailable, "netstack's explanation did not decode");
            return;
         end if;
      end if;
      Item.Server_Count := Natural (Unsigned_32'Min (Word_32 (P, Layout.Explain_Servers_At),
                                                     CCL_DNS.MAXIMUM_SERVERS));
      for K in 1 .. Item.Server_Count loop
         declare
            Base : constant Natural := Layout.Explain_Servers_At + 4 + (K - 1) * Layout.Explain_Server_Bytes;
            A : constant CuBit.Net_Address.Address with Import, Address => Page_Address (P, Base);
            Port : constant Unsigned_16 with Import,
              Address => Page_Address (P, Base + Layout.Explain_Server_Port_At);
            Origin : constant Unsigned_8 := Windows (P) (Base + Layout.Explain_Server_Origin_At);
            Rule : constant Unsigned_8 := Windows (P) (Base + Layout.Explain_Server_Rule_At);
         begin
            Item.Server_List (K) :=
              (Address => CCL_DNS.To_Text (Address_Text (A)), Port => Port, Transport => CCL_DNS.UDP,
               Rule => (if Rule in 1 .. 4 then CCL_DNS.Server_Rule'Val (Natural (Rule) - 1)
                        else CCL_DNS.Interface_Servers),
               Origin => (if Origin <= 4 then CCL_DNS.Server_Origin'Val (Natural (Origin))
                          else CCL_DNS.Unknown));
         end;
      end loop;
      Item.Attempts := Word_32 (P, Layout.Explain_Schedule_At);
      Item.First_Wait_Ms := Word_32 (P, Layout.Explain_Schedule_At + 4);
      Item.Deadline_Ms := Word_32 (P, Layout.Explain_Schedule_At + 8);
      Item.Local_Names := Natural (Word_32 (P, Layout.Explain_Local_Names_At));
   end Explain;
end CCL_DNS_Engine;
