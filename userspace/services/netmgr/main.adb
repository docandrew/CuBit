------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The network manager (netmgr.svc): configuration policy for every
--  interface netstack has, however many (docs/net-link.md section 7).
--
--  - Interfaces are named by stable identity (CuBit.Net_Link.Name_Of) and
--    configured from `net.interface.<name>` (Net_Interface_Settings):
--    Automatic (DHCP for IPv4, also what an absent setting means; SLAAC is
--    netstack's), Static, or Disabled.
--  - Events come from netstack without netstack ever calling netmgr: one
--    Watch submitted and parked there, answered with each interface that
--    changed after the sequence netmgr has handled (CuBit.Net_Management).
--  - On a link that comes Up, DHCP re-validates its lease (INIT-REBOOT) or
--    discovers one; a static interface has its settings applied again.
--  - DHCP runs per interface (DHCP_Client), its messages in a page lent to
--    netstack (DHCP_Open, DHCP_Send, a parked DHCP_Await).
--
--  The interface table lives in the heap (CuAlloc) and grows with the
--  interfaces: running out of memory leaves that interface unmanaged
--  (logged), never stops netmgr.
--
--  Clients holding its "netmgr" endpoint (Desktop) watch every interface
--  and apply a per-interface setting by stable name
--  (CuBit.Net_Manager_Control): the watch is the client's own parked
--  request, answered with a report written into the client's lent page
--  (CuBit.Net_Manager_Report); an applied setting is decoded with the same
--  codec as net.interface.<name> and holds until netmgr restarts.
--
--  Startup capabilities (its manifest; devmgr answers them at launch):
--    netstack     -> netstack, badged as the network manager
--    config       -> config.svc (net.*)
--    registration -> DRIVER_NETMGR registration
--    ready        -> devmgr (ready signal)
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Name_Provenance;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with System.Address_To_Access_Conversions;
with System.Machine_Code;

with CuBit.Messages; use CuBit.Messages;
with CuBit.Process_Events;
with CuBit.Kernel_ABI;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
with Memory_Object_ABI;
with CuBit.Net_Address;
with CuBit.Console_Route;
with CuBit.Log;
with CuBit.Net_Link;
with CuBit.Net_Management;
with CuBit.Settings;
with CuBit.Settings.Readable;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Notifications;
with CuBit.Net_Manager_Control;
with CuBit.Net_Manager_Report;
with DHCP_Client;
with Net_Interface_Settings;
with Network_Context;
with Startup;
with CuBit.Monotonic;

procedure main is
   use ASCII;
   package KA renames CuBit.Kernel_ABI;
   package MO renames CuBit.Handles.Memory_Objects;
   package MA renames Memory_Object_ABI;
   package NL renames CuBit.Net_Link;
   package NM renames CuBit.Net_Management;
   package NS renames Net_Interface_Settings;
   package D renames DHCP_Client;
   package NMC renames CuBit.Net_Manager_Control;
   package NMR renames CuBit.Net_Manager_Report;
   use type NL.Link_Condition, NL.Interface_Handle, NL.Link_Kind, NS.Policy;
   use all type CuBit.Settings.Outcome;

   --  devmgr's ready signal (no words); HW-002's CuBit.Driver_Readiness
   --  names it Ready_Label.
   Ready_Label : constant Unsigned_32 := 16#FF00#;
   --  How long a configuration call to netstack may take: netstack answers
   --  these at once, so a missed deadline means it is gone or stuck.
   Call_Deadline_MS : constant Unsigned_64 := 2_000;
   Page_Bytes : constant := NM.DHCP_Page_Bytes;
   Page_Count : constant := 1;
   --  The metric of a DHCP lease's routes: above a static setting's
   --  default (100), so a statically configured link is preferred.
   Automatic_Metric : constant NM.Route_Metric := 200;

   function Netstack return CuBit.Handles.Endpoint is
     (if Startup.Netstack.Present then Startup.Netstack.Value else CuBit.Handles.No_Endpoint);

   function Image (V : Unsigned_64) return String is
      S : constant String := Unsigned_64'Image (V);
   begin
      return S (S'First + 1 .. S'Last);
   end Image;

   Octet : constant := 16#FF#;
   function IPv4_Image (W : NM.IPv4_Word) return String is
     (Image (Unsigned_64 (W and Octet)) & "." & Image (Unsigned_64 (Shift_Right (W, 8) and Octet)) & "." &
      Image (Unsigned_64 (Shift_Right (W, 16) and Octet)) & "." & Image (Unsigned_64 (Shift_Right (W, 24))));

   ---------------------------------------------------------------------------
   --  The interface table (CuAlloc).
   ---------------------------------------------------------------------------
   function Allocate_Zeroed (Bytes, Alignment : Unsigned_64) return Unsigned_64
     with Import, Convention => C, External_Name => "cualloc_allocate_zeroed";
   function Reallocate (Item, Bytes : Unsigned_64) return Unsigned_64
     with Import, Convention => C, External_Name => "cualloc_reallocate";
   Heap_Alignment : constant := 16;

   type Slot_State is (Free, Live);

   type Interface_Record is record
      State     : Slot_State := Free;
      Handle    : NL.Interface_Handle;
      Name      : NL.Interface_Name;
      Setting   : NS.Interface_Setting;
      Condition : NL.Link_Condition := NL.Down;
      --  How many times netstack has seen its link come Up (a change
      --  while Up both before and after is a bounce we did not see).
      Ups       : NM.Up_Count := 0;
      Ups_Valid : Boolean := False;   --  Ups came from an event
      --  For the log lines: its kind and the address it attached with.
      Kind      : NL.Link_Kind := NL.Ethernet;
      MAC       : NL.Hardware_Address := NL.No_Address;
      Client    : D.Client;
      --  The DHCP page lent to netstack (Automatic only).
      Page      : Unsigned_64 := 0;
      DHCP_Buf  : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Opened    : Boolean := False;
      --  The configuration netstack last accepted (what a watcher sees),
      --  and how many settings a client applied to it.
      Applied   : NM.Configuration;
      Applies   : NMR.Apply_Count := 0;
   end record;
   type Record_Access is access all Interface_Record;
   package Records is new System.Address_To_Access_Conversions (Interface_Record);

   Record_Bytes : constant Unsigned_64 :=
     Unsigned_64 ((Interface_Record'Size + System.Storage_Unit - 1) / System.Storage_Unit);
   Table_Base : Unsigned_64 := 0;
   Capacity   : Natural := 0;

   function Item (Index : Positive) return Record_Access is
     (Record_Access (Records.To_Pointer
        (To_Address (Integer_Address (Table_Base + Unsigned_64 (Index - 1) * Record_Bytes)))))
   with Pre => Index <= Capacity;

   --  A free slot (growing the table when none is), or 0 when out of memory.
   function Claim return Natural is
   begin
      for I in 1 .. Capacity loop
         if Item (I).State = Free then
            Item (I).all := (others => <>);
            return I;
         end if;
      end loop;
      declare
         Wanted : constant Natural := Natural'Max (1, Capacity * 2);
         Bytes : constant Unsigned_64 := Unsigned_64 (Wanted) * Record_Bytes;
         Grown : constant Unsigned_64 :=
           (if Table_Base = 0 then Allocate_Zeroed (Bytes, Heap_Alignment)
            else Reallocate (Table_Base, Bytes));
         First : constant Positive := Capacity + 1;
      begin
         if Grown = 0 then
            return 0;
         end if;
         Table_Base := Grown;
         Capacity := Wanted;
         for I in First .. Capacity loop
            Item (I).all := (others => <>);
         end loop;
         return First;
      end;
   end Claim;

   function Find (H : NL.Interface_Handle) return Natural is
   begin
      for I in 1 .. Capacity loop
         if Item (I).State = Live and then Item (I).Handle = H then
            return I;
         end if;
      end loop;
      return 0;
   end Find;

   function Name_Of (R : Interface_Record) return String is (R.Name.Text (1 .. R.Name.Length));

   --  The report generation watchers see (CuBit.Net_Manager_Control):
   --  advanced by every change to an interface or to the DNS servers;
   --  never 0, so a watcher's first Seen of 0 is answered at once.
   Report_Generation : Unsigned_32 := 1;

   procedure Advance is
   begin
      Report_Generation := (if Report_Generation = Unsigned_32'Last then 1 else Report_Generation + 1);
   end Advance;

   ---------------------------------------------------------------------------
   --  Calls to netstack (synchronous, down the layering, with a deadline).
   ---------------------------------------------------------------------------
   function Condition_Image (C : NL.Link_Condition) return String is
     (case C is when NL.Up => "Up", when NL.Down => "Down", when NL.Dormant => "Dormant");

   function Reason_Image (R : NL.Down_Reason) return String is
     (case R is
         when NL.Not_Reported          => "Not_Reported",
         when NL.No_Carrier            => "No_Carrier",
         when NL.Administratively_Down => "Administratively_Down",
         when NL.Not_Associated        => "Not_Associated",
         when NL.Authentication_Failed => "Authentication_Failed",
         when NL.Hardware_Fault        => "Hardware_Fault");

   function MAC_Image (M : NL.Hardware_Address) return String is
      Hex  : constant String := "0123456789abcdef";
      Text : String (1 .. 3 * NL.Octets - 1) := [others => ':'];
   begin
      for I in NL.Octet_Index loop
         Text (3 * I + 1) := Hex (Natural (Shift_Right (M (I), 4)) + 1);
         Text (3 * I + 2) := Hex (Natural (M (I) and 16#F#) + 1);
      end loop;
      return Text;
   end MAC_Image;

   --  One line in its logstore ring (coordination/release-stack.md,
   --  "bring-up logging convention"); devmgr introduces logstore once
   --  procmgr offers it, and lines wait until then (CuBit.Console_Route).
   procedure Say (Text : String; Warn : Boolean := False) is
   begin
      if Warn then
         CuBit.Log.Warning (Text);
      else
         CuBit.Log.Info (Text);
      end if;
   end Say;

   function Request (Op : NM.Operation; Words : NM.Words4 := [others => 0]) return Message is
     ((tag => (label => NM.Label (Op), length => Unsigned_8 (NM.Request_Words (Op)),
               protocol => 0, ipc => <>, reserved => 0),
       authorityTag => 0, words => [Words (0), Words (1), Words (2), Words (3)], senderDomain => <>));

   function Call (M : in out Message) return Boolean is
     (capCall (Netstack, M, Deadline_After (Call_Deadline_MS)).label = KA.Reply_OK);

   procedure Configure (R : in out Interface_Record; C : NM.Configuration) is
      M : Message := Request (NM.Configure, NM.Encode (R.Handle, C));
   begin
      if Call (M) then
         R.Applied := C;
         Advance;
         if C.Address = NM.No_IPv4 then
            Say ("netmgr: " & Name_Of (R) & " unconfigured");
         else
            Say ("netmgr: " & Name_Of (R) & " configured " & IPv4_Image (C.Address) & "/" &
                        Image (Unsigned_64 (C.Prefix)));
            --  What it applied, on one line for a screen photo.
            Say ("netmgr: " & Name_Of (R) & " applied method=" &
                 (case R.Setting.Kind is when NS.Static => "static",
                                         when NS.Automatic => "dhcp",
                                         when NS.Disabled => "none") &
                 " address=" & IPv4_Image (C.Address) & "/" & Image (Unsigned_64 (C.Prefix)) &
                 " gateway=" & (if C.Gateway = NM.No_IPv4 then "none" else IPv4_Image (C.Gateway)) &
                 " metric=" & Image (Unsigned_64 (C.Metric)) &
                 " routes=connected" & (if C.Gateway = NM.No_IPv4 then "" else ",default") &
                 " link=" & Condition_Image (R.Condition));
         end if;
      else
         Say ("netmgr: " & Name_Of (R) & " configure refused");
      end if;
   end Configure;

   --  The DNS servers from the settings (No_IPv4: none set), a client's
   --  override (Override_Set) and the last lease's.
   Settings_DNS_1, Settings_DNS_2 : NM.IPv4_Word := NM.No_IPv4;
   Override_DNS_1, Override_DNS_2 : NM.IPv4_Word := NM.No_IPv4;
   Override_Set : Boolean := False;
   Lease_DNS_1, Lease_DNS_2 : NM.IPv4_Word := NM.No_IPv4;
   --  What netstack resolves with now.
   Used_DNS_1, Used_DNS_2 : NM.IPv4_Word := NM.No_IPv4;
   Used_From : NMR.DNS_Source := NMR.None;

   procedure Set_DNS (Primary, Secondary : NM.IPv4_Word; From : NMR.DNS_Source) is
      --  Where they came from, as netstack's provenance and net.dns.explain
      --  name it (CuBit.Name_Provenance.Server_Origin).
      Origin : constant CuBit.Name_Provenance.Server_Origin :=
        (case From is
            when NMR.Lease => CuBit.Name_Provenance.Lease,
            when NMR.Settings => CuBit.Name_Provenance.Settings,
            when NMR.Override => CuBit.Name_Provenance.Override,
            when NMR.None => CuBit.Name_Provenance.Unknown);
      M : Message := Request
        (NM.Set_DNS, [Unsigned_64 (Primary), Unsigned_64 (Secondary),
                      Unsigned_64 (CuBit.Name_Provenance.Server_Origin'Enum_Rep (Origin)), 0]);
   begin
      if Call (M) then
         Say ("netmgr: DNS " & IPv4_Image (Primary));
         Used_DNS_1 := Primary;
         Used_DNS_2 := Secondary;
         Used_From := From;
         Advance;
      end if;
   end Set_DNS;

   --  The DNS servers by precedence: a client's override, then the
   --  settings, then the last lease's.
   procedure Apply_DNS is
   begin
      if Override_Set then
         Set_DNS (Override_DNS_1, Override_DNS_2, NMR.Override);
      elsif Settings_DNS_1 /= NM.No_IPv4 then
         Set_DNS (Settings_DNS_1, Settings_DNS_2, NMR.Settings);
      elsif Lease_DNS_1 /= NM.No_IPv4 then
         Set_DNS (Lease_DNS_1, Lease_DNS_2, NMR.Lease);
      end if;
   end Apply_DNS;

   ---------------------------------------------------------------------------
   --  DHCP
   ---------------------------------------------------------------------------
   --  A transaction identifier: unique per exchange, not secret (RFC 2131
   --  4.1 asks only that clients choose them to avoid collisions).
   function Random32 return Unsigned_32 is
      Low, High : Unsigned_32;
      Golden : constant Unsigned_32 := 16#9E37_79B9#;
   begin
      System.Machine_Code.Asm ("rdtsc",
        Outputs => [Unsigned_32'Asm_Output ("=a", Low), Unsigned_32'Asm_Output ("=d", High)],
        Volatile => True);
      return Low xor (High * Golden) xor Unsigned_32 (CuBit.Monotonic.Milliseconds and 16#FFFF_FFFF#);
   end Random32;

   function Outgoing (R : Interface_Record) return System.Address is
     (To_Address (Integer_Address (R.Page + NM.Outgoing_At)));
   function Incoming (R : Interface_Record) return System.Address is
     (To_Address (Integer_Address (R.Page + NM.Incoming_At)));

   --  Lend netstack the interface's DHCP page.
   procedure Open_DHCP (R : in out Interface_Record) is
      Created : Boolean;
   begin
      CuBit.Memory_Loans.Create_Mapped (Page_Count, R.DHCP_Buf, Created);
      if not Created then
         Say ("netmgr: " & Name_Of (R) & ": no memory for DHCP");
         return;
      end if;
      R.Page := Unsigned_64 (To_Integer (R.DHCP_Buf.Base));
      declare
         M : Message := Request (NM.DHCP_Open, [NL.Handle_Word (R.Handle), 0, 0, 0]);
         Tag : constant MessageTag :=
           CuBit.Memory_Loans.Call_Lending
             (Netstack, M, R.DHCP_Buf, Writable => True,
              Deadline => CuBit.Messages.Wait_Forever);
      begin
         R.Opened := Tag.label = KA.Reply_OK;
         if not R.Opened then
            Say ("netmgr: " & Name_Of (R) & ": DHCP channel refused");
         end if;
      end;
   end Open_DHCP;

   --  Carry out what the client asked for.
   procedure Act (R : in out Interface_Record; A : D.Action) is
      use type D.Phase;
   begin
      if A.Deconfigure then
         Configure (R, (others => <>));
      end if;
      if A.Configure then
         Say ("netmgr: " & Name_Of (R) & " DHCP bound " & IPv4_Image (A.Configured.Address) & "/" &
                     Image (Unsigned_64 (A.Configured.Prefix)) & " gw " & IPv4_Image (A.Configured.Router));
         Configure (R, (Address => A.Configured.Address, Prefix => A.Configured.Prefix,
                        Gateway => A.Configured.Router, Metric => Automatic_Metric));
         if A.Configured.DNS_1 /= NM.No_IPv4 then
            Lease_DNS_1 := A.Configured.DNS_1;
            Lease_DNS_2 := A.Configured.DNS_2;
            if not Override_Set and then Settings_DNS_1 = NM.No_IPv4 then
               Set_DNS (Lease_DNS_1, Lease_DNS_2, NMR.Lease);
            end if;
         end if;
      end if;
      --  The DHCP phase is part of the report.
      Advance;
      if A.Send and then R.Opened then
         if R.Client.Current = D.Selecting then
            Say ("netmgr: " & Name_Of (R) & " DHCP DISCOVER");
         elsif R.Client.Current = D.Rebooting then
            Say ("netmgr: " & Name_Of (R) & " DHCP INIT-REBOOT");
         end if;
         declare
            M : Message := Request
              (NM.DHCP_Send, [NL.Handle_Word (R.Handle), Unsigned_64 (A.Length), 0, 0]);
         begin
            if not Call (M) then
               null;   --  the link went down meanwhile: the next Up starts again
            end if;
         end;
      end if;
   end Act;

   ---------------------------------------------------------------------------
   --  Interfaces coming, changing, going
   ---------------------------------------------------------------------------

   --  The link's condition is now Now_Condition: act on a transition (only
   --  on one: Configure itself makes netstack report the interface again).
   --  Ups (when Ups_Known): netstack's count of the link coming Up; Up
   --  before and after with another count is a bounce (the link went down
   --  and came back, or joined another network, between two events).
   procedure Link_Changed (Index : Positive; Now_Condition : NL.Link_Condition;
                           Ups : NM.Up_Count := 0; Ups_Known : Boolean := False;
                           Reason : NL.Down_Reason := NL.Not_Reported;
                           Generation : NL.Generation := NL.Never_Reported) is
      R : Interface_Record renames Item (Index).all;
      Bounced : constant Boolean :=
        Ups_Known and then R.Ups_Valid and then R.Condition = NL.Up and then
        Now_Condition = NL.Up and then Ups /= R.Ups;
      Was_Up : constant Boolean := R.Condition = NL.Up and then not Bounced;
      Is_Up  : constant Boolean := Now_Condition = NL.Up;
      Old    : constant NL.Link_Condition := R.Condition;
   begin
      if Ups_Known then
         R.Ups := Ups;
         R.Ups_Valid := True;
      end if;
      if R.Condition = Now_Condition and then not Bounced then
         return;
      end if;
      R.Condition := Now_Condition;
      Advance;
      --  One line per transition, readable from a screen photo
      --  (coordination/release-stack.md): name, kind, MAC, new and old
      --  state, the link report's generation and the reason.
      Say ("netmgr: " & Name_Of (R) & " link " &
           (if Bounced then "bounced" else Condition_Image (Now_Condition)) &
           " reason=" & (if Now_Condition = NL.Down then Reason_Image (Reason)
                         elsif Bounced then "Bounced" else "Reported") &
           " was=" & Condition_Image (Old) &
           " kind=" & (if R.Kind = NL.Ethernet then "Ethernet" else "Wireless") &
           " mac=" & MAC_Image (R.MAC) &
           " gen=" & Image (Unsigned_64 (Generation)),
           Warn => Now_Condition /= NL.Up);
      if Bounced and then R.Setting.Kind = NS.Automatic then
         D.Link_Down (R.Client);
      end if;
      Network_Context.Changed ((Name => R.Name, Handle => R.Handle, Condition => Now_Condition));
      if Is_Up and then not Was_Up then
         case R.Setting.Kind is
            when NS.Static =>
               Say ("netmgr: " & Name_Of (R) & " static settings applied");
               declare
                  Config : constant NM.Configuration := R.Setting.Settings;
               begin
                  Configure (R, Config);
               end;
               Apply_DNS;
            when NS.Automatic =>
               if R.Opened then
                  declare
                     A : D.Action;
                     Out_Bytes : D.Bytes with Import, Address => Outgoing (R);
                  begin
                     D.Link_Up (R.Client, CuBit.Monotonic.Milliseconds, Random32, Out_Bytes, A);
                     Act (R, A);
                  end;
               end if;
            when NS.Disabled =>
               null;
         end case;
      elsif Was_Up and then not Is_Up then
         if R.Setting.Kind = NS.Automatic then
            D.Link_Down (R.Client);
         end if;
      end if;
   end Link_Changed;

   --  A new interface: name it, read its setting, take it on. Its link
   --  starts Down here; the caller passes on its condition.
   procedure Attached (H : NL.Interface_Handle; Condition : out NL.Link_Condition; Taken : out Boolean) is
      M : Message := Request (NM.Interface_Detail, [NL.Handle_Word (H), 0, 0, 0]);
      Index : Natural;
   begin
      Condition := NL.Down;
      Taken := False;
      if Find (H) /= 0 or else not Call (M) then
         return;
      end if;
      declare
         S : constant NM.Decoded_Summary :=
           NM.Decode_Summary ([M.words (0), M.words (1), M.words (2), M.words (3)]);
      begin
         if not S.Valid then
            return;
         end if;
         Index := Claim;
         if Index = 0 then
            Say ("netmgr: out of memory: an interface is left unmanaged");
            return;
         end if;
         Condition := S.Item.Condition;
         Taken := True;
         declare
            R : Interface_Record renames Item (Index).all;
         begin
            R.State := Live;
            R.Handle := H;
            --  netstack reports the address the interface attached with, so
            --  a factory-address name never changes with Set_Address.
            R.Name := NL.Name_Of (S.Item.Identity, S.Item.Address);
            R.Kind := S.Item.Kind;
            R.MAC := S.Item.Address;
            declare
               Stored : constant Startup.Settings.Net_Interface.Reading :=
                 Startup.Settings.Net_Interface.Read (Name_Of (R));
            begin
               case Stored.Kind is
                  when Present => R.Setting := Stored.Item;
                  when Absent | Unavailable => R.Setting := NS.Default;
                  when others =>
                     --  A setting that is there but unusable: leave the
                     --  interface alone rather than guess.
                     Say ("netmgr: net.interface." & Name_Of (R) & " " &
                                 CuBit.Settings.Outcome'Image (Stored.Kind));
                     R.Setting := (Kind => NS.Disabled);
               end case;
            end;
            Advance;
            Say ("netmgr: " & Name_Of (R) & " attached");
            Say ("netmgr: " & Name_Of (R) & " policy " &
                        (case R.Setting.Kind is when NS.Automatic => "automatic (DHCP, SLAAC)",
                                                when NS.Static => "static",
                                                when NS.Disabled => "disabled"));
            case R.Setting.Kind is
               when NS.Static =>
                  Say ("netmgr: " & Name_Of (R) & " static settings applied");
                  --  Applied now: netstack keeps the routes unusable while
                  --  the link is not Up.
                  declare
                     Config : constant NM.Configuration := R.Setting.Settings;
                  begin
                     Configure (R, Config);
                  end;
                  Apply_DNS;
               when NS.Automatic =>
                  R.Client := D.Create (S.Item.Address);
                  Open_DHCP (R);
               when NS.Disabled =>
                  null;
            end case;
         end;
      end;
   end Attached;

   --  Take on H if new, then act on its link's condition.
   procedure Reported (H : NL.Interface_Handle; Condition : NL.Link_Condition;
                       Ups : NM.Up_Count := 0; Ups_Known : Boolean := False;
                       Reason : NL.Down_Reason := NL.Not_Reported;
                       Generation : NL.Generation := NL.Never_Reported) is
      Initial : NL.Link_Condition;
      Taken : Boolean;
   begin
      if Find (H) = 0 then
         Attached (H, Initial, Taken);
         if not Taken then
            return;
         end if;
         --  A static interface attached Up is configured already: its first
         --  Up only needs saying.
         if Ups_Known then
            Item (Find (H)).Ups := Ups;
            Item (Find (H)).Ups_Valid := True;
         end if;
         if Item (Find (H)).Setting.Kind = NS.Static and then Condition = NL.Up then
            Item (Find (H)).Condition := NL.Up;
            declare
               R : Interface_Record renames Item (Find (H)).all;
            begin
               Say ("netmgr: " & Name_Of (R) & " link Up reason=Reported was=Down" &
                    " kind=" & (if R.Kind = NL.Ethernet then "Ethernet" else "Wireless") &
                    " mac=" & MAC_Image (R.MAC) &
                    (if Generation = NL.Never_Reported then ""   --  found by enumeration
                     else " gen=" & Image (Unsigned_64 (Generation))));
            end;
            Network_Context.Changed ((Name => Item (Find (H)).Name, Handle => H, Condition => NL.Up));
            return;
         end if;
      end if;
      Link_Changed (Find (H), Condition, Ups, Ups_Known, Reason, Generation);
   end Reported;

   procedure Detached (H : NL.Interface_Handle) is
      Index : constant Natural := Find (H);
   begin
      if Index = 0 then
         return;
      end if;
      declare
         R : Interface_Record renames Item (Index).all;
         Ignore : Boolean;
      begin
         Say ("netmgr: " & Name_Of (R) & " detached");
         Advance;
         Network_Context.Changed ((Name => R.Name, Handle => R.Handle, Condition => NL.Down));
         if CuBit.Memory_Loans.Ready (R.DHCP_Buf) then
            CuBit.Memory_Loans.Close (R.DHCP_Buf);
         end if;
         R := (others => <>);
      end;
   end Detached;

   ---------------------------------------------------------------------------
   --  Clients (CuBit.Net_Manager_Control)
   ---------------------------------------------------------------------------
   type Watcher is record
      Present  : Boolean := False;
      Handle   : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
      Client   : Process_ID := No_Process;
      Page_Mem : MO.Memory := MO.No_Memory;
      Seen     : Unsigned_32 := 0;
   end record;
   Watchers : array (1 .. NMC.Maximum_Watchers) of Watcher;

   type Waker_Watcher is record
      Present : Boolean := False;
      Client  : Process_ID := No_Process;
      Waker   : CuBit.Handles.Notifications.Waker := CuBit.Handles.Notifications.No_Waker;
   end record;
   Waker_Watchers : array (1 .. NMC.Maximum_Watchers) of Waker_Watcher;
   Last_Rung_Generation : Unsigned_32 := 0;

   procedure Ring_Waker_Watchers is
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if Last_Rung_Generation = Report_Generation then
         return;
      end if;
      Last_Rung_Generation := Report_Generation;
      for W of Waker_Watchers loop
         if W.Present and then CuBit.Handles.Notifications.Valid (W.Waker) then
            Ignore := CuBit.Handles.Notifications.Wake (W.Waker);
         end if;
      end loop;
   end Ring_Waker_Watchers;

   function Phase_Of (R : Interface_Record) return NMR.DHCP_Phase is
     (if R.Setting.Kind /= NS.Automatic then NMR.Not_Used
      else (case R.Client.Current is
              when D.Idle => NMR.Idle, when D.Selecting => NMR.Selecting,
              when D.Requesting => NMR.Requesting, when D.Bound => NMR.Bound,
              when D.Renewing => NMR.Renewing, when D.Rebinding => NMR.Rebinding,
              when D.Rebooting => NMR.Rebooting));

   function Current_Report return NMR.Report is
      R : NMR.Report;
   begin
      R.Generation := Report_Generation;
      R.DNS_1 := Used_DNS_1;
      R.DNS_2 := Used_DNS_2;
      R.DNS_From := Used_From;
      for I in 1 .. Capacity loop
         if Item (I).State = Live then
            if R.Total < NMR.Interface_Total'Last then
               R.Total := R.Total + 1;
            end if;
            if R.Count < NMR.Maximum_Records then
               declare
                  Name : NL.Interface_Name := Item (I).Name;
               begin
                  for C in Name.Length + 1 .. NL.Name_Characters loop
                     Name.Text (C) := ' ';
                  end loop;
                  R.Count := R.Count + 1;
                  R.Interfaces (R.Count) :=
                    (Name      => Name,
                     Kind      => Item (I).Kind,
                     Condition => Item (I).Condition,
                     Setting   => (case Item (I).Setting.Kind is
                                     when NS.Automatic => NMR.Automatic,
                                     when NS.Static => NMR.Static,
                                     when NS.Disabled => NMR.Disabled),
                     Settings  => Item (I).Applied,
                     MAC       => Item (I).MAC,
                     DHCP      => Phase_Of (Item (I).all),
                     Applies   => Item (I).Applies);
               end;
            end if;
         end if;
      end loop;
      return R;
   end Current_Report;

   procedure Answer_Watchers is
      Have : Boolean := False;
      R : NMR.Report;
   begin
      for W of Watchers loop
         if W.Present and then W.Seen /= Report_Generation then
            if not Have then
               R := Current_Report;
               Have := True;
            end if;
            declare
               use type MA.Outcome, System.Address;
               Address : System.Address := System.Null_Address;
               Acquired : Boolean := False;
               Ignore : Unsigned_64;
               M : Message := NULL_MESSAGE;
            begin
               if MO.Valid (W.Page_Mem)
                 and then MO.Page_Count_Of (W.Page_Mem) * Page_Bytes >= NMC.Page_Bytes
                 and then MO.Map (W.Page_Mem, Writable => True, Address => Address) = MA.Done
                 and then Address /= System.Null_Address
               then
                  Acquired := True;
               end if;
               if Acquired and then NMR.Normal (R) then
                  declare
                     Page : NMR.Words with Import, Volatile, Address => Address;
                  begin
                     Page := NMR.Encode (R);
                  end;
                  CuBit.Memory_Loans.Close_Mapped (W.Page_Mem);
                  M.tag := (label => KA.Reply_OK, length => 1, protocol => 0, ipc => <>, reserved => 0);
                  M.words (0) := Unsigned_64 (Report_Generation);
               else
                  CuBit.Memory_Loans.Close_Mapped (W.Page_Mem);
                  M.tag := (label => KA.Reply_Error, length => 1, protocol => 0, ipc => <>, reserved => 0);
                  M.words (0) := Unsigned_64 (NMC.Refusal'Enum_Rep (NMC.Malformed));
               end if;
               Ignore := replyCap (W.Handle, M);
               W := (others => <>);
            end;
         end if;
      end loop;
      Ring_Waker_Watchers;
   end Answer_Watchers;

   procedure Answer_Client (To : Process_ID; OK : Boolean; Why : NMC.Refusal := NMC.Malformed) is
      Ignore : Unsigned_64;
   begin
      Ignore := reply (To, (tag => (label => (if OK then KA.Reply_OK else KA.Reply_Error), length => 1,
                                    protocol => 0, ipc => <>, reserved => 0),
                            authorityTag => 0,
                            words => [(if OK then 0 else Unsigned_64 (NMC.Refusal'Enum_Rep (Why))), 0, 0, 0], senderDomain => <>));
   end Answer_Client;

   procedure Park_Watch (From : Process_ID; Msg : Message) is
      package HIPC renames CuBit.Handles.IPC;
      package N renames CuBit.Handles.Notifications;
      Taken : constant HIPC.Received_Handles := HIPC.Take_Offered (From, 2);
      Has_Waker : Boolean := False;
      Mem_Carried : HIPC.Carried;
      Has_Mem : Boolean := False;
      Ignore_Close : Boolean;
      Ignore_C : HIPC.Close_Result;
      pragma Unreferenced (Ignore_Close, Ignore_C);
   begin
      for K in 1 .. Taken.Count loop
         declare
            Carried : constant HIPC.Carried := HIPC.Carried_At (Taken, K);
            Accepted : constant HIPC.Accepted_Waker := HIPC.Accept_Waker (Carried);
         begin
            if Accepted.OK and then not Has_Waker then
               Has_Waker := True;
               declare
                  Free : Natural := 0;
               begin
                  for I in Waker_Watchers'Range loop
                     if Waker_Watchers (I).Present and then Waker_Watchers (I).Client = From then
                        if N.Valid (Waker_Watchers (I).Waker) then
                           Ignore_Close := N.Close (Waker_Watchers (I).Waker);
                        end if;
                        Waker_Watchers (I).Waker := Accepted.Value;
                        Free := I;
                        exit;
                     elsif not Waker_Watchers (I).Present and then Free = 0 then
                        Free := I;
                     end if;
                  end loop;
                  if Free /= 0 and then not Waker_Watchers (Free).Present then
                     Waker_Watchers (Free) := (Present => True, Client => From, Waker => Accepted.Value);
                  elsif Free = 0 then
                     Ignore_Close := N.Close (Accepted.Value);
                  end if;
               end;
            elsif not Has_Mem then
               Mem_Carried := Carried;
               Has_Mem := True;
            else
               Ignore_C := HIPC.Close (Carried);
            end if;
         end;
      end loop;
      if Msg.words (1) > Unsigned_64 (Unsigned_32'Last) or else not Has_Mem then
         if Has_Mem then
            Ignore_C := HIPC.Close (Mem_Carried);
         end if;
         Answer_Client (From, False, NMC.Malformed);
         return;
      end if;
      if Has_Waker then
         declare
            Seen : constant Unsigned_32 := Unsigned_32 (Msg.words (1));
            Page_Mem : MO.Memory := MO.No_Memory;
            Address : System.Address;
            Mapped_Bytes : Unsigned_64;
            Acquired : Boolean;
            R : NMR.Report;
            M : Message := NULL_MESSAGE;
            Ignore : Unsigned_64;
         begin
            if Seen = Report_Generation then
               Ignore_C := HIPC.Close (Mem_Carried);
               M.tag := (label => KA.Reply_OK, length => 1, protocol => 0, ipc => <>, reserved => 0);
               M.words (0) := Unsigned_64 (Report_Generation);
               Ignore := reply (From, M);
               return;
            end if;
            R := Current_Report;
            CuBit.Memory_Loans.Map_Carried
              (Mem_Carried, NMC.Page_Bytes, Writable => True, Mem => Page_Mem,
               Base => Address, Mapped_Bytes => Mapped_Bytes, OK => Acquired);
            if Acquired and then NMR.Normal (R) then
               declare
                  Page : NMR.Words with Import, Volatile, Address => Address;
               begin
                  Page := NMR.Encode (R);
               end;
               CuBit.Memory_Loans.Close_Mapped (Page_Mem);
               M.tag := (label => KA.Reply_OK, length => 1, protocol => 0, ipc => <>, reserved => 0);
               M.words (0) := Unsigned_64 (Report_Generation);
               Ignore := reply (From, M);
            else
               CuBit.Memory_Loans.Close_Mapped (Page_Mem);
               Answer_Client (From, False, NMC.Malformed);
            end if;
         end;
         return;
      end if;
      declare
         AM : constant HIPC.Accepted_Memory := HIPC.Accept_Memory (Mem_Carried);
      begin
         if not AM.OK then
            Ignore_C := HIPC.Close (Mem_Carried);
            Answer_Client (From, False, NMC.Malformed);
            return;
         end if;
         for W of Watchers loop
            if not W.Present then
               declare
                  Saved : constant CuBit.Handles.IPC.Saved_Reply := CuBit.Handles.IPC.Save_Reply;
               begin
                  if not Saved.Saved then
                     Ignore_Close := MO.Close (AM.Value);
                     Answer_Client (From, False, NMC.Busy);
                     return;
                  end if;
                  W := (Present => True, Handle => Saved.Handle, Client => From,
                        Page_Mem => AM.Value,
                        Seen => Unsigned_32 (Msg.words (1)));
               end;
               Answer_Watchers;
               return;
            end if;
         end loop;
         Ignore_Close := MO.Close (AM.Value);
         Answer_Client (From, False, NMC.Busy);
      end;
   end Park_Watch;

   --  Put Setting in force on R: the old policy's configuration (and DHCP
   --  client) goes, the new one's comes.
   procedure Reapply (R : in out Interface_Record; Setting : NS.Interface_Setting) is
   begin
      case R.Setting.Kind is
         when NS.Automatic =>
            if D.Valid (R.Client) then
               D.Link_Down (R.Client);
            end if;
            Configure (R, (others => <>));
         when NS.Static =>
            Configure (R, (others => <>));
         when NS.Disabled =>
            null;
      end case;
      R.Setting := Setting;
      R.Applies := (if R.Applies = NMR.Apply_Count'Last then 0 else R.Applies + 1);
      Say ("netmgr: " & Name_Of (R) & " policy " &
           (case Setting.Kind is when NS.Automatic => "automatic (DHCP, SLAAC)",
                                 when NS.Static => "static",
                                 when NS.Disabled => "disabled") & " (applied by a client)");
      case Setting.Kind is
         when NS.Static =>
            Configure (R, Setting.Settings);
            Apply_DNS;
         when NS.Automatic =>
            if not R.Opened then
               R.Client := D.Create (R.MAC);
               Open_DHCP (R);
            end if;
            if R.Opened and then R.Condition = NL.Up and then D.Valid (R.Client) then
               declare
                  A : D.Action;
                  Out_Bytes : D.Bytes with Import, Address => Outgoing (R);
               begin
                  D.Link_Up (R.Client, CuBit.Monotonic.Milliseconds, Random32, Out_Bytes, A);
                  Act (R, A);
               end;
            end if;
         when NS.Disabled =>
            null;
      end case;
      Advance;
   end Reapply;

   procedure Apply_Request (From : Process_ID; Msg : Message) is
      Lengths : constant NMC.Decoded_Lengths := NMC.Decode_Lengths (Msg.words (1));
      Page_Mem : MO.Memory := MO.No_Memory;
      Address : System.Address;
      Mapped_Bytes : Unsigned_64;
      Acquired : Boolean;
   begin
      if not Lengths.Valid then
         Answer_Client (From, False, NMC.Malformed);
         return;
      end if;
      CuBit.Memory_Loans.Map_Offered
        (From, NMC.Page_Bytes, Writable => False, Mem => Page_Mem,
         Base => Address, Mapped_Bytes => Mapped_Bytes, OK => Acquired);
      if not Acquired then
         Answer_Client (From, False, NMC.Malformed);
         return;
      end if;
      declare
         Page : String (1 .. NMC.Page_Bytes) with Import, Volatile, Address => Address;
         Name : constant String := Page (1 .. Lengths.Name);
         Source : constant String := Page (Lengths.Name + 1 .. Lengths.Name + Lengths.Source);
         Setting : NS.Interface_Setting;
         Decoded : Boolean;
         Index : Natural := 0;
      begin
         CuBit.Memory_Loans.Close_Mapped (Page_Mem);
         for I in 1 .. Capacity loop
            if Item (I).State = Live and then Name_Of (Item (I).all) = Name then
               Index := I;
            end if;
         end loop;
         if Index = 0 then
            Answer_Client (From, False, NMC.Unknown_Interface);
            return;
         end if;
         NS.Decode (Source, Setting, Decoded);
         if not Decoded then
            Say ("netmgr: " & Name & ": a client's setting did not decode", Warn => True);
            Answer_Client (From, False, NMC.Invalid_Setting);
            return;
         end if;
         Reapply (Item (Index).all, Setting);
         Answer_Client (From, True);
      end;
   end Apply_Request;

   procedure DNS_Request (From : Process_ID; Msg : Message) is
   begin
      if Msg.words (0) > Unsigned_64 (Unsigned_32'Last)
        or else Msg.words (1) > Unsigned_64 (Unsigned_32'Last)
        or else Msg.words (2) > Unsigned_64 (NMC.DNS_Choice'Enum_Rep (NMC.DNS_Choice'Last))
      then
         Answer_Client (From, False, NMC.Malformed);
         return;
      end if;
      if Msg.words (2) = Unsigned_64 (NMC.DNS_Choice'Enum_Rep (NMC.Use_These)) then
         if Msg.words (0) = Unsigned_64 (NM.No_IPv4) then
            Answer_Client (From, False, NMC.Invalid_Setting);
            return;
         end if;
         Override_Set := True;
         Override_DNS_1 := NM.IPv4_Word (Msg.words (0));
         Override_DNS_2 := NM.IPv4_Word (Msg.words (1));
      else
         Override_Set := False;
      end if;
      Apply_DNS;
      Advance;
      Answer_Client (From, True);
   end DNS_Request;

   procedure Client_Request (From : Process_ID; Msg : Message) is
   begin
      if not NMC.Is_Operation (Msg.tag.label)
        or else Natural (Msg.tag.length) /= NMC.Request_Words (NMC.Operation_Of (Msg.tag.label))
      then
         Answer_Client (From, False, NMC.Malformed);
         return;
      end if;
      case NMC.Operation_Of (Msg.tag.label) is
         when NMC.Watch   => Park_Watch (From, Msg);
         when NMC.Apply   => Apply_Request (From, Msg);
         when NMC.Set_DNS => DNS_Request (From, Msg);
      end case;
   end Client_Request;

   procedure Retire_Pages is
   begin
      null;
   end Retire_Pages;

   ---------------------------------------------------------------------------
   --  The event loop
   ---------------------------------------------------------------------------
   Seen : Unsigned_32 := 0;
   Watch_Waker_Sent : Boolean := False;
   --  netstack refused the watch (or went away): asking again would only
   --  be refused again.
   Watch_Ended : Boolean := False;

   procedure Drain_Watch is
      package HIPC renames CuBit.Handles.IPC;
      package N renames CuBit.Handles.Notifications;
      use type N.ABI.Outcome;
   begin
      if Watch_Ended or else not Startup.Netstack.Present then
         return;
      end if;
      loop
         declare
            M : Message := Request (NM.Watch, [Unsigned_64 (Seen), 1, 0, 0]);
            Tag : MessageTag;
         begin
            if not Watch_Waker_Sent then
               declare
                  Waker : N.Waker := N.No_Waker;
                  Out_Status : constant N.ABI.Outcome :=
                    N.Mint_Thread_Waker (Badge => 1, Grant => False, Result => Waker);
                  Result : HIPC.Call_Result;
                  Ignore_Close : Boolean;
               begin
                  if Out_Status = N.ABI.Ok then
                     Result := HIPC.Call_With
                       (Netstack, M, Deadline_After (Call_Deadline_MS),
                        [1 => HIPC.Moved (Waker)], Capacity => 0);
                     if not Result.Sent_Taken then
                        Ignore_Close := N.Close (Waker);
                     end if;
                     if Result.Answered then
                        Tag := Result.Tag;
                        Watch_Waker_Sent := True;
                     else
                        Tag := NULL_TAG;
                     end if;
                  else
                     Tag := capCall (Netstack, M, Deadline_After (Call_Deadline_MS));
                  end if;
               end;
            else
               Tag := capCall (Netstack, M, Deadline_After (Call_Deadline_MS));
            end if;
            if Tag.label /= KA.Reply_OK then
               Say ("netmgr: interface watch refused");
               Watch_Ended := True;
               return;
            end if;
            exit when Tag.length = 0;
            declare
               W : constant NM.Words4 := [M.words (0), M.words (1), M.words (2), M.words (3)];
               E : constant NM.Decoded_Event := NM.Decode_Event (W);
            begin
               if not E.Valid then
                  return;
               end if;
               case E.Item.Event is
                  when NM.Attached | NM.Changed =>
                     Reported (E.Item.Handle, E.Item.Condition, E.Item.Ups, Ups_Known => True,
                               Reason => E.Item.Reason, Generation => E.Item.Generation);
                  when NM.Detached =>
                     Detached (E.Item.Handle);
               end case;
               Seen := E.Item.Sequence;
            end;
         end;
      end loop;
   end Drain_Watch;

   procedure Drain_DHCP is
      use type D.Phase;
   begin
      if not Startup.Netstack.Present then
         return;
      end if;
      for I in 1 .. Capacity loop
         if Item (I).State = Live and then Item (I).Opened then
            declare
               R : Interface_Record renames Item (I).all;
               M : Message := Request (NM.DHCP_Await, [NL.Handle_Word (R.Handle), 1, 0, 0]);
               A : D.Action;
               In_Bytes : D.Bytes with Import, Address => Incoming (R);
               Out_Bytes : D.Bytes with Import, Address => Outgoing (R);
            begin
               if Call (M) and then M.words (0) in 1 .. Unsigned_64 (NM.Maximum_Message) then
                  declare
                     Before : constant D.Phase := R.Client.Current;
                  begin
                     D.Receive (R.Client, CuBit.Monotonic.Milliseconds, In_Bytes, Natural (M.words (0)),
                                Out_Bytes, A);
                     if Before in D.Requesting | D.Rebooting | D.Renewing | D.Rebinding
                       and then R.Client.Current = D.Selecting
                     then
                        Say ("netmgr: " & Name_Of (R) & " DHCP NAK");
                     end if;
                  end;
                  Act (R, A);
               end if;
            end;
         end if;
      end loop;
   end Drain_DHCP;


   --  The earliest DHCP timer.
   function Next_Deadline return Unsigned_64 is
      Earliest : Unsigned_64 := Unsigned_64'Last;
   begin
      for I in 1 .. Capacity loop
         if Item (I).State = Live and then Item (I).Setting.Kind = NS.Automatic then
            Earliest := Unsigned_64'Min (Earliest, D.Next_Deadline (Item (I).Client));
         end if;
      end loop;
      return Earliest;
   end Next_Deadline;

   procedure Run_Timers is
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      for I in 1 .. Capacity loop
         if Item (I).State = Live and then Item (I).Setting.Kind = NS.Automatic
           and then Item (I).Opened and then D.Next_Deadline (Item (I).Client) <= Now
         then
            declare
               R : Interface_Record renames Item (I).all;
               A : D.Action;
               Out_Bytes : D.Bytes with Import, Address => Outgoing (R);
            begin
               D.Tick (R.Client, Now, Random32, Out_Bytes, A);
               Act (R, A);
            end;
         end if;
      end loop;
   end Run_Timers;

   --  The interfaces netstack has now.
   procedure Enumerate is
      Previous : Unsigned_64 := 0;
   begin
      loop
         declare
            M : Message := Request (NM.Interface_Next, [Previous, 0, 0, 0]);
         begin
            exit when not Call (M) or else not NL.Valid_Handle_Word (M.words (0))
              or else M.words (0) = Previous;
            Previous := M.words (0);
            declare
               D_M : Message := Request (NM.Interface_Detail, [Previous, 0, 0, 0]);
            begin
               if Call (D_M) then
                  declare
                     S : constant NM.Decoded_Summary :=
                       NM.Decode_Summary ([D_M.words (0), D_M.words (1), D_M.words (2), D_M.words (3)]);
                  begin
                     if S.Valid then
                        Reported (NL.Handle_Of (Previous), S.Item.Condition);
                     end if;
                  end;
               end if;
            end;
         end;
      end loop;
   end Enumerate;

   --  A DNS setting as an IPv4 word (No_IPv4 when absent, refused or not IPv4).
   generic
      with package Setting is new CuBit.Settings.Readable (<>);
      with function Address_Of (Item : Setting.Value) return CuBit.Net_Address.Address;
   function DNS_Word return NM.IPv4_Word;
   function DNS_Word return NM.IPv4_Word is
      Stored : constant Setting.Reading := Setting.Read;
   begin
      if Stored.Kind /= Present then
         if Stored.Kind /= Absent then
            Say ("netmgr: " & Setting.Setting_Key & " " & CuBit.Settings.Outcome'Image (Stored.Kind));
         end if;
         return NM.No_IPv4;
      end if;
      if not CuBit.Net_Address.Is_Mapped (Address_Of (Stored.Item)) then
         Say ("netmgr: " & Setting.Setting_Key & " is not an IPv4 address; IPv6 DNS is not configured yet");
         return NM.No_IPv4;
      end if;
      return NM.Word_Of (Address_Of (Stored.Item));
   end DNS_Word;
   function Same (Item : CuBit.Net_Address.Address) return CuBit.Net_Address.Address is (Item);
   function Primary_DNS is new DNS_Word (Startup.Settings.Net_Dns_Primary, Same);
   function Secondary_DNS is new DNS_Word (Startup.Settings.Net_Dns_Secondary, Same);

   Ignore : Unsigned_64;
begin
   --  ABI-002: its lines into its logstore ring, never the kernel console;
   --  queued until devmgr introduces logstore (CuBit.Late_Introduction).
   CuBit.Console_Route.Route_Named ("logstore");
   --  Stop (devmgr's, at shutdown): nothing to finish; the runtime ends
   --  the process when a receive returns it (CuBit.Messages).
   CuBit.Messages.Exit_On_Stop;
   CuBit.Handles.IPC.Accept_Handles (4);
   Say ("netmgr: starting");
   Ignore := registerDriver (DRIVER_NETMGR, Startup.Registration);

   Settings_DNS_1 := Primary_DNS;
   Settings_DNS_2 := Secondary_DNS;

   declare
      Ready : Message := (tag => (label => Ready_Label, length => 0, protocol => 0, ipc => <>, reserved => 0),
                          authorityTag => 0, words => [others => 0], senderDomain => <>);
   begin
      Ignore := Unsigned_64 (capCall (Startup.Ready, Ready, Wait_Forever).label);
      Say ("netmgr: signaled ready");
   end;

   if Startup.Netstack.Present then
      Apply_DNS;
      Enumerate;
      Drain_Watch;
      Drain_DHCP;
   else
      Say ("netmgr: no netstack");
   end if;

   loop
      declare
         Activity : constant Activity_Result := Wait_For_Activity_Until (Next_Deadline);
         Sender : Process_ID;
         Request_Message : Message;
         Found : Boolean;
      begin
         exit when Activity = Unavailable;
         --  Kernel notices (a Stop among them) are read, not left to wake
         --  the wait again at once.
         CuBit.Process_Events.Serve_Defaults;
         Drain_Watch;
         Drain_DHCP;
         loop
            Poll_Service_Request (Sender, Request_Message, Found);
            exit when not Found;
            Client_Request (Sender, Request_Message);
         end loop;
         Run_Timers;
         Retire_Pages;
         Answer_Watchers;
      end;
   end loop;
   Say ("netmgr: activity wait unavailable");
end main;
