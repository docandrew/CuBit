with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Network_Authority; use CuBit.Network_Authority;
with Network_Grants;
with CuBit.Launch_Policy;
with UDP_Tests;

with CuBit.Process_IDs;
with CuBit.Net_Address; use CuBit.Net_Address;
with CuBit.Network_Sections;
procedure Main is
   function V4 (IPv4 : Unsigned_32) return CuBit.Net_Address.Address renames Mapped;
   Any : constant CuBit.Net_Address.Address := Unspecified;
   use type CuBit.Process_IDs.Process_ID;
   function PID (Word : Interfaces.Unsigned_64) return CuBit.Process_IDs.Process_ID
     renames CuBit.Process_IDs.From_Word;
   Narrow : constant Scope := (Connect_TCP, V4 (16#0A00_0200#), 120, 80, 443, False, 4);
   Listener : constant Scope := (Listen_TCP, V4 (16#0A00_020F#), 128, 8080, 8080, False, 4);
   --  A LAN endpoint whose address DHCP chooses (ccl-remote): any address
   --  this machine holds, one port.
   LAN_Listener : constant Scope := (Listen_TCP, Any, 0, 8445, 8445, False, 8);
   Decoded : Scope;
   Success : Boolean;
   Grants : Network_Grants.Table;
   Tag, Other_Tag, New_Tag : Unsigned_64;
   Full : Unsigned_64;
   Capacity : constant Network_Grants.Reservation :=
     Network_Grants.Reservation'Last;
begin
   declare
      package Policy renames CuBit.Launch_Policy;
      use type Policy.Network_Approval;
   begin
      --  No program name carries a network approval (CAP-011): only a
      --  plan entry's (network approve-declared) does.
      pragma Assert (not Policy.Allows (Policy.No_Network, Broad_Outbound_TCP));
      pragma Assert (Policy.Allows (Policy.Declared_Network, Listener));
   end;
   pragma Assert (not Valid (Denied_Scope));
   pragma Assert (Valid (Broad_Outbound_TCP));
   pragma Assert (Valid (Narrow) and Valid (Listener));
   pragma Assert (Allows (Narrow, Connect_TCP, V4 (16#0A00_0201#), 80));
   pragma Assert (Allows (Narrow, Connect_TCP, V4 (16#0A00_02FF#), 443));
   pragma Assert (not Allows (Narrow, Connect_TCP, V4 (16#0A00_0301#), 80));
   pragma Assert (not Allows (Narrow, Connect_TCP, V4 (16#0A00_0201#), 79));
   pragma Assert (not Allows (Narrow, Connect_TCP, V4 (16#0A00_0201#), 444));
   pragma Assert (not Allows (Narrow, Listen_TCP, V4 (16#0A00_0201#), 80));
   pragma Assert (not Allows (Broad_Outbound_TCP, Connect_TCP, V4 (16#0101_0101#), 0));
   pragma Assert (Allows (Listener, Listen_TCP, V4 (16#0A00_020F#), 8080));
   pragma Assert (not Allows (Listener, Listen_TCP, V4 (16#0A00_0210#), 8080));
   pragma Assert (not Allows (Listener, Listen_TCP, V4 (16#0A00_020F#), 8081));
   pragma Assert (Includes (Broad_Outbound_TCP, Narrow));
   pragma Assert (not Includes (Narrow, Broad_Outbound_TCP));
   pragma Assert (not Includes (Broad_Outbound_TCP, Listener));
   pragma Assert (Valid (LAN_Listener));
   pragma Assert (Allows (LAN_Listener, Listen_TCP, V4 (16#C0A8_0117#), 8445));
   pragma Assert (not Allows (LAN_Listener, Listen_TCP, V4 (16#C0A8_0117#), 8446));
   pragma Assert (not Allows (LAN_Listener, Connect_TCP, V4 (16#C0A8_0117#), 8445));
   pragma Assert (not Valid ((LAN_Listener with delta Last_Port => 8446)));
   pragma Assert (not Valid ((LAN_Listener with delta Resolve_Names => True)));
   pragma Assert (Valid ((LAN_Listener with delta Network => V4 (16#C0A8_0100#), Prefix => 120)));
   pragma Assert (not Valid ((LAN_Listener with delta Network => V4 (16#E000_0000#), Prefix => 104)));
   pragma Assert (CuBit.Launch_Policy.Allows (CuBit.Launch_Policy.Declared_Network, LAN_Listener));
   pragma Assert (not Includes (Listener, LAN_Listener));
   for Prefix in CuBit.Network_Authority.Prefix_Length loop
      declare
         S : constant Scope := (Connect_TCP, Any, Prefix, 1, 65535, False, 4);
      begin
         Decode (0, 0, Descriptor (S), Decoded, Success);
         pragma Assert (Success and Decoded = S);
      end;
   end loop;
   Decode (Word (Narrow.Network, 0), Word (Narrow.Network, 1), Descriptor (Narrow), Decoded, Success);
   pragma Assert (Success and Decoded = Narrow);
   Decode (Word (V4 (16#0A00_0201#), 0), Word (V4 (16#0A00_0201#), 1), Descriptor (Narrow),
           Decoded, Success);
   pragma Assert (not Success); -- host bits in network prefix
   Decode (0, 0, Shift_Left (Unsigned_64'(1), 63), Decoded, Success);
   pragma Assert (not Success); -- no action
   Decode (0, 0, Descriptor (Narrow) and not Shift_Left (Unsigned_64'(2 ** Connection_Bits - 1), 49),
           Decoded, Success);
   pragma Assert (not Success); -- no connections declared
   Decode (Word (Narrow.Network, 0), Word (Narrow.Network, 1),
           Descriptor ((Narrow with delta Connections => Connection_Count'Last)),
           Decoded, Success);
   pragma Assert (Success and Decoded.Connections = Connection_Count'Last);
   pragma Assert (Includes (Narrow, (Narrow with delta Connections => 1)));
   pragma Assert (not Includes (Narrow, (Narrow with delta Connections => 5)));
   --  A bit set past the prefix anywhere in the 128 bits.
   --  Byte 15 (the top byte of word 1) lies past a /120; under ::/0 any
   --  bit at all does.
   Decode (Word (Narrow.Network, 0), Word (Narrow.Network, 1) or Shift_Left (1, 56),
           Descriptor (Narrow), Decoded, Success);
   pragma Assert (not Success);
   Decode (1, 0, Descriptor (Broad_Outbound_TCP), Decoded, Success);
   pragma Assert (not Success);
   for Invalid_Prefix in 129 .. 255 loop
      Decode (0, 0, Descriptor (Broad_Outbound_TCP) or
              Shift_Left (Unsigned_64 (Invalid_Prefix), 32), Decoded, Success);
      pragma Assert (not Success);
   end loop;
   --  One address type: IPv6 and mapped IPv4 under one 128-bit match.
   declare
      Doc : constant CuBit.Net_Address.Address :=
        [16#20#, 16#01#, 16#0D#, 16#B8#, others => 0];     --  2001:db8::/32
      Host : constant CuBit.Net_Address.Address := (Doc with delta 15 => 1);
      Doc_UDP : constant Scope := (Connect_UDP, Doc, 32, 53, 53, False, 2);
      All_IPv4 : constant Scope := (Connect_UDP, IPv4_Any, 96, 53, 53, False, 2);
      Everything : constant Scope := (Connect_UDP, Any, 0, 53, 53, False, 2);
   begin
      pragma Assert (Valid (Doc_UDP) and Valid (All_IPv4) and Valid (Everything));
      pragma Assert (Allows (Doc_UDP, Connect_UDP, Host, 53));
      pragma Assert (not Allows (Doc_UDP, Connect_UDP, V4 (16#0A00_0203#), 53));
      pragma Assert (Allows (All_IPv4, Connect_UDP, V4 (16#0A00_0203#), 53));
      pragma Assert (not Allows (All_IPv4, Connect_UDP, Host, 53));
      pragma Assert (Allows (Everything, Connect_UDP, Host, 53));
      pragma Assert (Allows (Everything, Connect_UDP, V4 (16#0A00_0203#), 53));
      pragma Assert (Includes (Everything, Doc_UDP) and Includes (Everything, All_IPv4));
      pragma Assert (not Includes (All_IPv4, Doc_UDP) and not Includes (Doc_UDP, All_IPv4));
      pragma Assert (not Valid ((Doc_UDP with delta Network => Host)));   --  host bits
      Decode (Word (Doc, 0), Word (Doc, 1), Descriptor (Doc_UDP), Decoded, Success);
      pragma Assert (Success and Decoded = Doc_UDP);
      pragma Assert (From_Words (Word (Host, 0), Word (Host, 1)) = Host);
      pragma Assert (Word (Doc, 0) = 16#B80D_0120#);
      --  Listeners: ::/0, every IPv4 address, or a unicast network; never a
      --  multicast one or :: with a prefix.
      pragma Assert (Valid ((Listener with delta Network => Any, Prefix => 0)));
      pragma Assert (Valid ((Listener with delta Network => IPv4_Any, Prefix => 96)));
      pragma Assert (Valid ((Listener with delta Network => Doc, Prefix => 32)));
      pragma Assert (not Valid ((Listener with delta Network => [16#FF#, 16#02#, others => 0],
                                                    Prefix => 16)));
      pragma Assert (not Valid ((Listener with delta Network => Any, Prefix => 8)));
   end;
   --  .cubit.network: what Encode writes, Decode reads back; anything
   --  else is refused with nothing decoded.
   declare
      package NS renames CuBit.Network_Sections;
      use type NS.Decode_Status;
      Doc : constant CuBit.Net_Address.Address := [16#20#, 16#01#, 16#0D#, 16#B8#, others => 0];
      List : NS.Network_List := [others => Any];
      Back : NS.Network_List;
      Bytes : NS.Section_Bytes;
      Length : NS.Section_Length;
      Count : NS.Network_Count;
      Status : NS.Decode_Status;
   begin
      for N in 0 .. NS.Maximum_Networks loop
         for I in 1 .. N loop
            List (I) := (if I mod 2 = 0 then Doc else V4 (16#0A00_0200# + Unsigned_32 (I)));
         end loop;
         NS.Encode (List, N, Bytes, Length);
         pragma Assert (Length = NS.Header_Bytes + N * NS.Entry_Bytes);
         NS.Decode (Bytes (1 .. Length), Back, Count, Status);
         pragma Assert (Status = NS.Decoded and Count = N);
         pragma Assert (for all I in 1 .. N => Back (I) = List (I));
         if N > 0 then
            NS.Decode (Bytes (1 .. Length - 1), Back, Count, Status);
            pragma Assert (Status = NS.Bad_Length and Count = 0);
         end if;
      end loop;
      NS.Encode (List, 2, Bytes, Length);
      NS.Decode (Bytes (1 .. 7), Back, Count, Status);
      pragma Assert (Status = NS.Too_Short and Count = 0);
      declare
         Wrong : NS.Section_Bytes := Bytes;
      begin
         Wrong (1) := Wrong (1) xor 1;
         NS.Decode (Wrong (1 .. Length), Back, Count, Status);
         pragma Assert (Status = NS.Bad_Magic);
         Wrong := Bytes;
         Wrong (1 + NS.Version_At) := 2;
         NS.Decode (Wrong (1 .. Length), Back, Count, Status);
         pragma Assert (Status = NS.Bad_Version);
         Wrong := Bytes;
         Wrong (1 + NS.Count_At) := NS.Maximum_Networks + 1;
         NS.Decode (Wrong (1 .. Length), Back, Count, Status);
         pragma Assert (Status = NS.Too_Many and Count = 0);
         Wrong := Bytes;
         Wrong (1 + NS.Count_At) := 3;
         NS.Decode (Wrong (1 .. Length), Back, Count, Status);
         pragma Assert (Status = NS.Bad_Length and Count = 0);
      end;
   end;
   pragma Assert (not Network_Grants.Owned (Grants, PID (42), 0));
   Network_Grants.Install (Grants, PID (0), Narrow, Capacity, Tag, Success);
   pragma Assert (not Success and Tag = 0);
   Network_Grants.Install (Grants, PID (42), Denied_Scope, Capacity, Tag, Success);
   pragma Assert (not Success and Tag = 0);
   Network_Grants.Install (Grants, PID (42), Narrow, Capacity, Tag, Success);
   pragma Assert (Success and Tag >= First_Grant_Tag);
   pragma Assert (Network_Grants.Allows (Grants, PID (42), Tag, Connect_TCP, V4 (16#0A00_0202#), 443));
   pragma Assert (not Network_Grants.Allows (Grants, PID (43), Tag, Connect_TCP, V4 (16#0A00_0202#), 443));
   pragma Assert (not Network_Grants.May_Resolve (Grants, PID (42), Tag));
   Network_Grants.Install (Grants, PID (43), Broad_Outbound_TCP, Capacity, Other_Tag, Success);
   pragma Assert (Success and Other_Tag /= Tag);
   pragma Assert (Network_Grants.May_Resolve (Grants, PID (43), Other_Tag));
   pragma Assert (not Network_Grants.May_Resolve (Grants, PID (42), Other_Tag));
   Network_Grants.Release (Grants, PID (43), Tag);
   pragma Assert (Network_Grants.Owned (Grants, PID (42), Tag));
   Network_Grants.Release (Grants, PID (42), Tag);
   pragma Assert (not Network_Grants.Owned (Grants, PID (42), Tag));
   Network_Grants.Install (Grants, PID (42), Listener, Capacity, New_Tag, Success);
   pragma Assert (Success and New_Tag /= Tag);
   pragma Assert (not Network_Grants.Owned (Grants, PID (42), Tag));
   for I in 3 .. Network_Grants.Maximum_Grants loop
      Network_Grants.Install (Grants, PID (42), Narrow, Capacity, New_Tag, Success);
      pragma Assert (Success);
   end loop;
   Network_Grants.Install (Grants, PID (42), Narrow, Capacity, New_Tag, Success);
   pragma Assert (not Success and New_Tag = 0);
   --  Reservations: declared channels are reserved at install, never
   --  overcommitted, and charged one per open channel.
   declare
      Small : Network_Grants.Table;
      First_Tag, Second_Tag, Third_Tag : Unsigned_64;
      Ten : constant Network_Grants.Reservation := 10;
   begin
      Network_Grants.Install (Small, PID (42), Narrow, Ten, First_Tag, Success);
      pragma Assert (Success and Network_Grants.Reserved (Small) = 4);
      Network_Grants.Install (Small, PID (43), Narrow, Ten, Second_Tag, Success);
      pragma Assert (Success and Network_Grants.Reserved (Small) = 8);
      Network_Grants.Install (Small, PID (44), Narrow, Ten, Third_Tag, Success);
      pragma Assert (not Success and Third_Tag = 0); -- 12 > 10
      Network_Grants.Install (Small, PID (44), (Narrow with delta Connections => 2), Ten, Third_Tag, Success);
      pragma Assert (Success and Network_Grants.Reserved (Small) = 10);
      for I in 1 .. 4 loop
         Network_Grants.Charge (Small, PID (42), First_Tag, Success, Full);
         pragma Assert (Success);
      end loop;
      Network_Grants.Charge (Small, PID (42), First_Tag, Success, Full);
      pragma Assert (not Success); -- all four declared channels open
      Network_Grants.Charge (Small, PID (43), First_Tag, Success, Full);
      pragma Assert (not Success); -- another owner's grant
      pragma Assert (Network_Grants.In_Use (Small, Second_Tag) = 0);
      Network_Grants.Refund (Small, First_Tag);
      pragma Assert (Network_Grants.In_Use (Small, First_Tag) = 3);
      Network_Grants.Charge (Small, PID (42), First_Tag, Success, Full);
      pragma Assert (Success and Network_Grants.In_Use (Small, First_Tag) = 4);
      Network_Grants.Release (Small, PID (43), Second_Tag);
      pragma Assert (Network_Grants.Reserved (Small) = 6);
      Network_Grants.Install (Small, PID (45), Narrow, Ten, Second_Tag, Success);
      pragma Assert (Success and Network_Grants.Reserved (Small) = 10);
      Network_Grants.Charge (Small, PID (42), 0, Success, Full);
      pragma Assert (not Success);
      --  Owner 42 exits: its scope and reservation go, others stay.
      declare
         Released : Network_Grants.Tag_List;
      begin
         Network_Grants.Release_Owner (Small, PID (42), Released);
         pragma Assert (Released (1) = First_Tag);
         pragma Assert (for all I in 2 .. Released'Last => Released (I) = 0);
         pragma Assert (Network_Grants.Reserved (Small) = 6);
         pragma Assert (not Network_Grants.Owned (Small, PID (42), First_Tag));
         pragma Assert (Network_Grants.Owned (Small, PID (44), Third_Tag));
         pragma Assert (Network_Grants.In_Use (Small, First_Tag) = 0);
         Network_Grants.Charge (Small, PID (42), First_Tag, Success, Full);
         pragma Assert (not Success); -- stale tag after exit
         Network_Grants.Release_Owner (Small, PID (0), Released);
         pragma Assert (for all T of Released => T = 0);
         pragma Assert (Network_Grants.Reserved (Small) = 6);
      end;
   end;
   --  NET-001: a scope passed down a launch chain reserves once, at its
   --  root. Window (root) -> Hub -> several RequestServers, only the
   --  leaves connecting: every leaf may open channels while the chain has
   --  room, the pool holds only the root's reservation, and the whole
   --  chain never exceeds what the root declared.
   declare
      Pool : Network_Grants.Table;
      Eight : constant Network_Grants.Reservation := 8;
      Outbound : constant Scope := (Connect_TCP, Any, 0, 1, 65535, True, 8);
      --  The children declare more than the window: the window bounds them.
      Wide : constant Scope := (Outbound with delta Connections => 32);
      Window, Hub : Unsigned_64;
      Servers : array (1 .. 3) of Unsigned_64;
      Ignored : Network_Grants.Tag_List;
      --  procmgr's two steps: under the launcher's grant, then its network.
      procedure Within
        (Owner : Unsigned_64; Item : Scope; Launcher : Unsigned_64; Parent : Unsigned_64;
         Tag : out Unsigned_64; Success : out Boolean) is
      begin
         Network_Grants.Install_Within (Pool, PID (Owner), Item, PID (Launcher), Parent, Tag, Success);
         pragma Assert (not Network_Grants.Owned (Pool, PID (Owner), Tag));   --  pending
         if Success then
            Network_Grants.Place_Network (Pool, PID (Owner), Tag, Item.Network, Success);
         end if;
      end Within;
   begin
      Network_Grants.Install (Pool, PID (50), Outbound, Eight, Window, Success);
      pragma Assert (Success and Network_Grants.Reserved (Pool) = 8);
      --  A second root cannot fit: the pool is full ...
      Network_Grants.Install (Pool, PID (60), Outbound, Eight, New_Tag, Success);
      pragma Assert (not Success);
      --  ... but the chain below the window reserves nothing more.
      Within (51, Wide, 50, Window, Hub, Success);
      pragma Assert (Success and Network_Grants.Reserved (Pool) = 8);
      for S in Servers'Range loop
         Within (52 + Unsigned_64 (S), Wide, 51, Hub, Servers (S), Success);
         pragma Assert (Success and Network_Grants.Reserved (Pool) = 8);
      end loop;
      --  Only from the launcher that holds the parent grant, and only
      --  within it.
      Within (59, Outbound, 52, Hub, New_Tag, Success);
      pragma Assert (not Success);
      Within (59, (Outbound with delta Action => Connect_UDP), 51, Hub, New_Tag, Success);
      pragma Assert (not Success);
      --  Its network must lie within the launcher's: a narrower one may,
      --  and the grant is unusable until placed.
      declare
         Narrow_Hub, Narrow_Child : Unsigned_64;
         Ten : constant Scope := (Connect_TCP, V4 (16#0A00_0000#), 104, 1, 65535, False, 4);
      begin
         Within (70, Ten, 51, Hub, Narrow_Hub, Success);
         pragma Assert (Success);
         Network_Grants.Install_Within
           (Pool, PID (71), (Ten with delta Prefix => 120), PID (70), Narrow_Hub, Narrow_Child, Success);
         pragma Assert (Success and not Network_Grants.Owned (Pool, PID (71), Narrow_Child));
         Network_Grants.Place_Network (Pool, PID (71), Narrow_Child, V4 (16#0B00_0200#), Success);
         pragma Assert (not Success);   --  11.0.2.0/24 is not within 10.0.0.0/8
         Network_Grants.Place_Network (Pool, PID (71), Narrow_Child, V4 (16#0A00_0201#), Success);
         pragma Assert (not Success);   --  host bits past /24
         Network_Grants.Place_Network (Pool, PID (71), Narrow_Child, V4 (16#0A00_0200#), Success);
         pragma Assert (Success and Network_Grants.Owned (Pool, PID (71), Narrow_Child));
         pragma Assert (Network_Grants.Allows (Pool, PID (71), Narrow_Child, Connect_TCP, V4 (16#0A00_0207#), 80));
         pragma Assert (not Network_Grants.Allows (Pool, PID (71), Narrow_Child, Connect_TCP, V4 (16#0A00_0307#), 80));
         Network_Grants.Release_Owner (Pool, PID (71), Ignored);
         Network_Grants.Release_Owner (Pool, PID (70), Ignored);
         pragma Assert (Network_Grants.Limit (Pool, Narrow_Hub) = 0);
      end;
      --  The three servers share the window's eight channels.
      for Round in 1 .. 8 loop
         Network_Grants.Charge
           (Pool, PID (52 + Unsigned_64 (Round mod 3 + 1)), Servers (Round mod 3 + 1), Success, Full);
         pragma Assert (Success);
      end loop;
      Network_Grants.Charge (Pool, PID (53), Servers (1), Success, Full);
      pragma Assert (not Success and Full = Window);   --  the root is full: named
      pragma Assert (Network_Grants.Subtree_In_Use (Pool, Window) = 8);
      pragma Assert (Network_Grants.Subtree_In_Use (Pool, Hub) = 8);
      pragma Assert (Network_Grants.In_Use (Pool, Hub) = 0);   --  it connects nothing itself
      --  A closed channel frees room for any of them.
      Network_Grants.Refund (Pool, Servers (2));
      pragma Assert (Network_Grants.Subtree_In_Use (Pool, Window) = 7);
      Network_Grants.Charge (Pool, PID (53), Servers (1), Success, Full);
      pragma Assert (Success);
      --  The Hub exits first: retired, it still counts for its servers,
      --  and nobody can use it.
      Network_Grants.Release_Owner (Pool, PID (51), Ignored);
      pragma Assert (not Network_Grants.Owned (Pool, PID (51), Hub));
      pragma Assert (Network_Grants.Subtree_In_Use (Pool, Hub) = 8);
      Network_Grants.Charge (Pool, PID (51), Hub, Success, Full);
      pragma Assert (not Success);
      --  Servers close their channels and exit; the Hub goes with the
      --  last, and the window's count is back to zero.
      for S in Servers'Range loop
         while Network_Grants.In_Use (Pool, Servers (S)) > 0 loop
            Network_Grants.Refund (Pool, Servers (S));
         end loop;
         Network_Grants.Release_Owner (Pool, PID (52 + Unsigned_64 (S)), Ignored);
      end loop;
      pragma Assert (Network_Grants.Limit (Pool, Hub) = 0);   --  gone
      pragma Assert (Network_Grants.Subtree_In_Use (Pool, Window) = 0);
      pragma Assert (Network_Grants.Reserved (Pool) = 8);
      Network_Grants.Release_Owner (Pool, PID (50), Ignored);
      pragma Assert (Network_Grants.Reserved (Pool) = 0);
      --  Depth is bounded: a chain Maximum_Depth deep, and no deeper.
      declare
         Parent : Unsigned_64;
         Child : Unsigned_64;
      begin
         Network_Grants.Install (Pool, PID (100), Outbound, Eight, Parent, Success);
         for D in 1 .. Network_Grants.Maximum_Depth loop
            Within (100 + Unsigned_64 (D), Outbound, 100 + Unsigned_64 (D) - 1, Parent, Child, Success);
            pragma Assert (Success = (D < Network_Grants.Maximum_Depth));
            exit when not Success;
            Parent := Child;
         end loop;
         Network_Grants.Charge (Pool, PID (100 + Network_Grants.Maximum_Depth - 1), Parent, Success, Full);
         pragma Assert (Success and Network_Grants.Subtree_In_Use (Pool, Parent) = 1);
      end;
   end;
   UDP_Tests.Run;
   Ada.Text_IO.Put_Line ("Network authority: scope decoding, CIDR/ports, direction, DNS, owner, stale tags, bounded table, reservations, owner exit, launch chains reserve once (NET-001), 128-bit scopes, .cubit.network PASS");
end Main;
