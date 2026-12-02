pragma Ada_2022;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Network_Authority; use CuBit.Network_Authority;
with CuBit.Launch_Policy;
with Network_Grants;
with UDP_Channels; use UDP_Channels;
with CuBit.Process_IDs;
with CuBit.Net_Address; use CuBit.Net_Address;

package body UDP_Tests is
   function V4 (IPv4 : Unsigned_32) return CuBit.Net_Address.Address renames Mapped;
   Any : constant CuBit.Net_Address.Address := Unspecified;
   use type CuBit.Process_IDs.Process_ID;
   function PID (Word : Interfaces.Unsigned_64) return CuBit.Process_IDs.Process_ID
     renames CuBit.Process_IDs.From_Word;
   procedure Authority is
      NTP : constant Scope := (Connect_UDP, V4 (16#0A00_0202#), 128, 123, 123, False, 4);
      Named : constant Scope := (Connect_UDP, Any, 0, 123, 123, True, 4);
      Decoded : Scope;
      Success : Boolean;
      Grants : Network_Grants.Table;
      Tag, Named_Tag : Unsigned_64;
      Capacity : constant Network_Grants.Reservation := 8;
      package Policy renames CuBit.Launch_Policy;
   begin
      pragma Assert (Valid (NTP) and Valid (Named));
      pragma Assert (Allows (NTP, Connect_UDP, V4 (16#0A00_0202#), 123));
      pragma Assert (not Allows (NTP, Connect_TCP, V4 (16#0A00_0202#), 123));
      pragma Assert (not Allows (NTP, Listen_TCP, V4 (16#0A00_0202#), 123));
      pragma Assert (not Allows (NTP, Connect_UDP, V4 (16#0A00_0203#), 123));
      pragma Assert (not Allows (NTP, Connect_UDP, V4 (16#0A00_0202#), 124));
      pragma Assert (not Allows (Broad_Outbound_TCP, Connect_UDP, V4 (16#0A00_0202#), 123));
      --  A TCP ceiling never contains UDP authority, and the reverse.
      pragma Assert (not Includes (Broad_Outbound_TCP, NTP));
      pragma Assert (not Includes (NTP, (Connect_TCP, V4 (16#0A00_0202#), 128, 123, 123, False, 4)));
      pragma Assert (Includes (Named, (Connect_UDP, V4 (16#0A00_0202#), 128, 123, 123, False, 4)));
      pragma Assert (not Includes (NTP, Named));
      --  Browser approval is TCP only; UDP needs declared approval.
      pragma Assert (Policy.Allows (Policy.Declared_Network, NTP));
      Decode (Word (NTP.Network, 0), Word (NTP.Network, 1), Descriptor (NTP), Decoded, Success);
      pragma Assert (Success and Decoded = NTP);
      pragma Assert ((Shift_Right (Descriptor (NTP), 40) and 255) = 3);
      pragma Assert (Shift_Right (Descriptor (NTP), 49) = 4);
      Decode (0, 0, Descriptor (Named), Decoded, Success);
      pragma Assert (Success and Decoded = Named);
      for Unknown in Unsigned_64'(5) .. 255 loop
         Decode (0, 0, (Descriptor (Named) and not Shift_Left (Unsigned_64'(255), 40)) or
                 Shift_Left (Unknown, 40), Decoded, Success);
         pragma Assert (not Success and Decoded = Denied_Scope);
      end loop;
      Decode (0, 0, Descriptor (Named) and not Shift_Left (Unsigned_64'(255), 40),
              Decoded, Success);
      pragma Assert (not Success); -- operation zero
      Network_Grants.Install (Grants, PID (42), NTP, Capacity, Tag, Success);
      pragma Assert (Success);
      pragma Assert (Network_Grants.Allows (Grants, PID (42), Tag, Connect_UDP, V4 (16#0A00_0202#), 123));
      pragma Assert (not Network_Grants.Allows (Grants, PID (42), Tag, Connect_TCP, V4 (16#0A00_0202#), 123));
      pragma Assert (not Network_Grants.May_Resolve (Grants, PID (42), Tag));
      Network_Grants.Install (Grants, PID (42), Named, Capacity, Named_Tag, Success);
      pragma Assert (Success and Network_Grants.May_Resolve (Grants, PID (42), Named_Tag));
      pragma Assert (not Network_Grants.May_Resolve (Grants, PID (43), Named_Tag));
      --  By name: a scope that may resolve, for its action and ports only.
      pragma Assert (Network_Grants.Allows_Named (Grants, PID (42), Named_Tag, Connect_UDP, 123));
      pragma Assert (not Network_Grants.Allows_Named (Grants, PID (42), Named_Tag, Connect_UDP, 124));
      pragma Assert (not Network_Grants.Allows_Named (Grants, PID (42), Named_Tag, Connect_TCP, 123));
      pragma Assert (not Network_Grants.Allows_Named (Grants, PID (42), Tag, Connect_UDP, 123));
      pragma Assert (not Network_Grants.Allows_Named (Grants, PID (43), Named_Tag, Connect_UDP, 123));
      --  A Resolve scope (net.dns.lookup): may ask the resolver, connects
      --  nowhere, and is exactly Resolve_Only (no network, ports or
      --  connections); a Resolve descriptor with any of them is refused.
      declare
         Resolve_Tag : Unsigned_64;
      begin
         pragma Assert (Valid (Resolve_Only));
         pragma Assert (not Valid ((Resolve_Only with delta Connections => 1)));
         pragma Assert (not Valid ((Resolve_Only with delta First_Port => 53, Last_Port => 53)));
         pragma Assert (not Valid ((Resolve_Only with delta Resolve_Names => False)));
         pragma Assert (not Valid ((Resolve_Only with delta Network => V4 (16#0A00_0203#), Prefix => 128)));
         pragma Assert (not Valid ((NTP with delta Connections => 0)));
         for Action in Operation loop
            pragma Assert (not Allows (Resolve_Only, Action, V4 (16#0A00_0203#), 53));
            pragma Assert (not Allows (Resolve_Only, Action, Any, 0));
         end loop;
         Decode (0, 0, Descriptor (Resolve_Only), Decoded, Success);
         pragma Assert (Success and Decoded = Resolve_Only);
         Decode (0, 0, Descriptor ((Resolve_Only with delta Connections => 1)), Decoded, Success);
         pragma Assert (not Success);
         pragma Assert (Policy.Allows (Policy.Declared_Network, Resolve_Only));
         Network_Grants.Install (Grants, PID (44), Resolve_Only, Capacity, Resolve_Tag, Success);
         pragma Assert (Success and Network_Grants.May_Resolve (Grants, PID (44), Resolve_Tag));
         for Action in Operation loop
            pragma Assert (not Network_Grants.Allows (Grants, PID (44), Resolve_Tag, Action, V4 (16#0A00_0203#), 53));
            pragma Assert (not Network_Grants.Allows_Named (Grants, PID (44), Resolve_Tag, Action, 53));
         end loop;
      end;
   end Authority;

   procedure Channels is
      Item : Table;
      Success : Boolean;
      Index : Channel_Index;
      Result : Delivery;
      Peer : constant CuBit.Net_Address.Address := V4 (16#0A00_0202#);
      Next_Peer : constant CuBit.Net_Address.Address := V4 (16#0A00_0203#);
      Port : Unsigned_16;
      Previous : Unsigned_16;
      Repeats  : Natural := 0;
      --  Starting points as netstack's keyed hash gives them: arbitrary.
      Seed : Unsigned_32 := 12_345;
      procedure Open_From
        (Item : in out Table; Index : Channel_Index; Address : CuBit.Net_Address.Address;
         Port : Unsigned_16; Success : out Boolean) is
      begin
         Seed := Seed * 1_103_515_245 + 12_345;
         Open (Item, Index, Address, Port,
               Unsigned_16 (Shift_Right (Seed, 16) and 16#FFFF#), Success);
      end Open_From;
   begin
      Open_From (Item, 0, Any, 123, Success);
      pragma Assert (not Success and not Active (Item, 0));
      Open_From (Item, 0, V4 (0), 123, Success);
      pragma Assert (not Success and not Active (Item, 0));
      Open_From (Item, 0, Peer, 0, Success);
      pragma Assert (not Success and not Active (Item, 0));
      for I in Channel_Index loop
         Open_From (Item, I, Peer, 18446, Success);
         pragma Assert (Success and Local_Port (Item, I) >= First_Ephemeral);
         for J in Channel_Index'First .. I - 1 loop
            pragma Assert (Local_Port (Item, J) /= Local_Port (Item, I));
         end loop;
      end loop;
      Open_From (Item, 3, Peer, 18446, Success);
      pragma Assert (not Success); -- an active slot is not reopened
      Port := Local_Port (Item, 3);

      --  Only the exact endpoint reaches the channel (its datagrams go to
      --  the channel's receive ring, CuBit.Datagram_Rings).
      Deliver (Item, Port, Next_Peer, 18446, 2, Index, Result);
      pragma Assert (Result = No_Channel);
      Deliver (Item, Port, Peer, 18447, 2, Index, Result);
      pragma Assert (Result = No_Channel);
      Deliver (Item, Port + 1000, Peer, 18446, 2, Index, Result);
      pragma Assert (Result = No_Channel);
      Deliver (Item, Port, Peer, 18446, Maximum_Payload + 1, Index, Result);
      pragma Assert (Result = Oversized);
      Deliver (Item, Port, Peer, 18446, Maximum_Payload, Index, Result);
      pragma Assert (Result = Matched and Index = 3);

      --  Closing stops the old port matching.
      Close (Item, 3);
      pragma Assert (not Active (Item, 3));
      Deliver (Item, Port, Peer, 18446, 1, Index, Result);
      pragma Assert (Result = No_Channel);
      Open_From (Item, 3, Peer, 18446, Success);
      pragma Assert (Success);

      --  Reopen repeatedly from arbitrary starting points: ports stay in
      --  range, never collide with the seven channels that remain open, and
      --  spread over the range (a reuse of the port just freed is allowed,
      --  as RFC 6056's algorithms allow it, but must be rare).
      Previous := Local_Port (Item, 3);
      for Round in 1 .. 40_000 loop
         Close (Item, 3);
         Open_From (Item, 3, Peer, 18446, Success);
         pragma Assert (Success and Local_Port (Item, 3) >= First_Ephemeral);
         if Local_Port (Item, 3) = Previous then
            Repeats := Repeats + 1;
         end if;
         for J in Channel_Index loop
            pragma Assert
              (J = 3 or else Local_Port (Item, J) /= Local_Port (Item, 3));
         end loop;
         Previous := Local_Port (Item, 3);
      end loop;
      pragma Assert (Repeats < 40);   --  about 40,000 / 16,384 expected
   end Channels;

   procedure Run is
   begin
      Authority;
      Channels;
      Ada.Text_IO.Put_Line
        ("UDP: scope direction/decoding, launch policy, endpoint filtering, " &
         "exact matching, size bound, port uniqueness and wrap PASS");
   end Run;
end UDP_Tests;
