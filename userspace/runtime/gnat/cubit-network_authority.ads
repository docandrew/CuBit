pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Net_Address;

--  Typed network scopes. Wire encoding is protocol data, never authority.
--
--  A scope's network is a prefix of the one 16-byte address type
--  (CuBit.Net_Address): IPv4 is held mapped, so an IPv4 /24 is
--  ::ffff:10.0.2.0/120 and every check is one 128-bit prefix match, with no
--  address family. The family appears only on the wire.
package CuBit.Network_Authority with SPARK_Mode is
   package Addresses renames CuBit.Net_Address;
   use type Addresses.Address;
   --  Connect_UDP names one remote prefix and port range for a connected
   --  datagram channel. It never permits binding a chosen local port.
   --  Resolve may ask netstack's resolver (net.dns.lookup, NET-003) and
   --  connects nowhere: no network, no ports, no connections.
   type Operation is (Connect_TCP, Listen_TCP, Connect_UDP, Resolve);
   for Operation use (Connect_TCP => 1, Listen_TCP => 2, Connect_UDP => 3, Resolve => 4);
   subtype Connecting is Operation range Connect_TCP .. Connect_UDP;
   subtype Prefix_Length is Addresses.Prefix_Length;
   --  Channels the holder may keep open at once under this scope, declared
   --  up front and reserved by netstack when the scope is installed
   --  (descriptor bits 49 .. 63). A valid scope asks for at least one,
   --  except a Resolve scope, which asks for none.
   Connection_Bits : constant := 15;
   subtype Connection_Count is Natural range 0 .. 2 ** Connection_Bits - 1;
   type Scope is record
      Action : Operation := Connect_TCP;
      Network : Addresses.Address := Addresses.Unspecified;
      Prefix : Prefix_Length := 0;
      First_Port : Unsigned_16 := 0;
      Last_Port : Unsigned_16 := 0;
      Resolve_Names : Boolean := False;
      Connections : Connection_Count := 0;
   end record;
   Denied_Scope : constant Scope := (others => <>);
   Resolve_Only : constant Scope :=
     (Resolve, Addresses.Unspecified, 0, 0, 0, True, 0);
   Broad_Outbound_TCP : constant Scope :=
     (Connect_TCP, Addresses.Unspecified, 0, 1, Unsigned_16'Last, True,
      Connection_Count'Last);

   --  The whole IPv4 space, ::ffff:0.0.0.0/96: what "any IPv4 address"
   --  ((ipv4 "0.0.0.0" 0) in a manifest) means.
   IPv4_Any : constant Addresses.Address := Addresses.Mapped (0);

   --  A unicast network a listener may bind within: for IPv4 a nonzero
   --  address below 224.0.0.0 (not multicast or reserved), for IPv6 not
   --  multicast (ff00::/8) and not ::.
   function Unicast_Network (Network : Addresses.Address) return Boolean is
     (if Addresses.Is_Mapped (Network)
      then Addresses.IPv4_Of (Network) /= 0 and then
           Shift_Right (Addresses.IPv4_Of (Network), 24) < 224
      else Network (0) /= 16#FF# and then Network /= Addresses.Unspecified);

   function Valid (Item : Scope) return Boolean;
   function Allows
     (Item : Scope; Action : Operation; Address : Addresses.Address;
      Port : Unsigned_16) return Boolean;
   function Includes (Ceiling, Requested : Scope) return Boolean;
   --  Everything but the network: ports, prefix, action, DNS, connections.
   function Descriptor (Item : Scope) return Unsigned_64;
   --  A scope from the network's two message words (Addresses.Word) and
   --  its descriptor.
   procedure Decode
     (Low, High, Descriptor : Unsigned_64; Item : out Scope;
      Success : out Boolean)
     with Post => (if Success then Valid (Item));
   --  The descriptor's fields alone (Network ::), each in range, not yet a
   --  valid scope: for a scope whose network comes separately.
   procedure Decode_Descriptor
     (Descriptor : Unsigned_64; Item : out Scope; Success : out Boolean)
     with Post => (if not Success then Item = Denied_Scope);

   --  Fixed bootstrap endpoint contexts, assigned only by trusted devmgr.
   --  Dynamic tags below are opaque keys into netstack's scope table.
   Policy_Authority_Tag : constant Unsigned_64 := Unsigned_64'Last;
   Manager_Authority_Tag : constant Unsigned_64 := Unsigned_64'Last - 1;
   Driver_Authority_Tag : constant Unsigned_64 := Unsigned_64'Last - 2;
   First_Grant_Tag : constant Unsigned_64 := 2 ** 32;
   Last_Grant_Tag : constant Unsigned_64 := Driver_Authority_Tag - 1;
   Manifest_Request : constant Unsigned_8 := 10;
   --  In a manifest a network request is a .cubit.caps entry of kind
   --  Manifest_Request whose first parameter (32 bits) is the request's
   --  ordinal among the manifest's network requests (0, 1, ...), naming its
   --  network in the .cubit.network section (CuBit.Network_Sections), and
   --  whose second (64 bits) is its Descriptor.
   --  INSTALL_SCOPE (policy endpoint): words 0 = process ID, 1 and 2 = the
   --  network (Addresses.Word 0 and 1), 3 = the descriptor. A root scope:
   --  it reserves its channels from netstack's capacity. Replies the tag.
   OP_INSTALL_SCOPE : constant Unsigned_32 := 16#0440#;
   Install_Scope_Words : constant := 4;
   --  A scope a launcher passes on to a child it starts, which reserves
   --  nothing more (NET-001), in two steps (a message has four words):
   --  INSTALL_SCOPE_WITHIN: words 0 = the child's process ID, 1 = the tag
   --  of the launcher's grant it lies within, 2 = the launcher's process
   --  ID, 3 = the child's descriptor. Replies the child's tag; the grant
   --  is unusable until PLACE_SCOPE: words 0 = the child's process ID,
   --  1 = its tag, 2 and 3 = its network (Addresses.Word 0 and 1).
   OP_INSTALL_SCOPE_WITHIN : constant Unsigned_32 := 16#0443#;
   OP_PLACE_SCOPE : constant Unsigned_32 := 16#0444#;
   Install_Within_Words : constant := 4;
   Place_Scope_Words : constant := 4;
   OP_RELEASE_SCOPE : constant Unsigned_32 := 16#0441#;
   --  words: process ID. From the policy endpoint when that process has
   --  exited (and before its PID is reused): closes its channels and
   --  listeners and releases its scopes and their reservations.
   OP_RELEASE_OWNER : constant Unsigned_32 := 16#0442#;
end CuBit.Network_Authority;
