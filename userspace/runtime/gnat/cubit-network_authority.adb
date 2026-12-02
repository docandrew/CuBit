pragma Ada_2022;
package body CuBit.Network_Authority with SPARK_Mode is
   --  The descriptor's fields (bits): ports 0 .. 15 and 16 .. 31, prefix
   --  32 .. 39, action 40 .. 47, DNS 48, connections 49 .. 63.
   Last_Port_Shift : constant := 16;
   Prefix_Shift : constant := 32;
   Action_Shift : constant := 40;
   Resolve_Bit : constant := 48;
   Connections_Shift : constant := 49;
   Field_Mask : constant := 16#FF#;

   function Valid (Item : Scope) return Boolean is
     (if Item.Action = Resolve then Item = Resolve_Only else
      Item.Connections /= 0 and then Item.First_Port /= 0 and then
      Item.Last_Port >= Item.First_Port and then
      Addresses.Canonical (Item.Network, Item.Prefix) and then
      --  A listener: one port, on whichever of this machine's addresses
      --  lie in the prefix (netstack binds only an address an interface
      --  holds): ::/0, or every IPv4 address (::ffff:0.0.0.0/96, a LAN
      --  endpoint whose address DHCP chooses: ccl-remote), or a unicast
      --  network.
      (if Item.Action = Listen_TCP then
         (Item.Prefix = 0 or else
          (Item.Network = IPv4_Any and then Item.Prefix = Addresses.Mapped_Prefix) or else
          Unicast_Network (Item.Network)) and then
         Item.First_Port = Item.Last_Port and then not Item.Resolve_Names));

   function Allows
     (Item : Scope; Action : Operation; Address : Addresses.Address;
      Port : Unsigned_16) return Boolean is
     (Valid (Item) and then Item.Action = Action and then Action in Connecting and then
      Addresses.Matches (Address, Item.Network, Item.Prefix) and then
      Port >= Item.First_Port and then Port <= Item.Last_Port);

   function Includes (Ceiling, Requested : Scope) return Boolean is
     (Valid (Ceiling) and then Valid (Requested) and then
      Ceiling.Action = Requested.Action and then
      Addresses.Contains (Ceiling.Network, Ceiling.Prefix,
                          Requested.Network, Requested.Prefix) and then
      Requested.First_Port >= Ceiling.First_Port and then
      Requested.Last_Port <= Ceiling.Last_Port and then
      (not Requested.Resolve_Names or else Ceiling.Resolve_Names) and then
      Requested.Connections <= Ceiling.Connections);

   function Descriptor (Item : Scope) return Unsigned_64 is
     (Unsigned_64 (Item.First_Port) or
      Shift_Left (Unsigned_64 (Item.Last_Port), Last_Port_Shift) or
      Shift_Left (Unsigned_64 (Item.Prefix), Prefix_Shift) or
      Shift_Left (Unsigned_64 (Operation'Enum_Rep (Item.Action)), Action_Shift) or
      (if Item.Resolve_Names then Shift_Left (Unsigned_64'(1), Resolve_Bit) else 0) or
      Shift_Left (Unsigned_64 (Item.Connections), Connections_Shift));

   procedure Decode_Descriptor
     (Descriptor : Unsigned_64; Item : out Scope; Success : out Boolean)
   is
      Prefix : constant Unsigned_64 := Shift_Right (Descriptor, Prefix_Shift) and Field_Mask;
      Action : constant Unsigned_64 := Shift_Right (Descriptor, Action_Shift) and Field_Mask;
   begin
      Item := Denied_Scope;
      Success := False;
      if Prefix > Unsigned_64 (Prefix_Length'Last) or else
        Action not in Operation'Enum_Rep (Operation'First) .. Operation'Enum_Rep (Operation'Last)
      then
         return;
      end if;
      Item :=
        (Action => (case Action is
                       when Operation'Enum_Rep (Connect_TCP) => Connect_TCP,
                       when Operation'Enum_Rep (Listen_TCP) => Listen_TCP,
                       when Operation'Enum_Rep (Connect_UDP) => Connect_UDP,
                       when others => Resolve),
         Network => Addresses.Unspecified,
         Prefix => Prefix_Length (Prefix),
         First_Port => Unsigned_16 (Descriptor and 16#FFFF#),
         Last_Port => Unsigned_16 (Shift_Right (Descriptor, Last_Port_Shift) and 16#FFFF#),
         Resolve_Names =>
           (Descriptor and Shift_Left (Unsigned_64'(1), Resolve_Bit)) /= 0,
         Connections => Connection_Count (Shift_Right (Descriptor, Connections_Shift)));
      Success := True;
   end Decode_Descriptor;

   procedure Decode
     (Low, High, Descriptor : Unsigned_64; Item : out Scope;
      Success : out Boolean)
   is
      Fields : Scope;
   begin
      Decode_Descriptor (Descriptor, Fields, Success);
      Item := (Fields with delta Network => Addresses.From_Words (Low, High));
      Success := Success and then Valid (Item);
      if not Success then
         Item := Denied_Scope;
      end if;
   end Decode;
end CuBit.Network_Authority;
