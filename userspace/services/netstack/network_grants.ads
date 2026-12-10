pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Process_IDs; use CuBit.Process_IDs;
with CuBit.Network_Authority; use CuBit.Network_Authority;
with CuBit.Net_Address;
--  Installed network scopes and the channels charged to each.
--
--  Every scope declares how many channels its holder may keep open
--  (Scope.Connections). A scope procmgr grants from a manifest's approval
--  (a root) reserves that many against the capacity netstack was started
--  with, and a root that would overcommit it is refused, so one holder can
--  never exhaust channels another was promised.
--
--  A scope a launcher passes on to a child it starts (Install_Within, within
--  the launcher's own) reserves nothing more (NET-001): the child draws on
--  its launcher's grant. Each grant counts the channels open in its whole
--  subtree (itself and everything launched under it), and a channel is
--  charged only if every grant from the holder's up to its root has room,
--  so a launch chain uses at most what its root reserved, however deep and
--  however many children it starts, and a scope only passed through costs
--  the pool nothing. A grant whose holder has exited while scopes launched
--  under it live is retired: it keeps counting for them, no one can use it,
--  and it goes with its last child.
--
--  Proved (tests/network-authority): the reservations never exceed the
--  capacity; no grant ever has more channels open in its subtree, or of its
--  own, than it declared. Tested: the counts return to zero when channels
--  close and holders exit, at every depth.
package Network_Grants with SPARK_Mode is
   Maximum_Grants : constant := 256;
   --  How many launches deep a scope may be passed on (a root is depth 0).
   Maximum_Depth : constant := 8;
   subtype Reservation is Natural
     range 0 .. Maximum_Grants * Connection_Count'Last;
   type Table is private;
   function Reserved (State : Table) return Reservation;
   --  No grant has more channels open, of its own or in its subtree, than
   --  it declared.
   function Within_Limits (State : Table) return Boolean;
   --  Only the authenticated policy endpoint may call Install/Release.
   --  Capacity is the number of channels netstack can hold at once.
   procedure Install
     (State : in out Table; Owner : Process_ID; Item : Scope;
      Capacity : Reservation; Tag : out Unsigned_64; Success : out Boolean)
     with Pre  => Reserved (State) <= Capacity and Within_Limits (State),
          Post => Reserved (State) <= Capacity and Within_Limits (State);
   --  A scope for Owner, launched by Launcher, within Launcher's grant
   --  Parent_Tag: it reserves nothing; its channels are also its
   --  launcher's. Installed in two steps, because one message carries
   --  either the network (two words) or the launch relation, not both:
   --  Install_Within makes the grant from Item (its ports, action, DNS and
   --  channel count; its network is ignored) with the launcher's network
   --  and Prefix as its requested prefix, pending; Place_Network then gives
   --  it its own network, which with Item it must lie within the launcher's
   --  grant (its channel count aside), and only then can it be used. A
   --  pending grant is released like any other (Release, Release_Owner).
   procedure Install_Within
     (State : in out Table; Owner : Process_ID; Item : Scope;
      Launcher : Process_ID; Parent_Tag : Unsigned_64;
      Tag : out Unsigned_64; Success : out Boolean)
     with Pre  => Within_Limits (State),
          Post => Within_Limits (State) and Reserved (State) = Reserved (State)'Old;
   procedure Place_Network
     (State : in out Table; Owner : Process_ID; Tag : Unsigned_64;
      Network : CuBit.Net_Address.Address; Success : out Boolean)
     with Pre  => Within_Limits (State),
          Post => Within_Limits (State) and Reserved (State) = Reserved (State)'Old;
   procedure Release (State : in out Table; Owner : Process_ID; Tag : Unsigned_64)
     with Pre  => Within_Limits (State),
          Post => Within_Limits (State) and
                  Reserved (State) <= Reserved (State)'Old;
   --  Release every scope Owner holds (its process has exited), returning
   --  their reservations; Tags lists what was released, zero elsewhere.
   type Tag_List is array (1 .. Maximum_Grants) of Unsigned_64;
   procedure Release_Owner
     (State : in out Table; Owner : Process_ID; Tags : out Tag_List)
     with Pre  => Within_Limits (State),
          Post => Within_Limits (State) and
                  Reserved (State) <= Reserved (State)'Old;
   function Owned (State : Table; Owner : Process_ID; Tag : Unsigned_64) return Boolean;
   --  Owner's scope under Tag (Denied_Scope if it holds none).
   function Scope_Of (State : Table; Owner : Process_ID; Tag : Unsigned_64) return Scope;
   function May_Resolve
     (State : Table; Owner : Process_ID; Tag : Unsigned_64) return Boolean;
   function Allows
     (State : Table; Owner : Process_ID; Tag : Unsigned_64; Action : Operation;
      Address : CuBit.Net_Address.Address; Port : Unsigned_16) return Boolean;
   --  Owner's scope under Tag allows Action to Port by name (it may
   --  resolve names), its prefix aside: the connect check then asks the
   --  name bindings (Name_Bindings) whether the address was resolved.
   function Allows_Named
     (State : Table; Owner : Process_ID; Tag : Unsigned_64; Action : Operation;
      Port : Unsigned_16) return Boolean;
   --  Channels open under Tag itself, those open in its subtree, and the
   --  number it declared.
   function In_Use (State : Table; Tag : Unsigned_64) return Connection_Count;
   function Subtree_In_Use (State : Table; Tag : Unsigned_64) return Connection_Count;
   function Limit (State : Table; Tag : Unsigned_64) return Connection_Count;
   --  Take one of Owner's channels under Tag. It fails once the grant, or
   --  any grant it was launched under, has as many open as it declared;
   --  Full is then that grant's tag (zero if Owner holds no grant Tag).
   procedure Charge
     (State : in out Table; Owner : Process_ID; Tag : Unsigned_64;
      Success : out Boolean; Full : out Unsigned_64)
     with Pre  => Within_Limits (State),
          Post => Within_Limits (State) and
                  Reserved (State) = Reserved (State)'Old;
   procedure Refund (State : in out Table; Tag : Unsigned_64)
     with Pre  => Within_Limits (State),
          Post => Within_Limits (State) and
                  Reserved (State) = Reserved (State)'Old;
private
   subtype Grant_Slot is Positive range 1 .. Maximum_Grants;
   --  0: a root, reserved from the pool.
   subtype Parent_Slot is Natural range 0 .. Maximum_Grants;
   subtype Grant_Depth is Natural range 0 .. Maximum_Depth - 1;
   subtype Child_Count is Natural range 0 .. Maximum_Grants;
   type Grant_Record is record
      Owner : Process_ID := No_Process;
      Tag : Unsigned_64 := 0;
      Item : Scope := Denied_Scope;
      Open : Connection_Count := 0;       --  its own channels
      Used : Connection_Count := 0;       --  its subtree's, its own included
      Parent : Parent_Slot := 0;
      Depth : Grant_Depth := 0;
      Children : Child_Count := 0;        --  grants launched under it
      Retired : Boolean := False;         --  its holder exited; kept for its children
      --  Install_Within's grant until Place_Network: unusable, and the
      --  prefix its network will have.
      Pending : Boolean := False;
      Requested_Prefix : Prefix_Length := 0;
   end record;
   type Grant_Array is array (Grant_Slot) of Grant_Record;
   type Table is record
      Entries : Grant_Array := [others => <>];
      Next_Tag : Unsigned_64 := First_Grant_Tag;
      Reserved : Reservation := 0;
   end record;
   function Reserved (State : Table) return Reservation is (State.Reserved);
   function Within_Limits (State : Table) return Boolean is
     (for all E of State.Entries =>
        E.Open <= E.Item.Connections and E.Used <= E.Item.Connections);
end Network_Grants;
