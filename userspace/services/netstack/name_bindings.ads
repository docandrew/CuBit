------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  netstack's name bindings: which name each address was resolved under,
--  from answers netstack's resolver accepted itself (never a program's
--  claim), until when, and with what provenance (CuBit.Name_Provenance:
--  which server, when, how long it took, the canonical name; NET-004). A
--  connect to an address may then be allowed by a scope that names hosts,
--  in whichever process connects; a later RESOLVE of the name may be
--  answered from here (the cache), saying so.
--
--  - A binding lives for its answer's TTL (capped at Maximum_TTL_Seconds),
--    then Grace_Milliseconds more for authority only: a program that
--    caches an answer longer than a short TTL is not refused a reconnect a
--    moment after the binding lapsed. A connect allowed only by the grace
--    is said so (Find's verdict), and netstack logs it.
--  - The table is bounded; a new binding takes a free slot, else the one
--    used least recently, and Bind says when a live one was evicted.
--  - Never_By_Name: addresses a name never authorizes (loopback,
--    link-local, private and unique-local, unspecified), so a public name
--    cannot be rebound to the machine or its local network.
--
--  Proved (tests/dns-codec, level 1): no run-time error; a name Find
--  reports ends with the root. Tested: lifetimes, grace, refresh, eviction.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Net_Address;
with DNS_Message;
with CuBit.Name_Provenance;

package Name_Bindings with SPARK_Mode is
   package NA renames CuBit.Net_Address;

   Capacity : constant := 512;
   Maximum_TTL_Seconds : constant := 86_400;
   Grace_Milliseconds : constant := 600_000;
   Milliseconds_Per_Second : constant := 1_000;

   subtype Slot_Count is Natural range 0 .. Capacity;
   subtype Slot is Positive range 1 .. Capacity;

   type Binding is record
      Used      : Boolean := False;
      Address   : NA.Address := NA.Unspecified;
      Name      : DNS_Message.Name;
      Canonical : DNS_Message.Name;     --  the end of its CNAME chain
      Expires   : Unsigned_64 := 0;     --  milliseconds
      Last_Used : Unsigned_64 := 0;
      Provenance : CuBit.Name_Provenance.Record_Fields;
   end record;
   type Binding_Array is array (Slot) of Binding;
   type Table is record
      Entries : Binding_Array;
      Evictions : Unsigned_64 := 0;     --  live bindings pushed out (visibility)
   end record;

   --  Addresses no name authorizes (RFC 6890's local ranges).
   function Never_By_Name (A : NA.Address) return Boolean;

   procedure Bind
     (T : in out Table; Name, Canonical : DNS_Message.Name; Address : NA.Address;
      TTL_Seconds : Unsigned_32; Provenance : CuBit.Name_Provenance.Record_Fields;
      Now : Unsigned_64; Evicted : out Boolean)
   with Pre => DNS_Message.Well_Formed (Name);

   type Verdict is (Unbound, Bound, Bound_In_Grace);
   --  A live binding for Address (refreshing its use): its name and slot.
   procedure Find
     (T : in out Table; Address : NA.Address; Now : Unsigned_64;
      Result : out Verdict; Name : out DNS_Message.Name; At_Slot : out Slot)
   with Post => (if Result /= Unbound then DNS_Message.Well_Formed (Name));

   --  The cache: the next slot after After (0: from the start) with a
   --  binding for Name still within its TTL (not its grace), or 0.
   function Next_For_Name
     (T : Table; Name : DNS_Message.Name; After : Slot_Count; Now : Unsigned_64) return Slot_Count;

   --  For the view: slot I, if used.
   function Entry_Of (T : Table; I : Slot) return Binding is (T.Entries (I));
end Name_Bindings;
