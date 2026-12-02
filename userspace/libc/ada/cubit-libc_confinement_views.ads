------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  What a process holds, as <cubit/confinement.h> shows it (WEB-006): its
--  startup table's entries and the filesystem service's access profile
--  for it, in the C layout of struct cubit_confinement.
--
--  @description
--  A program that confines itself (Ladybird's helpers: the port's
--  compat/sandbox/SandboxCuBit.cpp) compares this with what it expects and
--  refuses to run with anything more. The two sources are what CuBit
--  enforces, not what anyone says was granted:
--  * every startup table entry (CuBit.Startup_Tables: endpoints, network,
--    publications, the kernel's self entries, any kind), by binding name,
--    kind, need and state;
--  * every filesystem scope the filesystem service holds for the process
--    (FQ.Queue_List_Scopes, CuBit.File_Access wire entries): its
--    manifest's own and those its launcher delegated, with their rights.
--  Not covered: capabilities that arrive later over IPC (introductions,
--  channels); and an endpoint is known by its binding, not the service
--  role behind it.
--
--  This unit converts; it is proved free of run-time errors, and every
--  name it writes is NUL-terminated within its field. Its C glue is
--  CuBit.Libc_Confinement.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Startup_Tables;
with CuBit.File_Access;

package CuBit.Libc_Confinement_Views with SPARK_Mode is

   package ST renames CuBit.Startup_Tables;
   package FA renames CuBit.File_Access;

   --  The C header's capacities (CUBIT_CONFINEMENT_*).
   Maximum_Capabilities  : constant := ST.Maximum_Entries;
   Maximum_Places        : constant := FA.Maximum_Entries;
   Capability_Name_Bytes : constant := ST.Maximum_Name_Bytes;
   Place_Name_Bytes      : constant := FA.Maximum_Prefix_Bytes;

   NUL : constant Character := Character'Val (0);

   --  A name and its terminating NUL (C char[N + 1]).
   subtype Capability_Name_Index is Natural range 0 .. Capability_Name_Bytes;
   type Capability_Name is array (Capability_Name_Index) of Character;
   subtype Place_Name_Index is Natural range 0 .. Place_Name_Bytes;
   type Place_Name is array (Place_Name_Index) of Character;

   --  struct cubit_confinement_capability: the wire codes of
   --  CuBit.Startup_Tables (Capability_Kind, Need, Entry_State).
   type Capability_Record is record
      Kind     : Unsigned_8 := 0;
      Need     : Unsigned_8 := 0;
      State    : Unsigned_8 := 0;
      Reserved : Unsigned_8 := 0;
      Name     : Capability_Name := [others => NUL];
   end record;
   Capability_Record_Bytes : constant := 4 + Capability_Name_Bytes + 1;
   for Capability_Record use record
      Kind     at 0 range 0 .. 7;
      Need     at 1 range 0 .. 7;
      State    at 2 range 0 .. 7;
      Reserved at 3 range 0 .. 7;
      Name     at 4 range 0 .. (Capability_Name_Bytes + 1) * 8 - 1;
   end record;
   for Capability_Record'Size use Capability_Record_Bytes * 8;

   --  struct cubit_confinement_place: CuBit.File_Access's rights bits
   --  (Read 1, Write 2, Execute 4, Create 8) and the scope's name; an
   --  empty name is the whole namespace (a bootstrap wildcard).
   type Place_Record is record
      Rights : Unsigned_8 := 0;
      Name   : Place_Name := [others => NUL];
   end record;
   Place_Record_Bytes : constant := 1 + Place_Name_Bytes + 1;
   for Place_Record use record
      Rights at 0 range 0 .. 7;
      Name   at 1 range 0 .. (Place_Name_Bytes + 1) * 8 - 1;
   end record;
   for Place_Record'Size use Place_Record_Bytes * 8;

   subtype Capability_Slot is Positive range 1 .. Maximum_Capabilities;
   subtype Place_Slot is Positive range 1 .. Maximum_Places;
   subtype Capability_Count is Natural range 0 .. Maximum_Capabilities;
   subtype Place_Count is Natural range 0 .. Maximum_Places;
   type Capability_Array is array (Capability_Slot) of Capability_Record;
   type Place_Array is array (Place_Slot) of Place_Record;

   --  struct cubit_confinement.
   type View is record
      Capabilities_Held : Unsigned_32 := 0;
      Places_Held       : Unsigned_32 := 0;
      Capabilities      : Capability_Array;
      Places            : Place_Array;
   end record;
   Counts_Bytes     : constant := 8;
   Places_Offset    : constant := Counts_Bytes + Maximum_Capabilities * Capability_Record_Bytes;
   View_Bytes       : constant := Places_Offset + Maximum_Places * Place_Record_Bytes;
   for View use record
      Capabilities_Held at 0 range 0 .. 31;
      Places_Held       at 4 range 0 .. 31;
      Capabilities      at Counts_Bytes range 0 .. Maximum_Capabilities * Capability_Record_Bytes * 8 - 1;
      Places            at Places_Offset range 0 .. Maximum_Places * Place_Record_Bytes * 8 - 1;
   end record;
   for View'Size use View_Bytes * 8;

   --  A name field holding Text, NUL after it.
   function Terminated (Name : Capability_Name; Length : Natural) return Boolean is
     (Length <= Capability_Name_Bytes
      and then (for all I in Length .. Capability_Name_Bytes => Name (I) = NUL)
      and then (for all I in 0 .. Length - 1 => Name (I) /= NUL));
   function Terminated (Name : Place_Name; Length : Natural) return Boolean is
     (Length <= Place_Name_Bytes
      and then (for all I in Length .. Place_Name_Bytes => Name (I) = NUL)
      and then (for all I in 0 .. Length - 1 => Name (I) /= NUL));

   --  The table's entries, in its order, into Into (its places untouched).
   --  A valid table's names are kebab names, never NUL.
   procedure From_Table (Table : ST.Table; Into : in out View)
   with Pre  => ST.Valid_Table (Table),
        Post => Into.Capabilities_Held = Unsigned_32 (Table.Count)
                and then Into.Places = Into.Places'Old
                and then Into.Places_Held = Into.Places_Held'Old
                and then (for all I in 1 .. Table.Count =>
                            Into.Capabilities (I).Kind =
                              Unsigned_8 (ST.Capability_Kind'Enum_Rep (Table.Entries (I).Kind))
                            and then Into.Capabilities (I).Need =
                              Unsigned_8 (ST.Need'Enum_Rep (Table.Entries (I).Requirement))
                            and then Into.Capabilities (I).State =
                              Unsigned_8 (ST.Entry_State'Enum_Rep (Table.Entries (I).State))
                            and then Terminated (Into.Capabilities (I).Name,
                                                 Table.Entries (I).Label.Length));

   --  Entry K (from 0) of a Queue_List_Scopes answer: rights byte, u16
   --  prefix length, five zero bytes, the prefix (zero padded).
   function Entry_Base (K : Natural) return Positive is (1 + K * FA.Wire_Entry_Bytes)
   with Pre => K < Maximum_Places;

   function Entry_Length (Wire : FA.Wire_Bytes; K : Natural) return Natural is
     (Natural (Wire (Entry_Base (K) + 1)) + 256 * Natural (Wire (Entry_Base (K) + 2)))
   with Pre => Wire'First = 1 and then K < Maximum_Places
               and then Wire'Last >= Entry_Base (K) + FA.Wire_Entry_Bytes - 1;

   --  An entry the view can carry: rights within File_Access's four bits,
   --  a prefix that fits, printable (no NUL), zero padding.
   function Entry_Valid (Wire : FA.Wire_Bytes; K : Natural) return Boolean is
     (FA.Valid_Rights (Wire (Entry_Base (K)))
      and then Entry_Length (Wire, K) <= Place_Name_Bytes
      and then (for all J in Entry_Base (K) + 3 .. Entry_Base (K) + FA.Wire_Header_Bytes - 1 =>
                  Wire (J) = 0)
      and then (for all J in 0 .. Entry_Length (Wire, K) - 1 =>
                  Wire (Entry_Base (K) + FA.Wire_Header_Bytes + J) in 32 .. 126))
   with Pre => Wire'First = 1 and then K < Maximum_Places
               and then Wire'Last >= Entry_Base (K) + FA.Wire_Entry_Bytes - 1;

   --  Every one of the first Count entries is one the view can carry.
   function Profile_Valid (Wire : FA.Wire_Bytes; Count : Place_Count) return Boolean is
     (for all K in 0 .. Count - 1 => Entry_Valid (Wire, K))
   with Pre => Wire'First = 1 and then Wire'Length = Maximum_Places * FA.Wire_Entry_Bytes;

   --  Count entries of a Queue_List_Scopes answer into Into's places (its
   --  capabilities untouched). Valid: every entry is one Entry_Valid
   --  accepts; otherwise no place is reported (Places_Held 0), so a
   --  caller that checks Valid never sees a partial profile.
   procedure From_Scopes
     (Wire : FA.Wire_Bytes; Count : Place_Count; Into : in out View; Valid : out Boolean)
   with Pre  => Wire'First = 1 and then Wire'Length = Maximum_Places * FA.Wire_Entry_Bytes,
        Post => Into.Capabilities = Into.Capabilities'Old
                and then Into.Capabilities_Held = Into.Capabilities_Held'Old
                and then Valid = Profile_Valid (Wire, Count)
                and then Into.Places_Held = (if Valid then Unsigned_32 (Count) else 0)
                and then (if Valid then
                            (for all K in 0 .. Count - 1 =>
                               Into.Places (K + 1).Rights = Wire (Entry_Base (K))
                               and then Terminated (Into.Places (K + 1).Name,
                                                    Entry_Length (Wire, K))));

end CuBit.Libc_Confinement_Views;
