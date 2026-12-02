------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
package body CuBit.Libc_Confinement_Views with SPARK_Mode is

   --  A valid binding name, NUL-terminated. Its characters are kebab text,
   --  never NUL.
   procedure Label_Name (Label : ST.Name; Name : out Capability_Name)
   with Pre  => ST.Valid_Name (Label),
        Post => Terminated (Name, Label.Length);

   procedure Label_Name (Label : ST.Name; Name : out Capability_Name) is
   begin
      Name := [others => NUL];
      for J in 1 .. Label.Length loop
         pragma Assert (ST.Name_Character (Label.Text (J)));
         Name (J - 1) := Label.Text (J);
         pragma Loop_Invariant
           ((for all X in 0 .. J - 1 => Name (X) /= NUL)
            and then (for all X in J .. Capability_Name_Bytes => Name (X) = NUL));
      end loop;
   end Label_Name;

   --  Entry K's prefix, NUL-terminated (printable: never NUL).
   procedure Prefix_Name (Wire : FA.Wire_Bytes; K : Natural; Name : out Place_Name)
   with Pre  => Wire'First = 1 and then K < Maximum_Places
                and then Wire'Last >= Entry_Base (K) + FA.Wire_Entry_Bytes - 1
                and then Entry_Valid (Wire, K),
        Post => Terminated (Name, Entry_Length (Wire, K));

   procedure Prefix_Name (Wire : FA.Wire_Bytes; K : Natural; Name : out Place_Name) is
      Length : constant Natural := Entry_Length (Wire, K);
      First  : constant Positive := Entry_Base (K) + FA.Wire_Header_Bytes;
   begin
      Name := [others => NUL];
      for J in 0 .. Length - 1 loop
         pragma Assert (Wire (First + J) in 32 .. 126);
         Name (J) := Character'Val (Wire (First + J));
         pragma Loop_Invariant
           ((for all X in 0 .. J => Name (X) /= NUL)
            and then (for all X in J + 1 .. Place_Name_Bytes => Name (X) = NUL));
      end loop;
   end Prefix_Name;

   procedure From_Table (Table : ST.Table; Into : in out View) is
      Name : Capability_Name;
   begin
      for I in 1 .. Table.Count loop
         pragma Assert (ST.Valid_Entry (Table.Entries (I)));
         Label_Name (Table.Entries (I).Label, Name);
         Into.Capabilities (I) :=
           (Kind     => Unsigned_8 (ST.Capability_Kind'Enum_Rep (Table.Entries (I).Kind)),
            Need     => Unsigned_8 (ST.Need'Enum_Rep (Table.Entries (I).Requirement)),
            State    => Unsigned_8 (ST.Entry_State'Enum_Rep (Table.Entries (I).State)),
            Reserved => 0,
            Name     => Name);
         pragma Loop_Invariant
           (Into.Places = Into.Places'Loop_Entry
            and then Into.Places_Held = Into.Places_Held'Loop_Entry
            and then (for all X in 1 .. I =>
                        Into.Capabilities (X).Kind =
                          Unsigned_8 (ST.Capability_Kind'Enum_Rep (Table.Entries (X).Kind))
                        and then Into.Capabilities (X).Need =
                          Unsigned_8 (ST.Need'Enum_Rep (Table.Entries (X).Requirement))
                        and then Into.Capabilities (X).State =
                          Unsigned_8 (ST.Entry_State'Enum_Rep (Table.Entries (X).State))
                        and then Terminated (Into.Capabilities (X).Name,
                                             Table.Entries (X).Label.Length)));
      end loop;
      Into.Capabilities_Held := Unsigned_32 (Table.Count);
   end From_Table;

   procedure From_Scopes
     (Wire : FA.Wire_Bytes; Count : Place_Count; Into : in out View; Valid : out Boolean)
   is
      Name : Place_Name;
   begin
      Valid := Profile_Valid (Wire, Count);
      if not Valid then
         Into.Places_Held := 0;
         return;
      end if;
      for K in 0 .. Count - 1 loop
         Prefix_Name (Wire, K, Name);
         Into.Places (K + 1) := (Rights => Wire (Entry_Base (K)), Name => Name);
         pragma Loop_Invariant
           (Into.Capabilities = Into.Capabilities'Loop_Entry
            and then Into.Capabilities_Held = Into.Capabilities_Held'Loop_Entry
            and then (for all X in 0 .. K =>
                        Into.Places (X + 1).Rights = Wire (Entry_Base (X))
                        and then Terminated (Into.Places (X + 1).Name,
                                             Entry_Length (Wire, X))));
      end loop;
      Into.Places_Held := Unsigned_32 (Count);
   end From_Scopes;

end CuBit.Libc_Confinement_Views;
