--  <cubit/confinement.h>'s view (CuBit.Libc_Confinement_Views): a startup
--  table's entries come through in order with their wire codes and
--  NUL-terminated names; a filesystem profile's entries come through with
--  their rights and names, and a profile with any entry the view cannot
--  carry (rights beyond File_Access's four bits, a name too long, a NUL or
--  control byte in it, nonzero padding) reports no place at all. Prints
--  the layout for run.sh to compare with the C header's.
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Startup_Tables;
with CuBit.File_Access;
with CuBit.Libc_Confinement_Views;

procedure Main is
   package ST renames CuBit.Startup_Tables;
   package FA renames CuBit.File_Access;
   package V renames CuBit.Libc_Confinement_Views;
   use type ST.Entry_State;

   Failures, Checks : Natural := 0;

   procedure Check (Condition : Boolean; What : String) is
   begin
      Checks := Checks + 1;
      if not Condition then
         Failures := Failures + 1;
         Put_Line ("FAIL: " & What);
      end if;
   end Check;

   function Image (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Image;

   --  The name in a field up to its NUL.
   function Text_Of (Name : V.Capability_Name) return String is
      Length : Natural := 0;
   begin
      while Length <= Name'Last and then Name (Length) /= V.NUL loop
         Length := Length + 1;
      end loop;
      return [for I in 1 .. Length => Name (I - 1)];
   end Text_Of;
   function Text_Of (Name : V.Place_Name) return String is
      Length : Natural := 0;
   begin
      while Length <= Name'Last and then Name (Length) /= V.NUL loop
         Length := Length + 1;
      end loop;
      return [for I in 1 .. Length => Name (I - 1)];
   end Text_Of;

   subtype Profile is FA.Wire_Bytes (1 .. V.Maximum_Places * FA.Wire_Entry_Bytes);

   procedure Put_Entry (Wire : in out Profile; K : Natural; Rights : Unsigned_8; Name : String) is
      Base : constant Positive := V.Entry_Base (K);
   begin
      Wire (Base) := Rights;
      Wire (Base + 1) := Unsigned_8 (Name'Length mod 256);
      Wire (Base + 2) := Unsigned_8 (Name'Length / 256);
      for J in Name'Range loop
         Wire (Base + FA.Wire_Header_Bytes + (J - Name'First)) := Character'Pos (Name (J));
      end loop;
   end Put_Entry;

   Table : ST.Table := ST.Empty_Table;
   Into  : V.View;
   Wire  : Profile := [others => 0];
   Valid : Boolean;

   procedure Add (Label : String; Kind : ST.Capability_Kind; Need : ST.Need; State : ST.Entry_State) is
   begin
      Table.Count := Table.Count + 1;
      Table.Entries (Table.Count) :=
        (Label => ST.To_Name (Label), Kind => Kind, Requirement => Need, State => State,
         Handle => (if State = ST.Granted then 16#1_0001# + Unsigned_64 (Table.Count) else ST.No_Handle));
   end Add;

   Long_Name : constant String := "@system/" & [1 .. V.Place_Name_Bytes - 8 => 'a'];
begin
   --  The startup table.
   Add ("launcher", ST.Endpoint, ST.Required, ST.Granted);
   Add ("network", ST.Network, ST.Required, ST.Granted);
   Add ("display-timing", ST.Publication, ST.Optional, ST.Absent);
   Add ("a" & [1 .. V.Capability_Name_Bytes - 1 => 'b'], ST.Endpoint,
        ST.Optional, ST.Granted);
   Add (ST.Self_Process_Text, ST.Process, ST.Required, ST.Granted);
   Check (ST.Valid_Table (Table), "the test table is valid");
   Into.Places_Held := 7;
   V.From_Table (Table, Into);
   Check (Into.Capabilities_Held = 5, "five capabilities");
   Check (Into.Places_Held = 7, "the places are left alone");
   Check (Text_Of (Into.Capabilities (1).Name) = "launcher" and then Into.Capabilities (1).Kind = 1
          and then Into.Capabilities (1).Need = 1 and then Into.Capabilities (1).State = 2,
          "launcher: endpoint, required, granted");
   Check (Text_Of (Into.Capabilities (2).Name) = "network" and then Into.Capabilities (2).Kind = 5,
          "network: kind 5");
   Check (Into.Capabilities (3).Kind = 15 and then Into.Capabilities (3).Need = 2
          and then Into.Capabilities (3).State = 3, "an absent optional publication");
   Check (Text_Of (Into.Capabilities (4).Name)'Length = V.Capability_Name_Bytes
          and then Into.Capabilities (4).Name (V.Capability_Name_Bytes) = V.NUL,
          "a 64-byte name keeps its NUL");
   Check (Text_Of (Into.Capabilities (5).Name) = "self-process" and then Into.Capabilities (5).Kind = 11,
          "self-process: kind 11");

   --  A profile: a read place, a read-write one, the wildcard, a 256-byte name.
   Put_Entry (Wire, 0, 1, "@system/ladybird");
   Put_Entry (Wire, 1, 1 + 2 + 8, "@system/profile/cache");
   Put_Entry (Wire, 2, 15, "");
   Put_Entry (Wire, 3, 1, Long_Name);
   Into.Capabilities_Held := 5;
   V.From_Scopes (Wire, 4, Into, Valid);
   Check (Valid and then Into.Places_Held = 4, "four places");
   Check (Into.Capabilities_Held = 5, "the capabilities are left alone");
   Check (Text_Of (Into.Places (1).Name) = "@system/ladybird" and then Into.Places (1).Rights = 1,
          "a read place");
   Check (Text_Of (Into.Places (2).Name) = "@system/profile/cache" and then Into.Places (2).Rights = 11,
          "a read-write place");
   Check (Text_Of (Into.Places (3).Name) = "" and then Into.Places (3).Rights = 15,
          "the wildcard: an empty name");
   Check (Text_Of (Into.Places (4).Name) = Long_Name, "a 256-byte name");
   V.From_Scopes (Wire, 0, Into, Valid);
   Check (Valid and then Into.Places_Held = 0, "no places");

   --  Every malformed entry withholds the whole profile.
   declare
      procedure Refused (Change : not null access procedure (W : in out Profile); What : String) is
         W : Profile := Wire;
      begin
         Change (W);
         Into.Places_Held := 9;
         V.From_Scopes (W, 4, Into, Valid);
         Check (not Valid and then Into.Places_Held = 0, What);
      end Refused;
      procedure Rights_Beyond (W : in out Profile) is
      begin
         W (V.Entry_Base (1)) := 16;
      end Rights_Beyond;
      procedure Too_Long (W : in out Profile) is
      begin
         W (V.Entry_Base (3) + 1) := 1;
         W (V.Entry_Base (3) + 2) := 1;
      end Too_Long;
      procedure Inner_NUL (W : in out Profile) is
      begin
         W (V.Entry_Base (0) + FA.Wire_Header_Bytes + 3) := 0;
      end Inner_NUL;
      procedure Control_Byte (W : in out Profile) is
      begin
         W (V.Entry_Base (1) + FA.Wire_Header_Bytes) := 10;
      end Control_Byte;
      procedure Padding (W : in out Profile) is
      begin
         W (V.Entry_Base (2) + 5) := 1;
      end Padding;
   begin
      Refused (Rights_Beyond'Access, "rights beyond the four bits");
      Refused (Too_Long'Access, "a 257-byte name");
      Refused (Inner_NUL'Access, "a NUL inside a name");
      Refused (Control_Byte'Access, "a control byte in a name");
      Refused (Padding'Access, "nonzero padding");
   end;
   --  Entries past Count are not looked at.
   declare
      W : Profile := Wire;
   begin
      W (V.Entry_Base (5)) := 255;
      V.From_Scopes (W, 4, Into, Valid);
      Check (Valid and then Into.Places_Held = 4, "an entry past the count is ignored");
   end;
   --  A full profile.
   declare
      W : Profile := [others => 0];
   begin
      for K in 0 .. V.Maximum_Places - 1 loop
         Put_Entry (W, K, 1, Long_Name);
      end loop;
      V.From_Scopes (W, V.Maximum_Places, Into, Valid);
      Check (Valid and then Into.Places_Held = V.Maximum_Places
             and then Text_Of (Into.Places (V.Maximum_Places).Name) = Long_Name, "sixteen places");
   end;

   Put_Line ("layout capability " & Image (V.Capability_Record'Size / 8));
   Put_Line ("layout place " & Image (V.Place_Record'Size / 8));
   Put_Line ("layout places-offset " & Image (V.Places_Offset));
   Put_Line ("layout view " & Image (V.View'Size / 8));
   Put_Line ("layout capacities " & Image (V.Maximum_Capabilities) & " " & Image (V.Maximum_Places));
   Put_Line ("layout kinds " & Image (ST.Capability_Kind'Enum_Rep (ST.Endpoint)) & " "
             & Image (ST.Capability_Kind'Enum_Rep (ST.Network)) & " "
             & Image (ST.Capability_Kind'Enum_Rep (ST.Publication)) & " "
             & Image (ST.Capability_Kind'Enum_Rep (ST.VM_Create)));
   if Failures = 0 then
      Put_Line ("PASS: confinement view (" & Image (Checks) & " checks)");
   else
      Put_Line ("FAIL: " & Image (Failures) & " of " & Image (Checks));
   end if;
end Main;
