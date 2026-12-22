------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  A component's declared interface offers and interface requests as bytes:
--  the ELF section .cubit.interfaces (COMP-001.1, docs/on-demand-components.md),
--  written by the manifest compiler from `provides` and `Request.Interface`
--  and read by procmgr's interface catalog and activation engine.
--
--  @description
--  Layout, little-endian:
--     header (Header_Bytes = 8)
--      0  u32  Magic ("CBIF")
--      4  u16  Format_Version (1)
--      6  u8   offer count (0 .. Maximum_Offers)
--      7  u8   need count  (0 .. Maximum_Needs)
--     offers (Offer_Bytes = 80 each)
--      0  u8   interface name length (1 .. Maximum_Name_Bytes)
--      1  u8   activation kind (0 = Eager, 1 = On_Demand, 2 = Per_Caller)
--      2  u8   purity class (0 = Pure_Worker, 1 = Domain_Local,
--                            2 = Read_Only_Feed, 3 = Parameterized_Proxy,
--                            4 = Login_Helper)
--      3  u8   max_clients (1 .. Maximum_Clients; must be 1 for Per_Caller)
--      4  u16  idle_seconds (1 .. Maximum_Idle_Seconds for On_Demand, else 0)
--      6  u16  ram_ceiling_mb (1 .. Maximum_RAM_Ceiling_MB)
--      8  u16  login_protocol_mask (nonzero iff Login_Helper, else 0)
--     10  6 x u8 reserved, zero
--     16  64 bytes interface name, zero padded
--     needs (Need_Bytes = 144 each)
--      0  u8   interface name length (1 .. Maximum_Name_Bytes)
--      1  u8   binding name length   (1 .. Maximum_Name_Bytes)
--      2  u8   flags (bit 0 = optional, bits 1..7 = 0)
--      3  13 x u8 reserved, zero
--     16  64 bytes interface name, zero padded
--     80  64 bytes binding name, zero padded
--
--  Proved (SPARK level 2): Encode and Decode are free of run-time errors,
--  and Decode accepts only Valid_Table values (pairwise distinct offers,
--  pairwise distinct needs/bindings, consistent activation parameters, and
--  no direct self-dependency where a manifest offers and requests the same
--  interface).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Interface_Declarations with Pure, SPARK_Mode is

   --  Wire request kind code in .cubit.caps for Request.Interface entries.
   Manifest_Request : constant Unsigned_8 := 25;

   --  "CBIF" read as a little-endian word.
   Magic          : constant Unsigned_32 := 16#4649_4243#;
   Format_Version : constant := 1;

   Maximum_Offers         : constant := 8;
   Maximum_Needs          : constant := 8;
   Maximum_Name_Bytes     : constant := 64;
   Maximum_Clients        : constant := 64;
   Maximum_Idle_Seconds   : constant := 3_600;
   Maximum_RAM_Ceiling_MB : constant := 4_096;

   Header_Bytes      : constant := 8;
   Offer_Fixed_Bytes : constant := 16;
   Offer_Bytes       : constant := Offer_Fixed_Bytes + Maximum_Name_Bytes;
   Need_Fixed_Bytes  : constant := 16;
   Need_Bytes        : constant := Need_Fixed_Bytes + 2 * Maximum_Name_Bytes;
   Maximum_Table_Bytes : constant :=
     Header_Bytes + Maximum_Offers * Offer_Bytes + Maximum_Needs * Need_Bytes;

   --  Header offsets.
   Magic_Offset       : constant := 0;
   Version_Offset     : constant := 4;
   Offer_Count_Offset : constant := 6;
   Need_Count_Offset  : constant := 7;

   --  Offer entry offsets.
   Offer_Len_Offset        : constant := 0;
   Offer_Act_Offset        : constant := 1;
   Offer_Purity_Offset     : constant := 2;
   Offer_Clients_Offset    : constant := 3;
   Offer_Idle_Offset       : constant := 4;
   Offer_RAM_Offset        : constant := 6;
   Offer_Proto_Mask_Offset : constant := 8;
   Offer_Reserved_First    : constant := 10;
   Offer_Reserved_Bytes    : constant := 6;
   Offer_Contract_Offset   : constant := Offer_Fixed_Bytes;

   Valid_Login_Protocol_Mask : constant Unsigned_16 := 16#003F#;

   --  Need entry offsets.
   Need_Contract_Len_Offset : constant := 0;
   Need_Binding_Len_Offset  : constant := 1;
   Need_Flags_Offset        : constant := 2;
   Need_Reserved_First      : constant := 3;
   Need_Reserved_Bytes      : constant := 13;
   Need_Contract_Offset     : constant := Need_Fixed_Bytes;
   Need_Binding_Offset      : constant := Need_Fixed_Bytes + Maximum_Name_Bytes;
   Flag_Optional            : constant Unsigned_8 := 1;

   type Activation_Kind is (Eager, On_Demand, Per_Caller);
   for Activation_Kind use (Eager => 0, On_Demand => 1, Per_Caller => 2);

   type Purity_Class is
     (Pure_Worker, Domain_Local, Read_Only_Feed, Parameterized_Proxy, Login_Helper);
   for Purity_Class use
     (Pure_Worker         => 0,
      Domain_Local        => 1,
      Read_Only_Feed      => 2,
      Parameterized_Proxy => 3,
      Login_Helper        => 4);

   subtype Name_Length is Natural range 0 .. Maximum_Name_Bytes;
   subtype Name_Index  is Positive range 1 .. Maximum_Name_Bytes;
   type Name_Bytes is array (Name_Index) of Character;

   type Interface_Name is record
      Length : Name_Length := 0;
      Text   : Name_Bytes  := [others => Character'Val (0)];
   end record;

   function Interface_Character (C : Character) return Boolean is
     (C in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '-' | '_' | '@');

   function Valid_Interface_Name (Item : Interface_Name) return Boolean is
     (Item.Length >= 1
      and then (for all I in 1 .. Item.Length => Interface_Character (Item.Text (I)))
      and then (for all I in Item.Length + 1 .. Maximum_Name_Bytes =>
                  Item.Text (I) = Character'Val (0)));

   function Binding_Character (C : Character) return Boolean is
     (C in 'a' .. 'z' | '0' .. '9' | '-');

   function Valid_Binding_Name (Item : Interface_Name) return Boolean is
     (Item.Length >= 1
      and then Item.Text (1) in 'a' .. 'z'
      and then Item.Text (Item.Length) /= '-'
      and then (for all I in 1 .. Item.Length => Binding_Character (Item.Text (I)))
      and then (for all I in 1 .. Item.Length - 1 =>
                  not (Item.Text (I) = '-' and then Item.Text (I + 1) = '-'))
      and then (for all I in Item.Length + 1 .. Maximum_Name_Bytes =>
                  Item.Text (I) = Character'Val (0)));

   subtype Client_Limit_Count is Natural range 0 .. Maximum_Clients;
   subtype Idle_Seconds_Count is Natural range 0 .. Maximum_Idle_Seconds;
   subtype RAM_Ceiling_Count  is Natural range 0 .. Maximum_RAM_Ceiling_MB;

   type Offer is record
      Contract       : Interface_Name;
      Activation     : Activation_Kind    := On_Demand;
      Purity         : Purity_Class       := Pure_Worker;
      Idle_Seconds   : Idle_Seconds_Count := 60;
      RAM_Ceiling_MB : RAM_Ceiling_Count  := 32;
      Max_Clients    : Client_Limit_Count := 8;
      Protocol_Mask  : Unsigned_16        := 0;
   end record;

   function Consistent_Offer (Item : Offer) return Boolean is
     (Item.RAM_Ceiling_MB in 1 .. Maximum_RAM_Ceiling_MB
      and then Item.Max_Clients in 1 .. Maximum_Clients
      and then (if Item.Purity = Login_Helper then
                  Item.Protocol_Mask /= 0
                  and then (Item.Protocol_Mask and not Valid_Login_Protocol_Mask) = 0
                  and then Item.Activation /= Eager
                else
                  Item.Protocol_Mask = 0)
      and then (case Item.Activation is
                   when On_Demand  => Item.Idle_Seconds in 1 .. Maximum_Idle_Seconds,
                   when Eager      => Item.Idle_Seconds = 0,
                   when Per_Caller => Item.Idle_Seconds = 0 and then Item.Max_Clients = 1));

   type Need is record
      Contract : Interface_Name;
      Binding  : Interface_Name;
      Optional : Boolean := False;
   end record;

   subtype Offer_Count is Natural range 0 .. Maximum_Offers;
   subtype Offer_Index is Positive range 1 .. Maximum_Offers;
   type Offer_Array is array (Offer_Index) of Offer;

   subtype Need_Count is Natural range 0 .. Maximum_Needs;
   subtype Need_Index is Positive range 1 .. Maximum_Needs;
   type Need_Array is array (Need_Index) of Need;

   type Table is record
      Offer_Total : Offer_Count := 0;
      Offers      : Offer_Array := [others => (others => <>)];
      Need_Total  : Need_Count  := 0;
      Needs       : Need_Array  := [others => (others => <>)];
   end record;

   function Valid_Table (T : Table) return Boolean is
     ((for all I in 1 .. T.Offer_Total =>
         Valid_Interface_Name (T.Offers (I).Contract)
         and then Consistent_Offer (T.Offers (I)))
      and then (for all I in 1 .. T.Offer_Total =>
                  (for all J in 1 .. T.Offer_Total =>
                     (if I /= J then T.Offers (I).Contract /= T.Offers (J).Contract)))
      and then (for all I in 1 .. T.Need_Total =>
                  Valid_Interface_Name (T.Needs (I).Contract)
                  and then Valid_Binding_Name (T.Needs (I).Binding))
      and then (for all I in 1 .. T.Need_Total =>
                  (for all J in 1 .. T.Need_Total =>
                     (if I /= J then
                        T.Needs (I).Contract /= T.Needs (J).Contract
                        and then T.Needs (I).Binding /= T.Needs (J).Binding)))
      and then (for all I in 1 .. T.Offer_Total =>
                  (for all J in 1 .. T.Need_Total =>
                     T.Offers (I).Contract /= T.Needs (J).Contract))
      and then (if (for some I in 1 .. T.Offer_Total =>
                      T.Offers (I).Purity = Login_Helper)
                then
                  (for all I in 1 .. T.Offer_Total =>
                     T.Offers (I).Purity = Login_Helper)
                  and then T.Need_Total = 0));

   subtype Table_Length is Natural range 0 .. Maximum_Table_Bytes;
   subtype Byte_Index   is Positive range 1 .. Maximum_Table_Bytes;
   type Bytes is array (Byte_Index range <>) of Unsigned_8;

   function Encoded_Length (Offers : Offer_Count; Needs : Need_Count) return Table_Length is
     (Header_Bytes + Offers * Offer_Bytes + Needs * Need_Bytes);

   function From_String (S : String) return Interface_Name
   with Pre => S'Length <= Maximum_Name_Bytes;

   procedure Encode (Item : Table; Output : out Bytes; Length : out Table_Length)
   with Pre  => Valid_Table (Item)
                and then Output'First = 1
                and then Output'Length >= Encoded_Length (Item.Offer_Total, Item.Need_Total),
        Post => Length = Encoded_Length (Item.Offer_Total, Item.Need_Total);

   type Decode_Result is
     (Decoded,
      Too_Short,
      Bad_Magic,
      Bad_Version,
      Bad_Count,
      Bad_Length,
      Bad_Name,
      Bad_Activation,
      Bad_Purity,
      Bad_Limits,
      Bad_Flags,
      Reserved_Nonzero,
      Duplicate_Offer,
      Duplicate_Need,
      Self_Dependency);

   procedure Decode (Raw : Bytes; Result : out Table; Outcome : out Decode_Result)
   with Pre  => Raw'First = 1,
        Post => (if Outcome = Decoded then Valid_Table (Result));

end CuBit.Interface_Declarations;
