------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK wire codecs and network/TLS state invariants for stateful
--  netmgr.svc, netstack.svc, and tls.svc hot-swap handoff (HOTSWAP-001.5).
--
--  @description
--  Encodes and validates pointer-free networking & TLS policy sections inside
--  a Service_Handoff_ABI ("CBSHND01") FIPS 180-4 SHA-384-sealed capsule:
--    - Sec_Net_Interfaces  : active NIC interfaces (MAC, MTU, IPv4/prefix,
--                            gateway, primary/secondary DNS, DHCP lease expiry,
--                            link/DHCP flags, driver role/name)
--    - Sec_Net_Routes      : IPv4 routing table entries with SPARK-proved
--                            Network_State_Consistent invariant (valid prefix
--                            length 0..32, every route references a live
--                            interface, no duplicate interface IDs or routes)
--    - Sec_TLS_Policy_State: FIPS 140-3 crypto policy (AES-256-GCM / P-384 /
--                            ML-KEM-768 hybrid), trust-bundle SHA-256 prefix,
--                            root CA count, active client-scope count
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Service_Handoff_ABI;

package Net_Handoff_ABI with SPARK_Mode, Pure is

   package SHA renames Service_Handoff_ABI;

   ---------------------------------------------------------------------------
   --  Section Kind Codes & Versioning
   ---------------------------------------------------------------------------
   Sec_Net_Interfaces   : constant Unsigned_32 := 16#0501#;
   Sec_Net_Routes       : constant Unsigned_32 := 16#0502#;
   Sec_TLS_Policy_State : constant Unsigned_32 := 16#0503#;

   Section_Version_V1 : constant Unsigned_16 := 1;

   Max_Interfaces     : constant := 16;
   Max_Routes         : constant := 64;
   Max_If_Name_Bytes  : constant := 32;

   Interface_Record_Bytes : constant := 80;
   Route_Record_Bytes     : constant := 32;
   TLS_Policy_Bytes       : constant := 64;

   If_Flag_Link_Up    : constant Unsigned_32 := 16#0001#;
   If_Flag_DHCP       : constant Unsigned_32 := 16#0002#;
   If_Flag_Default    : constant Unsigned_32 := 16#0004#;
   If_Flag_WiFi       : constant Unsigned_32 := 16#0008#;

   TLS_Flag_FIPS_Only    : constant Unsigned_32 := 16#0001#;
   TLS_Flag_MLKEM_Hybrid : constant Unsigned_32 := 16#0002#;
   TLS_Flag_Strict_SNI   : constant Unsigned_32 := 16#0004#;

   subtype MAC_Bytes is SHA.Byte_Buffer (0 .. 5);
   subtype Bundle_Digest_Bytes is SHA.Byte_Buffer (0 .. 31);

   type Interface_Record is record
      If_Id          : Unsigned_32 := 0;
      Flags          : Unsigned_32 := 0;
      MTU            : Unsigned_16 := 1500;
      Prefix_Len     : Unsigned_8  := 0;
      MAC            : MAC_Bytes   := [others => 0];
      IPv4_Addr      : Unsigned_32 := 0;
      Gateway_IPv4   : Unsigned_32 := 0;
      DNS_Primary    : Unsigned_32 := 0;
      DNS_Secondary  : Unsigned_32 := 0;
      Lease_Expiry_S : Unsigned_64 := 0;
      Name_Length    : Natural range 0 .. Max_If_Name_Bytes := 0;
      Name           : String (1 .. Max_If_Name_Bytes) := [others => ' '];
   end record;

   type Route_Record is record
      Dest_IPv4    : Unsigned_32 := 0;
      Prefix_Len   : Unsigned_8  := 0;
      Metric       : Unsigned_16 := 0;
      Next_Hop     : Unsigned_32 := 0;
      If_Id        : Unsigned_32 := 0;
      Flags        : Unsigned_32 := 0;
   end record;

   type TLS_Policy_State is record
      Policy_Flags       : Unsigned_32 := TLS_Flag_FIPS_Only or TLS_Flag_MLKEM_Hybrid;
      Root_CA_Count      : Unsigned_32 := 0;
      Active_Scope_Count : Unsigned_32 := 0;
      Active_Conn_Count  : Unsigned_32 := 0;
      Bundle_Epoch       : Unsigned_64 := 0;
      Bundle_SHA256      : Bundle_Digest_Bytes := [others => 0];
   end record;

   type Interface_Array is array (Natural range <>) of Interface_Record;
   type Route_Array is array (Natural range <>) of Route_Record;

   procedure Encode_Interface
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Interface_Record)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Interface_Record_Bytes - 1;

   procedure Decode_Interface
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Interface_Record;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= Interface_Record_Bytes - 1,
          Post => (if OK then
                     Item.If_Id >= 1
                     and then Item.MTU in 576 .. 9000
                     and then Item.Prefix_Len <= 32
                     and then Item.Name_Length in 1 .. Max_If_Name_Bytes);

   procedure Encode_Route
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Route_Record)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Route_Record_Bytes - 1;

   procedure Decode_Route
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Route_Record;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= Route_Record_Bytes - 1,
          Post => (if OK then Item.Prefix_Len <= 32 and then Item.If_Id >= 1);

   procedure Encode_TLS_Policy
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : TLS_Policy_State)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= TLS_Policy_Bytes - 1;

   procedure Decode_TLS_Policy
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out TLS_Policy_State;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= TLS_Policy_Bytes - 1,
          Post => (if OK then (Item.Policy_Flags and TLS_Flag_FIPS_Only) /= 0);

   function Interface_Exists (Ifs : Interface_Array; Id : Unsigned_32) return Boolean is
     (for some I in Ifs'Range => Ifs (I).If_Id = Id);

   --  Proves that:
   --    1. All interface IDs are >= 1, unique, have MTU in 576..9000 and Prefix_Len <= 32
   --    2. Every route has Prefix_Len <= 32 and binds to an existing interface
   --    3. No two routes share identical (Dest_IPv4, Prefix_Len, If_Id)
   function Network_State_Consistent
     (Ifs    : Interface_Array;
      Routes : Route_Array) return Boolean
     with Pre  => Ifs'Length <= Max_Interfaces and then Routes'Length <= Max_Routes,
          Post => Network_State_Consistent'Result =
            ((for all I in Ifs'Range =>
                Ifs (I).If_Id >= 1
                and then Ifs (I).MTU in 576 .. 9000
                and then Ifs (I).Prefix_Len <= 32
                and then Ifs (I).Name_Length in 1 .. Max_If_Name_Bytes
                and then (for all J in Ifs'Range =>
                            (if I /= J then Ifs (I).If_Id /= Ifs (J).If_Id)))
             and then
             (for all A in Routes'Range =>
                Routes (A).Prefix_Len <= 32
                and then Interface_Exists (Ifs, Routes (A).If_Id)
                and then (for all B in Routes'Range =>
                            (if A /= B then
                               not (Routes (A).Dest_IPv4 = Routes (B).Dest_IPv4
                                    and then Routes (A).Prefix_Len = Routes (B).Prefix_Len
                                    and then Routes (A).If_Id = Routes (B).If_Id)))));

end Net_Handoff_ABI;
