pragma Ada_2022;
package body CuBit.Name_Provenance with SPARK_Mode is
   Byte_Bits : constant := 8;

   procedure Put (Into : in out Fixed; At_Byte : Natural; Value : Unsigned_64; Width : Positive)
   with Pre => Width <= 8 and then At_Byte <= Fixed_Bytes - Width;
   procedure Put (Into : in out Fixed; At_Byte : Natural; Value : Unsigned_64; Width : Positive) is
   begin
      for K in 0 .. Width - 1 loop
         Into (At_Byte + K) := Unsigned_8 (Shift_Right (Value, Byte_Bits * K) and 16#FF#);
      end loop;
   end Put;

   --  Width octets as a number: at most 2 ** (8 * Width) - 1.
   function Get_16 (From : Fixed; At_Byte : Natural) return Unsigned_16 is
     (Unsigned_16 (From (At_Byte)) or Shift_Left (Unsigned_16 (From (At_Byte + 1)), Byte_Bits))
   with Pre => At_Byte <= Fixed_Bytes - 2;
   function Get_32 (From : Fixed; At_Byte : Natural) return Unsigned_32 is
     (Unsigned_32 (Get_16 (From, At_Byte)) or
      Shift_Left (Unsigned_32 (Get_16 (From, At_Byte + 2)), 2 * Byte_Bits))
   with Pre => At_Byte <= Fixed_Bytes - 4;
   function Get_64 (From : Fixed; At_Byte : Natural) return Unsigned_64 is
     (Unsigned_64 (Get_32 (From, At_Byte)) or
      Shift_Left (Unsigned_64 (Get_32 (From, At_Byte + 4)), 4 * Byte_Bits))
   with Pre => At_Byte <= Fixed_Bytes - 8;

   procedure Encode (Item : Record_Fields; Into : out Fixed) is
   begin
      Into := [others => 0];
      Into (Source_At) := Unsigned_8 (Source_Kind'Enum_Rep (Item.Source));
      Into (Answered_By_At) := Unsigned_8 (Answerer'Enum_Rep (Item.Answered_By));
      Into (Transport_At) := Unsigned_8 (Transport_Kind'Enum_Rep (Item.Transport));
      Into (DNSSEC_At) := Unsigned_8 (DNSSEC_Status'Enum_Rep (Item.DNSSEC));
      Into (Rule_At) := Unsigned_8 (Server_Rule'Enum_Rep (Item.Rule));
      Into (Chain_Length_At) := Unsigned_8 (Item.Chain_Length);
      Into (Origin_At) := Unsigned_8 (Server_Origin'Enum_Rep (Item.Origin));
      for K in CuBit.Net_Address.Byte_Index loop
         Into (Server_At + K) := Item.Server (K);
      end loop;
      Put (Into, Server_Port_At, Unsigned_64 (Item.Server_Port), 2);
      Put (Into, Original_TTL_At, Unsigned_64 (Item.Original_TTL), 4);
      Put (Into, Remaining_TTL_At, Unsigned_64 (Item.Remaining_TTL), 4);
      Put (Into, Round_Trip_At, Unsigned_64 (Item.Round_Trip_Milliseconds), 4);
      Put (Into, Asked_At_At, Item.Asked_At, 8);
   end Encode;

   procedure Decode (From : Fixed; Item : out Record_Fields; OK : out Boolean) is
      S : constant Unsigned_8 := From (Source_At);
      A : constant Unsigned_8 := From (Answered_By_At);
      T : constant Unsigned_8 := From (Transport_At);
      D : constant Unsigned_8 := From (DNSSEC_At);
      R : constant Unsigned_8 := From (Rule_At);
      C : constant Unsigned_8 := From (Chain_Length_At);
      O : constant Unsigned_8 := From (Origin_At);
   begin
      Item := (others => <>);
      OK := S in 1 .. 3 and then A in 1 .. 3 and then T in 1 .. 4 and then D <= 3 and then
            R in 1 .. 4 and then C <= Maximum_Chain and then O <= 4;
      if not OK then
         return;
      end if;
      Item :=
        (Source => (case S is when 1 => Local_Entry, when 2 => Cache, when others => Upstream),
         Answered_By => (case A is when 1 => Netstack, when 2 => DNS_Service, when others => In_Process),
         Transport => (case T is when 1 => UDP, when 2 => TCP, when 3 => DoT, when others => DoH),
         DNSSEC => (case D is when 0 => Not_Checked, when 1 => Validated, when 2 => Insecure,
                              when others => Bogus),
         Rule => (case R is when 1 => Interface_Servers, when 2 => Per_Domain,
                            when 3 => Context_Servers, when others => Caller_Named),
         Origin => (case O is when 0 => Unknown, when 1 => Lease, when 2 => Settings,
                              when 3 => Override, when others => Caller),
         Chain_Length => Chain_Count (C),
         Server => [for K in CuBit.Net_Address.Byte_Index => From (Server_At + K)],
         Server_Port => Get_16 (From, Server_Port_At),
         Original_TTL => Get_32 (From, Original_TTL_At),
         Remaining_TTL => Get_32 (From, Remaining_TTL_At),
         Round_Trip_Milliseconds => Get_32 (From, Round_Trip_At),
         Asked_At => Get_64 (From, Asked_At_At));
   end Decode;
end CuBit.Name_Provenance;
