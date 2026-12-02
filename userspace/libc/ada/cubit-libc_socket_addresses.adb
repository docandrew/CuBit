pragma Ada_2022;
package body CuBit.Libc_Socket_Addresses with SPARK_Mode is
   Byte_Bits : constant := 8;
   Byte_Mask : constant := 16#FF#;

   function Field_16 (Data : Wire; At_Byte : Natural) return Unsigned_16 is
     (Unsigned_16 (Data (At_Byte + 1)) or Shift_Left (Unsigned_16 (Data (At_Byte + 2)), Byte_Bits))
   with Pre => At_Byte <= IPv6_Bytes - 2;

   procedure Decode
     (Data : Wire; Length : Wire_Length; Item : out Endpoint; Status : out Decode_Status)
   is
      Code : Unsigned_16;
   begin
      Item := (others => <>);
      if Length < Family_At + 2 then
         Status := Too_Short;
         return;
      end if;
      Code := Field_16 (Data, Family_At);
      --  The port is in network order: its first byte is the high one.
      if Code = IPv4_Family_Code then
         if Length < IPv4_Bytes then
            Status := Too_Short;
            return;
         end if;
         Item := (Of_Family => IPv4,
                  Address   => NA.Mapped ([Data (IPv4_Address_At + 1), Data (IPv4_Address_At + 2),
                                           Data (IPv4_Address_At + 3), Data (IPv4_Address_At + 4)]),
                  Port      => Shift_Left (Unsigned_16 (Data (Port_At + 1)), Byte_Bits) or
                               Unsigned_16 (Data (Port_At + 2)));
         Status := Decoded;
      elsif Code = IPv6_Family_Code then
         if Length < IPv6_Bytes then
            Status := Too_Short;
            return;
         end if;
         if (for some I in IPv6_Scope_At + 1 .. IPv6_Scope_At + 4 => Data (I) /= 0) then
            Status := Scoped;
            return;
         end if;
         Item := (Of_Family => IPv6,
                  Address   => [for I in NA.Address_Index => Data (IPv6_Address_At + 1 + I)],
                  Port      => Shift_Left (Unsigned_16 (Data (Port_At + 1)), Byte_Bits) or
                               Unsigned_16 (Data (Port_At + 2)));
         Status := Decoded;
      else
         Status := Unknown_Family;
      end if;
   end Decode;

   procedure Encode (Item : Endpoint; Data : out Wire; Length : out Wire_Length) is
      Code : constant Unsigned_16 :=
        (case Item.Of_Family is when IPv4 => IPv4_Family_Code, when IPv6 => IPv6_Family_Code);
   begin
      Data := [others => 0];
      Data (Family_At + 1) := Unsigned_8 (Code and Byte_Mask);
      Data (Family_At + 2) := Unsigned_8 (Shift_Right (Code, Byte_Bits));
      Data (Port_At + 1) := Unsigned_8 (Shift_Right (Item.Port, Byte_Bits));
      Data (Port_At + 2) := Unsigned_8 (Item.Port and Byte_Mask);
      case Item.Of_Family is
         when IPv4 =>
            for I in 1 .. IPv4_Address_Bytes loop
               Data (IPv4_Address_At + I) := NA.IPv4_Of (Item.Address) (I);
            end loop;
         when IPv6 =>
            for I in NA.Address_Index loop
               Data (IPv6_Address_At + 1 + I) := Item.Address (I);
            end loop;
      end case;
      Length := Length_Of (Item.Of_Family);
   end Encode;
end CuBit.Libc_Socket_Addresses;
