pragma Ada_2022;
package body CuBit.Network_Sections with SPARK_Mode is
   Byte_Bits : constant := 8;

   procedure Encode
     (Networks : Network_List; Count : Network_Count;
      Output : out Section_Bytes; Length : out Section_Length)
   is
      procedure Put (At_Byte : Positive; Value : Unsigned_32; Width : Positive)
      with Pre => Width <= 4 and then At_Byte <= Maximum_Bytes - Width + 1;
      procedure Put (At_Byte : Positive; Value : Unsigned_32; Width : Positive) is
      begin
         for I in 0 .. Width - 1 loop
            Output (At_Byte + I) := Unsigned_8 (Shift_Right (Value, Byte_Bits * I) and 16#FF#);
         end loop;
      end Put;
   begin
      Output := [others => 0];
      Put (1, Magic, 4);
      Put (1 + Version_At, Version, 2);
      Put (1 + Count_At, Unsigned_32 (Count), 2);
      for N in 1 .. Count loop
         for B in CuBit.Net_Address.Byte_Index loop
            Output (Header_Bytes + (N - 1) * Entry_Bytes + B + 1) := Networks (N) (B);
         end loop;
      end loop;
      Length := Length_Of (Count);
   end Encode;

   procedure Decode
     (Section : Bytes; Networks : out Network_List; Count : out Network_Count;
      Status : out Decode_Status)
   is
      function Field (At_Byte, Width : Positive) return Unsigned_32 is
        (if Width = 2
         then Unsigned_32 (Section (At_Byte)) or
              Shift_Left (Unsigned_32 (Section (At_Byte + 1)), Byte_Bits)
         else Unsigned_32 (Section (At_Byte)) or
              Shift_Left (Unsigned_32 (Section (At_Byte + 1)), Byte_Bits) or
              Shift_Left (Unsigned_32 (Section (At_Byte + 2)), 2 * Byte_Bits) or
              Shift_Left (Unsigned_32 (Section (At_Byte + 3)), 3 * Byte_Bits))
      with Pre => Width in 2 | 4 and then At_Byte in Section'Range and then
                  Section'Last - At_Byte >= Width - 1;
      Declared : Unsigned_32;
   begin
      Networks := [others => CuBit.Net_Address.Unspecified];
      Count := 0;
      if Section'Length < Header_Bytes then
         Status := Too_Short;
         return;
      elsif Field (1, 4) /= Magic then
         Status := Bad_Magic;
         return;
      elsif Field (1 + Version_At, 2) /= Version then
         Status := Bad_Version;
         return;
      end if;
      Declared := Field (1 + Count_At, 2);
      if Declared > Maximum_Networks then
         Status := Too_Many;
         return;
      elsif Section'Length /= Length_Of (Network_Count (Declared)) then
         Status := Bad_Length;
         return;
      end if;
      for N in 1 .. Network_Count (Declared) loop
         for B in CuBit.Net_Address.Byte_Index loop
            Networks (N) (B) := Section (Header_Bytes + (N - 1) * Entry_Bytes + B + 1);
         end loop;
      end loop;
      Count := Network_Count (Declared);
      Status := Decoded;
   end Decode;
end CuBit.Network_Sections;
