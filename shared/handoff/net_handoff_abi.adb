------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body Net_Handoff_ABI with SPARK_Mode is

   procedure Encode_Interface
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Interface_Record)
   is
   begin
      SHA.Write_LE32 (Buf, Off + 0,  Item.If_Id);
      SHA.Write_LE32 (Buf, Off + 4,  Item.Flags);
      SHA.Write_LE16 (Buf, Off + 8,  Item.MTU);
      Buf (Off + 10) := Item.Prefix_Len;
      Buf (Off + 11) := Unsigned_8 (Item.Name_Length);
      for I in 0 .. 5 loop
         Buf (Off + 12 + I) := Item.MAC (I);
      end loop;
      SHA.Write_LE16 (Buf, Off + 18, 0);
      SHA.Write_LE32 (Buf, Off + 20, Item.IPv4_Addr);
      SHA.Write_LE32 (Buf, Off + 24, Item.Gateway_IPv4);
      SHA.Write_LE32 (Buf, Off + 28, Item.DNS_Primary);
      SHA.Write_LE32 (Buf, Off + 32, Item.DNS_Secondary);
      SHA.Write_LE32 (Buf, Off + 36, 0);
      SHA.Write_LE64 (Buf, Off + 40, Item.Lease_Expiry_S);
      for I in 1 .. Max_If_Name_Bytes loop
         if I <= Item.Name_Length then
            Buf (Off + 48 + I - 1) := Unsigned_8 (Character'Pos (Item.Name (I)));
         else
            Buf (Off + 48 + I - 1) := 0;
         end if;
      end loop;
   end Encode_Interface;

   procedure Decode_Interface
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Interface_Record;
      OK   : out Boolean)
   is
      R    : Interface_Record;
      NLen : Unsigned_8;
      Pad1 : Unsigned_16;
      Pad2 : Unsigned_32;
   begin
      Item := R;
      OK   := False;
      R.If_Id         := SHA.Read_LE32 (Buf, Off + 0);
      R.Flags         := SHA.Read_LE32 (Buf, Off + 4);
      R.MTU           := SHA.Read_LE16 (Buf, Off + 8);
      R.Prefix_Len    := Buf (Off + 10);
      NLen            := Buf (Off + 11);
      for I in 0 .. 5 loop
         R.MAC (I) := Buf (Off + 12 + I);
      end loop;
      Pad1            := SHA.Read_LE16 (Buf, Off + 18);
      R.IPv4_Addr     := SHA.Read_LE32 (Buf, Off + 20);
      R.Gateway_IPv4  := SHA.Read_LE32 (Buf, Off + 24);
      R.DNS_Primary   := SHA.Read_LE32 (Buf, Off + 28);
      R.DNS_Secondary := SHA.Read_LE32 (Buf, Off + 32);
      Pad2            := SHA.Read_LE32 (Buf, Off + 36);
      R.Lease_Expiry_S := SHA.Read_LE64 (Buf, Off + 40);

      if Pad1 /= 0 or else Pad2 /= 0
        or else R.If_Id = 0
        or else R.MTU < 576 or else R.MTU > 9000
        or else R.Prefix_Len > 32
        or else NLen = 0 or else NLen > Max_If_Name_Bytes
      then
         return;
      end if;

      R.Name_Length := Natural (NLen);
      for I in 1 .. R.Name_Length loop
         R.Name (I) := Character'Val (Buf (Off + 48 + I - 1));
      end loop;
      Item := R;
      OK   := True;
   end Decode_Interface;

   procedure Encode_Route
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Route_Record)
   is
   begin
      SHA.Write_LE32 (Buf, Off + 0,  Item.Dest_IPv4);
      Buf (Off + 4) := Item.Prefix_Len;
      Buf (Off + 5) := 0;
      SHA.Write_LE16 (Buf, Off + 6,  Item.Metric);
      SHA.Write_LE32 (Buf, Off + 8,  Item.Next_Hop);
      SHA.Write_LE32 (Buf, Off + 12, Item.If_Id);
      SHA.Write_LE32 (Buf, Off + 16, Item.Flags);
      SHA.Write_LE32 (Buf, Off + 20, 0);
      SHA.Write_LE64 (Buf, Off + 24, 0);
   end Encode_Route;

   procedure Decode_Route
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Route_Record;
      OK   : out Boolean)
   is
      R    : Route_Record;
      Pad1 : Unsigned_8;
      Pad2 : Unsigned_32;
      Pad3 : Unsigned_64;
   begin
      Item := R;
      OK   := False;
      R.Dest_IPv4  := SHA.Read_LE32 (Buf, Off + 0);
      R.Prefix_Len := Buf (Off + 4);
      Pad1         := Buf (Off + 5);
      R.Metric     := SHA.Read_LE16 (Buf, Off + 6);
      R.Next_Hop   := SHA.Read_LE32 (Buf, Off + 8);
      R.If_Id      := SHA.Read_LE32 (Buf, Off + 12);
      R.Flags      := SHA.Read_LE32 (Buf, Off + 16);
      Pad2         := SHA.Read_LE32 (Buf, Off + 20);
      Pad3         := SHA.Read_LE64 (Buf, Off + 24);
      if Pad1 /= 0 or else Pad2 /= 0 or else Pad3 /= 0
        or else R.Prefix_Len > 32
        or else R.If_Id = 0
      then
         return;
      end if;
      Item := R;
      OK   := True;
   end Decode_Route;

   procedure Encode_TLS_Policy
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : TLS_Policy_State)
   is
   begin
      SHA.Write_LE32 (Buf, Off + 0,  Item.Policy_Flags);
      SHA.Write_LE32 (Buf, Off + 4,  Item.Root_CA_Count);
      SHA.Write_LE32 (Buf, Off + 8,  Item.Active_Scope_Count);
      SHA.Write_LE32 (Buf, Off + 12, Item.Active_Conn_Count);
      SHA.Write_LE64 (Buf, Off + 16, Item.Bundle_Epoch);
      SHA.Write_LE64 (Buf, Off + 24, 0);
      for I in 0 .. 31 loop
         Buf (Off + 32 + I) := Item.Bundle_SHA256 (I);
      end loop;
   end Encode_TLS_Policy;

   procedure Decode_TLS_Policy
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out TLS_Policy_State;
      OK   : out Boolean)
   is
      T   : TLS_Policy_State;
      Res : Unsigned_64;
   begin
      Item := T;
      OK   := False;
      T.Policy_Flags       := SHA.Read_LE32 (Buf, Off + 0);
      T.Root_CA_Count      := SHA.Read_LE32 (Buf, Off + 4);
      T.Active_Scope_Count := SHA.Read_LE32 (Buf, Off + 8);
      T.Active_Conn_Count  := SHA.Read_LE32 (Buf, Off + 12);
      T.Bundle_Epoch       := SHA.Read_LE64 (Buf, Off + 16);
      Res                  := SHA.Read_LE64 (Buf, Off + 24);
      if Res /= 0 or else (T.Policy_Flags and TLS_Flag_FIPS_Only) = 0 then
         return;
      end if;
      for I in 0 .. 31 loop
         T.Bundle_SHA256 (I) := Buf (Off + 32 + I);
      end loop;
      Item := T;
      OK   := True;
   end Decode_TLS_Policy;

   function Network_State_Consistent
     (Ifs    : Interface_Array;
      Routes : Route_Array) return Boolean
   is
   begin
      for I in Ifs'Range loop
         if Ifs (I).If_Id = 0
           or else Ifs (I).MTU < 576 or else Ifs (I).MTU > 9000
           or else Ifs (I).Prefix_Len > 32
           or else Ifs (I).Name_Length = 0
         then
            return False;
         end if;
         for J in Ifs'Range loop
            if I /= J and then Ifs (I).If_Id = Ifs (J).If_Id then
               return False;
            end if;
            pragma Loop_Invariant
              (for all K in Ifs'First .. J =>
                 (if I /= K then Ifs (I).If_Id /= Ifs (K).If_Id));
         end loop;
         pragma Loop_Invariant
           (for all M in Ifs'First .. I =>
              Ifs (M).If_Id >= 1
              and then Ifs (M).MTU in 576 .. 9000
              and then Ifs (M).Prefix_Len <= 32
              and then Ifs (M).Name_Length in 1 .. Max_If_Name_Bytes
              and then (for all J in Ifs'Range =>
                          (if M /= J then Ifs (M).If_Id /= Ifs (J).If_Id)));
      end loop;

      for A in Routes'Range loop
         if Routes (A).Prefix_Len > 32 then
            return False;
         end if;
         declare
            Found : Boolean := False;
         begin
            for K in Ifs'Range loop
               if Ifs (K).If_Id = Routes (A).If_Id then
                  Found := True;
                  exit;
               end if;
               pragma Loop_Invariant
                 (for all P in Ifs'First .. K => Ifs (P).If_Id /= Routes (A).If_Id);
            end loop;
            if not Found then
               return False;
            end if;
         end;
         for B in Routes'Range loop
            if A /= B
              and then Routes (A).Dest_IPv4 = Routes (B).Dest_IPv4
              and then Routes (A).Prefix_Len = Routes (B).Prefix_Len
              and then Routes (A).If_Id = Routes (B).If_Id
            then
               return False;
            end if;
            pragma Loop_Invariant
              (for all Q in Routes'First .. B =>
                 (if A /= Q then
                    not (Routes (A).Dest_IPv4 = Routes (Q).Dest_IPv4
                         and then Routes (A).Prefix_Len = Routes (Q).Prefix_Len
                         and then Routes (A).If_Id = Routes (Q).If_Id)));
         end loop;
         pragma Loop_Invariant
           (for all P in Routes'First .. A =>
              Routes (P).Prefix_Len <= 32
              and then Interface_Exists (Ifs, Routes (P).If_Id)
              and then (for all B in Routes'Range =>
                          (if P /= B then
                             not (Routes (P).Dest_IPv4 = Routes (B).Dest_IPv4
                                  and then Routes (P).Prefix_Len = Routes (B).Prefix_Len
                                  and then Routes (P).If_Id = Routes (B).If_Id))));
      end loop;
      return True;
   end Network_State_Consistent;

end Net_Handoff_ABI;
