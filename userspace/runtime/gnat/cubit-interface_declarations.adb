------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Interface_Declarations with SPARK_Mode is

   function From_String (S : String) return Interface_Name is
      R : Interface_Name := (Length => S'Length, Text => [others => Character'Val (0)]);
   begin
      for I in 1 .. S'Length loop
         R.Text (I) := S (S'First + (I - 1));
      end loop;
      return R;
   end From_String;

   procedure Put_16 (Output : in out Bytes; At_Byte : Positive; Value : Unsigned_16)
   with Pre => At_Byte in Output'Range and then At_Byte < Output'Last;
   procedure Put_16 (Output : in out Bytes; At_Byte : Positive; Value : Unsigned_16) is
   begin
      Output (At_Byte)     := Unsigned_8 (Value and 16#FF#);
      Output (At_Byte + 1) := Unsigned_8 (Shift_Right (Value, 8));
   end Put_16;

   procedure Put_32 (Output : in out Bytes; At_Byte : Positive; Value : Unsigned_32)
   with Pre => At_Byte in Output'Range and then At_Byte <= Output'Last - 3;
   procedure Put_32 (Output : in out Bytes; At_Byte : Positive; Value : Unsigned_32) is
   begin
      for K in 0 .. 3 loop
         Output (At_Byte + K) := Unsigned_8 (Shift_Right (Value, 8 * K) and 16#FF#);
      end loop;
   end Put_32;

   procedure Encode (Item : Table; Output : out Bytes; Length : out Table_Length) is
      Needs_Start : constant Positive := 1 + Header_Bytes + Item.Offer_Total * Offer_Bytes;
   begin
      Output := [others => 0];
      Length := Encoded_Length (Item.Offer_Total, Item.Need_Total);
      Put_32 (Output, 1 + Magic_Offset, Magic);
      Put_16 (Output, 1 + Version_Offset, Format_Version);
      Output (1 + Offer_Count_Offset) := Unsigned_8 (Item.Offer_Total);
      Output (1 + Need_Count_Offset)  := Unsigned_8 (Item.Need_Total);

      for I in 1 .. Item.Offer_Total loop
         declare
            Base : constant Positive := 1 + Header_Bytes + (I - 1) * Offer_Bytes;
            O    : Offer renames Item.Offers (I);
         begin
            Output (Base + Offer_Len_Offset)     := Unsigned_8 (O.Contract.Length);
            Output (Base + Offer_Act_Offset)     := Unsigned_8 (Activation_Kind'Enum_Rep (O.Activation));
            Output (Base + Offer_Purity_Offset)  := Unsigned_8 (Purity_Class'Enum_Rep (O.Purity));
            Output (Base + Offer_Clients_Offset) := Unsigned_8 (O.Max_Clients);
            Put_16 (Output, Base + Offer_Idle_Offset, Unsigned_16 (O.Idle_Seconds));
            Put_16 (Output, Base + Offer_RAM_Offset, Unsigned_16 (O.RAM_Ceiling_MB));
            Put_16 (Output, Base + Offer_Proto_Mask_Offset, O.Protocol_Mask);
            for K in 1 .. O.Contract.Length loop
               Output (Base + Offer_Contract_Offset + K - 1) := Character'Pos (O.Contract.Text (K));
            end loop;
         end;
      end loop;

      for I in 1 .. Item.Need_Total loop
         declare
            Base : constant Positive := Needs_Start + (I - 1) * Need_Bytes;
            N    : Need renames Item.Needs (I);
         begin
            Output (Base + Need_Contract_Len_Offset) := Unsigned_8 (N.Contract.Length);
            Output (Base + Need_Binding_Len_Offset)  := Unsigned_8 (N.Binding.Length);
            Output (Base + Need_Flags_Offset)        := (if N.Optional then Flag_Optional else 0);
            for K in 1 .. N.Contract.Length loop
               Output (Base + Need_Contract_Offset + K - 1) := Character'Pos (N.Contract.Text (K));
            end loop;
            for K in 1 .. N.Binding.Length loop
               Output (Base + Need_Binding_Offset + K - 1) := Character'Pos (N.Binding.Text (K));
            end loop;
         end;
      end loop;
   end Encode;

   function Get_16 (Raw : Bytes; At_Byte : Positive) return Unsigned_16 is
     (Unsigned_16 (Raw (At_Byte)) or Shift_Left (Unsigned_16 (Raw (At_Byte + 1)), 8))
   with Pre => At_Byte in Raw'Range and then At_Byte < Raw'Last;

   function Get_32 (Raw : Bytes; At_Byte : Positive) return Unsigned_32 is
     (Unsigned_32 (Raw (At_Byte))
      or Shift_Left (Unsigned_32 (Raw (At_Byte + 1)), 8)
      or Shift_Left (Unsigned_32 (Raw (At_Byte + 2)), 16)
      or Shift_Left (Unsigned_32 (Raw (At_Byte + 3)), 24))
   with Pre => At_Byte in Raw'Range and then At_Byte <= Raw'Last - 3;

   procedure Read_Interface_Name
     (Raw    : Bytes;
      At_Pos : Positive;
      Len    : Natural;
      Item   : out Interface_Name;
      OK     : out Boolean)
   with Pre  => At_Pos in Raw'Range
                and then At_Pos <= Raw'Last - Maximum_Name_Bytes + 1,
        Post => (if OK then Valid_Interface_Name (Item));

   procedure Read_Interface_Name
     (Raw    : Bytes;
      At_Pos : Positive;
      Len    : Natural;
      Item   : out Interface_Name;
      OK     : out Boolean)
   is
   begin
      Item := (Length => 0, Text => [others => Character'Val (0)]);
      if Len not in 1 .. Maximum_Name_Bytes then
         OK := False;
         return;
      end if;
      for K in 1 .. Maximum_Name_Bytes loop
         pragma Loop_Invariant (for all J in 1 .. K - 1 =>
                                  (if J <= Len
                                   then Interface_Character (Item.Text (J))
                                   else Item.Text (J) = Character'Val (0)));
         declare
            B : constant Unsigned_8 := Raw (At_Pos + K - 1);
            C : constant Character := Character'Val (Natural (B));
         begin
            if K <= Len then
               if not Interface_Character (C) then
                  OK := False;
                  return;
               end if;
               Item.Text (K) := C;
            else
               if B /= 0 then
                  OK := False;
                  return;
               end if;
               Item.Text (K) := Character'Val (0);
            end if;
         end;
      end loop;
      Item.Length := Len;
      OK := True;
   end Read_Interface_Name;

   procedure Read_Binding_Name
     (Raw    : Bytes;
      At_Pos : Positive;
      Len    : Natural;
      Item   : out Interface_Name;
      OK     : out Boolean)
   with Pre  => At_Pos in Raw'Range
                and then At_Pos <= Raw'Last - Maximum_Name_Bytes + 1,
        Post => (if OK then Valid_Binding_Name (Item));

   procedure Read_Binding_Name
     (Raw    : Bytes;
      At_Pos : Positive;
      Len    : Natural;
      Item   : out Interface_Name;
      OK     : out Boolean)
   is
   begin
      Item := (Length => 0, Text => [others => Character'Val (0)]);
      if Len not in 1 .. Maximum_Name_Bytes then
         OK := False;
         return;
      end if;
      for K in 1 .. Maximum_Name_Bytes loop
         pragma Loop_Invariant (for all J in 1 .. K - 1 =>
                                  (if J <= Len
                                   then Binding_Character (Item.Text (J))
                                   else Item.Text (J) = Character'Val (0)));
         declare
            B : constant Unsigned_8 := Raw (At_Pos + K - 1);
            C : constant Character := Character'Val (Natural (B));
         begin
            if K <= Len then
               if not Binding_Character (C) then
                  OK := False;
                  return;
               end if;
               Item.Text (K) := C;
            else
               if B /= 0 then
                  OK := False;
                  return;
               end if;
               Item.Text (K) := Character'Val (0);
            end if;
         end;
      end loop;
      Item.Length := Len;
      if not Valid_Binding_Name (Item) then
         OK := False;
         return;
      end if;
      OK := True;
   end Read_Binding_Name;

   procedure Decode (Raw : Bytes; Result : out Table; Outcome : out Decode_Result) is
      O_Count     : Natural;
      N_Count     : Natural;
      Needs_Start : Positive;
   begin
      Result := (Offer_Total => 0,
                 Offers      => [others => (others => <>)],
                 Need_Total  => 0,
                 Needs       => [others => (others => <>)]);
      if Raw'Length < Header_Bytes then
         Outcome := Too_Short;
         return;
      end if;
      if Get_32 (Raw, 1 + Magic_Offset) /= Magic then
         Outcome := Bad_Magic;
         return;
      end if;
      if Get_16 (Raw, 1 + Version_Offset) /= Format_Version then
         Outcome := Bad_Version;
         return;
      end if;
      O_Count := Natural (Raw (1 + Offer_Count_Offset));
      N_Count := Natural (Raw (1 + Need_Count_Offset));
      if O_Count > Maximum_Offers or else N_Count > Maximum_Needs then
         Outcome := Bad_Count;
         return;
      end if;
      if Raw'Length /= Encoded_Length (O_Count, N_Count) then
         Outcome := Bad_Length;
         return;
      end if;

      for I in 1 .. O_Count loop
         pragma Loop_Invariant (Result.Offer_Total = I - 1);
         pragma Loop_Invariant (Result.Need_Total = 0);
         pragma Loop_Invariant (Valid_Table (Result));
         declare
            Base     : constant Positive := 1 + Header_Bytes + (I - 1) * Offer_Bytes;
            Act_Byte : constant Unsigned_8 := Raw (Base + Offer_Act_Offset);
            Pur_Byte : constant Unsigned_8 := Raw (Base + Offer_Purity_Offset);
            Cli_Val  : constant Natural := Natural (Raw (Base + Offer_Clients_Offset));
            Idle_Val  : constant Natural := Natural (Get_16 (Raw, Base + Offer_Idle_Offset));
            RAM_Val   : constant Natural := Natural (Get_16 (Raw, Base + Offer_RAM_Offset));
            Mask_Val  : constant Unsigned_16 := Get_16 (Raw, Base + Offer_Proto_Mask_Offset);
            Item      : Offer := (others => <>);
            Name_OK  : Boolean;
         begin
            for R in 0 .. Offer_Reserved_Bytes - 1 loop
               if Raw (Base + Offer_Reserved_First + R) /= 0 then
                  Outcome := Reserved_Nonzero;
                  return;
               end if;
            end loop;

            if Act_Byte = Activation_Kind'Enum_Rep (Eager) then
               Item.Activation := Eager;
            elsif Act_Byte = Activation_Kind'Enum_Rep (On_Demand) then
               Item.Activation := On_Demand;
            elsif Act_Byte = Activation_Kind'Enum_Rep (Per_Caller) then
               Item.Activation := Per_Caller;
            else
               Outcome := Bad_Activation;
               return;
            end if;

            if Pur_Byte = Purity_Class'Enum_Rep (Pure_Worker) then
               Item.Purity := Pure_Worker;
            elsif Pur_Byte = Purity_Class'Enum_Rep (Domain_Local) then
               Item.Purity := Domain_Local;
            elsif Pur_Byte = Purity_Class'Enum_Rep (Read_Only_Feed) then
               Item.Purity := Read_Only_Feed;
            elsif Pur_Byte = Purity_Class'Enum_Rep (Parameterized_Proxy) then
               Item.Purity := Parameterized_Proxy;
            elsif Pur_Byte = Purity_Class'Enum_Rep (Login_Helper) then
               Item.Purity := Login_Helper;
            else
               Outcome := Bad_Purity;
               return;
            end if;

            if Cli_Val not in 1 .. Maximum_Clients
              or else Idle_Val > Maximum_Idle_Seconds
              or else RAM_Val not in 1 .. Maximum_RAM_Ceiling_MB
            then
               Outcome := Bad_Limits;
               return;
            end if;
            Item.Max_Clients    := Cli_Val;
            Item.Idle_Seconds   := Idle_Val;
            Item.RAM_Ceiling_MB := RAM_Val;
            Item.Protocol_Mask  := Mask_Val;
            if not Consistent_Offer (Item) then
               Outcome := Bad_Limits;
               return;
            end if;

            Read_Interface_Name
              (Raw, Base + Offer_Contract_Offset,
               Natural (Raw (Base + Offer_Len_Offset)), Item.Contract, Name_OK);
            if not Name_OK then
               Outcome := Bad_Name;
               return;
            end if;

            for Prev in 1 .. Result.Offer_Total loop
               if Result.Offers (Prev).Contract = Item.Contract then
                  Outcome := Duplicate_Offer;
                  return;
               end if;
               if (Result.Offers (Prev).Purity = Login_Helper)
                 /= (Item.Purity = Login_Helper)
               then
                  Outcome := Bad_Purity;
                  return;
               end if;
            end loop;

            if Item.Purity = Login_Helper and then N_Count /= 0 then
               Outcome := Bad_Purity;
               return;
            end if;

            Result.Offer_Total := I;
            Result.Offers (I)  := Item;
         end;
      end loop;

      Needs_Start := 1 + Header_Bytes + O_Count * Offer_Bytes;
      for I in 1 .. N_Count loop
         pragma Loop_Invariant (Result.Offer_Total = O_Count);
         pragma Loop_Invariant (Result.Need_Total = I - 1);
         pragma Loop_Invariant (Valid_Table (Result));
         declare
            Base       : constant Positive := Needs_Start + (I - 1) * Need_Bytes;
            Flags_Byte : constant Unsigned_8 := Raw (Base + Need_Flags_Offset);
            Item       : Need;
            C_OK, B_OK : Boolean;
         begin
            if (Flags_Byte and (not Flag_Optional)) /= 0 then
               Outcome := Bad_Flags;
               return;
            end if;
            for R in 0 .. Need_Reserved_Bytes - 1 loop
               if Raw (Base + Need_Reserved_First + R) /= 0 then
                  Outcome := Reserved_Nonzero;
                  return;
               end if;
            end loop;

            Read_Interface_Name
              (Raw, Base + Need_Contract_Offset,
               Natural (Raw (Base + Need_Contract_Len_Offset)), Item.Contract, C_OK);
            if not C_OK then
               Outcome := Bad_Name;
               return;
            end if;

            Read_Binding_Name
              (Raw, Base + Need_Binding_Offset,
               Natural (Raw (Base + Need_Binding_Len_Offset)), Item.Binding, B_OK);
            if not B_OK then
               Outcome := Bad_Name;
               return;
            end if;

            Item.Optional := (Flags_Byte and Flag_Optional) /= 0;

            for Prev in 1 .. Result.Need_Total loop
               if Result.Needs (Prev).Contract = Item.Contract
                 or else Result.Needs (Prev).Binding = Item.Binding
               then
                  Outcome := Duplicate_Need;
                  return;
               end if;
            end loop;

            for Off in 1 .. Result.Offer_Total loop
               if Result.Offers (Off).Contract = Item.Contract then
                  Outcome := Self_Dependency;
                  return;
               end if;
            end loop;

            Result.Need_Total := I;
            Result.Needs (I)  := Item;
         end;
      end loop;

      Outcome := Decoded;
   end Decode;

end CuBit.Interface_Declarations;
