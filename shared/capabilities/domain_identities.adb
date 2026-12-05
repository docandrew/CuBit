-------------------------------------------------------------------------------
--  CuBit OS
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Trust Domain identities proof lemmas (CTX-001).
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Domain_Identities with
   SPARK_Mode => On
is
   procedure Lemma_Encode_Injective (S1, S2 : Slot; G1, G2 : Generation) is
      I1 : constant Domain_Identity := Encode (S1, G1);
      I2 : constant Domain_Identity := Encode (S2, G2);
   begin
      if I1 = I2 then
         pragma Assert (Slot_Of (I1) = Slot_Of (I2));
         pragma Assert (Generation_Of (I1) = Generation_Of (I2));
      end if;
      if S1 /= No_Slot then
         pragma Assert (Slot_Of (I1) = S1);
         pragma Assert (Slot_Of (No_Domain) = No_Slot);
      end if;
   end Lemma_Encode_Injective;

   procedure Lemma_Decode_Encode (Id : Domain_Identity) is
      W  : constant Unsigned_64 := Unsigned_64 (Id);
      Lo : constant Unsigned_64 := W and Slot_Mask;
      Hi : constant Unsigned_64 := Shift_Right (W, Slot_Bits);
   begin
      pragma Assert (Shift_Left (Hi, Slot_Bits) = (W and not Slot_Mask));
      pragma Assert ((Shift_Left (Hi, Slot_Bits) or Lo) = W);
   end Lemma_Decode_Encode;

   procedure Lemma_From_To_Word (Id : Domain_Identity) is
   begin
      null;
   end Lemma_From_To_Word;

end Domain_Identities;
