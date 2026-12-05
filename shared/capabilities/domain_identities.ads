-------------------------------------------------------------------------------
--  CuBit OS
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Trust Domain identities (CTX-001): the one 64-bit opaque word that names a
--  Trust Domain wherever it crosses the kernel/userspace boundary.
--
--  @description
--  Mirrors Process_Identities: a domain identity packs a kernel domain slot
--  (low 24 bits) and a monotonically advancing generation (high 40 bits).
--  A slot's generation only advances, so a Domain_Identity is never reused
--  across domain teardown/recreation (zero ABA reuse in brokers).
--
--  Proved (gnatprove --level=2, 0 pragma Assume, tests/trust-domains):
--  * Encode/Decode round-trip exactness (Slot_Of, Generation_Of, Decode_Encode);
--  * Encode injectivity: distinct (slot, generation) pairs produce distinct
--    identities, and any nonzero slot never collides with No_Domain;
--  * System_Domain is well-formed and distinct from No_Domain.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Domain_Identities with
   SPARK_Mode => On,
   Pure
is
   type Domain_Identity is private;

   No_Domain     : constant Domain_Identity;
   System_Domain : constant Domain_Identity;

   Slot_Bits       : constant := 24;
   Generation_Bits : constant := 64 - Slot_Bits;

   type Slot is mod 2 ** Slot_Bits;
   type Generation is mod 2 ** Generation_Bits;

   No_Slot            : constant Slot := 0;
   System_Slot        : constant Slot := 1;
   Initial_Generation : constant Generation := 1;

   function Slot_Of (Id : Domain_Identity) return Slot;
   function Generation_Of (Id : Domain_Identity) return Generation;

   function Encode (S : Slot; G : Generation) return Domain_Identity
   with
      Post => Slot_Of (Encode'Result) = S
              and then Generation_Of (Encode'Result) = G;

   --  Explicit ABI register/message boundary conversions only.
   function To_Word (Id : Domain_Identity) return Unsigned_64;
   function From_Word (W : Unsigned_64) return Domain_Identity
   with
      Post => To_Word (From_Word'Result) = W;

   --  Distinct (slot, generation) pairs give distinct identities, and a
   --  nonzero slot never encodes to No_Domain.
   procedure Lemma_Encode_Injective (S1, S2 : Slot; G1, G2 : Generation)
   with
      Ghost,
      Global => null,
      Post   => (if Encode (S1, G1) = Encode (S2, G2) then S1 = S2 and then G1 = G2)
                and then (if S1 /= No_Slot then Encode (S1, G1) /= No_Domain);

   --  Every identity is the exact encoding of its decoded parts.
   procedure Lemma_Decode_Encode (Id : Domain_Identity)
   with
      Ghost,
      Global => null,
      Post   => Encode (Slot_Of (Id), Generation_Of (Id)) = Id;

   --  Word round-trip exactness: From_Word is the left inverse of To_Word.
   procedure Lemma_From_To_Word (Id : Domain_Identity)
   with
      Ghost,
      Global => null,
      Post   => From_Word (To_Word (Id)) = Id;

private
   type Domain_Identity is new Unsigned_64;

   No_Domain : constant Domain_Identity := 0;

   Slot_Mask : constant Unsigned_64 := 2 ** Slot_Bits - 1;

   System_Domain : constant Domain_Identity :=
     Domain_Identity (Unsigned_64 (Initial_Generation) * (2 ** Slot_Bits)
                      + Unsigned_64 (System_Slot));

   function Slot_Of (Id : Domain_Identity) return Slot is
     (Slot (Unsigned_64 (Id) and Slot_Mask));

   function Generation_Of (Id : Domain_Identity) return Generation is
     (Generation (Shift_Right (Unsigned_64 (Id), Slot_Bits)));

   function Encode (S : Slot; G : Generation) return Domain_Identity is
     (Domain_Identity (Shift_Left (Unsigned_64 (G), Slot_Bits) or Unsigned_64 (S)));

   function To_Word (Id : Domain_Identity) return Unsigned_64 is
     (Unsigned_64 (Id));

   function From_Word (W : Unsigned_64) return Domain_Identity is
     (Domain_Identity (W));

end Domain_Identities;
