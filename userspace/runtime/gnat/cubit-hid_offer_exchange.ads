pragma Ada_2022;
with Interfaces;
package CuBit.HID_Offer_Exchange with Pure, SPARK_Mode is
   use type Interfaces.Unsigned_64;
   type Disposition is (Queued, Not_Approved, Malformed, Capacity, Unknown_Controller,
      Controller_Mismatch, GPIO_Not_Admitted, Duplicate_Device, Copy_Failed);
   for Disposition use (Queued => 1, Not_Approved => 2, Malformed => 3, Capacity => 4,
      Unknown_Controller => 5, Controller_Mismatch => 6, GPIO_Not_Admitted => 7,
      Duplicate_Device => 8, Copy_Failed => 9);
   function Valid_Disposition (Value : Interfaces.Unsigned_64) return Boolean is
     (for some D in Disposition => Disposition'Enum_Rep (D) = Value);
end CuBit.HID_Offer_Exchange;
