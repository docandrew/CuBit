with Interfaces; use Interfaces;
package Region_PTE with Pure, SPARK_Mode => On is
   type Access_Mode is (Inaccessible, Read_Only, Read_Write, Read_Execute);

   -- AArch64 VMSAv8-64 4 KiB L3 descriptor bits
   Valid_Bit   : constant Unsigned_64 := 2 ** 0;
   Page_Bit    : constant Unsigned_64 := 2 ** 1;
   Attr_WB_Bit : constant Unsigned_64 := 2 ** 2;     -- AttrIndx = 1 (Normal WB)
   AP_User_Bit : constant Unsigned_64 := 2 ** 6;     -- AP[1] = 1 (EL0)
   AP_RO_Bit   : constant Unsigned_64 := 2 ** 7;     -- AP[2] = 1 (Read-Only)
   SH_IS_Bits  : constant Unsigned_64 := 3 * 2 ** 8; -- Inner Shareable
   AF_Bit      : constant Unsigned_64 := 2 ** 10;    -- Access Flag
   NG_Bit      : constant Unsigned_64 := 2 ** 11;    -- Non-global
   PXN_Bit     : constant Unsigned_64 := 2 ** 53;    -- Privileged Execute-Never
   UXN_Bit     : constant Unsigned_64 := 2 ** 54;    -- Unprivileged Execute-Never

   Frame_Mask  : constant Unsigned_64 := 16#0000_FFFF_FFFF_F000#;
   Change_Mask : constant Unsigned_64 :=
     Valid_Bit or Page_Bit or AP_RO_Bit or PXN_Bit or UXN_Bit;

   type Decision is record
      Allowed : Boolean;
      Value   : Unsigned_64;
   end record;

   -- Expected physical page address, not PFN. Only normal user RAM leaves;
   -- caller establishes exclusive physical ownership separately.
   function Plan (Old, Expected_Address : Unsigned_64; Mode : Access_Mode)
     return Decision
   with Post =>
     (if not Plan'Result.Allowed then Plan'Result.Value = Old
      else (Plan'Result.Value and not Change_Mask) = (Old and not Change_Mask)
        and then not ((Plan'Result.Value and Valid_Bit) /= 0 and
                      (Plan'Result.Value and AP_RO_Bit) = 0 and
                      (Plan'Result.Value and UXN_Bit) = 0));

   function Current (Value : Unsigned_64) return Access_Mode is
     (if (Value and Valid_Bit) = 0 or else (Value and Page_Bit) = 0
        or else (Value and AP_User_Bit) = 0
      then Inaccessible
      elsif (Value and AP_RO_Bit) = 0 then Read_Write
      elsif (Value and UXN_Bit) /= 0 then Read_Only
      else Read_Execute);
end Region_PTE;
