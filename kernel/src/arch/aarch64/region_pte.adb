package body Region_PTE with SPARK_Mode => On is
   function Plan (Old, Expected_Address : Unsigned_64; Mode : Access_Mode)
     return Decision
   is
      Known : constant Unsigned_64 :=
        Frame_Mask or Valid_Bit or Page_Bit or Attr_WB_Bit or
        AP_User_Bit or AP_RO_Bit or SH_IS_Bits or AF_Bit or NG_Bit or
        PXN_Bit or UXN_Bit;
      Flags : Unsigned_64;
   begin
      if Expected_Address = 0 or else (Expected_Address and not Frame_Mask) /= 0
        or else (Old and Frame_Mask) /= Expected_Address
        or else (Old and AP_User_Bit) = 0
        or else (Old and not Known) /= 0
        or else ((Old and Valid_Bit) /= 0 and then
                 (Old and AP_RO_Bit) = 0 and then (Old and UXN_Bit) = 0)
        or else (Mode /= Inaccessible and then (Old and Valid_Bit) /= 0)
      then
         return (False, Old);
      end if;

      Flags := (case Mode is
         when Inaccessible => Page_Bit or AP_RO_Bit or PXN_Bit or UXN_Bit,
         when Read_Only    => Valid_Bit or Page_Bit or AP_RO_Bit or PXN_Bit or UXN_Bit,
         when Read_Write   => Valid_Bit or Page_Bit or PXN_Bit or UXN_Bit,
         when Read_Execute => Valid_Bit or Page_Bit or AP_RO_Bit or PXN_Bit);
      return (True, (Old and not Change_Mask) or Flags);
   end Plan;
end Region_PTE;
