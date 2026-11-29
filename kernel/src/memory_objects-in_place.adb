-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- Memory_Objects.In_Place - implementation: each rewrite is one Replace of
-- the constructor's item.
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Memory_Objects.In_Place with SPARK_Mode is

    procedure Adopt (T : in out Tables.Table; H : Tables.Handle; Pages : Page_Count) is
    begin
        Tables.Replace (T, H, Adopted_Capability (Item (T, H), Pages),
                        Tables.Is_Bound (T, Tables.Slot_Of (H)));
    end Adopt;

    procedure Unadopt (T : in out Tables.Table; H : Tables.Handle) is
    begin
        Tables.Replace (T, H, Unadopted_Capability (Item (T, H)),
                        Tables.Is_Bound (T, Tables.Slot_Of (H)));
    end Unadopt;

    procedure Map (T : in out Tables.Table; H : Tables.Handle; Slot : Mapping_Slot) is
    begin
        Tables.Replace (T, H, Mapped_Capability (Item (T, H), Slot), Bound => True);
    end Map;

    procedure Unmap (T : in out Tables.Table; H : Tables.Handle) is
    begin
        Tables.Replace (T, H, Mapped_Capability (Item (T, H), No_Mapping_Slot), Bound => False);
    end Unmap;

    procedure Restamp (T : in out Tables.Table; H : Tables.Handle; Current : Generation) is
    begin
        Tables.Replace (T, H, Restamped_Capability (Item (T, H), Current),
                        Tables.Is_Bound (T, Tables.Slot_Of (H)));
    end Restamp;

end Memory_Objects.In_Place;
