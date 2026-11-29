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

    procedure Revoke (O : in out Object; T : in out Tables.Table; H : Tables.Handle;
                      Result : out Revoke_Result; Began_Ending : out Boolean) is
        C : constant Capability := Item (T, H);
    begin
        if C.gen not in Generation then
            -- Generation 0 names no object's life: stale.
            Result := Stale;
            Began_Ending := False;
            return;
        end if;
        Memory_Objects.Revoke (O, C.gen, C.rights, Adopter => Adopted_Pages (C) > 0,
                               Result => Result, Began_Ending => Began_Ending);
        if Result = Revoked and then not Began_Ending then
            Tables.Replace (T, H, Restamped_Capability (C, O.Gen),
                            Tables.Is_Bound (T, Tables.Slot_Of (H)));
        end if;
    end Revoke;

end Memory_Objects.In_Place;
