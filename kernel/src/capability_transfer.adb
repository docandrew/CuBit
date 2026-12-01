-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- Capability_Transfer - implementation (decisions only; no table access).
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Capability_Transfer with SPARK_Mode is

    function Decide (Source : Capability; Item : Entry_Request) return Outcome is
        Copied : CI.Outcome;
    begin
        case Item.Mode is
            when Move =>
                if CI.Travels (Source) then
                    return (Accepted => True, Sent => CI.Moved (Source));
                else
                    return (Accepted => False, Why => ABI.Not_Transferable);
                end if;
            when Copy =>
                Copied := CI.Derive (Source, Item.As);
                if Copied.Accepted then
                    return (Accepted => True, Sent => Copied.Copy);
                else
                    return (Accepted => False, Why => Copied.Why);
                end if;
        end case;
    end Decide;

    procedure Lemma_Sent_Derives (Source : Capability; Item : Entry_Request) is
    begin
        case Item.Mode is
            when Move =>
                pragma Assert (isSubsetOf (CI.Moved (Source).rights, Source.rights));
                pragma Assert (CI.Is_Derivation (CI.Moved (Source), Source));
            when Copy =>
                CI.Lemma_Copy_Derives (Source, Item.As);
        end case;
    end Lemma_Sent_Derives;

end Capability_Transfer;
