-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- Capability_Derivation - implementation (decisions only; no table access).
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Capability_Derivation with SPARK_Mode is

    procedure Lemma_Copy_Derives (Source : Capability; Item : Request) is
        Sent : constant CapabilityRights := Sent_Rights (Source.capType, Item.Rights);
    begin
        pragma Assert (isSubsetOf (Sent, Item.Rights));
        pragma Assert (isSubsetOf (Item.Rights, Source.rights));
        pragma Assert (for all R in CapabilityRight => (if Sent (R) then Item.Rights (R)));
        pragma Assert (for all R in CapabilityRight => (if Item.Rights (R) then Source.rights (R)));
        pragma Assert (for all R in CapabilityRight => (if Sent (R) then Source.rights (R)));
        pragma Assert (isSubsetOf (Sent, Source.rights));
    end Lemma_Copy_Derives;

    procedure Lemma_Memory_Copy (Source : Capability; Item : Request) is
    begin
        Lemma_Copy_Derives (Source, Item);
    end Lemma_Memory_Copy;

    procedure Lemma_Memory_Move (Source : Capability) is null;

    function Derive (Source : Capability; Item : Request) return Outcome is
    begin
        if Derivable (Source, Item) then
            Lemma_Copy_Derives (Source, Item);
            return (Accepted => True, Copy => Copy_Of (Source, Item));
        elsif not Transferable (Source.capType) then
            return (Accepted => False, Why => ABI.Not_Transferable);
        elsif not Source.rights (RIGHT_GRANT) then
            return (Accepted => False, Why => ABI.Insufficient_Rights);
        elsif not Copyable (Source) then
            -- A device-vector capability, or a malformed interrupt range.
            return (Accepted => False, Why => ABI.Not_Transferable);
        elsif Item.Set_Tag and then Source.capType not in CAP_ENDPOINT | CAP_NOTIFICATION then
            return (Accepted => False, Why => ABI.Invalid_Argument);
        elsif Item.Narrow and then not Range_Kind (Source.capType)
          and then Source.capType /= CAP_SCHEDULING
        then
            return (Accepted => False, Why => ABI.Invalid_Argument);
        elsif Source.capType = CAP_MEMORY and then Item.Rights (RIGHT_WRITE)
          and then Item.Rights (RIGHT_EXECUTE)
        then
            -- CD-X 2: write and execute together never leave a code
            -- object's root.
            return (Accepted => False, Why => ABI.Write_With_Execute);
        else
            -- More rights, a wider object, or a new tag on a tagged endpoint.
            return (Accepted => False, Why => ABI.Would_Amplify);
        end if;
    end Derive;

end Capability_Derivation;
