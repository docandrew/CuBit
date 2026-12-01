-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Handles in messages (IPC-013 H1): what one entry of a message's handle
-- list sends, decided from the sender's capability alone.
--
-- @description
-- A message carries up to Max_Message_Handles handles (Capability_ABI's
-- Transfer_List). Each entry either MOVES its source (the default: the
-- capability leaves the sender's table unchanged and arrives as it was) or
-- COPIES it (Copy_Handle: a Capability_Derivation derivation, so it needs
-- RIGHT_GRANT and can only keep or narrow rights, ranges and shares, and
-- badge an untagged endpoint). Neither works for a kind that never travels
-- (Capability_Derivation.Travels: replies, CSPACE, device vectors...).
--
-- The table side (taking moved entries out of the sender's table, all or
-- nothing; installing into the receiver's) is Capability_Transfer.Moves.
--
-- Proved (gnatprove, tests/capability-transfer): every capability sent is a
-- derivation of its source (Capability_Derivation.Is_Derivation): a move is
-- the source itself, a copy never has more rights, a wider object or a new
-- tag on a tagged endpoint; a refusal names why.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces; use Interfaces;
with Capabilities; use Capabilities;
with Capability_ABI;
with Capability_Derivation;

package Capability_Transfer with SPARK_Mode is

    package ABI renames Capability_ABI;
    package CI renames Capability_Derivation;

    Max_Message_Handles : constant := ABI.Max_Message_Handles;

    subtype Handle_Count is Natural range 0 .. Max_Message_Handles;
    subtype Handle_Index is Handle_Count range 1 .. Max_Message_Handles;

    type Transfer_Mode is (Move, Copy);

    -- One decoded entry: its source's handle word, and for a copy what the
    -- copy is (rights, badge, narrowing).
    type Entry_Request is record
        Source : Unsigned_64   := ABI.No_Handle;
        Mode   : Transfer_Mode := Move;
        As     : CI.Request;
    end record;

    type Entry_Array is array (Handle_Index) of Entry_Request;

    -- The capabilities a message carries while in flight.
    type Item_Array is array (Handle_Index) of Capability;
    type Bundle is record
        Count : Handle_Count := 0;
        Items : Item_Array   := [others => NULL_CAPABILITY];
    end record;
    Empty_Bundle : constant Bundle :=
      (Count => 0, Items => [others => NULL_CAPABILITY]);

    -- Handle words a receiver got, in entry order.
    type Word_Array is array (Handle_Index) of Unsigned_64;

    ---------------------------------------------------------------------------
    -- Decoding
    ---------------------------------------------------------------------------

    -- The entry's words without Copy_Handle: a plain Derivation.
    function Without_Copy (Words : ABI.Derivation) return ABI.Derivation is
        ([Words with delta ABI.Flags => Words (ABI.Flags) and not ABI.Copy_Handle]);

    function Copies (Words : ABI.Derivation) return Boolean is
        ((Words (ABI.Flags) and ABI.Copy_Handle) /= 0);

    -- Known flag bits; a copy is a well-formed derivation; a move says
    -- nothing but its source.
    function Entry_Well_Formed (Words : ABI.Derivation) return Boolean is
        ((Words (ABI.Flags) and not ABI.Transfer_Flags) = 0
         and then (if Copies (Words)
                   then CI.Well_Formed (Without_Copy (Words))
                   else Words (ABI.Rights) = 0 and then Words (ABI.Flags) = 0
                        and then Words (ABI.Tag) = 0 and then Words (ABI.Base) = 0
                        and then Words (ABI.Length) = 0));

    function Decode_Entry (Words : ABI.Derivation) return Entry_Request is
        ((Source => Words (ABI.Source),
          Mode   => (if Copies (Words) then Copy else Move),
          As     => (if Copies (Words) then CI.Decode (Without_Copy (Words))
                     else (Rights => NO_RIGHTS, Set_Tag => False,
                           Tag => NO_AUTHORITY_TAG, Narrow => False,
                           Base => 0, Length => 0))))
    with Pre => Entry_Well_Formed (Words);

    ---------------------------------------------------------------------------
    -- Decisions
    ---------------------------------------------------------------------------

    -- Item may send Source at all.
    function Allowed (Source : Capability; Item : Entry_Request) return Boolean is
        (case Item.Mode is
            when Move => CI.Travels (Source),
            when Copy => CI.Derivable (Source, Item.As));

    -- What arrives for Item (meaningful when Allowed).
    function Sent_As (Source : Capability; Item : Entry_Request) return Capability is
        (case Item.Mode is
            when Move => CI.Moved (Source),
            when Copy => CI.Copy_Of (Source, Item.As));

    type Outcome (Accepted : Boolean := False) is record
        case Accepted is
            when True  => Sent : Capability;
            when False => Why  : ABI.Refusal := ABI.Not_Transferable;
        end case;
    end record;

    -- What Item sends of Source, or why not.
    function Decide (Source : Capability; Item : Entry_Request) return Outcome
    with Post =>
        Decide'Result.Accepted = Allowed (Source, Item)
        and then (if Decide'Result.Accepted then
                     Decide'Result.Sent = Sent_As (Source, Item)
                     and then CI.Is_Derivation (Decide'Result.Sent, Source));

    -- Whatever is sent is a derivation of its source: rights, objects and
    -- tags never widen. (A ghost lemma for the table side.)
    procedure Lemma_Sent_Derives (Source : Capability; Item : Entry_Request)
    with
        Ghost,
        Pre  => Allowed (Source, Item),
        Post => CI.Is_Derivation (Sent_As (Source, Item), Source);

end Capability_Transfer;
