-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- How one capability may be derived from another (CAP-002): the kinds that
-- may be copied, the derivation request, and the rule a copy satisfies.
--
-- @description
-- A copy is a Derivation of the caller's capability: the same kind,
-- object, generation and tag, with at most the source's rights; a range
-- capability may be narrowed to a subrange, a scheduling capability to a
-- smaller share, and an untagged endpoint may be given a tag (badging, as
-- in seL4). The source must carry RIGHT_GRANT. Reply and CSPACE
-- capabilities are never copied.
--
-- Every path that copies a capability uses these rules (Capability_Transfer
-- and CAP_PROCESS Derive_Label).
--
-- Memory objects (IPC revision 2, S3a): a memory copy names the same
-- object with its kernel-written parameter cleared (never adopted, never
-- mapped); neither a copy nor a move carries RIGHT_REVOKE; a copy that keeps
-- execute has no write; a write-and-execute capability never moves (CD-X).
--
-- Proved (gnatprove, tests/capability-install, tests/capability-transfer):
-- rights never widen; a range never widens; a tag is only set on an
-- untagged endpoint; CD-X (Lemma_Memory_Copy, Lemma_Memory_Move).
-------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces; use Interfaces;
with Capabilities; use Capabilities;
with Capability_ABI;
with Realtime_Admission;
with Device_Vector_ABI;

package Capability_Derivation with SPARK_Mode is

    package ABI renames Capability_ABI;
    use type ABI.Refusal;
    package RA renames Realtime_Admission;

    ---------------------------------------------------------------------------
    -- Kinds
    ---------------------------------------------------------------------------

    -- Kinds a derivation may copy into another table. Never a reply (one-use
    -- authority of one thread), a CSPACE (scoped to its spawner), a
    -- resource quota (retired) or a hardware catalog entry.
    function Transferable (Kind : CapabilityType) return Boolean is
        (Kind in CAP_ENDPOINT | CAP_NOTIFICATION | CAP_IOPORT | CAP_IRQ |
                 CAP_PROCESS | CAP_DEVICE_MEM | CAP_SCHEDULING |
                 CAP_FIRMWARE_SNAPSHOT | CAP_PLATFORM_POWER | CAP_TRACE |
                 CAP_PROCESS_LIST | CAP_TEST_CONSOLE |
                 -- Debug sessions: procmgr passes what it minted on.
                 CAP_DEBUG_OBSERVE | CAP_DEBUG_PAUSE | CAP_DEBUG_MODIFY |
                 CAP_DEBUG_INSTRUMENT |
                 -- VM creation (VMM-001): devmgr to procmgr to the program
                 -- its startup plan approves.
                 CAP_VM_CREATE |
                 -- A notification's Wake handles (its Wait handle has no
                 -- RIGHT_GRANT, so it is never copied: Copyable).
                 CAP_NOTIFICATION_OBJECT |
                 -- Memory objects (IPC revision 2, S3a): copied and moved
                 -- within the rules below (CD-X).
                 CAP_MEMORY |
                 -- Trust Domain root authority (CTX-001): devmgr -> procmgr.
                 CAP_DOMAIN |
                 -- Hot-swap kernel upgrade authority: devmgr -> procmgr -> snapshots.
                 CAP_KERNEL_UPGRADE);

    -- Kinds whose object is a range (first, count or bytes): device memory
    -- (base, bytes), I/O ports (first port, count), interrupt vectors
    -- (first vector, count), notification roles (first role, count).
    function Range_Kind (Kind : CapabilityType) return Boolean is
        (Kind in CAP_DEVICE_MEM | CAP_IOPORT | CAP_IRQ | CAP_NOTIFICATION);

    ---------------------------------------------------------------------------
    -- Requests (decoded from ABI.Derivation, Source excluded)
    ---------------------------------------------------------------------------
    type Request is record
        Rights  : CapabilityRights := NO_RIGHTS;
        Set_Tag : Boolean := False;
        Tag     : Authority_Tag := NO_AUTHORITY_TAG;
        Narrow  : Boolean := False;
        Base    : Unsigned_64 := 0;
        Length  : Unsigned_64 := 0;
    end record;

    function Rights_Of (Mask : Unsigned_64) return CapabilityRights is
        ([RIGHT_READ    => (Mask and ABI.Right_Read) /= 0,
          RIGHT_WRITE   => (Mask and ABI.Right_Write) /= 0,
          RIGHT_EXECUTE => (Mask and ABI.Right_Execute) /= 0,
          RIGHT_GRANT   => (Mask and ABI.Right_Grant) /= 0,
          RIGHT_REVOKE  => (Mask and ABI.Right_Revoke) /= 0]);

    function Mask_Of (Rights : CapabilityRights) return Unsigned_64 is
        ((if Rights (RIGHT_READ) then ABI.Right_Read else 0) or
         (if Rights (RIGHT_WRITE) then ABI.Right_Write else 0) or
         (if Rights (RIGHT_EXECUTE) then ABI.Right_Execute else 0) or
         (if Rights (RIGHT_GRANT) then ABI.Right_Grant else 0) or
         (if Rights (RIGHT_REVOKE) then ABI.Right_Revoke else 0));

    -- The derivation words (but Source) are well formed: known rights and
    -- flag bits, a nonzero tag when one is set, no range unless narrowing.
    function Well_Formed (Words : ABI.Derivation) return Boolean is
        ((Words (ABI.Rights) and not ABI.All_Rights) = 0
         and then (Words (ABI.Flags) and not ABI.Derivation_Flags) = 0
         and then (if (Words (ABI.Flags) and ABI.Set_Tag) /= 0
                   then Words (ABI.Tag) /= NO_AUTHORITY_TAG
                   else Words (ABI.Tag) = NO_AUTHORITY_TAG)
         and then (if (Words (ABI.Flags) and ABI.Narrow) = 0
                   then Words (ABI.Base) = 0 and then Words (ABI.Length) = 0));

    function Decode (Words : ABI.Derivation) return Request is
        ((Rights  => Rights_Of (Words (ABI.Rights)),
          Set_Tag => (Words (ABI.Flags) and ABI.Set_Tag) /= 0,
          Tag     => Words (ABI.Tag),
          Narrow  => (Words (ABI.Flags) and ABI.Narrow) /= 0,
          Base    => Words (ABI.Base),
          Length  => Words (ABI.Length)))
    with Pre => Well_Formed (Words);

    ---------------------------------------------------------------------------
    -- Derivation
    ---------------------------------------------------------------------------

    -- A scheduling capability's (budget, period) in Realtime_Admission's
    -- ranges.
    function Valid_Share (Budget, Period : Unsigned_64) return Boolean is
        (Budget <= Unsigned_64 (RA.Microseconds'Last)
         and then Period in 1 .. Unsigned_64 (RA.Microseconds'Last));

    -- Child (budget, period) is no larger a share than Parent's.
    function Share_Covered (Child, Parent : ObjectRef) return Boolean is
        (Valid_Share (Child.ref, Child.param)
         and then Valid_Share (Parent.ref, Parent.param)
         and then RA.Covers (RA.Microseconds (Parent.ref),
                             RA.Microseconds (Parent.param),
                             RA.Microseconds (Child.ref),
                             RA.Microseconds (Child.param)));

    -- Copy is a derivation of Source: same kind and generation; at most
    -- Source's rights; the same object, or a narrower one (a subrange, a
    -- smaller share); the same tag, unless Source is an untagged endpoint.
    function Is_Derivation (Copy, Source : Capability) return Boolean is
        (Copy.capType = Source.capType
         and then Copy.gen = Source.gen
         and then isSubsetOf (Copy.rights, Source.rights)
         and then (Copy.object = Source.object
                   or else (Range_Kind (Source.capType)
                            and then isSubrangeOf (Copy.object, Source.object))
                   or else (Source.capType = CAP_SCHEDULING
                            and then Share_Covered (Copy.object, Source.object))
                   -- A memory copy: the same object, its kernel-written
                   -- parameter (adoption, mapping) cleared.
                   or else (Source.capType = CAP_MEMORY
                            and then Copy.object.ref = Source.object.ref
                            and then Copy.object.param = 0))
         and then (Copy.authorityTag = Source.authorityTag
                   or else (Source.capType in CAP_ENDPOINT | CAP_NOTIFICATION
                            and then Source.authorityTag = NO_AUTHORITY_TAG)));

    -- Device-vector capabilities (the device manager's vector authority, a
    -- driver's allocated block) are made by ALLOCATE_DEVICE_VECTORS only and
    -- never copied: a copy could name vectors bound to someone else.
    function Names_Device_Vectors (Item : ObjectRef) return Boolean is
        (Item.ref <= Unsigned_64 (Device_Vector_ABI.Last_Vector)
         and then (Item.param = 0
                   or else Item.ref + (Item.param - 1) >=
                           Unsigned_64 (Device_Vector_ABI.First_Vector)))
    with Pre => Item.param = 0 or else Item.param - 1 <= Unsigned_64'Last - Item.ref;

    -- Source's kind may leave its table when copied: a transferable kind,
    -- and never a device-vector capability.
    function Kind_Travels (Source : Capability) return Boolean is
        (Transferable (Source.capType)
         and then (if Source.capType = CAP_IRQ then
                      Source.object.param > 0
                      and then Source.object.param - 1 <=
                               Unsigned_64'Last - Source.object.ref
                      and then not Names_Device_Vectors (Source.object)));

    -- A read-only (non-grant) allocated device-vector block may be moved once
    -- from devmgr to its driver during bootstrap; the root vector authority
    -- carries RIGHT_GRANT and never moves or copies.
    function Movable_Device_Vectors (Source : Capability) return Boolean is
        (Source.capType = CAP_IRQ
         and then Source.object.param > 0
         and then Source.object.param - 1 <= Unsigned_64'Last - Source.object.ref
         and then Names_Device_Vectors (Source.object)
         and then not Source.rights (RIGHT_GRANT));

    -- A memory capability with both write and execute rights: a code
    -- object's root, which never leaves its holder (CD-X 3, S3A-DESIGN.md
    -- 6.1). Only procmgr's code-object authority makes one.
    function Write_And_Execute (Source : Capability) return Boolean is
        (Source.capType = CAP_MEMORY
         and then Source.rights (RIGHT_WRITE) and then Source.rights (RIGHT_EXECUTE));

    -- Source itself may leave its table (a move, Capability_Transfer): its
    -- kind travels (or it is a read-only allocated device-vector block), and
    -- it is not a write-and-execute memory capability.
    function Travels (Source : Capability) return Boolean is
        ((Kind_Travels (Source) or else Movable_Device_Vectors (Source))
         and then not Write_And_Execute (Source));

    -- Source may be copied: its kind travels and it carries RIGHT_GRANT
    -- (the right to pass it on). A write-and-execute root may be copied:
    -- the copy is never both (Derivable, CD-X 2).
    function Copyable (Source : Capability) return Boolean is
        (Kind_Travels (Source) and then Source.rights (RIGHT_GRANT));

    -- The narrower object Item asks for is inside Source's.
    function Narrowing_Within (Source : Capability; Item : Request) return Boolean is
        ((Range_Kind (Source.capType)
          and then isSubrangeOf ((ref => Item.Base, param => Item.Length),
                                 Source.object))
         or else (Source.capType = CAP_SCHEDULING
                  and then Share_Covered ((ref => Item.Base, param => Item.Length),
                                          Source.object)));

    -- Everything Item asks of Source is allowed.
    function Derivable (Source : Capability; Item : Request) return Boolean is
        (Copyable (Source)
         and then isSubsetOf (Item.Rights, Source.rights)
         and then (if Item.Set_Tag then
                      Source.capType in CAP_ENDPOINT | CAP_NOTIFICATION
                      and then Source.authorityTag = NO_AUTHORITY_TAG
                      and then Item.Tag /= NO_AUTHORITY_TAG)
         and then (if Item.Narrow then Narrowing_Within (Source, Item))
         -- CD-X 2: a memory copy that keeps execute has no write.
         and then (if Source.capType = CAP_MEMORY then
                      not (Item.Rights (RIGHT_WRITE) and then Item.Rights (RIGHT_EXECUTE))));

    -- Revoke stays with the owner (IPC revision 2, S2b; S3a for memory
    -- objects): an endpoint send capability or a memory capability that
    -- leaves its table, copied or moved, never carries RIGHT_REVOKE. Only
    -- the handle Create returns (or a process's own self endpoint) has it,
    -- so a grantee's Revoke is refused.
    function Strips_Revoke (Kind : CapabilityType) return Boolean is
        (Kind in CAP_ENDPOINT | CAP_MEMORY);

    function Sent_Rights (Kind : CapabilityType; Rights : CapabilityRights)
      return CapabilityRights is
        (if Strips_Revoke (Kind) then (Rights with delta RIGHT_REVOKE => False) else Rights)
    with Post => isSubsetOf (Sent_Rights'Result, Rights)
                 and then (if Strips_Revoke (Kind) then not Sent_Rights'Result (RIGHT_REVOKE));

    -- Source as it arrives when moved: itself, but for an endpoint's
    -- RIGHT_REVOKE.
    function Moved (Source : Capability) return Capability is
        ((Source with delta rights => Sent_Rights (Source.capType, Source.rights)));

    -- A memory capability's object as a copy carries it: the same object,
    -- with the kernel-written parameter (adopted pages, mapping) cleared, so
    -- a copy is never adopted and never mapped.
    function Memory_Copy_Object (Source : ObjectRef) return ObjectRef is
        ((ref => Source.ref, param => 0));

    -- The copy Item asks for (meaningful when Derivable).
    function Copy_Of (Source : Capability; Item : Request) return Capability is
        ((capType      => Source.capType,
          rights       => Sent_Rights (Source.capType, Item.Rights),
          authorityTag => (if Item.Set_Tag then Item.Tag else Source.authorityTag),
          object       => (if Source.capType = CAP_MEMORY
                           then Memory_Copy_Object (Source.object)
                           elsif Item.Narrow
                           then (ref => Item.Base, param => Item.Length)
                           else Source.object),
          gen          => Source.gen));

    -- What Item asks of Source derives from it: Sent_Rights only narrows
    -- the rights Item asked for, which Source has (transitivity, element by
    -- element).
    procedure Lemma_Copy_Derives (Source : Capability; Item : Request)
    with Ghost,
         Pre  => Derivable (Source, Item),
         Post => Is_Derivation (Copy_Of (Source, Item), Source);

    -- What an in-place rewrite of a capability (Capability_Tables.Replace,
    -- whose precondition this is in the kernel's tables) may change
    -- (S3A-DESIGN.md 2, design review 1 #9; slice 1 review #2). Never its
    -- kind, its object or its tag. Two forms:
    --
    -- Keeping: adopt, unadopt, map, unmap. The parameter may change and the
    -- rights only narrow; the generation stays, so a stale capability is
    -- never written back as current.
    function Replaceable_Keeping (New_Item, Old_Item : Capability) return Boolean is
        (New_Item.capType = Old_Item.capType
         and then New_Item.object.ref = Old_Item.object.ref
         and then New_Item.authorityTag = Old_Item.authorityTag
         and then New_Item.gen = Old_Item.gen
         and then isSubsetOf (New_Item.rights, Old_Item.rights));

    -- C carries the authority to revoke its object: RIGHT_REVOKE, which
    -- no copy or move carries (Strips_Revoke), so only the object's
    -- creator holds it. The one place a kind adds its own revoke authority
    -- (S2b: the endpoint receive holder, if that is by kind).
    function Holds_Revoke (C : Capability) return Boolean is
        (C.rights (RIGHT_REVOKE));

    -- Re-stamp, for any kind whose Revoke advances its object's generation
    -- and keeps the revoker's own capability (a memory object's root; S2b's
    -- endpoint receive holder): the revoker's capability, which holds the
    -- revoke authority, unchanged but one generation on. Nothing else may
    -- move a generation in place.
    function Restamps (New_Item, Old_Item : Capability) return Boolean is
        (Holds_Revoke (Old_Item)
         and then Old_Item.gen < Generation'Last
         and then New_Item = (Old_Item with delta gen => Old_Item.gen + 1));

    -- The re-stamped capability. Current is the object's generation after
    -- its Revoke advanced it, read under the object's lock: so the
    -- capability re-stamped is the one whose generation was the object's
    -- before (the revoker's, current when Revoke checked it), never a stale
    -- one, and it comes out current. The caller's object rule supplies
    -- Current; the table's rule (Restamps) holds whatever it is.
    function Restamped (C : Capability; Current : Generation) return Capability is
        ((C with delta gen => Current))
    with Pre  => Holds_Revoke (C) and then C.gen < Generation'Last
                 and then Current = C.gen + 1,
         Post => Restamps (Restamped'Result, C) and then Restamped'Result.gen = Current;

    function Replaceable (New_Item, Old_Item : Capability) return Boolean is
        (Replaceable_Keeping (New_Item, Old_Item) or else Restamps (New_Item, Old_Item));

    -- CD-X (S3A-DESIGN.md 6.1), for a memory capability:
    -- (1) a copy or a move has execute only if its source has it;
    -- (2) a copy that has execute has no write;
    -- (3) nothing that leaves a table, copied or moved, has both;
    -- and neither carries RIGHT_REVOKE, and a copy is never adopted or
    -- mapped.
    procedure Lemma_Memory_Copy (Source : Capability; Item : Request)
    with Ghost,
         Pre  => Source.capType = CAP_MEMORY and then Derivable (Source, Item),
         Post => (if Copy_Of (Source, Item).rights (RIGHT_EXECUTE)
                  then Source.rights (RIGHT_EXECUTE))
                 and then not (Copy_Of (Source, Item).rights (RIGHT_WRITE)
                               and then Copy_Of (Source, Item).rights (RIGHT_EXECUTE))
                 and then not Copy_Of (Source, Item).rights (RIGHT_REVOKE)
                 and then Copy_Of (Source, Item).object.param = 0
                 and then Copy_Of (Source, Item).object.ref = Source.object.ref;

    procedure Lemma_Memory_Move (Source : Capability)
    with Ghost,
         Pre  => Source.capType = CAP_MEMORY and then Travels (Source),
         Post => (if Moved (Source).rights (RIGHT_EXECUTE) then Source.rights (RIGHT_EXECUTE))
                 and then not (Moved (Source).rights (RIGHT_WRITE)
                               and then Moved (Source).rights (RIGHT_EXECUTE))
                 and then not Moved (Source).rights (RIGHT_REVOKE)
                 and then Moved (Source).object = Source.object;

    type Outcome (Accepted : Boolean := False) is record
        case Accepted is
            when True  => Copy : Capability;
            when False => Why  : ABI.Refusal := ABI.Invalid_Argument;
        end case;
    end record;

    -- The copy Item asks of Source, or why not.
    function Derive (Source : Capability; Item : Request) return Outcome
    with Post =>
        Derive'Result.Accepted = Derivable (Source, Item)
        and then (if Derive'Result.Accepted then
                     Derive'Result.Copy = Copy_Of (Source, Item)
                     and then Is_Derivation (Derive'Result.Copy, Source)
                     and then (if Strips_Revoke (Source.capType) then
                                 not Derive'Result.Copy.rights (RIGHT_REVOKE))
                     and then (if Source.capType = CAP_MEMORY then
                                 not (Derive'Result.Copy.rights (RIGHT_WRITE)
                                      and then Derive'Result.Copy.rights (RIGHT_EXECUTE))))
        -- Its own refusal word (class G): a memory copy asked for write and
        -- execute together, and nothing else was wrong.
        and then (if not Derive'Result.Accepted then
                     (Derive'Result.Why = ABI.Write_With_Execute) =
                       (Copyable (Source)
                        and then Source.capType = CAP_MEMORY
                        and then not Item.Set_Tag and then not Item.Narrow
                        and then Item.Rights (RIGHT_WRITE)
                        and then Item.Rights (RIGHT_EXECUTE)));

end Capability_Derivation;
