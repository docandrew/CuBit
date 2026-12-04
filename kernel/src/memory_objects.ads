-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Memory objects (IPC revision 2, S3a): the state of one object and of one
-- mapping, and the rules of every change to them, in SPARK
-- (tests/memory-objects; design ipc-model/S3A-DESIGN.md, revision b).
--
-- @description
-- A memory object is a fixed number of frames that capabilities name by
-- (object, generation). A capability is current when its generation is the
-- object's and the object is Live; anything else is stale and changes
-- nothing here. The kernel (Process.Memory_Objects) holds the object's
-- lock around the Object transitions and the holder's address-space lock
-- around the Progress ones; the object's identity and generation, the
-- frames, PTEs, TLB rounds and accounts are the kernel's.
--
-- Object: the counts of current capabilities (Handles, Writers, Adopters),
-- of mappings that may still show the frames (Attached: from Map_Begin
-- until the mapping's retirement is final, after a covering TLB round),
-- Sealed (one-way; executable mappings need it, writable ones are refused
-- after it), the creator's life, and one mapping per process (Mapped_By).
--
-- Mapping: its object-lock view (phase, mode, holder, the generation it
-- was made with, marked by a Revoke or End, detached by a Close) and its
-- address-space view (Progress: pages installed, the retire cursor, the
-- pass, Unmap_After, the TLB round counter read after its last edit).
--
-- Proved (gnatprove level 2, tests/memory-objects):
--   MO-1 the frames are released exactly when no current capability and no
--        attached mapping remain, never while Quarantined (Release_Ended:
--        only once Ended);
--   MO-2 a mapping's mode lies within its capability's rights;
--   MO-3 an executable mapping exists only if Sealed; once Sealed, no
--        writable mapping is ever attached again;
--   MO-4 a stale capability changes nothing;
--   MO-5 Revoke keeps exactly the revoker's own capability counted and
--        marks exactly the attached mappings of an older generation; it
--        needs RIGHT_REVOKE;
--   MO-6 Ending exactly when the creator is dead and no current adopter is
--        left, by any path;
--   MO-7 Install adds a chunk only while no retire pass is set;
--   MO-8 a Live object always has a generation left for End; Revoke stops
--        one short of the limit; Create refuses a generation with no End
--        left (so it is always callable);
--   MO-9 a mapping is finalized only after a TLB round that began after its
--        last edit has completed, and at most once; a re-homed one is gone
--        only after its clear pass is covered the same way;
--   MO-10 the capabilities Adopt, Unadopt, Map and Unmap write back keep
--        the generation, kind, object, tag and rights; a revoker's re-stamp
--        is its current capability one generation on (Replaceable, and
--        In_Place proves each Replace's precondition);
--   MO-11 the provenance gate: Seal only with write and execute and a
--        current code-object authority.
-- Assumed, not proved (the glue's correspondence, reviewed and tested by
-- memory-objects-check): the kernel calls these transitions at the points
-- the design names, under the locks it names, and keeps the counts equal
-- to the capabilities and mappings that exist.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Capabilities; use Capabilities;
with Capability_Derivation;

package Memory_Objects with SPARK_Mode is

    ---------------------------------------------------------------------------
    -- Sizes
    ---------------------------------------------------------------------------
    -- One frame index: a directory page of 512 index pages of 512 frames.
    Index_Entries : constant := 512;
    Maximum_Pages : constant := Index_Entries * Index_Entries;
    subtype Page_Count is Positive range 1 .. Maximum_Pages;
    subtype Page_Total is Natural range 0 .. Maximum_Pages;

    -- Every current capability is in some table: at most every process's
    -- whole table (256 processes x 32768 slots).
    Maximum_References : constant := 2 ** 23;
    subtype Reference_Count is Natural range 0 .. Maximum_References;

    -- The processes that may hold a mapping (Process.ProcessID's range).
    type Holder_Id is range 0 .. 255;
    type Holder_Set is array (Holder_Id) of Boolean;
    No_Holders : constant Holder_Set := [others => False];

    -- The object generation (Object_Table's ledger plus one, never 0).
    subtype Generation is Unsigned_32 range 1 .. Unsigned_32'Last;
    Generation_Limit : constant Generation := Unsigned_32'Last - 1;

    -- The Generation_Limit of the kernel's Objects table (Object_Table,
    -- whose ledger generation is the object's minus one). With it, a
    -- ledger that Invalidate can still advance is one whose object can
    -- still End; and Create refuses (Generation_Exhausted) exactly the slot
    -- at the ledger's limit, which its Release then retires for ever.
    Table_Generation_Limit : constant Unsigned_32 := Generation_Limit - 1;

    -- TLB round counters (TLB_Shootdown.Rounds_Begun / Rounds_Completed).
    subtype Round_Number is Unsigned_64;

    ---------------------------------------------------------------------------
    -- The object
    ---------------------------------------------------------------------------
    type Object_State is (Live, Ending, Ended, Quarantined);

    type Mapping_Mode is (Map_Read, Map_Read_Write, Map_Read_Execute);

    type Object is record
        State            : Object_State := Live;
        Gen              : Generation := 1;
        Pages            : Page_Count := 1;
        Sealed           : Boolean := False;
        Creator_Live     : Boolean := True;
        Handles          : Reference_Count := 0;
        Writers          : Reference_Count := 0;
        Adopters         : Reference_Count := 0;
        Attached         : Reference_Count := 0;
        Read_Attached    : Reference_Count := 0;
        Writable_Attached : Reference_Count := 0;
        Exec_Attached    : Reference_Count := 0;
        Retiring_Marked  : Reference_Count := 0;
        Mapped_By        : Holder_Set := No_Holders;
        -- The frames were released (the record goes with them).
        Released         : Boolean := False;
    end record;

    -- The object's own rules.
    function Valid (O : Object) return Boolean is
      (O.Writers <= O.Handles
       and then O.Adopters <= O.Handles
       and then O.Attached = O.Read_Attached + O.Writable_Attached + O.Exec_Attached
       -- MO-3
       and then (if O.Exec_Attached > 0 then O.Sealed)
       and then (if O.Sealed then O.Writable_Attached = 0)
       -- MO-8
       and then (if O.State = Live then O.Gen <= Generation_Limit - 1)
       -- MO-6
       and then (if O.State = Live and then not O.Creator_Live then O.Adopters > 0)
       and then (if O.State /= Live then O.Handles = 0)
       and then (if O.State = Ended then O.Retiring_Marked = 0)
       -- MO-1
       and then (if O.Released then
                   O.Handles = 0 and then O.Attached = 0
                   and then O.State /= Quarantined));

    -- No current capability and no attached mapping: the frames may go.
    function Releasable (O : Object) return Boolean is
      (O.Handles = 0 and then O.Attached = 0 and then O.State /= Quarantined);

    -- A capability of generation Gen is current.
    function Current (O : Object; Gen : Generation) return Boolean is
      (O.State = Live and then Gen = O.Gen);

    -- A transition that kept the object's history: one-way flags stay.
    function Kept (Before, After : Object) return Boolean is
      ((if Before.Sealed then After.Sealed)
       and then (if not Before.Creator_Live then not After.Creator_Live)
       and then After.Gen >= Before.Gen
       and then After.Pages = Before.Pages
       and then (if Before.State = Quarantined then After.State = Quarantined))
    with Ghost;

    ---------------------------------------------------------------------------
    -- Rights
    ---------------------------------------------------------------------------
    function Permits (Rights : CapabilityRights; Mode : Mapping_Mode) return Boolean is
      (Rights (RIGHT_READ)
       and then (case Mode is
                   when Map_Read    => True,
                   when Map_Read_Write   => Rights (RIGHT_WRITE),
                   when Map_Read_Execute => Rights (RIGHT_EXECUTE)));

    function Bit (B : Boolean) return Natural is (if B then 1 else 0);

    ---------------------------------------------------------------------------
    -- Life
    ---------------------------------------------------------------------------
    type Create_Result is (Created, Generation_Exhausted);

    -- A new object: its creator holds the one root capability (Rights).
    -- Always callable: a generation with no End left (the slot's ledger at
    -- Table_Generation_Limit) is refused, and the record is released (its
    -- slot retires).
    procedure Create (O : out Object; Gen : Generation; Pages : Page_Count;
                      Rights : CapabilityRights; Result : out Create_Result)
    with Post => Valid (O) and then O.Gen = Gen and then O.Pages = Pages
                 and then (Result = Created) = (Gen <= Generation_Limit - 1)
                 and then (if Result = Created then
                             O.State = Live and then O.Creator_Live
                             and then not O.Sealed and then O.Handles = 1
                             and then O.Writers = Bit (Rights (RIGHT_WRITE))
                             and then O.Adopters = 0 and then O.Attached = 0
                             and then not Releasable (O) and then not O.Released
                           else
                             O.State = Ended and then O.Handles = 0
                             and then O.Attached = 0 and then O.Released);

    -- A copy (at a meeting, or a derive) entered a table. Counted only when
    -- current (MO-4: a stale copy arrives stale and is never counted).
    procedure Copy_Counted (O : in out Object; Gen : Generation; Writable : Boolean)
    with Pre  => Valid (O) and then not O.Released
                 and then O.Handles < Maximum_References,
         Post => Valid (O) and then Kept (O'Old, O) and then not O.Released
                 and then (if Current (O'Old, Gen) then
                             O = (O'Old with delta Handles => O'Old.Handles + 1,
                                                    Writers => O'Old.Writers + Bit (Writable))
                           else O = O'Old);

    -- What a close (or an exit's close) did.
    type Close_Result is record
        Counted      : Boolean := False;  -- it was current: counts fell
        Began_Ending : Boolean := False;  -- the last adopter left a dead creator
        Release      : Boolean := False;  -- the frames go now (MO-1)
    end record;

    -- A capability of generation Gen left its table (Close, an exit). Its
    -- adoption counts only if it is current.
    procedure Close (O : in out Object; Gen : Generation; Writable, Adopted : Boolean;
                     Result : out Close_Result)
    with Pre  => Valid (O) and then not O.Released
                 and then (if Current (O, Gen) then
                             O.Handles > 0
                             and then (if Writable then O.Writers > 0
                                       else O.Writers < O.Handles)
                             and then (if Adopted then O.Adopters > 0
                                       else O.Adopters < O.Handles)),
         Post => Valid (O) and then Kept (O'Old, O)
                 and then Result.Counted = Current (O'Old, Gen)
                 and then (if not Result.Counted then O = O'Old and then not Result.Release)
                 and then (if Result.Counted and then not Result.Began_Ending then
                             O = (O'Old with delta Handles => O'Old.Handles - 1,
                                                   Writers => O'Old.Writers - Bit (Writable),
                                                   Adopters => O'Old.Adopters - Bit (Adopted),
                                                   Released => O.Released))
                 and then Result.Began_Ending =
                            (Result.Counted and then not O'Old.Creator_Live
                             and then Adopted and then O'Old.Adopters = 1)
                 and then (if Result.Began_Ending then
                             O.State = Ending and then O.Gen = O'Old.Gen + 1
                             and then O.Handles = 0 and then O.Adopters = 0
                             and then O.Attached = O'Old.Attached)
                 and then Result.Release = (Releasable (O) and then not Releasable (O'Old))
                 and then O.Released = Result.Release;

    -- Adopt: the holder's reservation succeeded (Reserved); a current,
    -- not yet adopted capability becomes an adopter.
    type Adopt_Result is (Adopted, Already_Adopted, Stale, Not_Reserved);

    procedure Adopt (O : in out Object; Gen : Generation; Already, Reserved : Boolean;
                     Result : out Adopt_Result)
    with Pre  => Valid (O) and then not O.Released
                 and then (if Current (O, Gen) and then not Already then O.Adopters < O.Handles),
         Post => Valid (O) and then Kept (O'Old, O) and then not O.Released
                 and then Result = (if not Current (O'Old, Gen) then Stale
                                    elsif Already then Already_Adopted
                                    elsif not Reserved then Not_Reserved
                                    else Adopted)
                 and then (if Result = Adopted then
                             O = (O'Old with delta Adopters => O'Old.Adopters + 1)
                           else O = O'Old);

    -- Unadopt: a current adopted capability gives its adoption back (a
    -- stale one only refunds its holder: nothing here).
    procedure Unadopt (O : in out Object; Gen : Generation; Result : out Close_Result)
    with Pre  => Valid (O) and then not O.Released
                 and then (if Current (O, Gen) then O.Adopters > 0),
         Post => Valid (O) and then Kept (O'Old, O) and then not O.Released
                 and then Result.Counted = Current (O'Old, Gen)
                 and then not Result.Release
                 and then (if not Result.Counted then O = O'Old)
                 and then Result.Began_Ending =
                            (Result.Counted and then not O'Old.Creator_Live
                             and then O'Old.Adopters = 1)
                 and then (if Result.Counted and then not Result.Began_Ending then
                             O = (O'Old with delta Adopters => O'Old.Adopters - 1))
                 and then (if Result.Began_Ending then
                             O.State = Ending and then O.Gen = O'Old.Gen + 1
                             and then O.Handles = 0 and then O.Adopters = 0
                             and then O.Attached = O'Old.Attached);

    -- The creator exited: with no adopter, the object ends (MO-6).
    procedure Creator_Exit (O : in out Object; Began_Ending : out Boolean)
    with Pre  => Valid (O) and then not O.Released,
         Post => Valid (O) and then Kept (O'Old, O) and then not O.Released
                 and then not O.Creator_Live
                 and then Began_Ending = (O'Old.State = Live and then O'Old.Adopters = 0)
                 and then (if Began_Ending then O.State = Ending and then O.Gen = O'Old.Gen + 1)
                 and then (if not Began_Ending then
                             O = (O'Old with delta Creator_Live => False));

    ---------------------------------------------------------------------------
    -- Creator-exit deferred-accounting invariant (MO-9)
    ---------------------------------------------------------------------------
    -- Distinct role types prevent mixing up an object's billed Creator, an
    -- exiting process whose deferred flag is being computed, and a mapping's
    -- Holder_Id.
    type Creator_Id is range 0 .. 255;
    type Exiting_Id is range 0 .. 255;
    No_Creator_Id : constant Creator_Id := 0;
    No_Exiting_Id : constant Exiting_Id := 0;
    subtype Valid_Exiting_Id is Exiting_Id range 1 .. Exiting_Id'Last;

    type Freeing_Mode is (Not_Freeing, Sync_Freeing, Async_Reaper);

    function Creator_Matches (Creator : Creator_Id; Exiting : Valid_Exiting_Id) return Boolean is
      (Creator /= No_Creator_Id and then Natural (Creator) = Natural (Exiting));

    -- MO-9: an object billed to Exiting keeps Exiting's memory account charged
    -- past Release_Held whenever it transitions to Freeing asynchronously
    -- (Async_Reaper) OR stays not Released.
    function Accounting_Deferred
      (O       : Object;
       Creator : Creator_Id;
       Exiting : Valid_Exiting_Id;
       Mode    : Freeing_Mode) return Boolean is
      (Creator_Matches (Creator, Exiting)
       and then (Mode = Async_Reaper or else not O.Released));

    procedure Note_Exit_Accounting
      (O        : Object;
       Creator  : Creator_Id;
       Exiting  : Valid_Exiting_Id;
       Mode     : Freeing_Mode;
       Deferred : in out Boolean)
    with Pre  => Valid (O)
                 and then (if Mode = Sync_Freeing then O.Released),
         Post => Deferred =
                   (Deferred'Old
                    or else Accounting_Deferred (O, Creator, Exiting, Mode))
                 and then (if Creator_Matches (Creator, Exiting)
                             and then (Mode = Async_Reaper or else not O.Released)
                           then Deferred);

    ---------------------------------------------------------------------------
    -- Revoke and Seal
    ---------------------------------------------------------------------------
    type Revoke_Result is (Revoked, Stale, Rights_Refused, Epoch_Exhausted);

    -- Revoke by the revoker's capability (generation Gen, Rights, Adopter:
    -- whether it is adopted). It needs RIGHT_REVOKE, which only the root
    -- has (copies and moves strip it). The generation advances; the
    -- revoker's capability is the only one counted. The kernel then marks
    -- the old generation's mappings (Mark).
    procedure Revoke (O : in out Object; Gen : Generation; Rights : CapabilityRights;
                      Adopter : Boolean;
                      Result : out Revoke_Result; Began_Ending : out Boolean)
    with Pre  => Valid (O) and then not O.Released,
         Post => Valid (O) and then Kept (O'Old, O) and then not O.Released
                 and then Result = (if not Current (O'Old, Gen) then Stale
                                    elsif not Rights (RIGHT_REVOKE) then Rights_Refused
                                    elsif O'Old.Gen >= Generation_Limit - 1 then Epoch_Exhausted
                                    else Revoked)
                 and then (if Result /= Revoked then O = O'Old and then not Began_Ending)
                 and then (if Result = Revoked then
                             Rights (RIGHT_REVOKE)
                             and then O.Gen = O'Old.Gen + 1
                             and then Began_Ending =
                                        (not O'Old.Creator_Live and then not Adopter)
                             and then (if not Began_Ending then
                                         O.State = Live and then O.Handles = 1
                                         and then O.Writers = Bit (Rights (RIGHT_WRITE))
                                         and then O.Adopters = Bit (Adopter)
                                       else O.State = Ending and then O.Handles = 0)
                             and then O.Attached = O'Old.Attached
                             and then O.Sealed = O'Old.Sealed);

    -- End (no adopter is left of a dead creator, or the object must go):
    -- the generation advances, every capability is stale; the kernel marks
    -- every attached mapping.
    procedure End_Object (O : in out Object)
    with Pre  => Valid (O) and then not O.Released and then O.State = Live,
         Post => Valid (O) and then Kept (O'Old, O) and then not O.Released
                 and then O.State = Ending and then O.Gen = O'Old.Gen + 1
                 and then O.Handles = 0 and then O.Writers = 0 and then O.Adopters = 0
                 and then O.Attached = O'Old.Attached;

    -- Trust Domain teardown (CTX-001, TD-5): forcibly ends a domain-owned
    -- object when Live, overriding any broker adoption (O.Adopters > 0) so no
    -- multi-domain broker can keep a torn-down domain's memory alive.
    procedure End_For_Domain_Teardown
      (O            : in out Object;
       Began_Ending : out Boolean)
    with Pre  => Valid (O) and then not O.Released,
         Post => Valid (O) and then Kept (O'Old, O) and then not O.Released
                 and then Began_Ending = (O'Old.State = Live)
                 and then O.State /= Live
                 and then O.Handles = 0 and then O.Writers = 0 and then O.Adopters = 0
                 and then not Current (O, O'Old.Gen)
                 and then (if Began_Ending then
                              O.State = Ending and then O.Gen = O'Old.Gen + 1
                              and then O.Attached = O'Old.Attached
                              and then O.Retiring_Marked = O'Old.Retiring_Marked
                           else
                              O = O'Old);

    -- Every marked mapping is final: Ending becomes Ended.
    procedure Finish_Ending (O : in out Object)
    with Pre  => Valid (O) and then not O.Released,
         Post => Valid (O) and then Kept (O'Old, O) and then not O.Released
                 and then (if O'Old.State = Ending and then O'Old.Retiring_Marked = 0
                           then O = (O'Old with delta State => Ended)
                           else O = O'Old);

    -- An object that ended with no attached mapping left (Creator_Exit,
    -- Revoke or Unadopt began its ending; Finish_Ending made it Ended)
    -- releases its frames now (MO-1): only Ended, never while a mapping
    -- may still show them. Close and Finalize release by their own
    -- Release; this is the release of every other path (S3A-DESIGN.md
    -- revision c).
    procedure Release_Ended (O : in out Object; Release : out Boolean)
    with Pre  => Valid (O) and then not O.Released,
         Post => Valid (O) and then Kept (O'Old, O)
                 and then Release = (O'Old.State = Ended and then Releasable (O'Old))
                 and then O = (O'Old with delta Released => Release);

    type Seal_Result is
      (Sealed_Now, Already_Sealed, Stale, Rights_Refused, Not_Authorized, Writable_Mapped);

    -- Seal by a capability of generation Gen with Rights. It needs write
    -- and execute (only the root has both) and procmgr's code-object
    -- authority: Authority_Current is the kernel's lookup of a current
    -- CAP_EXECUTABLE_MEMORY handle with RIGHT_WRITE (S3A-DESIGN.md 6.1).
    -- The provenance gate: nothing seals without both.
    procedure Seal (O : in out Object; Gen : Generation; Rights : CapabilityRights;
                    Authority_Current : Boolean; Result : out Seal_Result)
    with Pre  => Valid (O) and then not O.Released,
         Post => Valid (O) and then Kept (O'Old, O) and then not O.Released
                 and then Result =
                   (if not Current (O'Old, Gen) then Stale
                    elsif not (Rights (RIGHT_WRITE) and then Rights (RIGHT_EXECUTE))
                    then Rights_Refused
                    elsif not Authority_Current then Not_Authorized
                    elsif O'Old.Sealed then Already_Sealed
                    elsif O'Old.Writable_Attached > 0 then Writable_Mapped
                    else Sealed_Now)
                 and then (if O.Sealed and then not O'Old.Sealed then
                             Rights (RIGHT_WRITE) and then Rights (RIGHT_EXECUTE)
                             and then Authority_Current)
                 and then (if Result = Sealed_Now then O = (O'Old with delta Sealed => True)
                           else O = O'Old);

    -- The object failed a transition (a PTE the kernel expected is gone):
    -- nothing new, its frames never released.
    procedure Quarantine (O : in out Object)
    with Pre  => Valid (O) and then not O.Released,
         Post => Valid (O) and then O = (O'Old with delta State => Quarantined,
                                                      Handles => 0, Writers => 0,
                                                      Adopters => 0);

    ---------------------------------------------------------------------------
    -- Mappings: the object-lock view
    ---------------------------------------------------------------------------
    type Mapping_Phase is (Installing, Live_Mapping, Retiring, Swapped, Gone);
    type Pass_Kind is (None, Swap, Clear);

    type Mapping is record
        Phase    : Mapping_Phase := Gone;
        Mode     : Mapping_Mode := Map_Read;
        Holder   : Holder_Id := 0;
        Gen      : Generation := 1;
        Marked   : Boolean := False;
        Detached : Boolean := False;
    end record;

    function Attached (M : Mapping) return Boolean is
      (M.Phase in Installing | Live_Mapping | Retiring);

    -- An Installing or Live mapping has had no Unmap and no Close: those
    -- make it Retiring (Detach), so it is never Live with a pass set.
    function Mapping_Valid (M : Mapping) return Boolean is
      ((if M.Marked then Attached (M)) and then (if M.Detached then M.Phase /= Swapped)
       and then (if M.Detached then M.Phase not in Installing | Live_Mapping));

    type Map_Result is
      (Mapped, Stale, Rights_Refused, Sealed_Refused, Not_Sealed, Already_Mapped);

    -- Map_Begin by a current capability with Rights, for Holder: the
    -- mapping is counted from now until its retirement is final.
    procedure Map_Begin (O : in out Object; Gen : Generation; Rights : CapabilityRights;
                         Mode : Mapping_Mode; Holder : Holder_Id;
                         M : out Mapping; Result : out Map_Result)
    with Pre  => Valid (O) and then not O.Released and then O.Attached < Maximum_References,
         Post => Valid (O) and then Kept (O'Old, O) and then not O.Released
                 and then Result =
                   (if not Current (O'Old, Gen) then Stale
                    elsif not Permits (Rights, Mode) then Rights_Refused
                    elsif Mode = Map_Read_Write and then O'Old.Sealed then Sealed_Refused
                    elsif Mode = Map_Read_Execute and then not O'Old.Sealed then Not_Sealed
                    elsif O'Old.Mapped_By (Holder) then Already_Mapped
                    else Mapped)
                 and then (if Result = Mapped then
                             Mapping_Valid (M) and then M.Phase = Installing
                             and then M.Mode = Mode and then M.Holder = Holder
                             and then M.Gen = O'Old.Gen and then not M.Marked
                             and then not M.Detached
                             -- MO-2
                             and then Permits (Rights, M.Mode)
                             and then O = (O'Old with delta
                                Attached => O'Old.Attached + 1,
                                Read_Attached =>
                                  O'Old.Read_Attached + Bit (Mode = Map_Read),
                                Writable_Attached =>
                                  O'Old.Writable_Attached + Bit (Mode = Map_Read_Write),
                                Exec_Attached =>
                                  O'Old.Exec_Attached + Bit (Mode = Map_Read_Execute),
                                Mapped_By => [O'Old.Mapped_By with delta Holder => True])
                           else O = O'Old);

    -- Install finished: Live, unless it was marked or detached meanwhile
    -- (then it retires itself).
    procedure Map_Done (M : in out Mapping)
    with Pre  => Mapping_Valid (M),
         Post => Mapping_Valid (M)
                 and then (if M'Old.Phase = Installing and then not M'Old.Marked
                              and then not M'Old.Detached
                           then M = (M'Old with delta Phase => Live_Mapping)
                           elsif M'Old.Phase = Installing
                           then M = (M'Old with delta Phase => Retiring)
                           else M = M'Old);

    -- Revoke's or End's pass over the attached mappings: M is marked
    -- exactly when it is attached, of an older generation than the
    -- object's, not already marked, and not the revoker's own (Own).
    procedure Mark (O : in out Object; M : in out Mapping; Own : Boolean;
                    Marked_Now : out Boolean)
    with Pre  => Valid (O) and then not O.Released and then Mapping_Valid (M)
                 and then O.State /= Ended
                 and then O.Retiring_Marked < Maximum_References,
         Post => Valid (O) and then Kept (O'Old, O) and then not O.Released
                 and then Mapping_Valid (M)
                 and then Marked_Now = (Attached (M'Old) and then not M'Old.Marked
                                        and then M'Old.Gen /= O'Old.Gen and then not Own)
                 and then (if Marked_Now then
                             M = (M'Old with delta Marked => True,
                                                   Phase => (if M'Old.Phase = Live_Mapping
                                                             then Retiring else M'Old.Phase))
                             and then O = (O'Old with delta
                                             Retiring_Marked => O'Old.Retiring_Marked + 1)
                           else M = M'Old and then O = O'Old);

    -- Trust Domain teardown lemma (CTX-001, TD-5): even when a broker has
    -- adopted O (O.Adopters > 0) and holds a live mapping M at O's current
    -- generation, End_For_Domain_Teardown followed by Mark forcibly ends O,
    -- clears all adopters, invalidates O's prior generation, and moves M into
    -- Retiring so the swap/clear + TLB shootdown pass cuts off the broker.
    procedure Lemma_Domain_Teardown_Overrides_Adoption
      (O            : in out Object;
       M            : in out Mapping;
       Began_Ending : out Boolean;
       Marked_Now   : out Boolean)
    with Ghost,
         Pre  => Valid (O) and then not O.Released and then O.State = Live
                 and then O.Adopters > 0
                 and then O.Retiring_Marked < Maximum_References
                 and then Mapping_Valid (M)
                 and then M.Phase = Live_Mapping
                 and then not M.Marked
                 and then M.Gen = O.Gen,
         Post => Valid (O) and then Mapping_Valid (M)
                 and then Began_Ending
                 and then O.State = Ending
                 and then O.Adopters = 0
                 and then O.Handles = 0
                 and then not Current (O, O'Old.Gen)
                 and then Marked_Now
                 and then M.Marked
                 and then M.Phase = Retiring;

    -- The revoker's own mapping lives in its re-stamped capability: it
    -- takes the new generation.
    procedure Restamp_Own (O : Object; M : in out Mapping)
    with Pre  => Mapping_Valid (M),
         Post => Mapping_Valid (M) and then M = (M'Old with delta Gen => O.Gen);

    -- Unmap, or a Close of the mapped capability: the mapping retires (an
    -- unmap pass), Installing or Live alike, so Map_Done never makes it Live
    -- again (S3A-PATH2.md revision c, F9); a closed one is Detached and its
    -- closer runs the pass.
    procedure Detach (M : in out Mapping; Closed : Boolean)
    with Pre  => Mapping_Valid (M),
         Post => Mapping_Valid (M)
                 and then (if Attached (M'Old) then
                             M = (M'Old with delta
                                    Phase => Retiring,
                                    Detached => M'Old.Detached or else Closed)
                           else M = M'Old)
                 and then M.Phase not in Installing | Live_Mapping;

    ---------------------------------------------------------------------------
    -- Mappings: the address-space view (the holder's address-space lock)
    ---------------------------------------------------------------------------
    type Progress is record
        Pages       : Page_Count := 1;
        Installed   : Page_Total := 0;
        Cursor      : Page_Total := 0;
        Pass        : Pass_Kind := None;
        Unmap_After : Boolean := False;
        -- Rounds_Begun read (acquire, after a fence) after the last edit.
        Edited      : Round_Number := 0;
    end record;

    function Progress_Valid (P : Progress) return Boolean is
      (P.Installed <= P.Pages and then P.Cursor <= P.Installed
       and then (if P.Pass = None then P.Cursor = 0 and then not P.Unmap_After)
       and then (if P.Pass = Clear then not P.Unmap_After));

    -- Map_Batch_Pages: the PTEs one address-space hold edits at most.
    Map_Batch_Pages : constant := 512;
    subtype Chunk is Positive range 1 .. Map_Batch_Pages;

    -- Install the next chunk of up to K pages; Stopped when a retire pass is
    -- set (MO-7).
    procedure Install_Chunk (P : in out Progress; K : Chunk; First, Count : out Page_Total;
                             Stopped : out Boolean)
    with Pre  => Progress_Valid (P),
         Post => Progress_Valid (P)
                 and then Stopped = (P'Old.Pass /= None)
                 and then (if Stopped then P = P'Old and then Count = 0)
                 and then (if not Stopped then
                             First = P'Old.Installed
                             and then Count = Natural'Min (K, P'Old.Pages - P'Old.Installed)
                             and then P = (P'Old with delta Installed => P'Old.Installed + Count));

    -- A mark reaches the address space: a swap pass, unless the mapping is
    -- already being cleared (a mark never downgrades a clear pass).
    procedure Deliver_Mark (P : in out Progress)
    with Pre  => Progress_Valid (P),
         Post => Progress_Valid (P)
                 and then (if P'Old.Pass = None then P = (P'Old with delta Pass => Swap)
                           else P = P'Old);

    -- An unmap or close reaches the address space: a clear pass, or after
    -- the running swap pass.
    procedure Deliver_Unmap (P : in out Progress)
    with Pre  => Progress_Valid (P),
         Post => Progress_Valid (P)
                 and then (case P'Old.Pass is
                             when None  => P = (P'Old with delta Pass => Clear),
                             when Swap  => P = (P'Old with delta Unmap_After => True),
                             when Clear => P = P'Old);

    -- One retire hold: the next chunk of up to K pages (First, Count) is
    -- edited by the kernel and Begun is Rounds_Begun read after it (with a
    -- fence); or a finished swap pass owed a clear pass starts it; or
    -- nothing is left (Count = 0).
    procedure Retire_Chunk (P : in out Progress; K : Chunk; Begun : Round_Number;
                            First, Count : out Page_Total)
    with Pre  => Progress_Valid (P) and then P.Pass /= None
                 and then Begun >= P.Edited,
         Post => Progress_Valid (P) and then P.Pass /= None
                 and then P.Installed = P'Old.Installed
                 and then (if P'Old.Cursor < P'Old.Installed then
                             First = P'Old.Cursor
                             and then Count = Natural'Min (K, P'Old.Installed - P'Old.Cursor)
                             and then P.Cursor = P'Old.Cursor + Count
                             and then P.Edited = Begun
                             and then P.Pass = P'Old.Pass
                           elsif P'Old.Pass = Swap and then P'Old.Unmap_After then
                             Count = 0 and then P.Pass = Clear and then P.Cursor = 0
                           else Count = 0 and then P = P'Old);

    -- The pass has edited every installed page and owes nothing more.
    function Pass_Done (P : Progress) return Boolean is
      (P.Pass /= None and then P.Cursor = P.Installed
       and then not (P.Pass = Swap and then P.Unmap_After));

    -- No CPU can still hold a translation from before the last edit: a
    -- round that began after it has completed (Completed is
    -- Rounds_Completed, read with acquire).
    function Covered (P : Progress; Completed : Round_Number) return Boolean is
      (Completed > P.Edited);

    type Finalize_Result is (Not_Yet, Rehomed, Gone_Now, Already_Final);

    -- Finalize under the object lock (MO-9): only once the pass is done and
    -- covered by a completed round, and only while still attached (so at
    -- most once). A swap re-homes the mapping (it no longer shows the
    -- object; its holder may map again); a clear is gone.
    --
    -- Glue (S3a path 6): re-homing clears Detached, but a Detached
    -- mapping's record is charged to its closer's mapping quota until Gone
    -- (S3A-DESIGN.md 6, #10). The glue carries that charge onto the
    -- re-homed record, and refunds it at Finalize_Rehomed's Gone_Now.
    procedure Finalize (O : in out Object; M : in out Mapping; P : Progress;
                        Completed : Round_Number; Result : out Finalize_Result;
                        Release : out Boolean)
    with Pre  => Valid (O) and then not O.Released and then Mapping_Valid (M)
                 and then Progress_Valid (P)
                 and then (if Attached (M) then
                             O.Attached > 0
                             and then (case M.Mode is
                                         when Map_Read         => O.Read_Attached > 0,
                                         when Map_Read_Write   => O.Writable_Attached > 0,
                                         when Map_Read_Execute => O.Exec_Attached > 0)
                             and then (if M.Marked then O.Retiring_Marked > 0)
                             and then O.Mapped_By (M.Holder)),
         Post => Valid (O) and then Kept (O'Old, O) and then Mapping_Valid (M)
                 and then (if not Attached (M'Old) then
                             Result = Already_Final and then O = O'Old and then M = M'Old
                             and then not Release)
                 and then (if Attached (M'Old) and then not (Pass_Done (P) and then Covered (P, Completed))
                           then Result = Not_Yet and then O = O'Old and then M = M'Old
                                and then not Release)
                 -- MO-9: finalized only when done and covered.
                 and then (if Result in Rehomed | Gone_Now then
                             Attached (M'Old) and then Pass_Done (P) and then Covered (P, Completed)
                             and then not Attached (M)
                             and then O.Attached = O'Old.Attached - 1
                             and then O.Read_Attached =
                                        O'Old.Read_Attached - Bit (M'Old.Mode = Map_Read)
                             and then O.Writable_Attached =
                                        O'Old.Writable_Attached - Bit (M'Old.Mode = Map_Read_Write)
                             and then O.Exec_Attached =
                                        O'Old.Exec_Attached - Bit (M'Old.Mode = Map_Read_Execute)
                             and then O.Retiring_Marked =
                                        O'Old.Retiring_Marked - Bit (M'Old.Marked)
                             and then not O.Mapped_By (M'Old.Holder)
                             and then O.Handles = O'Old.Handles
                             and then (Result = Rehomed) = (P.Pass = Swap)
                             and then Release = (Releasable (O) and then not Releasable (O'Old))
                             and then O.Released = Release);

    -- A re-homed mapping (Swapped: on its holder's list only, no object)
    -- is gone once its clear pass is done and covered by a completed round
    -- (MO-9 for the swap frame and the window, which are reused only
    -- after). The clear pass starts from Unmap_After (Deliver_Unmap, then
    -- Retire_Chunk) and runs under the holder's locks only.
    procedure Finalize_Rehomed (M : in out Mapping; P : Progress; Completed : Round_Number;
                                Result : out Finalize_Result)
    with Pre  => Mapping_Valid (M) and then Progress_Valid (P),
         Post => Mapping_Valid (M) and then Result /= Rehomed
                 and then Result =
                   (if M'Old.Phase /= Swapped then Already_Final
                    elsif not (P.Pass = Clear and then Pass_Done (P)
                               and then Covered (P, Completed))
                    then Not_Yet
                    else Gone_Now)
                 and then (if Result = Gone_Now then M = (M'Old with delta Phase => Gone)
                           else M = M'Old);

    ---------------------------------------------------------------------------
    -- The capability's kernel-written parameter, and the in-place rewrites
    -- (MO-10)
    ---------------------------------------------------------------------------
    -- object.param: the adopted pages in the low half, the mapping record's
    -- slot in the high half (0: none for either).
    Half_Bits : constant := 32;
    subtype Mapping_Slot is Unsigned_32;
    No_Mapping_Slot : constant Mapping_Slot := 0;

    Half : constant Unsigned_64 := 2 ** Half_Bits;

    -- An adopted page count as the capability carries it.
    subtype Pages_Word is Unsigned_64 range 0 .. Maximum_Pages;

    function Adopted_Pages (C : Capability) return Pages_Word is
      (if C.object.param mod Half <= Maximum_Pages then C.object.param mod Half else 0);

    function Mapping_Of (C : Capability) return Mapping_Slot is
      (Mapping_Slot (C.object.param / Half));

    function Param_Of (Pages : Pages_Word; Slot : Mapping_Slot) return Unsigned_64 is
      (Pages + Unsigned_64 (Slot) * Half)
    with Post => Param_Of'Result mod Half = Pages
                 and then Param_Of'Result / Half = Unsigned_64 (Slot);

    -- C with a new parameter: its kind, object, tag, rights and generation
    -- kept (the generation-keeping form of Replaceable).
    function With_Param (C : Capability; Pages : Pages_Word; Slot : Mapping_Slot)
      return Capability
    with Post => Capability_Derivation.Replaceable_Keeping (With_Param'Result, C)
                 and then With_Param'Result.capType = C.capType
                 and then With_Param'Result.authorityTag = C.authorityTag
                 and then With_Param'Result.gen = C.gen
                 and then With_Param'Result.rights = C.rights
                 and then With_Param'Result.object.ref = C.object.ref
                 and then Adopted_Pages (With_Param'Result) = Pages
                 and then Mapping_Of (With_Param'Result) = Slot;

    -- Adopt: the pages adopted, the mapping kept.
    function Adopted_Capability (C : Capability; Pages : Page_Count) return Capability is
      (With_Param (C, Pages_Word (Pages), Mapping_Of (C)))
    with Post => Capability_Derivation.Replaceable_Keeping (Adopted_Capability'Result, C)
                 and then Adopted_Capability'Result.rights = C.rights
                 and then Adopted_Pages (Adopted_Capability'Result) = Pages_Word (Pages);

    -- Unadopt.
    function Unadopted_Capability (C : Capability) return Capability is
      (With_Param (C, 0, Mapping_Of (C)))
    with Post => Capability_Derivation.Replaceable_Keeping (Unadopted_Capability'Result, C)
                 and then Unadopted_Capability'Result.rights = C.rights
                 and then Adopted_Pages (Unadopted_Capability'Result) = 0;

    -- Map (its mapping record's slot) and Unmap (No_Mapping_Slot).
    function Mapped_Capability (C : Capability; Slot : Mapping_Slot) return Capability is
      (With_Param (C, Adopted_Pages (C), Slot))
    with Post => Capability_Derivation.Replaceable_Keeping (Mapped_Capability'Result, C)
                 and then Mapped_Capability'Result.rights = C.rights
                 and then Mapping_Of (Mapped_Capability'Result) = Slot;

    -- A revoker's re-stamp (Capability_Derivation.Restamped): Current is
    -- the object's generation after Revoke answered Revoked (O.Gen, read
    -- under the object lock), one past the generation Revoke found the
    -- revoker's capability current at; so only that capability is ever
    -- re-stamped, never a stale one, and it holds RIGHT_REVOKE.
    function Restamped_Capability (C : Capability; Current : Generation) return Capability is
      (Capability_Derivation.Restamped (C, Current))
    with Pre  => C.rights (RIGHT_REVOKE) and then C.gen < Generation_Limit
                 and then Current = C.gen + 1,
         Post => Capability_Derivation.Restamps (Restamped_Capability'Result, C)
                 and then Capability_Derivation.Replaceable (Restamped_Capability'Result, C)
                 and then Restamped_Capability'Result.gen = Current
                 and then Restamped_Capability'Result.rights = C.rights
                 and then Restamped_Capability'Result.object = C.object;

end Memory_Objects;
