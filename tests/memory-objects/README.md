# Memory objects (IPC revision 2, S3a)

`kernel/src/memory_objects.ad[sb]` holds the state of one memory object and one mapping, and the rules of every change
to them. The design is `ipc-model/S3A-DESIGN.md`, revision b, as approved after three review rounds. The kernel glue
(`Process.Memory_Objects`) calls these transitions under the locks the design names. That glue comes in later slices.

- `run.sh`: hosted scenario tests, with contracts checked at run time (`-gnata`).
- `run.sh --prove`: GNATprove level 2 on `memory_objects.adb` and on `test_in_place.ads` (an instance of
  `Memory_Objects.In_Place` over a small capability table, `test_memory_tables.ads`). The result is 177 checks, none
  unproved, none justified, no `pragma Assume`.
- `mutations.sh`: the mutation gate.
  - Each mutant is one exact text change to a copy of the unit. Every mutant must fail its proof, and the control
    must still prove.
  - It also holds the CD-X mutants of `Capability_Derivation`. Those are proved in that unit.
  - It holds the `Memory_Objects.In_Place` mutants too, proved in `test_in_place.ads`: a rewrite that widens
    rights, skips a generation or moves the object fails `Replace`'s precondition.
  - The mutants of `Capability_Tables.Replace`'s body are in `tests/capability-transfer/mutations.py`.

## Proved (`Memory_Objects`)

| | Property |
|---|---|
| MO-1 | The frames are released exactly when no current capability and no attached mapping remain. Never while the object is Quarantined. |
| MO-2 | A mapping's mode lies within its capability's rights. |
| MO-3 | An executable mapping exists only if the object is Sealed. Once Sealed, no writable mapping is attached again. |
| MO-4 | A stale capability changes nothing: counting, closing, adopting, mapping, revoking and sealing. |
| MO-5 | Revoke needs RIGHT_REVOKE, and keeps only the revoker's capability counted. Mark marks exactly the attached mappings of an older generation, except the revoker's own. |
| MO-6 | Ending happens exactly when the creator is dead and no current adopter is left: by its exit, a close, an unadopt or a Revoke. |
| MO-7 | Install adds a chunk only while no retire pass is set. A mark never downgrades a Clear pass. |
| MO-8 | A Live object always keeps a generation for End. Revoke stops one short of the limit. Create is always callable: it refuses a generation with no End left (the slot's ledger is at `Table_Generation_Limit`, so its release retires it). |
| MO-9 | A mapping is finalized only once its pass is done and a TLB round that began after its last edit has completed. It is finalized at most once. A swap re-homes the mapping and clears its holder's bit. A re-homed mapping is gone (`Finalize_Rehomed`) only after its clear pass is done and covered the same way. |
| MO-10 | Adopt, Unadopt, Map and Unmap write back a capability with the same kind, object, tag, rights and generation (`Replaceable_Keeping`). A revoker's re-stamp is its current capability, which holds the revoke authority, one generation on: onto the object's generation after the Revoke (`Capability_Derivation.Restamped`, a form for any kind). `Memory_Objects.In_Place` makes every such write, and its instance proves `Capability_Tables.Replace`'s precondition (`May_Replace`, `Capability_Derivation.Replaceable`) for each. Its `Revoke` runs the object's Revoke with the capability's own generation and rights, and re-stamps only on Revoked, so a stale root (an ended object's, its slot reused) is never re-stamped; the re-stamped capability is current. `tests/capability-tables/replace-callers.sh --check` (in `make test-removed-abi`) fails on any other caller of `Replace` in kernel/src. |
| MO-11 | The provenance gate: Seal only with write and execute and a current code-object authority. |

## Proved elsewhere in this slice

- `Capability_Tables.Replace` (`tests/capability-tables`) rewrites a live entry in place. Its slot, generation and
  handle word stay. Only the item and the Bound bit change. Its precondition includes the instance's `May_Replace`
  rule for the item it replaces.
- `Capability_Derivation` (`tests/capability-install`, `tests/capability-transfer`) proves CD-X for `CAP_MEMORY`:
  - a copy or a move has execute only if its source has it;
  - a copy with execute has no write;
  - nothing that leaves a table has both;
  - neither a copy nor a move carries Revoke;
  - a copy is never adopted or mapped;
  - a copy asking for write and execute together is refused with its own word, `Write_With_Execute`.

## Not proved here

The glue's correspondence is not proved. That covers which transition is called where, under which lock, and whether
the counts stay equal to the capabilities and mappings that exist. It is reviewed per path and tested live by
`memory-objects-check`. The concurrency windows are modelled in `tests/memory-object-windows`.

The glue is not SPARK, so what it passes in is assumed, not proved: that the handle it rewrites with `In_Place` is
current in that table, that `Authority_Current` is its lookup of a current `CAP_EXECUTABLE_MEMORY` handle with
`RIGHT_WRITE`, that `Rights` are the capability's own, and and that the object record it passes to `In_Place.Revoke` is
the one the capability names, read under that object's lock. Each is reviewed per path.
