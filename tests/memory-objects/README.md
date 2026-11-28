# Memory objects (IPC revision 2, S3a)

`kernel/src/memory_objects.ad[sb]` holds the state of one memory object and one mapping, and the rules of every change
to them. The design is `ipc-model/S3A-DESIGN.md`, revision b, as approved after three review rounds. The kernel glue
(`Process.Memory_Objects`) calls these transitions under the locks the design names. That glue comes in later slices.

- `run.sh`: hosted scenario tests, with contracts checked at run time (`-gnata`).
- `run.sh --prove`: GNATprove level 2 on `memory_objects.adb`. The result is 130 checks, none unproved, none
  justified, no `pragma Assume`.
- `mutations.sh`: the mutation gate.
  - Each mutant is one exact text change to a copy of the unit. Every mutant must fail its proof, and the control
    must still prove.
  - It also holds the CD-X mutants of `Capability_Derivation`. Those are proved in that unit.
  - The `Capability_Tables.Replace` mutants are in `tests/capability-transfer/mutations.py`.

## Proved (`Memory_Objects`)

| | Property |
|---|---|
| MO-1 | The frames are released exactly when no current capability and no attached mapping remain. Never while the object is Quarantined. |
| MO-2 | A mapping's mode lies within its capability's rights. |
| MO-3 | An executable mapping exists only if the object is Sealed. Once Sealed, no writable mapping is attached again. |
| MO-4 | A stale capability changes nothing: counting, closing, adopting, mapping, revoking and sealing. |
| MO-5 | Revoke keeps only the revoker's capability counted. Mark marks exactly the attached mappings of an older generation, except the revoker's own. |
| MO-6 | Ending happens exactly when the creator is dead and no current adopter is left: by its exit, a close, an unadopt or a Revoke. |
| MO-7 | Install adds a chunk only while no retire pass is set. A mark never downgrades a Clear pass. |
| MO-8 | A Live object always keeps a generation for End. Revoke stops one short of the limit. |
| MO-9 | A mapping is finalized only once its pass is done and a TLB round that began after its last edit has completed. It is finalized at most once. A swap re-homes the mapping and clears its holder's bit. |
| MO-10 | The capabilities written back by Adopt, Unadopt, Map, Unmap and a revoker's re-stamp are `Capability_Derivation.Replaceable` for the old one. Rights are unchanged. |

## Proved elsewhere in this slice

- `Capability_Tables.Replace` (`tests/capability-tables`) rewrites a live entry in place. Its slot, generation and
  handle word stay. Only the item and the Bound bit change.
- `Capability_Derivation` (`tests/capability-install`, `tests/capability-transfer`) proves CD-X for `CAP_MEMORY`:
  - a copy or a move has execute only if its source has it;
  - a copy with execute has no write;
  - nothing that leaves a table has both;
  - neither a copy nor a move carries Revoke;
  - a copy is never adopted or mapped.

## Not proved here

The glue's correspondence is not proved. That covers which transition is called where, under which lock, and whether
the counts stay equal to the capabilities and mappings that exist. It is reviewed per path and tested live by
`memory-objects-check`. The concurrency windows are modelled in `tests/memory-object-windows`.
