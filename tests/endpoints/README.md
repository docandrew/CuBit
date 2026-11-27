# Endpoints (IPC revision 2, S2)

`kernel/src/endpoint_lists.ad[sb]` and `kernel/src/endpoints.ad[sb]`: how an
endpoint keeps its blocked callers, fairly between processes, in O(1) with no
allocation (PLAN-V2 1.2).

- `run.sh`: hosted tests (round robin by process, FIFO within one, cancel of a
  representative or a follower, the 64-thread-against-1 case, close and drain).
- `run.sh --prove`: gnatprove level 2 of both units (run it under
  `systemd-run --user --scope -p MemoryMax=24G`). No `pragma Assume`, no
  justification.
- `mutations.py`: seeded faults the proof must catch.

What is proved, and what is assumed, is in each unit's header. In short:
every operation keeps the list shapes and the ring-and-queue agreement; Wait
adds exactly its caller, Take and Cancel remove exactly one thread; a waiting
process's turn never grows and every Take that serves another process brings
it one place closer (so it is served within fewer than Process_Count Takes,
however many threads the others have); an empty endpoint has nobody waiting.
Assumed: the kernel serializes the operations on one endpoint (its lock).
