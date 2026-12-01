# Handles in messages (IPC-013 H1, IPC revision 2 S2)

`nix develop -c make -C kernel test-capability-transfer`; the proof:
`systemd-run --user --scope -p MemoryMax=24G -p MemorySwapMax=0 nix develop -c make -C kernel prove-capability-transfer`;
the mutation check: the same scope around `python3 -I tests/capability-transfer/mutations.py OUTDIR`.

A message (a call, a Send or a reply) carries up to `Max_Message_Handles`
(64) handles. `Capability_Transfer` decides what one entry sends from the
sender's capability alone; `Capability_Transfer.Moves` (a generic over
`Capability_Tables`) does it on tables.

Messages meet (IPC revision 2, S2): an endpoint holds blocked threads, never
messages. A call's handles stay in the caller's table, usable, until it
meets its receiver; the meeting moves them in one step with both tables
locked. So there is no in-flight state, and a capability always has a live
holder:

- `Check_Batch`: every entry may be sent (its source current, its kind allowed
  to travel, a moved handle named by no other entry, `Named_Twice`, and not
  bound to its holder, `Bound_To_Holder`), or the first that may not.
- `Install_All`: the bundle enters the receiver's table, every handle or none
  (rolled back when the table's limit, capacity or memory refuses one
  part-way).
- `Transfer_Direct`, every meeting (a call or Send and the receiver that takes
  it; a reply and its caller): check, install in the receiver's table and take
  the moves out of the sender's (`Close_Moves`) in the same step. The kernel
  decides delivery first, under the same lock hold (review HC-1), so there is
  nothing to undo and no state in between for another thread to see.

`test_transfer.ads` instantiates the generic twice, as `tests/capability-tables`
does: `Small` (4 leaves, generations retire at 3) and `Kernel` (the kernel's
512 leaves and 32-bit generations), over `Fake_Pages`. `message_path.ads`
composes the steps at kernel geometry.

## Proved

GNATprove level 2 (`-u test_transfer.ads -u capability_transfer.adb
-u message_path.adb`, both instances): see the last proof run's
`build/gnatprove/gnatprove.out` (none unproved, none justified, no
`pragma Assume`). The tables themselves: `tests/capability-tables`.

- No run-time errors.
- A move sends the capability unchanged; a copy is a
  `Capability_Derivation` derivation; either way what is sent
  `Is_Derivation` of its source (rights, ranges, shares and tags never widen).
  Reply, CSPACE and device-vector capabilities never travel.
- `Check_Batch` accepts exactly the admissible lists; a refusal names an
  entry that is not admissible.
- A refused `Transfer_Direct` changes no table. A transferred one: each moved
  handle is Stale in the sender, every other slot unchanged but for its link,
  the sender's count fell by the moves; every capability arrived in its own
  slot, current, in entry order, and the receiver's count rose by the list's.
- `Install_All` never disturbs a live entry.
- Into a reservation (`Reserved => True`, review N4: the receive's declared
  capacity, held with `Capability_Tables.Reserve` before it blocked): the
  target never refuses (no allocation, no limit), and the reservation falls
  by exactly the handles that came; a refused entry leaves it whole. Without
  it, the reservation is untouched.
- A meeting (`Message_Path.Meet`): met, each moved handle is in exactly one
  table, the receiver's; refused, nothing arrived. Before it another thread of
  the sender may close or bind the handle or receive a new one: the meeting
  then refuses or moves exactly what is current.
- Replies (`Message_Path.Reply_Then_Use`, review HC-1): once a reply moved a
  handle the replier never holds it again, and whatever the requester does
  next (keep, close, forward to a third table) it is in at most one table,
  exactly one unless closed.
- Holder binding (`Message_Path.Bind_And_Send`, review HC-2): a handle is
  never both bound and moved, whichever of the bind lookup and the meeting
  comes first. `Capability_Tables.Bind` changes only the slot's Bound bit;
  a vacated slot is never bound.

Not proved here (regression-tested or assumed): that the kernel glue in
`Process.IPC` (meet, replyWithHandlesIn and replySavedWithHandlesIn, which
decide delivery before Transfer_Direct) and the binding lookups
(`Process_Capabilities.Bind` in MAP_DEVICE, MAP_INTO, MAP_FB, the platform
pool, SET_LATENCY_CONTRACT's reservation, REGISTER_DRIVER; `Bind_Line` in
ENABLE_IRQ routing) run these steps under the endpoint's and the table locks,
and the call and list pages' lifetime (async-ipc's handle cases).

## Mutations

`mutations.py` proves each mutant in its own directory with its own object
directory. The control (a comment) must prove; each other must not: moving
any kind, an unnarrowed copy, a meeting that closes the copies' sources
instead of the moves, no Named_Twice check, no rollback, a meeting that
leaves its moves in the sender (a capability in two tables), the moves taken
out before the receiver's table accepts the bundle (review HC-1), a meeting
that copies instead of moving, collecting the source instead of what is
sent; and (review H1C1) a meeting that ignores the Bound bit, a bind lookup
that binds a stale word, a vacated slot that stays bound (HC-2), and a
forward that leaves the handle in the requester (MC-4). Mutants of
`message_path.adb` are proved with it.

## Hosted tests

`main.adb`: decoding (a move with rights or a badge is malformed), every
decision, meetings (refusals move nothing, Named_Twice, a copy without Grant
refuses the whole list; a moved handle leaves the sender at once and its old
word is stale), installs at a limit and out of memory half-way (rolled back),
a direct transfer refused and then made, a full 64-handle message refused by
a full receiver (every handle still the sender's) and then moved, the meeting
at kernel geometry (a full receiver, a sibling's bind or close before it, a
plain meeting), the reply path with each requester step (the reviewer's
forward-on duplicate among them), and the forced interleavings of bind and
meeting in both orders (bound first: the move is refused, Bound_To_Holder;
moved first: nothing is bound).
