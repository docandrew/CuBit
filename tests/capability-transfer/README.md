# Handles in messages (IPC-013 H1)

`nix develop -c make -C kernel test-capability-transfer`; the proof:
`systemd-run --user --scope -p MemoryMax=24G -p MemorySwapMax=0 nix develop -c make -C kernel prove-capability-transfer`;
the mutation check: the same scope around `python3 -I tests/capability-transfer/mutations.py OUTDIR`.

A message (a call or a reply) carries up to `Max_Message_Handles` (64)
handles. `Capability_Transfer` decides what one entry sends from the sender's
capability alone; `Capability_Transfer.Moves` (a generic over
`Capability_Tables`) does it on tables:

- `Stage`, a call's handles going in flight: check the whole list
  (`Check_Batch`), collect the bundle, and put the moved entries In_Flight in
  the sender's table (`Reserve_Moves`): same slot, same handle word, still
  counted, unusable (Check is `Travelling`, the ABI refusal `In_Flight`).
- `Take`, the receiver taking them: `Install_All` (every handle or none,
  rolled back when the table's limit, capacity or memory refuses one
  part-way), and only then `Settle_Moves`, which takes the moves out of the
  sender's table. A refused take leaves them in flight.
- `Restore_Moves`, a call that ends without a take, for any reason (refused,
  timed out, answered without a take, the server gone): the moves are Live
  again under the same words. It allocates nothing, so it cannot fail.
- `Transfer_Direct`, a reply: install in the requester's table and take
  the moves out of the replier's in the same step. The kernel decides the
  reply's delivery first, under the same lock hold (review HC-1), so there
  is nothing to undo and no state in between for another thread to see.
- A handle bound to its holder (`Capability_Tables.Bind`, review HC-2) is
  never moved: `Check_Batch` refuses it with `Bound_To_Holder`.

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
- `Check_Batch` accepts exactly the admissible lists: every entry names a
  current handle, may send it, a moved handle is named by no other entry
  (`Named_Twice`) and is not bound to its holder (`Bound_To_Holder`). A
  refusal names an entry that is not admissible.
- A refused `Stage` or `Transfer_Direct` changes no table.
- After `Stage`: each moved handle is `Travelling` in the sender, its entry
  as it was but for its state; every slot no move names is unchanged;
  copies' sources are current; the sender's count is unchanged. After
  `Transfer_Direct`: each moved handle is Stale in the replier, every other
  slot unchanged but for its link, the replier's count fell by the moves.
- `Settle_Moves`: each move's handle is Stale and its slot vacant, the count
  falls by the number of moves. `Restore_Moves`: each move is Current again,
  its entry exactly as before it went in flight, the count unchanged.
- `Install_All` never disturbs an occupied entry (Live or In_Flight);
  installed, every capability is in its own slot, current, in entry order,
  and the count rises by the bundle's count; refused, the count is unchanged.
- The whole path (`Message_Path.Send_Then_End`): for every move, after each
  step of send -> in flight -> taken, or -> a refused take -> returned, or ->
  returned without a take, the handle is in exactly one place: the sender
  (Live or In_Flight) or, once it arrived, the receiver; and that holds
  whatever another thread of the sender does between the steps
  (`Interfere`: sends the same handles again, closes or binds the first,
  receives a new handle), each of which is refused or leaves the moves be.
- Replies (`Message_Path.Reply_Then_Use`, review HC-1): once a reply moved a
  handle the replier never holds it again, and whatever the requester does
  next (keep, close, forward to a third table) it is in at most one table,
  exactly one unless closed.
- Holder binding (`Message_Path.Bind_And_Send`, review HC-2): a handle is
  never both bound and staged, whichever of the bind lookup and the stage
  comes first. `Capability_Tables.Bind` changes only the slot's Bound bit;
  a vacated slot is never bound.

Not proved here (regression-tested or assumed): that the kernel glue in
`Process.IPC` (capCallWithHandles, takeOffered, replyWithHandlesIn and
replySavedWithHandlesIn, which decide delivery before Transfer_Direct) and
the binding lookups (`Process_Capabilities.Bind` in MAP_DEVICE, MAP_INTO,
MAP_FB, the platform pool, SET_LATENCY_CONTRACT's reservation,
REGISTER_DRIVER; `Bind_Line` in ENABLE_IRQ routing) run these steps under
the mailbox locks, and the call and list pages' lifetime (async-ipc's
handle cases); cycles in flight (no handle kind carries a queue before H3's
Receive handles; H3's plan is in coordination/ipc-model.md).

## Mutations

`mutations.py` proves each mutant in its own directory with its own object
directory. The control (a comment) must prove; each other must not: moving
any kind, an unnarrowed copy, a move that never goes in flight, no
Named_Twice check, no rollback, settling before the install, a restore or a
settle that does nothing, an In_Flight entry that reads as Current, an
In_Flight entry left out of the count, collecting the source instead of what
is sent; and (review H1C1) a reply whose moves wait In_Flight in the replier
(HC-1), a Stage that ignores the Bound bit, a bind lookup that binds a
handle in flight, a vacated slot that stays bound (HC-2), a sibling that
restores an in-flight entry, and a forward that leaves the handle in the
requester (MC-4). Mutants of `message_path.adb` are proved with it.

## Hosted tests

`main.adb`: decoding (a move with rights or a badge is malformed), every
decision, staging (refusals move nothing, Named_Twice, a copy without Grant
refuses the whole list; a handle in flight can be neither closed nor sent
again; restore keeps the word), installs at a limit and out of memory
half-way (rolled back), a direct transfer refused and then made (the move
leaves the replier at once), a full 64-handle message refused by a full
receiver and then taken, the message path at kernel geometry (taken, refused
take, not taken, each interference between the steps), the reply path with
each requester step (the reviewer's forward-on duplicate among them), and
the forced interleavings of bind and stage in both orders (bound first: the
move is refused, Bound_To_Holder; staged first: nothing is bound).
