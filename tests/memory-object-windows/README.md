# Memory-object concurrency windows (IPC revision 2, S3a)

Models of the windows S3A-DESIGN.md §8 names, written before the glue. Each model is a SPARK state machine whose
steps are its critical sections, so any interleaving of the parties is a sequence of steps.

- `run.sh` enumerates every interleaving over distinct states (`explorer.ad[sb]`). Every state of a correct model
  must satisfy its invariant and every end its settled outcome; a cycle (livelock) counts as a failure. Each broken
  variant (a `.Broken` child, not SPARK) must reach an unsafe state or a livelock.
- `run.sh --prove` proves at level 2 that every correct step keeps its model's invariant, so the property holds in
  every interleaving, not only the enumerated ones.

| Model | Window | Broken variants that must fail |
|---|---|---|
| W1 `w1_install` | Map installing chunks vs Revoke's mark vs Close; all PTE decisions in one hold of the holder's address-space lock | the mark checked under the object lock, the install in a later hold |
| W2 `w2_retire` | retirement finalized by TLB round epoch vs the holder's Unmap, a frozen holder, the last Close; swapped mappings re-homed | finalize with no covering round; no re-home; finalize waiting for the holder's own flush (livelock) |
| W3 `w3_adopted_move` | an adopted capability moved at a meeting vs creator exit, sender exit, receiver close | the sender's refund after the table locks; the adopter count handed over in two steps |
| W4 `w4_copy_count` | a meeting copy's count vs Revoke by a third process; End at the generation limit | the count ignoring the generation; Revoke to the limit with "current" lacking the Live test |
| W5 `w5_handle_update` | Adopt and Map vs a sibling's Close and a meeting move of the same handle | Adopt in two holds; Map binding the slot in a later hold |
| W6 `w6_bindings` | the object and holder bindings vs Revoke vs signal vs S1's notification Revoke | the event ignoring the binder's generation |
| W7 `w7_seal` | procmgr's RW → Seal → RX flow vs another process mapping RW or RX and writing | the writable count falling before the flush; Map RW ignoring Sealed; Map RX without Sealed |
| W8 `w8_lifetime_pin` | a revoker's chunk on holder H vs H's exit, page-table teardown and PID reuse; pin to unpin with preemption off; the reaper sleeps on H and the last unpin wakes it | no lifetime pin; no wake at the last unpin (deadlock); a pinner descheduled while pinned |
| W9 `w9_kill_inflight` | killProcess at every interrupt window of a Create (Building) and a Close (Freeing), then the exit release's steps (1) resume, (2) handles, (3) created list (revision c) | a window between a frame's free and the cursor's advance; step (3) before step (1) |
| W10 `w10_pending_close` | Process.Object_Closes' contract: a close whose end needs a lock before the table lock, its end recorded on the closer in the drop's hold, vs kill at every window and the closer's teardown | no record (the object orphaned); the record cleared in a later stretch than the end (ended twice) |
| W11 `w11_sibling_map` | path 2 (S3A-PATH2.md rev c): sibling threads' Map (preparation, Map hold, chunks with tables first, Map_Done and the Unbound claim, an allocation failure's rollback), Unmap of the same handle, and a second Map reusing the freed record and slot | the slot cleared after the Detach hold; freed before a covering round; Map_Done without the life check; Unbound cancelled without a claim; the rollback after slot reuse; the chunk recorded before its tables; Detach leaving Installing |
| W12 `w12_kill_mapping` | path 2: killProcess at every window of a map's life (preparation, Map, install, Unmap or Close, the pass), then the exit's handles, step 2m takeover through the holder list, the account's close and page-table teardown | the takeover through the handles; step 2m after page-table teardown; the takeover leaving Unbound; Reserve and its record in two stretches; step 2m finalizing before its round; the account closing before step 2m |

These are models. They don't prove the kernel glue. The glue implements the steps as the design names them, and
its reviews check that correspondence.
