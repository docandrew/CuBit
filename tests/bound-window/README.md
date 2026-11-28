# Bound-notification window (IPC revision 2, S2b)

A model of a ReplyRecv by a thread with a bound notification, racing a Wake
of that notification and a Call to the endpoint (PLAN-V2 1.3, the lock
order: the receive takes the notification lock and then, after releasing
it, the endpoint lock; the Wake rings the bound thread under the endpoint
lock and Process.lock after releasing the notification lock).

`run.sh` enumerates every interleaving of the five critical sections and
checks the invariant at every state and the outcome at every end. It also
enumerates a variant whose flag check sits in a hold of its own, before
the one that blocks, and requires it to lose the wake: the recheck must be
made in the same hold as becoming blocked. `run.sh --prove` proves
(level 2) that every step keeps the invariant, so the property holds in
every interleaving, and that a settled state has:
- the receiver returned, never left blocked;
- exactly one item, the notification or the call;
- if the call won, the Wake's bits still in the object with the flag set,
  so the next receive finds them first.

This is a model. The kernel glue that implements it is S2b's and comes
after S2's review and the rebase onto S1.
