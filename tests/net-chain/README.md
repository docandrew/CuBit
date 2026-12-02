# Network grants down a launch chain (NET-001)

A network scope a launcher passes on to a child it starts is installed
within the launcher's grant (netstack's `Network_Grants.Install_Within`
and `Place_Network`): it reserves nothing from netstack's capacity, and
every grant from a holder up to its root bounds the channels open below
it. Before, every holder reserved its declared connections from the one
pool (64 channels), so Ladybird's window and Hub (32 each) left no room for
RequestServer.

```sh
nix develop -c make -C kernel world
nix develop -c tests/headless/run.sh --test net-chain --accel kvm --timeout 120
```

`net-chain-check.app` is started by the plan (`init-net-chain.ccl`) as the
root; it launches itself as the middle, which launches a leaf that only holds
its scope and one that opens TCP connections to the host peer (`peer.py`,
127.0.0.1:18490) until netstack refuses. All four declare 32 connections:
four reservations (128) could never fit, so before NET-001 the leaves'
launch was refused (NOT_AVAILABLE). Now the chain shares its root's 32: the
middle holds 8, the connecting leaf gets the other 24 and the 25th is
refused, netstack naming the launcher's scope as the one used up.

Hosted, `tests/network-authority` checks the grant tree itself (and proves
it): a chain shares its root's channels, a retired grant counts for its
children until the last goes, depth is bounded, and a child's network must
lie within its launcher's.
