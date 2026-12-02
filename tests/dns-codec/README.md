# DNS codec (DNS_Message)

`userspace/net/src/dns_message.ads`: DNS queries built from a name and a
type, and responses walked record by record (RFC 1035 4.1, RFC 6891 EDNS(0),
RFC 3596, RFC 2782, RFC 4035's AD/CD/DO bits). Used by `net.dns.lookup`
(in the caller's process) and netstack's resolver. Every byte of a response
is treated as hostile.

```sh
nix develop -c tests/dns-codec/run.sh           # hosted tests
nix develop -c tests/dns-codec/run.sh --prove   # and gnatprove, level 1
```

| What | Proved (level 1) | Tested (Linux-hosted) |
|---|---|---|
| names | no run-time error for any bytes and offset; the decoded name is at most 255 octets and ends with the root; pointers are followed only to strictly lower offsets (no loop) | labels and root, case, service labels, 63- and 255-octet limits, refused texts; a pointer to itself and a forward pointer refused |
| records | no run-time error; each step moves forward and stays inside the message | question, CNAME through pointers, A, AAAA, MX, OPT with DO; 200,000 random and mutated messages decode or are refused |
| queries | the length is `Query_Length` | header, question and OPT bytes checked by hand |

Checked as decoded, not proved: every label is 1 .. 63 octets.

Netstack's name bindings (`userspace/services/netstack/name_bindings.ads`)
are tested and proved here too: no run-time error and a reported name ends
with the root (proved); lifetimes, the 10-minute authority grace, the TTL
cap, refresh, eviction (counted) and the addresses no name authorizes
(tested). So is the provenance record's wire form
(`userspace/runtime/gnat/cubit-name_provenance.ads`, NET-004): proved to stay
in its buffers and refuse unknown kinds; tested to round-trip.
