# Third-Party Licenses — CuBit Signal Core (`cubit-signal-core`)

`signal.app` and `cubit-signal-core` integrate official Signal Protocol
cryptographic libraries licensed under **AGPL-3.0-only**. Accordingly, the
`signal.app` binary and `cubit-signal-core` crate are distributed under the
terms of the GNU Affero General Public License v3.0 (compatible with CuBit's
GPL-3.0-or-later under GPLv3 §13).

---

## 1. `signalapp/libsignal` (`libsignal-protocol`, `libsignal-core`, `signal-crypto`, v0.99.4)

- **Project:** https://github.com/signalapp/libsignal
- **Copyright:** Copyright © 2020–2026 Signal Messenger, LLC
- **License:** AGPL-3.0-only
- **Capabilities used:** PQXDH (Curve25519 + ML-KEM-1024 / FIPS 203 via
  `libcrux-ml-kem`), Double Ratchet, SPQR (`SparsePostQuantumRatchet`),
  60-digit Safety Numbers (`Fingerprint`), and AES-256-GCM (`signal-crypto`).

## 2. `signalapp/SparsePostQuantumRatchet` (`spqr`, v1.5.3)

- **Project:** https://github.com/signalapp/SparsePostQuantumRatchet
- **Copyright:** Copyright © Signal Messenger, LLC
- **License:** AGPL-3.0-only

## 3. `libcrux-ml-kem` (v0.0.10)

- **Project:** https://github.com/cryspen/libcrux
- **License:** Apache-2.0
- **Role:** Formally verified ML-KEM-1024 (FIPS 203) key encapsulation inside
  `libsignal-protocol` PQXDH.
