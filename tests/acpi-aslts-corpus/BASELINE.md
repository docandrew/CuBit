# ASLTS baseline: the interpreter on wip/integration

**Measured:** 2026-11-29, on wip/integration cfc35851e (`lib/aml_execute` / `lib/aml_namespace`).

**Setup:**
- Runner built `-O2 -gnatp`.
- ACPICA `acpiexec` built `-O2` from the pinned tree 232ff3f8 (version 20260408), invoked as `asltsrun` invokes it.
- Hosted only: no native or hardware run.
- Six jobs on a shared 16-core host.

## Per test

This is the primary score. One test is one ASLTS root method's status record.

| Group | Engine | PASS | FAIL | SKIPPED | BLOCKED | Reported |
|---|---|---:|---:|---:|---:|---:|
| Conformance | CuBit | 236 | 18 | 0 | 4 | 258 |
| Conformance | ACPICA | 5,708 | 1,004 | 2 | 402 | 7,116 |
| Bug demos | CuBit | 620 | 56 | 16 | 124 | 816 |
| Bug demos | ACPICA | 1,720 | 392 | 32 | 240 | 2,384 |

- **6,590 tests pass on ACPICA but not on CuBit.**
- In almost every case CuBit never reports the test at all. A typed refusal ends the whole payload, so every later test in it is lost.
- The `complex/operand/tests/*` collections alone account for about 4,000 of them: onamedglob, oreftonamed, onamedloc, oconst, opackageel, oreturn, oarg, olocal and oreftopackageel.
- Wherever a CuBit payload passes, its test records match ACPICA's one for one.

## Per payload

This is context only. A payload is one compiled MAIN.asl in one mode, 1,368 in all.

| PASS | FAIL | UNSUPPORTED | BLOCKED | TIMEOUT |
|---:|---:|---:|---:|---:|
| 648 | 62 | 404 | 228 | 26 |

## Speed

`tests/aml-bench` measures single runs while the corpus was also running, so these numbers are noisy. Ratio is CuBit wall time divided by ACPICA's.

| Case | CuBit | ACPICA | Ratio |
|---|---:|---:|---:|
| buffer_fields | 72.2 s | 2.25 s | 32.1 |
| strings | 17.8 s | 1.45 s | 12.3 |
| packages | 22.6 s | 2.07 s | 10.9 |
| named_objects | 14.8 s | 1.91 s | 7.7 |
| branches | 25.8 s | 3.40 s | 7.6 |
| int_arith | 21.4 s | 3.12 s | 6.9 |
| serialized | 6.2 s | 1.49 s | 4.2 |
| method_calls | 7.6 s | 2.00 s | 3.8 |

On the 634 payloads that pass on both engines, total wall time is 1,248 s for CuBit and 708 s for ACPICA.

## Why this replaces the earlier figures

The earlier "633/1166 accepted, ACPICA 828/1166" figures were flawed in three ways:
- They counted whole payloads.
- They ran acpiexec without asltsrun's `-ef -el -to 60 -b"ex,MN00"`.
- They treated a SKIPPED record as BLOCKED for CuBit, while ACPICA treated it as PASS.

Neither the earlier figures nor these numbers say anything about native behaviour.
