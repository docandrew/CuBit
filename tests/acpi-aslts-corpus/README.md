# ASLTS corpus: CuBit and ACPICA, scored per test

This corpus runs ACPICA's ASLTS runtime suite on the CuBit AML interpreter. It runs the same compiled AML on `acpiexec` built from the same ACPICA tree, and scores both engines the same way.

- **Source:** ACPICA commit 232ff3f8, archive SHA-256 in `upstream.json`. There are 342 runtime `MAIN.asl` entrypoints, each built in the four ASLTS modes (n32, n64, o32, o64): 1,368 payloads.
- **Compilation:**
  - The pinned `iasl` (see `sources.json`) runs with the upstream install flags `-of -cr -vs`, plus each collection's own Makefile variables.
  - Standalone leaves take the expected diagnostics of their configured aggregate (`aggregate-flags.json`). An aggregate code is applied only if this compile actually emits it.
  - If the only error is iasl's Device-without-_HID/_ADR lint (6141), the compile is retried with just that diagnostic expected. `--strict` disables the retry.
- **ACPICA:** `acpiexec -ef -el -to 60 -b"ex,MN00"`, or `thr,6,1` for `mt_*` collections, exactly as `tests/aslts/bin/asltsrun` invokes it.
- **CuBit:** `run_aml` (`tests/aml-machine`, the AML machine acpi.svc runs) loads the payload with `--error-method --test-tables`, runs module-level code and `MN00`, and prints each `RP0P` status record.

## Scoring

The unit is the ASLTS test: one root method's `:STST:` or `:CTST:` record, with PASS, FAIL, SKIPPED or BLOCKED.

- Both engines go through the same parser (`run.py:parse_records`).
- A test CuBit never reported (because the payload stopped early) counts as MISSING against ACPICA.
- `bdemo` payloads demonstrate historical ACPICA bugs. They are reported separately from conformance.

Each payload also gets a CuBit outcome, kept as context:

| Outcome | Meaning |
|---|---|
| PASS | MN00 = 0, ERRS = 0, no FAIL record |
| FAIL | Assertion errors |
| UNSUPPORTED | Typed refusal |
| BLOCKED | Compile failure or no report |
| TIMEOUT | Fuel or wall limit |

## Running

Run inside the Nix development shell, after `export TMPDIR=/home/doc/cubit-build-tmp`.

```sh
# acpiexec from the pinned tree (once)
make -C ACPICA_TREE/generate/unix acpiexec OPT_CFLAGS="-O2 -D_FORTIFY_SOURCE=2"

bash tests/acpi-aslts-corpus/run.sh ACPICA_TREE \
    ACPICA_TREE/generate/unix/bin/acpiexec OUTPUT_DIR [--select REGEX] [--jobs N]
```

- **Outputs:** `OUTPUT_DIR/SUMMARY.json` (per-test counts, gaps by collection, timing) and `RESULT.json` (every payload). Each `cases/<id>/` holds its logs and `case.json`.
- **Re-runs:** a re-run reuses finished cases; `--rerun` forces them.
- **Selftest:** `selftest.py` checks the runner's classification on six synthetic payloads.

Results are hosted only, not native or hardware integration. `BASELINE.md` holds the current numbers.
