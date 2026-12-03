# AML speed suite

Eight self-checking AML loops run on the CuBit hosted runner (`tests/aml-machine`) and on ACPICA's `acpiexec`, built from the same pinned ACPICA tree the ASLTS corpus uses.

**Method.** Each case runs at 1× and 3× its iteration count, and its checksum is recomputed for each count.
- The time difference, divided by the extra iterations, is the cost of one iteration.
- That cancels every fixed cost on both sides: process start, table load and namespace initialization.
- An engine that skips work fails its checksum or doesn't scale.

**ACPICA build.** Stock `acpiexec` is a debug build.
- `ACPI_EXEC_APP` defines `ACPI_FULL_DEBUG`, `ACPI_MUTEX_DEBUG` and `ACPI_DBG_TRACK_ALLOCATIONS`, which roughly double its interpreter's cost.
- `acpica-release.patch` removes those three, keeping the debugger and disassembler that `acpiexec` needs.
- It also guards the one `-va` option that only exists with allocation tracking.

```sh
cp -a ACPICA_TREE acpica-release
patch -d acpica-release -p1 < tests/aml-bench/acpica-release.patch
make -C acpica-release/generate/unix acpiexec OPT_CFLAGS="-O2 -D_FORTIFY_SOURCE=2"

python3 tests/aml-bench/bench.py --runner tests/aml-machine/bin/run_aml \
    --acpiexec acpica-release/generate/unix/bin/acpiexec --iasl IASL --output OUT
```

**Scope.** These are hosted measurements of the interpreter alone, with no hardware regions.

**Not yet comparable.** The CuBit machine doesn't implement Serialized methods' mutex or the interpreter lock, which ACPICA takes per call, so `serialized` and `method_calls` will rise somewhat once it does.
