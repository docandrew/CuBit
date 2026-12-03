#!/usr/bin/env python3
"""AML speed suite: the same AML on the CuBit hosted runner and on acpiexec.

Each case in cases/ loops ITER times and checks its own checksum, so an
engine that computes the wrong answer is reported as failed, never as fast.

Method: each case runs at 1x and at 3x its ITER, with the checksum
recomputed for each count. The difference between the two times, divided
by the extra iterations, is the cost of one iteration. It cancels every
fixed cost on both sides (process start, table load, namespace
initialization), and an engine that skipped work would not scale.

Compare against a production-configured acpiexec. ACPICA's acpiexec build
defines ACPI_FULL_DEBUG, ACPI_MUTEX_DEBUG and ACPI_DBG_TRACK_ALLOCATIONS
(source/include/platform/acenv.h), which roughly double its interpreter's
cost. Build one without them, keeping ACPI_DEBUGGER and ACPI_DISASSEMBLER,
which acpiexec needs.

Usage (inside the Nix development shell):
    bench.py --runner RUNNER --acpiexec RELEASE_ACPIEXEC --iasl IASL --output DIR
"""

import argparse
import json
import pathlib
import re
import subprocess
import sys
import time

HERE = pathlib.Path(__file__).resolve().parent
CASES = HERE / "cases"

COMPILE_TIMEOUT_SECONDS = 30
RUN_TIMEOUT_SECONDS = 600
PASS_MARKER = ":bench:speed:CASE:PASS:"
SCALE = 3
MICROSECONDS = 1e6
WORD_MASK = (1 << 64) - 1


def int_arith(n):
    total = 0
    for i in range(n):
        total = ((total + (i & 0xFF)) ^ ((i << 1) & WORD_MASK)) & WORD_MASK
    return total


# The checksum each case computes for n iterations.
CHECKSUMS = {
    "branches": lambda n: sum([1, 3, 5, 7, 7][i % 5] for i in range(n)),
    "buffer_fields": lambda n: sum((i & 0xFFFFFFFF) + (i & 0x1FFF) + (i & 0xFF) for i in range(n)),
    "int_arith": int_arith,
    "method_calls": lambda n: sum(range(n)),
    "named_objects": lambda n: sum(range(n)) + n,
    "packages": lambda n: sum(i + 8 for i in range(n)),
    "serialized": lambda n: n,
    "strings": lambda n: n * 10,
}

ITER_PATTERN = re.compile(r"Name \(ITER, (\d+)\)")
CHECK_PATTERN = re.compile(r"(Method \(CHK0, 0, NotSerialized\)\s*\{\s*Return \()(.*?)(\)\s*\})", re.S)


def variant(source, factor, output):
    """The case at factor x ITER, its expected checksum written in."""
    text = source.read_text()
    iterations = int(ITER_PATTERN.search(text).group(1)) * factor
    text = ITER_PATTERN.sub(f"Name (ITER, {iterations})", text)
    text = CHECK_PATTERN.sub(lambda m: m.group(1) + hex(CHECKSUMS[source.stem](iterations)) + m.group(3), text)
    text = text.replace('Include ("common.asi")', f'Include ("{CASES / "common.asi"}")')
    path = output / f"{source.stem}_x{factor}.asl"
    path.write_text(text)
    prefix = path.with_suffix("")
    result = subprocess.run([str(ARGS.iasl), "-p", str(prefix), str(path)], capture_output=True, text=True,
                            timeout=COMPILE_TIMEOUT_SECONDS)
    if result.returncode != 0:
        sys.exit(f"compile failed for {path.name}:\n{result.stdout}{result.stderr}")
    return prefix.with_suffix(".aml"), iterations


def best_time(argv, check, repeat):
    """Minimum wall time over repeat runs, or None if any run is wrong."""
    best = None
    for _ in range(repeat):
        started = time.monotonic()
        try:
            result = subprocess.run([str(a) for a in argv], capture_output=True, text=True,
                                    timeout=RUN_TIMEOUT_SECONDS)
        except subprocess.TimeoutExpired:
            return None
        elapsed = time.monotonic() - started
        if not check(result.stdout + result.stderr):
            return None
        best = elapsed if best is None else min(best, elapsed)
    return best


def cubit_passed(text):
    return any(line.startswith("ASLTS_RESULT ") and '"status":"PASS"' in line for line in text.splitlines())


def acpica_passed(text):
    return PASS_MARKER in text


def per_iteration(argv, check, small, large, extra, repeat):
    """Microseconds per iteration from the 1x and SCALE x runs."""
    low = best_time(argv + [small], check, repeat)
    high = best_time(argv + [large], check, repeat)
    if low is None or high is None:
        return None
    return round((high - low) / extra * MICROSECONDS, 4)


def main():
    global ARGS
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--runner", type=pathlib.Path, required=True)
    parser.add_argument("--acpiexec", type=pathlib.Path, required=True, help="production-configured acpiexec")
    parser.add_argument("--iasl", type=pathlib.Path, required=True)
    parser.add_argument("--output", type=pathlib.Path, required=True)
    parser.add_argument("--repeat", type=int, default=3)
    parser.add_argument("--select", default="", help="substring filter on case names")
    ARGS = parser.parse_args()
    ARGS.output.mkdir(parents=True, exist_ok=True)

    rows = []
    print(f"{'case':16} {'CuBit us/iter':>14} {'ACPICA us/iter':>15} {'ratio':>7}")
    for source in sorted(CASES.glob("*.asl")):
        if ARGS.select not in source.stem:
            continue
        small, iterations = variant(source, 1, ARGS.output)
        large, scaled = variant(source, SCALE, ARGS.output)
        extra = scaled - iterations
        cubit = per_iteration([ARGS.runner], cubit_passed, small, large, extra, ARGS.repeat)
        acpica = per_iteration([ARGS.acpiexec, "-b", "ex,MN00"], acpica_passed, small, large, extra, ARGS.repeat)
        ratio = round(cubit / acpica, 3) if cubit is not None and acpica else None
        rows.append(dict(case=source.stem, iterations=iterations, cubit_us=cubit, acpica_us=acpica, ratio=ratio))
        shown = lambda value: "WRONG" if value is None else str(value)
        print(f"{source.stem:16} {shown(cubit):>14} {shown(acpica):>15} {shown(ratio):>7}", flush=True)

    (ARGS.output / "BENCH.json").write_text(json.dumps(dict(method="1x/3x difference", cases=rows), indent=2) + "\n")


if __name__ == "__main__":
    main()
