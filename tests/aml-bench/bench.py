#!/usr/bin/env python3
"""AML speed suite: the same AML on the CuBit hosted runner and on acpiexec.

Each case in cases/ loops long enough that table load and process start are
small next to execution, and checks its own checksum, so an engine that
computes the wrong answer is reported as failed, never as fast.

Wall time is the minimum of --repeat runs. The ratio is CuBit / ACPICA:
below 1.0 means CuBit is faster.

Usage (inside the Nix development shell):
    bench.py --runner RUNNER --acpiexec ACPIEXEC --iasl IASL --output DIR
"""

import argparse
import json
import pathlib
import subprocess
import sys
import time

HERE = pathlib.Path(__file__).resolve().parent
CASES = HERE / "cases"

COMPILE_TIMEOUT_SECONDS = 30
RUN_TIMEOUT_SECONDS = 300
PASS_MARKER = ":bench:speed:CASE:PASS:"


def timed(argv, cwd):
    started = time.monotonic()
    try:
        result = subprocess.run([str(a) for a in argv], cwd=cwd, capture_output=True, text=True,
                                timeout=RUN_TIMEOUT_SECONDS)
    except subprocess.TimeoutExpired:
        return None, "timeout"
    return time.monotonic() - started, result.stdout + result.stderr


def compile_case(iasl, source, output):
    prefix = output / source.stem
    result = subprocess.run([str(iasl), "-p", str(prefix), str(source)], cwd=CASES, capture_output=True, text=True,
                            timeout=COMPILE_TIMEOUT_SECONDS)
    aml = prefix.with_suffix(".aml")
    if result.returncode != 0 or not aml.is_file():
        sys.exit(f"compile failed for {source.name}:\n{result.stdout}{result.stderr}")
    return aml


def measure(argv, cwd, repeat, check):
    best = None
    for _ in range(repeat):
        elapsed, text = timed(argv, cwd)
        if elapsed is None:
            return dict(status="TIMEOUT", seconds=None)
        if not check(text):
            return dict(status="WRONG", seconds=elapsed, output_tail=text[-2000:])
        best = elapsed if best is None else min(best, elapsed)
    return dict(status="OK", seconds=round(best, 4))


def cubit_passed(text):
    return any(line.startswith("ASLTS_RESULT ") and '"status":"PASS"' in line for line in text.splitlines())


def acpica_passed(text):
    return PASS_MARKER in text


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--runner", type=pathlib.Path, required=True)
    parser.add_argument("--acpiexec", type=pathlib.Path, required=True)
    parser.add_argument("--iasl", type=pathlib.Path, required=True)
    parser.add_argument("--output", type=pathlib.Path, required=True)
    parser.add_argument("--repeat", type=int, default=3)
    parser.add_argument("--select", default="", help="substring filter on case names")
    args = parser.parse_args()
    args.output.mkdir(parents=True, exist_ok=True)

    rows = []
    for source in sorted(CASES.glob("*.asl")):
        if args.select not in source.stem:
            continue
        aml = compile_case(args.iasl, source, args.output)
        cubit = measure([args.runner, aml], args.output, args.repeat, cubit_passed)
        acpica = measure([args.acpiexec, "-b", "ex,MN00", aml], args.output, args.repeat, acpica_passed)
        ratio = None
        if cubit["status"] == "OK" and acpica["status"] == "OK" and acpica["seconds"]:
            ratio = round(cubit["seconds"] / acpica["seconds"], 2)
        rows.append(dict(case=source.stem, cubit=cubit, acpica=acpica, ratio=ratio))
        print(f"{source.stem:16} cubit={cubit['status']:7} {cubit['seconds']!s:>8}s  "
              f"acpica={acpica['status']:7} {acpica['seconds']!s:>8}s  ratio={ratio}", flush=True)

    (args.output / "BENCH.json").write_text(json.dumps(dict(cases=rows), indent=2) + "\n")


if __name__ == "__main__":
    main()
