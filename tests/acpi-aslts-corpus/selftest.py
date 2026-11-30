#!/usr/bin/env python3
"""Classification controls for the hosted ASLTS runner.

Each synthetic payload has a known outcome; the runner must report exactly
that outcome and the expected per-test records. These never enter corpus
counts.
"""

import argparse
import json
import pathlib
import sys

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))
from run import parse_records, run_command, save_json  # noqa: E402

COMPILE_TIMEOUT_SECONDS = 20
RUN_TIMEOUT_SECONDS = 30

PASS_RECORD = '":STST:synthetic:control:m000:PASS:"'
SKIP_RECORD = '":STST:synthetic:control:m001:SKIPPED:"'
FAIL_RECORD = '":STST:synthetic:control:m002:FAIL:Errors # 01000000:"'

# name -> (payload status, per-test statuses, ASL body)
CASES = {
    "pass": ("PASS", ["PASS"],
             f"Name(ERRS,Zero) Name(RMRC,One) Name(RP0P,Package(){{{PASS_RECORD}}}) Method(MN00,0){{Return(Zero)}}"),
    "skip": ("PASS", ["PASS", "SKIPPED"],
             f"Name(ERRS,Zero) Name(RMRC,2) Name(RP0P,Package(){{{PASS_RECORD},{SKIP_RECORD}}}) "
             "Method(MN00,0){Return(Zero)}"),
    "assertions": ("FAIL", ["FAIL"],
                   f"Name(ERRS,1) Name(RMRC,One) Name(RP0P,Package(){{{FAIL_RECORD}}}) Method(MN00,0){{Return(One)}}"),
    "no_report": ("BLOCKED", [], "Name(ERRS,Zero) Method(MN00,0){Return(Zero)}"),
    # Fatal is reported to the platform and execution continues, as in ACPICA.
    "fatal": ("PASS", ["PASS"],
              f"Name(ERRS,Zero) Name(RMRC,One) Name(RP0P,Package(){{{PASS_RECORD}}}) "
              "Method(MN00,0){Fatal(1,2,3) Return(Zero)}"),
    "loop": ("TIMEOUT", [], "Method(MN00,0){While(One){Noop}}"),
}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=pathlib.Path, required=True)
    parser.add_argument("--runner", type=pathlib.Path, required=True)
    parser.add_argument("--iasl", type=pathlib.Path, required=True)
    args = parser.parse_args()
    args.output.mkdir(parents=True, exist_ok=True)

    failures = []
    rows = []
    for name, (expected, expected_tests, body) in CASES.items():
        folder = args.output / name
        folder.mkdir(exist_ok=True)
        source = folder / "MAIN.asl"
        source.write_text(f'DefinitionBlock("", "DSDT", 2, "CUBIT", "CONTROL", 1) {{ {body} }}\n')

        compiled = run_command([args.iasl, "-p", folder / "MAIN", source], folder, folder / "compile.log",
                               COMPILE_TIMEOUT_SECONDS)
        if compiled["returncode"] != 0:
            failures.append(f"{name}: compile failed, see {compiled['log']}")
            continue

        ran = run_command([args.runner, folder / "MAIN.aml"], folder, folder / "runtime.log", RUN_TIMEOUT_SECONDS)
        text = (folder / "runtime.log").read_text(errors="replace")
        results = [line[len("ASLTS_RESULT "):] for line in text.splitlines() if line.startswith("ASLTS_RESULT ")]
        actual = "TIMEOUT" if ran["timeout"] else (json.loads(results[0])["status"] if results else "MISSING")
        tests = [item["status"] for item in parse_records(text)]

        if actual != expected or tests != expected_tests:
            failures.append(f"{name}: expected {expected} {expected_tests}, got {actual} {tests}")
        rows.append(dict(name=name, expected=expected, actual=actual, tests=tests))

    save_json(args.output / "RESULT.json", dict(cases=rows, failures=failures))
    print(f"CLASSIFICATION_CONTROLS {len(CASES) - len(failures)}/{len(CASES)}")
    for failure in failures:
        print("  " + failure)
    sys.exit(1 if failures else 0)


if __name__ == "__main__":
    main()
