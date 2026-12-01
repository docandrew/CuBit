#!/usr/bin/env python3
"""Pinned ASLTS runtime corpus, scored per test for CuBit and ACPICA alike.

Every runtime MAIN.asl entrypoint in the pinned ACPICA tree is compiled in
each of the four ASLTS modes (n32, n64, o32, o64) with the flags the
upstream Makefiles use. Each compiled payload then runs on:

  * the CuBit hosted runner (run_aml, tests/aml-machine), and
  * acpiexec built from the same pinned ACPICA tree, invoked exactly as
    tests/aslts/bin/asltsrun invokes it (-ef -el -to 60, "ex,MN00", or
    "thr,6,1" for mt_* collections).

The unit of scoring is the ASLTS *test*: one root method, reported as a
":STST:" (CuBit, from RP0P) or ":CTST:" (acpiexec, from Debug) status line
with PASS, FAIL, SKIPPED or BLOCKED. Both engines are scored from the same
records with the same parser, so SKIPPED means the same thing on both
sides. Payload outcomes are kept as well, as secondary context.

bdemo payloads are demonstrations of historical ACPICA bugs, not
conformance tests, and are reported separately from the conformance
collections.

Original sources are copied, never edited.
"""

import argparse
import collections
import concurrent.futures
import hashlib
import json
import os
import pathlib
import re
import resource
import shlex
import shutil
import subprocess
import sys
import time

HERE = pathlib.Path(__file__).resolve().parent

PAYLOAD_STATUSES = ("PASS", "FAIL", "UNSUPPORTED", "BLOCKED", "TIMEOUT", "NOT_RUN")
TEST_STATUSES = ("PASS", "FAIL", "SKIPPED", "BLOCKED")

# Upstream install target's common iasl flags.
COMMON_IASL_FLAGS = ["-of", "-cr", "-vs"]

# asltsrun's acpiexec invocation.
ACPIEXEC_OPTIONS = ["-ef", "-el", "-to", "60"]
ACPIEXEC_ENTRY = "MN00"
ACPIEXEC_THREADED_COMMAND = "thr,6,1"
ACPIEXEC_COMMAND = "ex"
THREADED_COLLECTION = "mt/"   # asltsrun's mt_* test cases (settings: mt_mutex = collections/mt/mutex)
THREADS = 6

COMPILE_TIMEOUT_SECONDS = 30
MAKE_QUERY_TIMEOUT_SECONDS = 15
CUBIT_TIMEOUT_SECONDS = 60
ACPICA_TIMEOUT_SECONDS = 90

# The iasl lint that some upstream namespace fixtures trip with this iasl
# release; retried with only that diagnostic expected.
DEVICE_LINT_CODE = "6141"
DEVICE_LINT_TEXT = "Device object requires a _HID or _ADR"

RUNNER_STACK_BYTES = 128 * 1024 * 1024

# ":STST:collection:case:method:STATUS:..." or the ":CTST:" live form.
RECORD_PATTERN = re.compile(r":(STST|CTST):([^:\"]*):([^:\"]*):([^:\"]*):(PASS|FAIL|SKIPPED|BLOCKED):")

QUERY_MAKEFILE = (
    "_cubit_aslts_vars:\n"
    "\t@printf \"FLAGS=%s\\nEXTRA=%s\\nMODULES=%s\\n\" "
    "'$(ASLTS_ASLFLAGS)' '$(ADD_ASLFLAGS)' '$(ASLMOD) $(ASLMODADD)'\n"
)


def sha256(path):
    return hashlib.sha256(pathlib.Path(path).read_bytes()).hexdigest()


def save_json(path, value):
    path = pathlib.Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    temporary = path.with_suffix(path.suffix + ".tmp")
    temporary.write_text(json.dumps(value, indent=2) + "\n")
    temporary.replace(path)


def run_command(argv, cwd, log, seconds):
    """Runs argv with output to log; returns a receipt with elapsed time."""
    started = time.monotonic()
    try:
        with pathlib.Path(log).open("w") as stream:
            result = subprocess.run(
                [str(a) for a in argv], cwd=cwd, stdout=stream, stderr=subprocess.STDOUT, timeout=seconds
            )
        return dict(
            argv=[str(a) for a in argv],
            returncode=result.returncode,
            elapsed=time.monotonic() - started,
            log=str(log),
            timeout=False,
        )
    except subprocess.TimeoutExpired:
        return dict(
            argv=[str(a) for a in argv], returncode=None, elapsed=time.monotonic() - started, log=str(log), timeout=True
        )


def parse_records(text):
    """Returns ASLTS test records as dicts, de-duplicated in first-seen order.

    acpiexec prints each record live (CTST) and again in the final summary
    (STST); the same test appears once in the result.
    """
    seen = collections.OrderedDict()
    for match in RECORD_PATTERN.finditer(text):
        _, collection_name, case_name, method, status = match.groups()
        key = f"{collection_name}:{case_name}:{method}"
        if key not in seen:
            seen[key] = status
        elif seen[key] != status:
            # A conflicting duplicate (e.g. a method run twice) keeps the worst.
            if TEST_STATUSES.index(status) > TEST_STATUSES.index(seen[key]):
                seen[key] = status
    return [dict(test=k, status=v) for k, v in seen.items()]


def threaded(source):
    """Whether asltsrun runs a payload threaded (its mt_* test cases)."""
    return collection_of(source).startswith(THREADED_COLLECTION)


def collection_of(source):
    """'tests/aslts/src/runtime/collections/functional/arithmetic/MAIN.asl' -> 'functional/arithmetic'."""
    parts = pathlib.PurePosixPath(source).parts
    index = parts.index("collections")
    return "/".join(parts[index + 1 : -1])


def is_bug_demo(source):
    return "/collections/bdemo/" in source


class Corpus:
    def __init__(self, args):
        self.args = args
        self.inventory = json.loads((HERE / "upstream.json").read_text())
        aggregate = json.loads((HERE / "aggregate-flags.json").read_text())
        self.aggregate_rows = {row["source"]: row for row in aggregate["rows"]}
        self.aggregate_evidence = aggregate["aggregate_evidence"]
        self.query = args.output / "query.mk"

    # -- Sources -------------------------------------------------------------

    def verify_upstream(self):
        for entry in self.aggregate_evidence:
            if sha256(self.args.upstream / entry["makefile"]) != entry["makefile_sha256"]:
                sys.exit("aggregate Makefile drift: " + entry["makefile"])

        for path, digest in self.inventory["source_files"].items():
            if sha256(self.args.upstream / path) != digest:
                sys.exit("upstream source drift: " + path)

    def mode_root(self, mode):
        return self.args.output / "source" / mode

    def stage_sources(self):
        """Copies the pinned sources into one tree per mode, so outputs never collide."""
        for mode in self.inventory["modes"]:
            root = self.mode_root(mode)
            marker = root / ".complete"
            if not marker.exists():
                for path in self.inventory["source_files"]:
                    target = root / path
                    target.parent.mkdir(parents=True, exist_ok=True)
                    shutil.copy2(self.args.upstream / path, target)
                marker.write_text(self.inventory["commit"] + "\n")
        self.query.write_text(QUERY_MAKEFILE)

    # -- Compilation ---------------------------------------------------------

    def compiler_contract(self, row, cwd, folder):
        """Returns (flags, extra, modules, note) for a case, or raises Blocked."""
        mode_flags = self.inventory["modes"][row["mode"]]
        makefile = cwd / "Makefile"

        if not makefile.exists():
            return mode_flags, [], ["MAIN"], "global mode flags; no local Makefile"

        query = run_command(
            [
                "make", "-s", "--no-print-directory", "-f", makefile, "-f", self.query, "_cubit_aslts_vars",
                "ASLTS_MODE=" + row["mode"], "ASLTS_VER=cubit-corpus", "ASL=" + str(self.args.iasl),
            ],
            cwd, folder / "make-vars.log", MAKE_QUERY_TIMEOUT_SECONDS,
        )
        if query["timeout"] or query["returncode"] != 0:
            raise Blocked("upstream Makefile variable query failed")

        values = dict(re.findall(r"^(FLAGS|EXTRA|MODULES)=(.*)$", pathlib.Path(query["log"]).read_text(), re.M))
        flags = shlex.split(values.get("FLAGS", "").replace('"', ""))
        extra = shlex.split(values.get("EXTRA", ""))
        modules = shlex.split(values.get("MODULES", ""))

        if flags != mode_flags or not modules or modules[0] != "MAIN":
            raise Blocked("unrecognized upstream compiler contract")

        return flags, extra, modules, "upstream Makefile variables"

    def compile_module(self, row, path, flags, extra, prefix, folder, notes):
        """Compiles one module; applies only expected diagnostics actually emitted."""
        argv = [self.args.iasl, *flags, *extra, "-p", prefix, path]
        result = run_command(argv, path.parent, folder / (path.stem + "-compile.log"), COMPILE_TIMEOUT_SECONDS)
        if result["timeout"] or result["returncode"] == 0:
            return result

        log_text = pathlib.Path(result["log"]).read_text(errors="replace")
        emitted = set(re.findall(r"Error\s+(\d+)", log_text))

        mapped = self.aggregate_rows.get(row["source"])
        has_makefile = (path.parent / "Makefile").exists()
        if mapped is not None and not has_makefile:
            expected = sorted(emitted & set(mapped["expected_diagnostic_codes"]))
            if expected:
                notes.append("aggregate expected diagnostics " + ",".join(expected))
                extra = extra + sum((["-vx", code] for code in expected), [])
                argv = [self.args.iasl, *flags, *extra, "-p", prefix, path]
                result = run_command(
                    argv, path.parent, folder / (path.stem + "-aggregate-compile.log"), COMPILE_TIMEOUT_SECONDS
                )
                if result["timeout"] or result["returncode"] == 0:
                    return result
                log_text = pathlib.Path(result["log"]).read_text(errors="replace")
                emitted = set(re.findall(r"Error\s+(\d+)", log_text))

        error_lines = [line for line in log_text.splitlines() if re.match(r"^Error\s+\d+", line)]
        only_device_lint = (
            not self.args.strict
            and error_lines
            and emitted == {DEVICE_LINT_CODE}
            and all(DEVICE_LINT_TEXT in line for line in error_lines)
        )
        if only_device_lint:
            notes.append("device lint " + DEVICE_LINT_CODE + " expected")
            argv = [self.args.iasl, *flags, *extra, "-vx", DEVICE_LINT_CODE, "-p", prefix, path]
            result = run_command(
                argv, path.parent, folder / (path.stem + "-lint-compile.log"), COMPILE_TIMEOUT_SECONDS
            )

        return result

    def compile_case(self, row, folder):
        source = self.mode_root(row["mode"]) / row["source"]
        cwd = source.parent
        flags, extra, modules, contract = self.compiler_contract(row, cwd, folder)
        flags = flags + COMMON_IASL_FLAGS
        notes = [contract]

        for module in modules:
            path = cwd / (module + ".asl")
            if not path.is_file():
                raise Blocked("upstream auxiliary ASL source missing: " + module)

            result = self.compile_module(row, path, flags, extra, folder / module, folder, notes)
            if result["timeout"]:
                raise Blocked("iasl wall limit")
            if result["returncode"] != 0 or not (folder / (module + ".aml")).is_file():
                raise Blocked("iasl compile failed")

        aml = folder / "MAIN.aml"
        expected_revision = 1 if row["mode"].endswith("32") else 2
        if aml.read_bytes()[8] != expected_revision:
            raise Blocked("compiler AML revision does not match mode")

        row["compile_notes"] = notes
        row["aml_sha256"] = sha256(aml)
        return aml

    # -- Execution -----------------------------------------------------------

    def run_cubit(self, row, aml, folder):
        # --error-method routes exceptions through \_ERR, as acpiexec's handler
        # does for ASLTS; the hosted runner only, never the service. The mt_*
        # cases run in THREADS executions, as acpiexec's thr,6,1.
        threads = ["--threads", str(THREADS)] if threaded(row["source"]) else []
        receipt = run_command([self.args.runner, "--error-method", "--test-tables", *threads, aml], folder,
                              folder / "cubit.log", CUBIT_TIMEOUT_SECONDS)
        text = pathlib.Path(receipt["log"]).read_text(errors="replace")
        outcome = dict(elapsed=receipt["elapsed"], tests=parse_records(text))

        if receipt["timeout"]:
            outcome.update(status="TIMEOUT", reason="hosted runner wall limit")
            return outcome

        results = [line[len("ASLTS_RESULT "):] for line in text.splitlines() if line.startswith("ASLTS_RESULT ")]
        if receipt["returncode"] != 0 or len(results) != 1:
            outcome.update(status="BLOCKED", reason="runner crash or missing result record")
            return outcome

        try:
            detail = json.loads(results[0])
        except ValueError:
            outcome.update(status="BLOCKED", reason="malformed runner result")
            return outcome

        outcome.update(status=detail.get("status", "BLOCKED"), reason=detail.get("reason", ""), detail=detail)
        return outcome

    def run_acpica(self, row, aml, folder):
        command = ACPIEXEC_THREADED_COMMAND if threaded(row["source"]) else ACPIEXEC_COMMAND
        argv = [self.args.acpiexec, *ACPIEXEC_OPTIONS, f"-b{command},{ACPIEXEC_ENTRY}", aml]
        receipt = run_command(argv, folder, folder / "acpica.log", ACPICA_TIMEOUT_SECONDS)
        text = pathlib.Path(receipt["log"]).read_text(errors="replace")
        outcome = dict(elapsed=receipt["elapsed"], tests=parse_records(text), returncode=receipt["returncode"])

        if receipt["timeout"]:
            outcome.update(status="TIMEOUT")
        elif "TEST ACPICA:" in text and "PASS" in text.split("TEST ACPICA:")[-1].splitlines()[0]:
            outcome.update(status="PASS")
        elif "TEST ACPICA:" in text:
            outcome.update(status="FAIL")
        else:
            outcome.update(status="NO_SUMMARY")
        return outcome

    def run_case(self, row):
        row = dict(row)
        folder = pathlib.Path(row["folder"])
        folder.mkdir(parents=True, exist_ok=True)

        try:
            aml = self.compile_case(row, folder)
        except Blocked as blocked:
            row.update(status="BLOCKED", reason=str(blocked), cubit=None, acpica=None)
            save_json(folder / "case.json", row)
            return row

        engines = self.args.engines
        row["cubit"] = self.run_cubit(row, aml, folder) if "cubit" in engines else None
        row["acpica"] = self.run_acpica(row, aml, folder) if "acpica" in engines else None
        row["status"] = row["cubit"]["status"] if row["cubit"] else "NOT_RUN"
        save_json(folder / "case.json", row)
        return row

    # -- Orchestration -------------------------------------------------------

    def rows(self):
        selected = re.compile(self.args.select) if self.args.select else None
        for entry in self.inventory["entrypoints"]:
            if selected and not selected.search(entry["path"]):
                continue
            for mode in self.inventory["modes"]:
                ident = hashlib.sha256((entry["path"] + "@" + mode).encode()).hexdigest()[:16]
                yield dict(
                    id=ident,
                    source=entry["path"],
                    collection=collection_of(entry["path"]),
                    bug_demo=is_bug_demo(entry["path"]),
                    mode=mode,
                    folder=str(self.args.output / "cases" / ident),
                    status="NOT_RUN",
                )

    def run(self):
        self.verify_upstream()
        self.stage_sources()
        rows = list(self.rows())
        if self.args.limit:
            rows = rows[: self.args.limit]

        todo = []
        for index, row in enumerate(rows):
            receipt = pathlib.Path(row["folder"]) / "case.json"
            if receipt.exists() and not self.args.rerun:
                rows[index] = json.loads(receipt.read_text())
            else:
                todo.append(index)

        started = time.monotonic()
        with concurrent.futures.ThreadPoolExecutor(max_workers=self.args.jobs) as pool:
            futures = {pool.submit(self.run_case, rows[i]): i for i in todo}
            for done, future in enumerate(concurrent.futures.as_completed(futures), start=1):
                index = futures[future]
                try:
                    rows[index] = future.result()
                except Exception as error:  # noqa: BLE001 - recorded, never passes
                    rows[index].update(status="BLOCKED", reason="harness exception: " + repr(error))
                if done % 50 == 0:
                    print(f"{done}/{len(todo)} cases, {time.monotonic() - started:.0f}s", flush=True)

        summary = summarize(rows)
        save_json(self.args.output / "RESULT.json", dict(summary=summary, cases=rows))
        save_json(self.args.output / "SUMMARY.json", summary)
        print_summary(summary)


class Blocked(Exception):
    pass


# -- Scoring -----------------------------------------------------------------


def test_table(rows, engine):
    """Maps (mode, test) to status for one engine."""
    table = {}
    for row in rows:
        result = row.get(engine)
        if not result:
            continue
        for item in result["tests"]:
            table[(row["mode"], row["collection"], item["test"])] = item["status"]
    return table


def count_tests(table, bug_demo):
    counts = collections.Counter()
    for (_, collection_name, _), status in table.items():
        if collection_name.startswith("bdemo") == bug_demo:
            counts[status] += 1
    return {status: counts[status] for status in TEST_STATUSES} | dict(total=sum(counts.values()))


def summarize(rows):
    cubit = test_table(rows, "cubit")
    acpica = test_table(rows, "acpica")

    # Tests ACPICA reports, scored for CuBit; a test CuBit never reported is MISSING.
    gap = collections.Counter()
    by_collection = collections.defaultdict(collections.Counter)
    regressions = []
    for key, acpica_status in acpica.items():
        cubit_status = cubit.get(key, "MISSING")
        gap[(acpica_status, cubit_status)] += 1
        if acpica_status == "PASS" and cubit_status != "PASS":
            by_collection[key[1]][cubit_status] += 1
            regressions.append(dict(mode=key[0], collection=key[1], test=key[2], cubit=cubit_status))

    payloads = collections.Counter(row["status"] for row in rows)
    timing = [
        (row["cubit"]["elapsed"], row["acpica"]["elapsed"])
        for row in rows
        if row.get("cubit") and row.get("acpica")
        and row["cubit"]["status"] == "PASS" and row["acpica"]["status"] == "PASS"
    ]

    return dict(
        tests=dict(
            conformance=dict(cubit=count_tests(cubit, False), acpica=count_tests(acpica, False)),
            bug_demos=dict(cubit=count_tests(cubit, True), acpica=count_tests(acpica, True)),
        ),
        acpica_versus_cubit={f"{a}->{c}": n for (a, c), n in sorted(gap.items())},
        acpica_pass_cubit_not_by_collection={k: dict(v) for k, v in sorted(by_collection.items())},
        acpica_pass_cubit_not=regressions,
        payloads={status: payloads[status] for status in PAYLOAD_STATUSES},
        payload_wall_seconds_both_pass=dict(
            cases=len(timing),
            cubit=round(sum(t[0] for t in timing), 3),
            acpica=round(sum(t[1] for t in timing), 3),
        ),
    )


def print_summary(summary):
    for group, engines in summary["tests"].items():
        for engine, counts in engines.items():
            line = " ".join(f"{k}={v}" for k, v in counts.items())
            print(f"ASLTS {group} {engine}: {line}")
    gaps = sum(
        n for k, n in summary["acpica_versus_cubit"].items() if k.startswith("PASS->") and not k.endswith("->PASS")
    )
    print(f"ASLTS tests ACPICA passes and CuBit does not: {gaps}")
    timing = summary["payload_wall_seconds_both_pass"]
    print(f"ASLTS wall time where both pass ({timing['cases']} payloads): cubit={timing['cubit']}s "
          f"acpica={timing['acpica']}s")


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--upstream", type=pathlib.Path, required=True, help="extracted pinned ACPICA tree")
    parser.add_argument("--output", type=pathlib.Path, required=True)
    parser.add_argument("--runner", type=pathlib.Path, required=True, help="CuBit run_aml (tests/aml-machine)")
    parser.add_argument("--iasl", type=pathlib.Path, required=True)
    parser.add_argument("--acpiexec", type=pathlib.Path, required=True, help="acpiexec built from the pinned tree")
    parser.add_argument("--engines", default="cubit,acpica", help="comma list: cubit, acpica")
    parser.add_argument("--jobs", type=int, default=max(1, (os.cpu_count() or 2) // 2))
    parser.add_argument("--select", help="regex over entrypoint paths")
    parser.add_argument("--limit", type=int)
    parser.add_argument("--rerun", action="store_true")
    parser.add_argument("--strict", action="store_true", help="do not retry the iasl device lint")
    args = parser.parse_args()

    for name in ("upstream", "output", "runner", "iasl", "acpiexec"):
        setattr(args, name, getattr(args, name).resolve())
    args.engines = set(args.engines.split(","))
    args.output.mkdir(parents=True, exist_ok=True)

    Corpus(args).run()


if __name__ == "__main__":
    # The runner is a child process and inherits this limit.
    soft, hard = resource.getrlimit(resource.RLIMIT_STACK)
    target = RUNNER_STACK_BYTES if hard == resource.RLIM_INFINITY else min(RUNNER_STACK_BYTES, hard)
    resource.setrlimit(resource.RLIMIT_STACK, (target, hard))
    main()
