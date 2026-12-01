#!/usr/bin/env python3
"""Build the hosted ASLTS corpus runner: the AML machine's run_aml.

Builds tests/aml-machine/run.gpr (the new core, -O2, checks suppressed as in
the native service) with the pinned Nix gprbuild and prints the path of the
built runner on success. --output is accepted for the corpus scripts and
names nothing: the project keeps its own object and executable directories.
"""

import argparse
import pathlib
import shutil
import subprocess
import sys

HERE = pathlib.Path(__file__).resolve().parent
REPO = HERE.parents[1]
PROJECT = REPO / "tests" / "aml-machine" / "run.gpr"
RUNNER = REPO / "tests" / "aml-machine" / "bin" / "run_aml"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=pathlib.Path, required=False)
    parser.parse_args()
    gprbuild = shutil.which("gprbuild")
    if gprbuild is None or not pathlib.Path(gprbuild).resolve().as_posix().startswith("/nix/store/"):
        sys.exit("build.py: run inside the Nix development shell (pinned gprbuild)")
    subprocess.run([gprbuild, "-q", "-p", "-j4", "-P", str(PROJECT)], check=True, stdout=sys.stderr)
    print(RUNNER)


if __name__ == "__main__":
    main()
