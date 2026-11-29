#!/usr/bin/env python3
"""Build the hosted ASLTS corpus runner.

Generates a GPR project in the output directory and builds it with the
pinned Nix gprbuild. Release flags match the native service's intended
profile (-O2, checks suppressed); the harness file itself is also held to
the house style switches.

Prints the path of the built runner on success.
"""

import argparse
import pathlib
import shutil
import subprocess
import sys

HERE = pathlib.Path(__file__).resolve().parent
REPO = HERE.parents[1]

# Production directories the runner links against, relative to the repo root.
SOURCE_DIRS = (
    "userspace/services/acpi/lib",
    "userspace/services/acpi",
    "shared/firmware",
    "shared/capabilities",
    "userspace/services/acpi/resource-consumer",
)

RELEASE_SWITCHES = ("-O2", "-gnat2022", "-gnatwa", "-gnatwe", "-gnatp")

# House style: 4-space indentation, no statement after then/else, 120 columns.
STYLE_SWITCHES = ("-gnaty4aAbCefhiklnprStuxM120",)

HARNESS_FILES = ("aslts_corpus_runner.adb",)

BUILD_TIMEOUT_SECONDS = 1800


def gpr_list(items):
    return ", ".join(f'"{item}"' for item in items)


def write_project(output, root):
    dirs = [HERE] + [root / d for d in SOURCE_DIRS]
    per_file = "\n".join(
        f'        for Switches ("{name}") use ({gpr_list(RELEASE_SWITCHES + STYLE_SWITCHES)});'
        for name in HARNESS_FILES
    )
    project = output / "aslts_corpus.gpr"
    project.write_text(
        "project ASLTS_Corpus is\n"
        f"    for Source_Dirs use ({gpr_list(dirs)});\n"
        '    for Object_Dir use "obj";\n'
        '    for Exec_Dir use "bin";\n'
        '    for Main use ("aslts_corpus_runner.adb");\n'
        "\n"
        "    package Compiler is\n"
        f"        for Default_Switches (\"Ada\") use ({gpr_list(RELEASE_SWITCHES)});\n"
        f"{per_file}\n"
        "    end Compiler;\n"
        "end ASLTS_Corpus;\n"
    )
    return project


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=pathlib.Path, required=True)
    parser.add_argument("--root", type=pathlib.Path, default=REPO)
    parser.add_argument("--jobs", type=int, default=4)
    args = parser.parse_args()

    output = args.output.resolve()
    output.mkdir(parents=True, exist_ok=True)

    gprbuild = shutil.which("gprbuild")
    if gprbuild is None or not pathlib.Path(gprbuild).resolve().as_posix().startswith("/nix/store/"):
        sys.exit("run inside the pinned Nix development shell")

    project = write_project(output, args.root.resolve())
    log_path = output / "build.log"
    argv = [gprbuild, "-p", "-P", str(project), f"-j{args.jobs}"]

    with log_path.open("w") as log:
        result = subprocess.run(argv, stdout=log, stderr=subprocess.STDOUT, timeout=BUILD_TIMEOUT_SECONDS)

    if result.returncode != 0:
        sys.exit(f"build failed; see {log_path}")

    print(output / "bin" / "aslts_corpus_runner")


if __name__ == "__main__":
    main()
