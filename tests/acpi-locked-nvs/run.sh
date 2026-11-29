#!/usr/bin/env bash
set -euo pipefail
suite_dir=$(cd -- "$(dirname -- "$0")" && pwd)
repo_dir=$(cd -- "$suite_dir/../.." && pwd)
if [[ $# == 1 && $1 == --validate-only ]]; then
  exec python3 "$repo_dir/tests/acpi_fixture_catalog.py" --validate-only "$suite_dir/sources.json"
fi
if [[ $# != 0 ]]; then echo 'Usage: run.sh [--validate-only]' >&2; exit 2; fi
export TMPDIR=/home/doc/cubit-build-tmp
ulimit -s 65536
ulimit -c 0
cd "$repo_dir"
sha256sum --check --quiet "$suite_dir/inputs.sha256"
task_build=$(mktemp -d "$TMPDIR/acpi-locked-nvs-XXXXXX")
snapshot="$task_build/source-inputs.sha256"
python3 "$repo_dir/tests/acpi_fixture_catalog.py" --snapshot-sha256 "$suite_dir/sources.json" --source-list "$suite_dir/unpinned-source-files.txt" > "$snapshot"
printf 'Hosted Lock/NVS logs: %s\n' "$task_build"
mkdir -p "$task_build/inputs"
while read -r digest relative; do
  case "$relative" in /*|*..*|*\ *) echo "invalid input path" >&2; exit 1;; esac
  test -f "$relative" && test ! -L "$relative"
  cp --parents -- "$relative" "$task_build/inputs"
done < "$snapshot"
(cd "$task_build/inputs" && sha256sum --check --quiet "$snapshot")
for profile in checked release; do
  mkdir -p "$task_build/$profile"
  nice -n 19 timeout --kill-after=2s 180 gprbuild -q -p -j1 -P "$task_build/inputs/tests/acpi-locked-nvs/$profile.gpr" -XACPI_TEST_SNAPSHOT="$task_build/inputs" -XACPI_TEST_BUILD="$task_build" > "$task_build/$profile/build.log" 2>&1
  for scenario in {0..11}; do
    nice -n 19 timeout --kill-after=2s 30 "$task_build/$profile/locked_owner_tests" "$scenario" > "$task_build/$profile/case-$scenario.log" 2>&1
    tail -n 1 "$task_build/$profile/case-$scenario.log"
  done
done
sha256sum --check --quiet "$suite_dir/inputs.sha256"
sha256sum --check --quiet "$snapshot"
printf 'Hosted Lock/NVS owner checks passed; logs: %s\n' "$task_build"
