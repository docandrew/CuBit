#!/usr/bin/env bash
# CuBitOS
# Copyright (C) 2026 Jon Andrew
#
# Compiles every AML regression fixture in fixtures/ with iasl and runs it
# with the hosted runner (bin/run_aml, built from run.gpr), each under a
# memory cap. A fixture's header comment says how to run it: "--threads N"
# for several executions, "Compile with -f" for AML iasl would reject (as
# ASLTS compiles its badasl collection). Every fixture runs with
# --error-method, which matters only to those that define \_ERR.
#
# Usage: run_fixtures.sh [IASL] [FIXTURE.asl ...]; exits 1 if any fixture
# does not pass.
set -u
here=$(cd "$(dirname "$0")" && pwd)
iasl=${1:-iasl}
shift || true
work=$(mktemp -d "${TMPDIR:-/tmp}/aml-fixtures.XXXX")
trap 'rm -rf "$work"' EXIT
failed=0

fixtures=("$@")
[ ${#fixtures[@]} -gt 0 ] || fixtures=("$here"/fixtures/*.asl)

for source in "${fixtures[@]}"; do
    name=$(basename "$source" .asl)
    force=()
    grep -q "Compile with -f" "$source" && force=(-f)
    threads=$(grep -m1 -oE -- "--threads [0-9]+" "$source")
    tables=$(grep -m1 -oE -- "--test-tables" "$source")

    if ! (cd "$work" && "$iasl" "${force[@]}" -p "$name" "$source" > "$name.compile.log" 2>&1); then
        echo "$name: COMPILE FAILED"
        failed=1
        continue
    fi

    # shellcheck disable=SC2086 - $threads and $tables are empty or words.
    result=$(systemd-run --user --scope --quiet -p MemoryMax=2G -p MemorySwapMax=0 \
                 timeout 120 "$here/bin/run_aml" --error-method $threads $tables "$work/$name.aml" | tail -1)
    status=$(echo "$result" | sed -nE 's/^ASLTS_RESULT \{"status":"([A-Z]+)".*/\1/p')
    echo "$name: ${status:-NO RESULT}"
    [ "$status" = PASS ] || failed=1
done

exit $failed
