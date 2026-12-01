#!/usr/bin/env bash
# Mutation check for the Memory_Objects proofs (IPC revision 2, S3a): each
# mutant is one exact text change to a copy of the unit, proved in its own
# directory; every mutant must FAIL to prove (and the control must prove).
# Run from the Nix shell, under a memory cap:
#   systemd-run --user --scope -p MemoryMax=24G nix develop -c \
#       bash tests/memory-objects/mutations.sh
set -u
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cd "$root/kernel"   # alr needs the kernel's workspace

units=(kernel/src/memory_objects.ads kernel/src/memory_objects.adb
       kernel/src/memory_objects-in_place.ads kernel/src/memory_objects-in_place.adb
       kernel/src/capability_tables.ads kernel/src/capability_tables.adb
       tests/capability-tables/fake_pages.ads tests/capability-tables/fake_pages.adb
       tests/memory-objects/test_memory_tables.ads tests/memory-objects/test_in_place.ads
       kernel/src/capabilities.ads kernel/src/capability_derivation.ads
       kernel/src/capability_derivation.adb kernel/src/realtime_admission.ads
       kernel/src/realtime_admission.adb shared/capabilities/capability_abi.ads
       shared/capabilities/capability_abi.adb shared/interrupts/device_vector_abi.ads
       shared/interrupts/device_vector_abi.adb)

# prove NAME FILE OLD NEW: OLD must occur exactly once in FILE.
prove() {
    local name=$1 file=$2 old=$3 new=$4 dir="$work/$1"
    mkdir -p "$dir/src"
    for u in "${units[@]}"; do cp "$root/$u" "$dir/src/"; done
    python3 -I - "$dir/src/$file" "$old" "$new" <<'PY' || { echo "MUTANT $name: NOT APPLIED"; return 1; }
import sys
path, old, new = sys.argv[1], sys.argv[2], sys.argv[3]
s = open(path).read()
if s.count(old) != 1:
    sys.exit(1)
open(path, 'w').write(s.replace(old, new))
PY
    cat > "$dir/t.gpr" <<EOF
project T is
   for Source_Dirs use ("$dir/src");
   for Object_Dir use "$dir/build";
   package Compiler is
      for Default_Switches ("Ada") use ("-gnat2022");
   end Compiler;
end T;
EOF
    alr exec -- gnatprove -P"$dir/t.gpr" -u "${5:-memory_objects.adb}" --level=2 -j2 \
        --counterexamples=off --report=fail >"$dir/log" 2>&1
    if [[ -n ${6:-} ]] && grep "medium\|high" "$dir/log" | grep -q -- "$6"; then
        echo "failed:$(grep "medium\|high" "$dir/log" | grep -m1 -- "$6")"
    elif [[ -n ${6:-} ]] && grep -q "medium\|high" "$dir/log"; then
        echo "wrong check (none matches '$6'):$(grep -m1 'medium\|high' "$dir/log")"
    elif grep -q "medium\|high" "$dir/log"; then
        echo "failed:$(grep -m1 'medium\|high' "$dir/log")"
    elif grep -q "error" "$dir/log"; then
        echo "error:$(grep -m1 'error' "$dir/log")"
    else
        echo "proved"
    fi
}

fail=0
mutant() {  # name file old new [unit to prove] [the check that must fail]
    local r
    # ONLY=prefix runs just the mutants whose names start with it.
    [[ -n ${ONLY:-} && $1 != "$ONLY"* ]] && return
    r=$(prove "$@")
    case $r in
        failed:*) echo "MUTANT $1: killed -- ${r#failed:}" ;;
        proved)   echo "MUTANT $1: SURVIVED (proof still passes)"; fail=1 ;;
        *)        echo "MUTANT $1: $r"; fail=1 ;;
    esac
}

# Control: a comment only; must prove.
r=$(prove control memory_objects.adb "    procedure End_Object (O : in out Object) is" \
      $'    -- control: a comment only\n    procedure End_Object (O : in out Object) is')
if [[ $r == proved ]]; then echo "CONTROL: proves"; else echo "CONTROL: $r"; fail=1; fi
r=$(prove control-in-place memory_objects-in_place.adb "    procedure Unmap (T : in out Tables.Table; H : Tables.Handle) is" \
      $'    -- control: a comment only\n    procedure Unmap (T : in out Tables.Table; H : Tables.Handle) is' \
      test_in_place.ads)
if [[ $r == proved ]]; then echo "CONTROL in place: proves"; else echo "CONTROL in place: $r"; fail=1; fi

A=memory_objects.adb
S=memory_objects.ads
mutant copy-counts-stale $A "    procedure Copy_Counted (O : in out Object; Gen : Generation; Writable : Boolean) is
    begin
        if Current (O, Gen) then" "    procedure Copy_Counted (O : in out Object; Gen : Generation; Writable : Boolean) is
    begin
        if True then"
mutant close-ignores-generation $A "        Result := (others => False);
        if not Current (O, Gen) then
            return;
        end if;
        Result.Counted := True;
        O.Handles := O.Handles - 1;" "        Result := (others => False);
        if False then
            return;
        end if;
        Result.Counted := True;
        O.Handles := O.Handles - 1;"
mutant creator-exit-ends-with-adopter $A "Began_Ending := O.State = Live and then O.Adopters = 0;" \
    "Began_Ending := O.State = Live;"
mutant revoke-keeps-adopters $A "                O.Adopters := Bit (Adopter);" "                null;"
mutant revoke-at-the-limit $A "        elsif O.Gen >= Generation_Limit - 1 then" "        elsif O.Gen >= Generation_Limit then"
mutant seal-with-writable-mapped $A "        elsif O.Writable_Attached > 0 then" "        elsif False then"
mutant map-rw-after-seal $A "        elsif Mode = Map_Read_Write and then O.Sealed then" "        elsif False then"
mutant map-rx-unsealed $A "        elsif Mode = Map_Read_Execute and then not O.Sealed then" "        elsif False then"
mutant map-ignores-rights $A "        elsif not Permits (Rights, Mode) then" "        elsif False then"
mutant two-mappings-per-process $A "        elsif O.Mapped_By (Holder) then" "        elsif False then"
mutant mark-spares-stale $A "Marked_Now := Attached (M) and then not M.Marked and then M.Gen /= O.Gen" \
    "Marked_Now := Attached (M) and then not M.Marked and then M.Gen /= O.Gen and then False"
mutant install-after-mark $A "        Stopped := P.Pass /= None;" "        Stopped := False;"
mutant mark-downgrades-clear $A "    procedure Deliver_Mark (P : in out Progress) is
    begin
        if P.Pass = None then" "    procedure Deliver_Mark (P : in out Progress) is
    begin
        if P.Pass /= Swap then"
mutant finalize-ignores-epoch $A "        elsif not (Pass_Done (P) and then Covered (P, Completed)) then" \
    "        elsif not Pass_Done (P) then"
mutant finalize-twice $A "        if not Attached (M) then
            Result := Already_Final;" "        if False then
            Result := Already_Final;"
mutant rehome-keeps-holder-bit $A "            O.Mapped_By (M.Holder) := False;" "            null;"
mutant release-ignores-attached $S "      (O.Handles = 0 and then O.Attached = 0 and then O.State /= Quarantined);" \
    "      (O.Handles = 0 and then O.State /= Quarantined);"
mutant release-quarantined $S "      (O.Handles = 0 and then O.Attached = 0 and then O.State /= Quarantined);" \
    "      (O.Handles = 0 and then O.Attached = 0);"
mutant restamp-widens-rights $S "      (Capability_Derivation.Restamped (C, Current))" \
    "      ((Capability_Derivation.Restamped (C, Current) with delta rights => (C.rights with delta RIGHT_EXECUTE => True)))"
# Slice 1 review #2: the generation is pinned.
mutant param-changes-generation $A "          (C with delta object => (ref => C.object.ref, param => Param));" \
    "          (C with delta object => (ref => C.object.ref, param => Param), gen => 0);"
mutant restamp-from-stale $S "    with Pre  => C.rights (RIGHT_REVOKE) and then C.gen < Generation_Limit
                 and then Current = C.gen + 1," \
    "    with Pre  => C.rights (RIGHT_REVOKE) and then C.gen < Generation_Limit,"
# Slice 1 review #6: Create is always callable; it refuses a generation
# with no End left (MO-8).
mutant create-at-the-limit $A "        if Gen <= Generation_Limit - 1 then" "        if Gen <= Generation_Limit then"
# Slice 1 review #4: the provenance gate (MO-11) and Revoke's right.
mutant seal-without-write-execute $A "        elsif not (Rights (RIGHT_WRITE) and then Rights (RIGHT_EXECUTE)) then" \
    "        elsif False then"
mutant seal-without-authority $A "        elsif not Authority_Current then" "        elsif False then"
mutant revoke-without-revoke $A "        elsif not Rights (RIGHT_REVOKE) then" "        elsif False then"
# Slice 1 review #3: a re-homed mapping goes only after its covered clear
# pass (MO-9).
mutant rehomed-gone-without-epoch $A "        elsif not (P.Pass = Clear and then Pass_Done (P) and then Covered (P, Completed)) then" \
    "        elsif not (P.Pass = Clear and then Pass_Done (P)) then"
mutant rehomed-gone-before-clear $A "        elsif not (P.Pass = Clear and then Pass_Done (P) and then Covered (P, Completed)) then" \
    "        elsif not (Pass_Done (P) and then Covered (P, Completed)) then"
# Slice 1 review #5: an unadopt that ends the object advances its generation.
mutant unadopt-ends-in-place $A "        if not O.Creator_Live and then O.Adopters = 1 then
            Begin_Ending (O);" "        if not O.Creator_Live and then O.Adopters = 1 then
            O.Adopters := 0;
            O.State := Ending;
            O.Handles := 0;
            O.Writers := 0;"

# Path 1 (revision c): Release_Ended releases only an Ended object, and
# never while a mapping is attached (MO-1).
mutant release-ended-while-attached $A "        Release := O.State = Ended and then Releasable (O);" \
    "        Release := O.State = Ended and then O.Handles = 0 and then O.State /= Quarantined;"
mutant release-ended-not-ended $A "        Release := O.State = Ended and then Releasable (O);" \
    "        Release := Releasable (O);"

# Slice 1 review #1: Replace's precondition (May_Replace) binds every
# in-place rewrite; proved in Memory_Objects.In_Place's instance.
# Each must fail on that precondition itself, not only on In_Place's own
# postcondition.
IP=memory_objects-in_place.adb
RP="precondition might fail, cannot prove May_Replace"
mutant in-place-widens-rights $IP "        Tables.Replace (T, H, Adopted_Capability (Item (T, H), Pages)," \
    "        Tables.Replace (T, H, (Adopted_Capability (Item (T, H), Pages) with delta rights =>
                                 (Item (T, H).rights with delta RIGHT_EXECUTE => True)),"  test_in_place.ads "$RP"
mutant in-place-skips-a-generation $IP "            Tables.Replace (T, H, Restamped_Capability (C, O.Gen)," \
    "            Tables.Replace (T, H, (C with delta gen => O.Gen + 1)," test_in_place.ads "$RP"
# Coordinator 2026-11-28: a re-stamp needs the revoke authority, and lands
# on the object's current generation (generic: S2b's receive holder too).
mutant in-place-revokes-without-revoke $IP "        Memory_Objects.Revoke (O, C.gen, C.rights, Adopter" \
    "        Memory_Objects.Revoke (O, C.gen, (C.rights with delta RIGHT_REVOKE => True), Adopter" test_in_place.ads
# Slice 1 re-review B: the generation Revoke checks is the capability's own,
# never one the caller (glue) passes: a stale root (an ended object's, its
# slot reused by an object one generation on) must not be re-stamped.
mutant in-place-restamps-reused-slot $IP "        Memory_Objects.Revoke (O, C.gen, C.rights, Adopter" \
    "        Memory_Objects.Revoke (O, O.Gen, C.rights, Adopter" test_in_place.ads
mutant in-place-restamps-unrevoked $IP "        if Result = Revoked and then not Began_Ending then" \
    "        if not Began_Ending then" test_in_place.ads
mutant restamped-without-revoke capability_derivation.ads "    with Pre  => Holds_Revoke (C) and then C.gen < Generation'Last" \
    "    with Pre  => C.gen < Generation'Last" capability_derivation.adb
mutant in-place-moves-object $IP "        Tables.Replace (T, H, Mapped_Capability (Item (T, H), Slot), Bound => True);" \
    "        Tables.Replace (T, H, (Mapped_Capability (Item (T, H), Slot) with delta object =>
                                 (ref => 0, param => 0)), Bound => True);" test_in_place.ads "$RP"
mutant adopt-changes-object $A "          (C with delta object => (ref => C.object.ref, param => Param));" \
    "          (C with delta object => (ref => C.object.ref + 1, param => Param));"

# Capability_Derivation's CD-X (proved in its own unit).
D=capability_derivation.ads
DB=capability_derivation.adb
mutant copy-write-and-execute $D "         and then (if Source.capType = CAP_MEMORY then
                      not (Item.Rights (RIGHT_WRITE) and then Item.Rights (RIGHT_EXECUTE))));" \
    "         and then True);" $DB
mutant move-write-and-execute $D "        (Kind_Travels (Source) and then not Write_And_Execute (Source));" \
    "        (Kind_Travels (Source));" $DB
mutant copy-keeps-param $D "                           then Memory_Copy_Object (Source.object)" \
    "                           then Source.object" $DB
mutant memory-keeps-revoke $D "        (Kind in CAP_ENDPOINT | CAP_MEMORY);" "        (Kind in CAP_ENDPOINT);" $DB
# Slice 1 review #7: write-with-execute has its own refusal word (class G).
mutant write-execute-word $DB "            return (Accepted => False, Why => ABI.Write_With_Execute);" \
    "            return (Accepted => False, Why => ABI.Would_Amplify);" $DB

# Path 2 rev c (F9): an Unmap or Close during the install must make it
# Retiring, or Map_Done makes it Live with a pass set.
mutant detach-leaves-installing $A "            M.Phase := Retiring;
            M.Detached := M.Detached or else Closed;" "            if M.Phase = Live_Mapping then
                M.Phase := Retiring;
            end if;
            M.Detached := M.Detached or else Closed;"

# MO-9: creator-exit deferred accounting invariant.
mutant mo9-forgets-async-reaper $A "        if Creator_Matches (Creator, Exiting)
          and then (Mode = Async_Reaper or else not O.Released)
        then" "        if Creator_Matches (Creator, Exiting)
          and then (not O.Released)
        then"
mutant mo9-forgets-unreleased $A "        if Creator_Matches (Creator, Exiting)
          and then (Mode = Async_Reaper or else not O.Released)
        then" "        if Creator_Matches (Creator, Exiting)
          and then (Mode = Async_Reaper)
        then"
mutant mo9-wrong-creator-check $A "        if Creator_Matches (Creator, Exiting)
          and then (Mode = Async_Reaper or else not O.Released)
        then" "        if False
          and then (Mode = Async_Reaper or else not O.Released)
        then"

if [[ $fail -eq 0 ]]; then echo "memory-objects mutations: PASS"; else echo "memory-objects mutations: FAIL"; exit 1; fi
