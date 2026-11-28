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
    if grep -q "medium\|high" "$dir/log"; then
        echo "failed:$(grep -m1 'medium\|high' "$dir/log")"
    elif grep -q "error" "$dir/log"; then
        echo "error:$(grep -m1 'error' "$dir/log")"
    else
        echo "proved"
    fi
}

fail=0
mutant() {  # name file old new [unit to prove]
    local r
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
mutant restamp-widens-rights $S "      ((C with delta gen => Gen))" \
    "      ((C with delta gen => Gen, rights => (C.rights with delta RIGHT_EXECUTE => True)))"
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

if [[ $fail -eq 0 ]]; then echo "memory-objects mutations: PASS"; else echo "memory-objects mutations: FAIL"; exit 1; fi
