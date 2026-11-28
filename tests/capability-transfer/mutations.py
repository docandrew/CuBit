#!/usr/bin/env python3
"""Mutation check of the Capability_Transfer proofs (IPC-013 H1).

Each mutant is one exact text change to a copy of the kernel units in its own
directory, proved with its own object directory (no shared gnatprove state).
The control mutant changes nothing the proof depends on and must still prove;
every other mutant must fail, and the unproved check it fails on is recorded.

Run inside the Nix shell, from anywhere, under a memory cap:
  systemd-run --user --scope -p MemoryMax=24G -p MemorySwapMax=0 \
      nix develop -c python3 -I tests/capability-transfer/mutations.py OUTDIR
"""
import os, re, shutil, subprocess, sys

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.abspath(os.path.join(HERE, '..', '..'))
SRC = os.path.join(ROOT, 'kernel', 'src')
KERNEL_UNITS = [
    'capabilities.ads', 'realtime_admission.ads', 'realtime_admission.adb',
    'capability_tables.ads', 'capability_tables.adb',
    'capability_derivation.ads', 'capability_derivation.adb',
    'capability_transfer.ads', 'capability_transfer.adb',
    'capability_transfer-moves.ads', 'capability_transfer-moves.adb',
]
T = 'capability_transfer.adb'
M = 'capability_transfer-moves.adb'
P = 'message_path.adb'
TB = 'capability_tables.adb'
TEST_UNITS = ['message_path.ads', 'message_path.adb']
MUTANTS = [
    ('control', M, '        return True;\n    end Is_Alone;',
     '        -- control: a comment only\n        return True;\n    end Is_Alone;'),
    ('move-any-kind', T, 'if CI.Travels (Source) then', 'if True then'),
    ('copy-unnarrowed', T, 'return (Accepted => True, Sent => Copied.Copy);',
     'return (Accepted => True, Sent => Source);'),
    ('move-keeps-source', M,
     '            if Entries (K).Mode = Move then\n                pragma Assert\n                  (for all J in 1 .. N =>',
     '            if Entries (K).Mode = Copy then\n                pragma Assert\n                  (for all J in 1 .. N =>'),
    ('no-named-twice', M, 'if Entries (K).Mode = Move and then not Is_Alone (Entries, N, K) then',
     'if False then'),
    ('no-rollback', M, '                    Roll_Back (T, Handles, K - 1);\n', ''),
    # A meeting's moves stay in the sender too (a capability in two tables).
    ('close-skipped', M,
     '                    Tables.Close (T, Handle_Of (Entries (K)), Removed);\n                    pragma Assert (Removed.Check = Tables.Current);',
     '                    Removed := (Check => Tables.Current, Removed => Tables.Item_At (T, Slot_Of (Entries (K))));'),
    # Review HC-1, S2: the moves are taken out before the receiver's table
    # accepts the bundle (a refused install would lose them).
    ('moves-before-install', M,
     '        Collect (From, Entries, N, Items);\n        Install_All (To, Items, Handles, Installed, Reserved);\n        if Installed.Status = Refused then\n            Result := (Status => Target_Refused, Target_Why => Installed.Why);\n            return;\n        end if;\n        Close_Moves (From, Entries, N);',
     '        Collect (From, Entries, N, Items);\n        Close_Moves (From, Entries, N);\n        Install_All (To, Items, Handles, Installed, Reserved);\n        if Installed.Status = Refused then\n            Result := (Status => Target_Refused, Target_Why => Installed.Why);\n            return;\n        end if;'),
    # Review HC-2: the meeting no longer refuses a handle bound to its holder.
    ('bound-unchecked', M,
     'if Entries (K).Mode = Move and then Bound_Source (T, Entries (K)) then',
     'if False then'),
    # Review HC-2: the binding lookup binds whatever the word names, live or
    # not (a moved handle's old slot reused by another entry).
    ('bind-stale', P,
     '      Bound := T.Check (Tab, H) = T.Current;',
     '      Bound := T.Check (Tab, H) /= T.Invalid;'),
    # Review HC-2: a vacated slot keeps its binding for the next occupant.
    ('bound-not-cleared', TB,
     'Next  => No_Link, Bound => False, Item => Empty_Element));\n        Mid_Model',
     'Next  => No_Link, Bound => E.Bound, Item => Empty_Element));\n        Mid_Model'),
    # Review MC-4: the reply path forwards without taking the handle out.
    ('forward-keeps-source', P,
     '''               M.Transfer_Direct (Requester, Third, Onward_Entries, 1, Forwarded,
                                  Onward_Items, Moved);''',
     '''               declare
                  use type M.Install_Status;
                  Took : M.Install_Result;
               begin
                  M.Install_All (Third, Onward_Items, Forwarded, Took);
                  Moved := (if Took.Status = M.Installed then (Status => M.Transferred)
                            else (Status => M.Target_Refused, Target_Why => ABI.Table_Full));
               end;'''),
    # S2: the meeting copies the sender's handles instead of moving them.
    ('meet-copies', M,
     '        Close_Moves (From, Entries, N);\n        Result := (Status => Transferred);',
     '        Result := (Status => Transferred);'),
    # S3a: Replace rewrites the entry under a new generation (its handle
    # word would go stale).
    ('replace-new-generation', TB,
     'Set_Entry (T, S, (Entry_Of (T, S) with delta Item => Item, Bound => Bound));',
     'Set_Entry (T, S, (Entry_Of (T, S) with delta Item => Item, Bound => Bound,\n                                                  Gen => Last_Generation));'),
    # S3a: Replace leaves the Bound bit as it was.
    ('replace-keeps-bound', TB,
     'Set_Entry (T, S, (Entry_Of (T, S) with delta Item => Item, Bound => Bound));',
     'Set_Entry (T, S, (Entry_Of (T, S) with delta Item => Item));'),
    ('collect-source', M,
     'Items.Items (K) := Sent_As (Source_Of (T, Entries (K)), Entries (K));',
     'Items.Items (K) := Source_Of (T, Entries (K));'),
]

GPR = '''project Transfer_Mutant is
   for Source_Dirs use ("{mut}", "{tests}", "{tables}", "{shared}/capabilities", "{shared}/interrupts");
   for Source_Files use
     ("main.adb", "test_transfer.ads", "fake_pages.ads", "fake_pages.adb",
      "device_vector_abi.ads", "device_vector_abi.adb",
      "capability_abi.ads", "capability_abi.adb", "message_path.ads", "message_path.adb",
      {units});
   for Object_Dir use "{obj}";
   for Main use ("main.adb");
   package Compiler is
      for Default_Switches ("Ada") use ("-gnat2022", "-gnata", "-gnato");
   end Compiler;
   package Prove is
      for Proof_Switches ("Ada") use ("--counterexamples=off");
   end Prove;
end Transfer_Mutant;
'''

def run(out, only):
    os.makedirs(out, exist_ok=True)
    results = []
    for name, unit, old, new in MUTANTS:
        if only and name not in only:
            continue
        d = os.path.join(out, name)
        shutil.rmtree(d, ignore_errors=True)
        mut = os.path.join(d, 'src'); os.makedirs(mut)
        for u in KERNEL_UNITS:
            shutil.copy(os.path.join(SRC, u), mut)
        for u in TEST_UNITS:
            shutil.copy(os.path.join(HERE, u), mut)
        p = os.path.join(mut, unit)
        text = open(p).read()
        if text.count(old) != 1:
            results.append((name, 'BAD MUTANT (text not found once)', ''))
            continue
        open(p, 'w').write(text.replace(old, new))
        gpr = os.path.join(d, 'mutant.gpr')
        open(gpr, 'w').write(GPR.format(
            mut=mut, tests=HERE, tables=os.path.join(ROOT, 'tests', 'capability-tables'),
            shared=os.path.join(ROOT, 'shared'), obj=os.path.join(d, 'obj'),
            units=', '.join('"%s"' % u for u in KERNEL_UNITS)))
        proc = subprocess.run(
            ['alr', 'exec', '--', 'gnatprove', '-P', gpr, '-u', 'test_transfer.ads',
             '-u', 'capability_transfer.adb', '-u', 'message_path.adb', '--level=2', '-j2',
             '--checks-as-errors=on', '--report=fail'],
            cwd=os.path.join(ROOT, 'kernel'), capture_output=True, text=True)
        log = proc.stdout + proc.stderr
        open(os.path.join(d, 'prove.log'), 'w').write(log)
        unproved = sorted(set(re.sub(r', in instantiation at test_transfer.ads:\d+', '', l)
                              for l in log.splitlines() if ': medium:' in l or ': high:' in l))
        proved = proc.returncode == 0 and not unproved
        if proc.returncode != 0 and not unproved:
            # It failed without an unproved check: it did not compile, or
            # gnatprove failed otherwise. That kills nothing (a broken
            # mutant), so it fails the gate rather than passing it.
            errors = [l for l in log.splitlines() if ': error:' in l][:2]
            results.append((name, 'BAD MUTANT (no proof result)', errors))
            continue
        results.append((name, 'proved' if proved else 'unproved', unproved[:2]))
    ok = True
    for name, verdict, why in results:
        expect = 'proved' if name == 'control' else 'unproved'
        status = 'OK' if verdict == expect else 'WRONG'
        ok &= status == 'OK'
        print('%-22s %-9s %s %s' % (name, verdict, status, ' | '.join(why)[:300]))
    print('mutations: %s' % ('PASS' if ok else 'FAIL'))
    return 0 if ok else 1

if __name__ == '__main__':
    # mutations.py [OUTDIR [MUTANT...]]: every mutant, or the ones named.
    sys.exit(run(sys.argv[1] if len(sys.argv) > 1 else os.path.join(HERE, 'build', 'mutants'),
                 sys.argv[2:]))
