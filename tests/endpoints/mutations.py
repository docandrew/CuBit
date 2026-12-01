#!/usr/bin/env python3
"""Mutation check of the Endpoints proofs (IPC revision 2, S2 and S2b).

Each mutant is one exact text change to a copy of the units in its own
directory, proved with its own object directory. The control mutant changes
nothing the proof depends on and must still prove; every other mutant must
fail, and the unproved check it fails on is recorded.

Run inside the Nix shell, from anywhere, under a memory cap:
  systemd-run --user --scope -p MemoryMax=24G -p MemorySwapMax=0 \\
      nix develop -c python3 -I tests/endpoints/mutations.py OUTDIR [MUTANT...]
"""
import os, re, shutil, subprocess, sys

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.abspath(os.path.join(HERE, '..', '..'))
SRC = os.path.join(ROOT, 'kernel', 'src')
UNITS = ['endpoint_lists.ads', 'endpoint_lists.adb', 'endpoints.ads', 'endpoints.adb']
L = 'endpoint_lists.adb'
E = 'endpoints.adb'
ES = 'endpoints.ads'
MUTANTS = [
    ('control', E, '    procedure Close (E : Endpoint) is\n    begin',
     '    procedure Close (E : Endpoint) is\n        -- control: a comment only\n    begin'),
    # A process served keeps no place: its next thread is never put back in
    # the ring (the ring and the queues disagree).
    ('take-no-rotate', E, '                        Insert_Tail (Ring, R, F);\n',
     '                        null;\n'),
    # A process new at the endpoint is queued but never joins the ring.
    ('wait-no-ring', E, '                    Insert_Tail (Ring, R, T);\n',
     '                    null;\n'),
    # Take serves the second process in the ring, not the head.
    ('take-not-head', E,
     '        T := Head (Ring_Of (E));\n        Lemma_Rep (Owner, Head, List_Endpoint, T);\n'
     '        Leave (E, T, In_Place => False);',
     '        T := Next (Ring, Head (Ring_Of (E)));\n        Lemma_Rep (Owner, Head, List_Endpoint, T);\n'
     '        Leave (E, T, In_Place => False);'),
    # A representative that leaves hands its place to the back of the ring
    # (its process's turn grows; a stale successor would leave the stale
    # part).
    ('cancel-loses-turn', E, '                    Replace (Ring, R, T, F);',
     '                    Remove (Ring, R, T);\n                    Insert_Tail (Ring, R, F);'),
    # Take moves a stale head's successor to the tail (PLAN-V2 12.7): the
    # stale-prefix invariant must break.
    ('stale-successor-to-tail', E,
     '                  and then (if not In_Place then Head (Ring_Of (E)) = T and then not Is_Stale (T, E)),',
     '                  and then (if not In_Place then Head (Ring_Of (E)) = T),'),
    # Close leaves the endpoint open (waiters could still join it).
    ('close-noop', E, '        Ended (E) := True;', '        null;'),
    # Remove leaves the positions behind the gap where they were.
    ('remove-no-shift', L,
     "                      then S0.Ps (J, M) - 1\n                      else S0.Ps (J, M))]];",
     "                      then S0.Ps (J, M)\n                      else S0.Ps (J, M))]];"),
    # Insert_Tail places the new thread one past the end.
    ('insert-past-end', L, '        Pos (K, N) := S0.Ln (L);', '        Pos (K, N) := S0.Ln (L) + 1;'),
    # Remove forgets to close the gap in the links.
    ('remove-no-relink', L, '            Next (K, P) := X;\n            Prev (K, X) := P;',
     '            null;'),
    # A leaving thread stays in its queue (it could be met twice).
    ('take-leaves-queued', E, '        Remove (Queue, Q, T);\n', '        null;\n'),
    # Rotate takes the served process out of the ring and never puts it
    # back: its waiting call would never be taken (S2 review 5).
    ('rotate-drops', E, '            Insert_Tail (Ring, R, H);\n', '            null;\n'),
    # Revoke leaves First_Live where it was: stale callers in the live part.
    ('revoke-keeps-live', E, '        Gen (E) := New_Gen;\n        First_Live (E) := None;\n',
     '        Gen (E) := New_Gen;\n'),
    # The walk visits the ring's head instead of the stale part's tail.
    ('walk-from-head', E, '            X := Prev (Ring, First_Live (E));',
     '            X := Head (R);'),
    # A joiner is stamped 0 instead of Gen.
    ('wait-stamp-zero', E, '            Stamp (T) := Gen (E);', '            Stamp (T) := 0;'),
    # The last waiter of a process leaves its list slot taken.
    ('slot-not-freed', E, '                    List_Endpoint (P, S) := No_Endpoint;\n',
     '                    null;\n'),
    # A leaving caller is not counted off.
    ('callers-not-counted', E, '        Callers (E) := Callers (E) - 1;', '        null;'),
]

GPR = '''project Endpoints_Mutant is
   for Source_Dirs use ("{mut}");
   for Source_Files use ({units});
   for Object_Dir use "{obj}";
   package Compiler is
      for Default_Switches ("Ada") use ("-gnat2022", "-gnato");
   end Compiler;
   package Prove is
      for Proof_Switches ("Ada") use ("--counterexamples=off");
   end Prove;
end Endpoints_Mutant;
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
        for u in UNITS:
            shutil.copy(os.path.join(SRC, u), mut)
        p = os.path.join(mut, unit)
        text = open(p).read()
        if text.count(old) != 1:
            results.append((name, 'BAD MUTANT (text not found once)', ''))
            continue
        open(p, 'w').write(text.replace(old, new))
        gpr = os.path.join(d, 'mutant.gpr')
        open(gpr, 'w').write(GPR.format(mut=mut, obj=os.path.join(d, 'obj'),
                                        units=', '.join('"%s"' % u for u in UNITS)))
        proc = subprocess.run(
            ['alr', 'exec', '--', 'gnatprove', '-P', gpr, '-u', 'endpoint_lists.adb',
             '-u', 'endpoints.adb', '--level=2', '-j2', '--checks-as-errors=on',
             '--report=fail'],
            cwd=os.path.join(ROOT, 'kernel'), capture_output=True, text=True)
        log = proc.stdout + proc.stderr
        open(os.path.join(d, 'prove.log'), 'w').write(log)
        unproved = sorted(set(l for l in log.splitlines()
                              if ': medium:' in l or ': high:' in l or ': error:' in l))
        proved = proc.returncode == 0 and not unproved
        results.append((name, 'proved' if proved else 'unproved', unproved[:2]))
        print('%-20s %s' % (name, results[-1][1]), flush=True)
    ok = True
    for name, verdict, why in results:
        expect = 'proved' if name == 'control' else 'unproved'
        status = 'OK' if verdict == expect else 'WRONG'
        ok &= status == 'OK'
        print('%-20s %-9s %s %s' % (name, verdict, status, ' | '.join(why)[:300]))
    print('mutations: %s' % ('PASS' if ok else 'FAIL'))
    return 0 if ok else 1

if __name__ == '__main__':
    sys.exit(run(sys.argv[1] if len(sys.argv) > 1 else os.path.join(HERE, 'build', 'mutants'),
                 sys.argv[2:]))
