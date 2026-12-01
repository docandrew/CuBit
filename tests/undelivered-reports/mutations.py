#!/usr/bin/env python3
"""Mutation check of the Undelivered_Reports proof (S2 review LOWs, in S2b).

Each mutant is one exact text change to a copy of the unit in its own
directory, proved with its own object directory. The control mutant changes
nothing the proof depends on and must still prove; every other mutant must
fail, and the unproved check it fails on is recorded.

Run inside the Nix shell, from anywhere, under a memory cap:
  systemd-run --user --scope -p MemoryMax=24G -p MemorySwapMax=0 \\
      nix develop -c python3 -I tests/undelivered-reports/mutations.py OUTDIR [MUTANT...]
"""
import os, re, shutil, subprocess, sys

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.abspath(os.path.join(HERE, '..', '..'))
SRC = os.path.join(ROOT, 'kernel', 'src')
UNITS = ['undelivered_reports.ads', 'undelivered_reports.adb']
B = 'undelivered_reports.adb'
MUTANTS = [
    ('control', B, '    begin\n        if Opens_Window (L, Now) then',
     '    begin\n        -- control: a comment only\n        if Opens_Window (L, Now) then'),
    # One line more per window than the bound.
    ('one-over', B, 'Print := L.Printed < Lines_Per_Window;',
     'Print := L.Printed <= Lines_Per_Window;'),
    # A loss past the bound is neither printed nor counted.
    ('uncounted', B, 'L.Unprinted := Plus_One (L.Unprinted);', 'null;'),
    # The next window's first line forgets what the last one did not print.
    ('carry-lost', B, 'Carried := (if L.Open then L.Unprinted else 0);', 'Carried := 0;'),
    # A new window keeps the old window's line count.
    ('window-keeps-count', B,
     'L := (Open => True, Opened => Now, Printed => 1, Unprinted => 0);',
     'L := (Open => True, Opened => Now, Printed => L.Printed, Unprinted => 0);'),
    # A window never closes: after one burst nothing is printed again.
    ('never-reopens', B, '        if Opens_Window (L, Now) then', '        if not L.Open then'),
]

GPR = '''project Reports_Mutant is
   for Source_Dirs use ("{mut}");
   for Source_Files use ({units});
   for Object_Dir use "{obj}";
   package Compiler is
      for Default_Switches ("Ada") use ("-gnat2022", "-gnato");
   end Compiler;
   package Prove is
      for Proof_Switches ("Ada") use ("--counterexamples=off");
   end Prove;
end Reports_Mutant;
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
            ['alr', 'exec', '--', 'gnatprove', '-P', gpr, '-u', 'undelivered_reports.adb',
             '--level=2', '-j2', '--checks-as-errors=on',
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
