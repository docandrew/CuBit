#!/usr/bin/env python3
"""Build check of what programs declare (CAP-002, CAP-003), first in `make world`.

1. No capability is ever named by a number. Programs name capabilities
   only through handles (CuBit.Handles in Ada, struct cubit_endpoint in C,
   cubit::Endpoint in Rust) obtained from the startup table, an accepted
   message or an offer. The type system already refuses an integer where a
   handle is expected; this check refuses the ways around it and the
   retired slot vocabulary.
2. One program entry (CAP-003, docs/declaration-checking.md section 3):
   only userspace/runtime/start/cubit_start.S defines _start; a
   hand-copied entry that dropped the launch block's length left a program
   without its startup table (CAP-003 R3). Its constants must equal the Ada
   declarations they copy.

    check_declarations.py [--root ROOT] [--self-test]

Exit status 0 when clean; 1 with one line per finding otherwise.
"""
import argparse
import pathlib
import re
import subprocess
import sys

# Retired slot vocabulary: any use is a finding.
RETIRED = [
    (re.compile(r'\bCapabilitySlot\b'), 'CapabilitySlot (integer capability slot type)'),
    (re.compile(r'\bCAP_SLOT_[A-Z_]+'), 'CAP_SLOT_* (fixed capability slot number)'),
    (re.compile(r'\bREPLY_CAP_SLOT\b'), 'REPLY_CAP_SLOT (the reply is thread state now)'),
    (re.compile(r'\bCCL_Manifest_Bindings\b'), 'CCL_Manifest_Bindings (generated slot numbers)'),
    (re.compile(r'\bsaveReplyCap\s*\(\s*[0-9A-Z_]'), 'saveReplyCap (slot) (use CuBit.Handles.IPC.Save_Reply)'),
    (re.compile(r'\brestoreReplyCap\b'), 'restoreReplyCap (RESTORE is retired)'),
    (re.compile(r'\bFind_Endpoint_Capability\b'), 'Find_Endpoint_Capability (no table scans)'),
    (re.compile(r'\bSYSCALL_POLICY_MINT_CAPABILITY\b'), 'POLICY_MINT_CAPABILITY (retired)'),
    (re.compile(r'\bSYSCALL_INSPECT_CAPABILITY\b'), 'raw INSPECT_CAPABILITY (use Describe)'),
    (re.compile(r'\bEndpointSlot\b'), 'EndpointSlot (Rust slot reference)'),
    (re.compile(r'\bpub const SLOT_[A-Z_]+\b'), 'Rust SLOT_* binding'),
]

# Handles may be built from words only inside the runtime's handle units,
# the libc's startup reader and the C ABI conversions.
FORGERY = [
    (re.compile(r'Unchecked_Conversion\s*\([^)]*CuBit\.Handles\.', re.S),
     'Unchecked_Conversion to or from a handle type'),
    (re.compile(r'\.opaque\s*=[^=]'), 'C code writing a handle word'),
    (re.compile(r'\(\s*cubit_endpoint\s*\)\s*\{'), 'C code building a handle from a word'),
]

# A literal system call number outside the glue that defines them.
LITERAL_SYSCALL = re.compile(r'\bsyscall\s*\(\s*[0-9]', re.I)

# Catalog declarations that laid out slots.
CATALOG_RETIRED = re.compile(r'\((application-slots|fixed-binding)\b')

SOURCE_SUFFIXES = {'.ads', '.adb', '.c', '.h', '.rs', '.ccl', '.S'}
# Patches are applied to sources, so the retired vocabulary is refused in
# them too.
PATCH_SUFFIXES = {'.patch', '.diff'}
SKIP_PARTS = {'build', '.git', 'target', 'node_modules', '__pycache__', 'runtime-src'}

# Paths (relative to the root, as posix prefixes) allowed to hold handle
# words: the runtime's handle units, the libc's startup table reader and the
# C ABI headers. The kernel side is the authority and is not checked here.
GLUE = (
    'userspace/runtime/gnat/cubit-handles',
    'userspace/runtime/gnat/cubit-kernel_calls',
    'userspace/runtime/gnat/cubit-messages',
    'userspace/libc/ada/cubit-libc_startup',
    'userspace/c/cubit_handles.h',
    'userspace/mesa/anv/cubit_handles.h',
    'userspace/rust/cubit/src/',
    'userspace/rust/std/',
    'tests/support/handles/',
)
# Recorded evidence: patches kept as the record of an earlier experiment,
# named one by one (never a pattern), each with why it may keep the old
# vocabulary. They are never applied to this tree.
RECORDED_EVIDENCE = {
    # The compositor startup diagnostics, measured on the pre-handle tree
    # with review.json and evidence/ beside it.
    'tests/compositor/startup-diagnostics/diagnostic.patch',
}

# Trees outside the check: the kernel (it defines capabilities), imported
# third-party sources, and fixture data.
EXCLUDED = (
    'kernel/',
    'shared/',
    'tools/check_declarations.py',
    'docs/',
    'userspace/ports/doom/src',
    'userspace/ports/sameboy/src',
)


# The one program entry (one per architecture), and the files that may
# define a _start of their own, each with why (named one by one, never a pattern).
START_SOURCE = 'userspace/runtime/start/cubit_start.S'
START_SOURCES = (
    START_SOURCE,
    'userspace/runtime/start/cubit_start_aarch64.S',
)
OWN_ENTRY = {
    # The binutils test's input: a Linux reference program assembled and
    # linked by as/ld on CuBit and compared with Linux's output.
    'tests/binutils/hello.s',
    # Deliberately malformed assembler input for the CCL console's gcc demo.
    'tests/ccl-console/bad.s',
}
ENTRY_SUFFIXES = {'.S', '.s', '.asm', '.rs', '.c'}
# A definition of _start: its label, or making it global or weak.
START_DEFINITION = re.compile(r'(^|[\s"])(_start\s*:|\.(globl|global|weak)\s+_start\b)', re.M)


def check_entry(rel, text):
    """A _start defined outside the shared entry."""
    if rel in START_SOURCES or rel in OWN_ENTRY:
        return []
    return [(rel, text.count('\n', 0, match.start()) + 1,
             f'_start defined here: include {START_SOURCE} instead')
            for match in START_DEFINITION.finditer(text)]


def ada_constant(text, name):
    """An Ada named number or Unsigned_64 constant: its value."""
    match = re.search(rf'\b{name}\s*:\s*constant(?:\s+Unsigned_64)?\s*:=\s*([^;]+);', text)
    if not match:
        return None
    value = match.group(1).replace('_', '')
    value = re.sub(r'16#([0-9A-Fa-f]+)#', lambda m: str(int(m.group(1), 16)), value)
    return value


def check_start_constants(root):
    """cubit_start*.S's constants equal the Ada declarations they copy."""
    findings = []
    gnat = root / 'userspace/runtime/gnat'
    try:
        block = (gnat / 'cubit-launch_block.adb').read_text()
        envelopes = (gnat / 'cubit-launch_envelopes.ads').read_text()
        tables = (gnat / 'cubit-startup_tables.ads').read_text()
    except OSError as error:
        return [(START_SOURCE, 0, f'cannot read the Ada declarations: {error}')]

    def number(text, name):
        value = ada_constant(text, name)
        return None if value is None else value

    word = int(number(envelopes, 'Word_Bytes') or 0)
    expected = {
        'CUBIT_LAUNCH_BLOCK_ADDRESS': number(block, 'Block_Address'),
        'CUBIT_ENVELOPE_MAGIC': number(envelopes, 'Magic'),
        'CUBIT_TRAILER_BYTES': str(2 * word) if word else None,
        'CUBIT_WORD_BYTES': str(word) if word else None,
    }
    header = number(tables, 'Header_Bytes')
    entries = number(tables, 'Maximum_Entries')
    fixed = number(tables, 'Entry_Fixed_Bytes')
    name = number(tables, 'Maximum_Name_Bytes')
    if None not in (header, entries, fixed, name):
        expected['CUBIT_MAXIMUM_TABLE_BYTES'] = str(int(header) + int(entries) * (int(fixed) + int(name)))

    for source in START_SOURCES:
        start = root / source
        if not start.is_file():
            findings.append((source, 0, 'the shared program entry is missing'))
            continue
        text = start.read_text()
        sets = {m.group(1): int(m.group(2), 0)
                for m in re.finditer(r'\.set\s+(\w+),\s*(0x[0-9A-Fa-f]+|[0-9]+)', text)}
        for constant, value in expected.items():
            if value is None or not value.strip().isdigit():
                findings.append((source, 0, f'{constant}: cannot find the Ada value it copies'))
            elif constant not in sets:
                findings.append((source, 0, f'{constant} is not set'))
            elif sets[constant] != int(value):
                findings.append((source, 0, f'{constant} is {sets[constant]:#x}, the Ada '
                                 f'declaration says {int(value):#x}'))
    return findings


def relevant(path, root):
    rel = path.relative_to(root).as_posix()
    if path.suffix not in SOURCE_SUFFIXES | PATCH_SUFFIXES or SKIP_PARTS & set(path.parts):
        return None
    if rel.startswith(EXCLUDED) or rel in RECORDED_EVIDENCE:
        return None
    return rel


def strip_comments(text, suffix):
    if suffix in {'.ads', '.adb'}:
        return re.sub(r'--[^\n]*', '', text)
    if suffix == '.ccl':
        return re.sub(r'#[^\n]*', '', text)
    text = re.sub(r'/\*.*?\*/', '', text, flags=re.S)
    return re.sub(r'//[^\n]*', '', text)


# A security test that forges a word on purpose says so on that line.
FORGED_ON_PURPOSE = 'capability-check: forged on purpose'


def hosted_test(rel):
    """Hosted tests run on Linux against mocks; only tests that run on
    CuBit (their paths name native fixtures or apps) hold real handles."""
    return rel.startswith('tests/') and '/native' not in rel


def check_text(rel, text, suffix):
    findings = []
    if suffix in PATCH_SUFFIXES:
        # Only the retired vocabulary: a patch mixes languages.
        for pattern, what in RETIRED:
            for match in pattern.finditer(text):
                findings.append((rel, text.count('\n', 0, match.start()) + 1, what))
        return findings
    exempt = {number for number, line in enumerate(text.splitlines(), 1)
              if FORGED_ON_PURPOSE in line}
    code = strip_comments(text, suffix)
    glue = rel.startswith(GLUE) or hosted_test(rel)
    for pattern, what in RETIRED:
        for match in pattern.finditer(code):
            findings.append((rel, code.count('\n', 0, match.start()) + 1, what))
    if not glue:
        for pattern, what in FORGERY:
            for match in pattern.finditer(code):
                findings.append((rel, code.count('\n', 0, match.start()) + 1, what))
        if suffix in {'.ads', '.adb'}:
            for match in LITERAL_SYSCALL.finditer(code):
                findings.append((rel, code.count('\n', 0, match.start()) + 1,
                                 'literal system call number (name it)'))
    if suffix == '.ccl':
        for match in CATALOG_RETIRED.finditer(code):
            findings.append((rel, code.count('\n', 0, match.start()) + 1,
                             f'catalog {match.group(1)} (slots are retired)'))
    return [f for f in findings if f[1] not in exempt]


def candidates(root):
    """Tracked and unignored files in a checkout; every file elsewhere.
    Walking a checkout would also read ignored build and port trees."""
    try:
        out = subprocess.run(
            ['git', '-C', str(root), 'ls-files', '-z', '--cached', '--others',
             '--exclude-standard'],
            check=True, capture_output=True).stdout
    except (OSError, subprocess.CalledProcessError):
        return sorted(root.rglob('*'))
    return sorted(root / name for name in out.decode(errors='replace').split('\0') if name)


def strip_ada_comments(text):
    """Strip Ada -- line comments so comments never trigger source checks."""
    return re.sub(r'--[^\n]*', '', text)


def strip_ccl_comments(text):
    """Strip CCL # line comments."""
    return re.sub(r'#[^\n]*', '', text)


FOUNDATION_INSTANTIATION_RE = (
    r'\bnew\s+CuBit\.Foundation\.'
    r'(?:Service|Driver|Block_Driver|Net_Driver|GPU_Driver|Input_Driver|Audio_Driver|App)\b'
)
FOUNDATION_INSTANTIATION_STMT = re.compile(
    FOUNDATION_INSTANTIATION_RE + r'[^;]*;', re.S)
FOUNDATION_NO_LOGSTORE = re.compile(
    r'\bRoute_Console_To_Logstore\s*=>\s*False\b', re.I)
CONSOLE_ROUTE_CALL = re.compile(
    r'\bConsole_Route\.(Route_To|Open|Route_Awaiting|Open_Awaiting|Route_Named)\b'
    r'|\bSet_Console_Sink\b'
    r'|\bnew\s+CuBit\.Foundation\.(Service|Driver|Block_Driver|Net_Driver|GPU_Driver|Input_Driver|Audio_Driver|App)\b')
CONSOLE_ROUTE_NEEDS_LOGSTORE = re.compile(
    r'\bConsole_Route\.(Route_To|Open|Route_Named)\b'
    r'|\bnew\s+CuBit\.Foundation\.(Service|Driver|Block_Driver|Net_Driver|GPU_Driver|Input_Driver|Audio_Driver|App)\b')
MANIFEST_HAS_LOGSTORE = re.compile(
    r'\(\s*(?:(?:Request\.)?Service\s+"logstore"|service\s+"logstore"|request-service(?:-optional)?\s+logstore\b)')
MANIFEST_HAS_TEST_CONSOLE = re.compile(r'\btest-console\b')
DEBUG_PRINT_CALL = re.compile(r'\bdebugPrint\b')

RUNTIME_WITH_FOUNDATION = re.compile(
    r'\bwith\s+CuBit\.Foundation\b|cubit-foundation|lib/foundation', re.I)
PRAGMA_ASSUME_RE = re.compile(r'\bpragma\s+Assume\b', re.I)
RAW_AUTHORITY_TAG_HEX = re.compile(
    r'(?:\bauthorityTag\b|\bAuthority_Tag\b|\bIssued_Tag\b)\s*(?:=>|:=|=|/=)\s*16#[0-9A-Fa-f_]+#'
    r'|16#[0-9A-Fa-f_]+#\s*(?:=|/=)\s*(?:[A-Za-z0-9_.]+\.)?(?:authorityTag|Authority_Tag)\b',
    re.I)


def check_component_console(rel_dir, manifest_text, ada_sources):
    """Check one component's manifest and Ada sources for console routing (CAP-003)."""
    findings = []
    m_code = strip_ccl_comments(manifest_text)
    has_logstore = bool(MANIFEST_HAS_LOGSTORE.search(m_code))
    has_test_console = bool(MANIFEST_HAS_TEST_CONSOLE.search(m_code))
    ada_code = '\n'.join(strip_ada_comments(s) for s in ada_sources)
    uses_dbg = bool(DEBUG_PRINT_CALL.search(ada_code))
    uses_route = bool(CONSOLE_ROUTE_CALL.search(ada_code))
    stripped_foundation = FOUNDATION_INSTANTIATION_STMT.sub(
        lambda m: '' if FOUNDATION_NO_LOGSTORE.search(m.group(0)) else m.group(0),
        ada_code)
    needs_logstore = bool(CONSOLE_ROUTE_NEEDS_LOGSTORE.search(stripped_foundation))
    if uses_dbg and not uses_route and not has_test_console:
        findings.append((
            f'{rel_dir}/manifest.ccl', 0,
            'calls debugPrint without routing console (use CuBit.Console_Route.Open/Route_To with Startup.Logstore or CuBit.Logging)'))
    if needs_logstore and not has_logstore:
        findings.append((
            f'{rel_dir}/manifest.ccl', 0,
            'routes console via CuBit.Console_Route without declaring logstore in manifest.ccl (CAP-003)'))
    return findings


def check_console_routing(root, files):
    """Every manifest-declared Ada component that prints must declare and route logstore."""
    findings = []
    manifests = [
        p for p in files
        if p.name == 'manifest.ccl' and p.is_file()
        and 'userspace' in p.relative_to(root).parts[:1]
        and not any(part in p.parts for part in ('build', 'ports', 'mesa', 'tests'))
    ]
    for manifest in manifests:
        comp_dir = manifest.parent
        rel_dir = comp_dir.relative_to(root).as_posix()
        ada_files = [
            p for p in sorted(comp_dir.glob('*.ad[sb]'))
            if p.is_file()
        ]
        if not ada_files:
            continue
        try:
            m_text = manifest.read_text(errors='replace')
            sources = [p.read_text(errors='replace') for p in ada_files]
        except OSError:
            continue
        findings.extend(check_component_console(rel_dir, m_text, sources))
    return findings


def is_declared_protocol_unit(rel):
    name = pathlib.PurePosixPath(rel).name
    return (name == 'cubit-foundation-authority_policy.ads'
            or name == 'cubit-foundation-authority_policy.adb'
            or name.endswith(('_protocol.ads', '_protocol.adb',
                              '-protocol.ads', '-protocol.adb',
                              '_contract.ads', '_contract.adb')))


def check_foundation_boundaries(rel, text):
    """Enforce Foundation layering, zero pragma Assume, and zero raw hex authorityTags."""
    findings = []
    code = strip_ada_comments(text)
    if rel == 'userspace/runtime/user_runtime.gpr' or rel.startswith('userspace/runtime/gnat/'):
        for match in RUNTIME_WITH_FOUNDATION.finditer(code):
            findings.append((rel, code.count('\n', 0, match.start()) + 1,
                             'user_runtime must not depend on CuBit.Foundation'))
    if rel.startswith('userspace/lib/foundation/'):
        for match in PRAGMA_ASSUME_RE.finditer(code):
            findings.append((rel, code.count('\n', 0, match.start()) + 1,
                             'pragma Assume is forbidden in CuBit.Foundation'))
    if rel.startswith(('userspace/services/', 'userspace/apps/')) and not is_declared_protocol_unit(rel):
        for match in RAW_AUTHORITY_TAG_HEX.finditer(code):
            findings.append((rel, code.count('\n', 0, match.start()) + 1,
                             'raw hex authorityTag literal outside Authority_Policy/protocol packages'))
    return findings


def scan(root):
    findings = check_start_constants(root)
    files = candidates(root)
    findings.extend(check_console_routing(root, files))
    # An exemption names a file that exists: none outlives its evidence.
    for rel in sorted(RECORDED_EVIDENCE):
        if not (root / rel).is_file():
            findings.append((rel, 0, 'recorded-evidence exemption names no file'))
    for path in files:
        if not path.is_file():
            continue
        rel_entry = path.relative_to(root).as_posix()
        if (path.suffix in ENTRY_SUFFIXES and not SKIP_PARTS & set(path.parts)
                and not rel_entry.startswith(('kernel/', 'docs/'))):
            try:
                findings.extend(check_entry(rel_entry, path.read_text(errors='replace')))
            except OSError:
                pass
        if (rel_entry == 'userspace/runtime/user_runtime.gpr'
                or (path.suffix in {'.ads', '.adb'} and not SKIP_PARTS & set(path.parts))):
            try:
                findings.extend(check_foundation_boundaries(
                    rel_entry, path.read_text(errors='replace')))
            except OSError:
                pass
        rel = relevant(path, root)
        if rel is None:
            continue
        try:
            text = path.read_text(errors='replace')
        except OSError:
            continue
        findings.extend(check_text(rel, text, path.suffix))
    return findings


def self_test():
    bad = [
        ('tests/x/fix.patch', '+   X := capCall (CAP_SLOT_DISPLAY, M, Wait_Forever);', '.patch'),
        ('userspace/apps/x/main.adb', 'Ignore := capCall (CapabilitySlot (15), M, Wait_Forever);', '.adb'),
        ('userspace/apps/x/main.adb', 'Ignore := syscall (128, 15, M\'Address);', '.adb'),
        ('userspace/apps/x/main.adb',
         'function To is new Ada.Unchecked_Conversion (Unsigned_64, CuBit.Handles.Endpoint);', '.adb'),
        ('userspace/apps/x/main.c', 'cubit_endpoint e; e.opaque = 15;', '.c'),
        ('userspace/apps/x/main.c', 'return (cubit_endpoint){15};', '.c'),
        ('userspace/ccl/catalogs/x.ccl', '(service-catalog v1 (application-slots 24 62))', '.ccl'),
        ('userspace/apps/x/lib.rs', 'pub const SLOT_CLOCK : u64 = 25;', '.rs'),
    ]
    good = [
        ('userspace/apps/x/main.adb', 'Tag := capCall (Startup.Clock, M, Wait_Forever);', '.adb'),
        ('userspace/apps/x/main.adb', '--  Old CapabilitySlot comments are fine.', '.adb'),
        ('userspace/runtime/gnat/cubit-handles-kernel.ads',
         'function To_Endpoint (W : Unsigned_64) return Endpoint is ((Word => W));', '.ads'),
        ('userspace/apps/x/main.adb', 'Now := CuBit.Monotonic.Milliseconds;', '.adb'),
        ('userspace/apps/x/main.adb',
         'R := syscall (128, 16#DEAD#, 0);  -- capability-check: forged on purpose', '.adb'),
        ('tests/x/hosted_test.c', 'cubit_endpoint e = (cubit_endpoint){15};', '.c'),
    ]
    failures = 0
    entry_bad = [
        ('userspace/services/x/entry.rs', 'global_asm!(".global _start", "_start:", "call rust_main");'),
        ('userspace/c/crt9.S', '_start:\n    call main'),
        ('userspace/rust/x/lib.rs', '".weak _start",'),
    ]
    entry_good = [
        (START_SOURCE, '    .global _start\n_start:'),
        ('userspace/runtime/start/cubit_start_aarch64.S', '    .global _start\n_start:'),
        ('userspace/rust/cubit/src/thread.rs', 'extern "C" fn thread_start<T>(start: *mut Start<T>) -> ! {'),
        ('userspace/c/crt0.S', '    .include "cubit_start.S"\n__cubit_language_start:'),
    ]
    for rel, text in entry_bad:
        if not check_entry(rel, text):
            print(f'self-test: entry not caught: {text}')
            failures += 1
    for rel, text in entry_good:
        if check_entry(rel, text):
            print(f'self-test: false entry finding: {text}')
            failures += 1
    for rel, text, suffix in bad:
        if not check_text(rel, text, suffix):
            print(f'self-test: not caught: {text}')
            failures += 1
    for rel, text, suffix in good:
        if check_text(rel, text, suffix):
            print(f'self-test: false finding: {text}')
            failures += 1
    # Console routing (CAP-003): unrouted debugPrint or missing logstore declaration.
    console_bad = [
        ('userspace/apps/x', '(Executable_Manifest requests => [])',
         ['procedure Main is begin debugPrint ("hi"); end Main;']),
        ('userspace/apps/x', '(Executable_Manifest requests => [])',
         ['procedure Main is begin CuBit.Console_Route.Route_Named ("logstore"); end Main;']),
        ('userspace/apps/x', '(Executable_Manifest requests => [(service "logstore" "logstore")])',
         ['procedure Main is begin debugPrint ("hi"); end Main;']),
        ('userspace/services/x', '(Executable_Manifest requests => [])',
         ['package Svc is new CuBit.Foundation.Block_Driver (Slot => S, Writes => Any, Probe_And_Init => P, Post => Po, Finished => F, Collect => C, Cancel => Ca, Note => N, Quiesce => Q);']),
        ('userspace/apps/x', '(Executable_Manifest requests => [])',
         ['package UI is begin CuBit.UI.App.Run; debugPrint ("hi"); end;']),
    ]
    console_good = [
        ('userspace/apps/x', '(Executable_Manifest requests => [(service "logstore" "logstore")])',
         ['procedure Main is begin CuBit.Console_Route.Route_To (Startup.Logstore); debugPrint ("hi"); end Main;']),
        ('userspace/apps/x', '(Executable_Manifest requests => [(service "logstore" "logstore")])',
         ['procedure Main is C : constant CuBit.Console_Route.Console := CuBit.Console_Route.Open (Startup.Logstore); begin CuBit.Console_Route.Put_Line (C, "hi"); end Main;']),
        ('userspace/apps/x', '(Executable_Manifest requests => [(test-console)])',
         ['procedure Main is begin debugPrint ("hi"); end Main;']),
        ('userspace/apps/x', '(Executable_Manifest requests => [])',
         ['package Svc is new CuBit.Foundation.Service (Route_Console_To_Logstore => False, Handle_Request => H, Quiesce => Q);']),
    ]
    boundary_bad = [
        ('userspace/runtime/user_runtime.gpr', 'for Source_Dirs use ("gnat", "../lib/foundation");'),
        ('userspace/runtime/gnat/x.ads', 'with CuBit.Foundation;'),
        ('userspace/lib/foundation/x.adb', 'pragma Assume (X > 0);'),
        ('userspace/services/x/main.adb', 'if Req.authorityTag = 16#4254_4144_4D49_0001# then'),
    ]
    boundary_good = [
        ('userspace/runtime/gnat/x.ads', '--  with CuBit.Foundation;'),
        ('userspace/lib/foundation/x.adb', '--  pragma Assume (X > 0);'),
        ('userspace/services/x/x_protocol.ads', 'Tag : constant := 16#4254_4144_4D49_0001#;'),
        ('userspace/services/x/main.adb', 'Msg := (tag => ..., authorityTag => 0, others => <>);'),
    ]
    for d, m, s in console_bad:
        if not check_component_console(d, m, s):
            print(f'self-test: console rule not caught: {m} / {s}')
            failures += 1
    for d, m, s in console_good:
        if check_component_console(d, m, s):
            print(f'self-test: false console finding: {m} / {s}')
            failures += 1
    for rel, text in boundary_bad:
        if not check_foundation_boundaries(rel, text):
            print(f'self-test: boundary rule not caught: {rel}: {text}')
            failures += 1
    for rel, text in boundary_good:
        if check_foundation_boundaries(rel, text):
            print(f'self-test: false boundary finding: {rel}: {text}')
            failures += 1
    print(f'self-test: {len(bad) + len(entry_bad) + len(console_bad) + len(boundary_bad)} rejected, '
          f'{len(good) + len(entry_good) + len(console_good) + len(boundary_good)} accepted, '
          f'{failures} wrong')
    return failures == 0


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument('--root', type=pathlib.Path,
                        default=pathlib.Path(__file__).resolve().parents[1])
    parser.add_argument('--self-test', action='store_true')
    args = parser.parse_args()
    if args.self_test:
        return 0 if self_test() else 1
    findings = scan(args.root.resolve())
    for rel, line, what in findings:
        print(f'{rel}:{line}: {what}')
    if findings:
        print(f'check_declarations: {len(findings)} finding(s): capabilities are named by handles, '
              'never numbers, and every program has the one shared entry '
              '(docs/capability-handles.md, docs/declaration-checking.md)')
        return 1
    print('check_declarations: clean')
    return 0


if __name__ == '__main__':
    sys.exit(main())
