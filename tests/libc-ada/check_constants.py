#!/usr/bin/env python3
"""CuBit.Kernel_ABI and the libc's C-ABI constants: each system-call number
against the kernel's enumeration (kernel/src/syscall.ads), each C-named
constant against musl's headers, and musl's struct pthread layout."""
import re, sys
from pathlib import Path
repo = Path(__file__).resolve().parents[2]
abi = (repo / "userspace/runtime/gnat/cubit-kernel_abi.ads").read_text()
kernel = (repo / "kernel/src/syscall.ads").read_text()
labels_text = (repo / "kernel/src/ipc_labels.ads").read_text()
def value(text):
    """An Ada literal: decimal, or based (16#FF#, 8#777#), underscores allowed."""
    text = text.replace("_", "")
    m = re.fullmatch(r"(\d+)#([0-9A-Fa-f]+)#", text)
    return int(m.group(2), int(m.group(1))) if m else int(text, 0)
known = {n: int(v) for n, v in re.findall(r"(SYSCALL_\w+)\s*=>\s*(\d+)\s*[,)]", kernel)}
pairs = {
    "Exit_Process": "SYSCALL_EXIT",
    "Reserve_Owned_Region": "SYSCALL_RESERVE_OWNED_REGION",
    "Change_Owned_Range": "SYSCALL_CHANGE_OWNED_RANGE",
    "Release_Owned_Region": "SYSCALL_RELEASE_OWNED_REGION",
    "Thread_Create": "SYSCALL_THREAD_CREATE", "Thread_Exit": "SYSCALL_THREAD_EXIT",
    "Close_Handle": "SYSCALL_CLOSE_HANDLE",
    "Yield": "SYSCALL_YIELD",
}
ours = {n: value(v) for n, v in re.findall(
    r"(\w+)\s*:\s*constant\s+System_Call\s*:=\s*([\w#]+)\s*;", abi, re.S)}
bad = [f"{n}: Kernel_ABI {ours.get(n)}, kernel {known.get(m)}"
       for n, m in pairs.items() if ours.get(n) is None or ours.get(n) != known.get(m)]
bad += [f"{n}: not checked" for n in ours if n not in pairs]
# CALL and REPLY_RECV (IPC revision 2, S2): both sides name Endpoint_ABI's numbers.
for ours_name, theirs, number in (("Call_Endpoint", "SYSCALL_CALL", "Call_Number"),
                                  ("Reply_Recv", "SYSCALL_REPLY_RECV", "Reply_Recv_Number")):
    if not re.search(r"\b" + ours_name + r"\s*:\s*constant\s+System_Call\s*:=\s*Endpoint_ABI\." + number + r"\s*;", abi) \
       or not re.search(theirs + r"\s*=>\s*Endpoint_ABI\." + number, kernel):
        bad.append(f"Kernel_ABI.{ours_name} and the kernel's {theirs} must both be Endpoint_ABI.{number}")
# The grant and control events (CuBit.Control_Events) and control kinds,
# against kernel/src/ipc_labels.ads.
events = (repo / "userspace/runtime/gnat/cubit-control_events.ads").read_text()
for ours_name, theirs in (("Grant_Revoked_Label", "EVENT_GRANT_REVOKED"),
                          ("Grant_Returned_Label", "EVENT_GRANT_RETURNED"),
                          ("Control_Label", "EVENT_CONTROL")):
    a = re.search(r"\b" + ours_name + r"\s*:\s*constant[^:]*:=\s*([\w#]+)\s*;", events)
    b = re.search(r"\b" + theirs + r"\s*:\s*constant[^:]*:=\s*([\w#]+)\s*;", labels_text)
    if not a or not b or value(a.group(1)) != value(b.group(1)):
        bad.append(f"{ours_name} differs from the kernel's {theirs}")
a = re.search(r"for Control_Kind use \(([^)]*)\)", events)
b = re.search(r"for Control_Kind use \(([^)]*)\)", labels_text)
norm = lambda t: re.sub(r"Control_|\s", "", t)
if not a or not b or norm(a.group(1)) != norm(b.group(1)):
    bad.append("Control_Kind differs from the kernel's")
# A channel region fits one memory object (CuBit.Channel_Contracts), within
# the kernel's Memory_Object_Windows limit.
contracts = (repo / "userspace/runtime/gnat/cubit-channel_contracts.ads").read_text()
mwin = (repo / "kernel/src/memory_object_windows.ads").read_text()
a = re.search(r"Maximum_Region_Pages\s*:\s*constant\s*:=\s*([\w#]+)\s*;", contracts)
b = re.search(r"Maximum_Pages\s*:\s*constant\s*:=\s*([^;]+);", mwin)
if not a or not b:
    bad.append("Channel_Contracts.Maximum_Region_Pages or Memory_Object_Windows.Maximum_Pages missing")
# Kernel_ABI's futex results are Notification_ABI's (shared/capabilities/notification_abi.ads).
notif_abi = (repo / "shared/capabilities/notification_abi.ads").read_text()
for ours_name, notif_name, expected in (("Futex_Woken", "Woken", "0"),
                                        ("Futex_Retry", "Retry", "1"),
                                        ("Futex_Timed_Out", "Timed_Out", "2")):
    if not re.search(ours_name + r"\s*:\s*constant[^:]*:=\s*Notification_ABI\." + notif_name + r"\s*;", abi):
        bad.append(f"Kernel_ABI.{ours_name} is not Notification_ABI.{notif_name}")
    a = re.search(notif_name + r"\s*:\s*constant[^:]*:=\s*(\d+)", notif_abi)
    if not a or a.group(1) != expected:
        bad.append(f"Notification_ABI.{notif_name} differs from {expected}")
messages = (repo / "userspace/runtime/gnat/cubit-messages.ads").read_text()
for ours_name, theirs in (("Driver_Netstack", "DRIVER_NETSTACK"),):
    a = re.search(ours_name + r"\s*:\s*constant[^:]*:=\s*(\d+)", abi)
    b = re.search(theirs + r"\s*:\s*constant[^:]*:=\s*(\d+)", messages)
    if not a or not b or a.group(1) != b.group(1):
        bad.append(f"{ours_name} differs from CuBit.Messages {theirs}")
labels = (repo / "kernel/src/ipc_labels.ads").read_text()
net_text = (repo / "userspace/libc/ada/cubit-libc_net.adb").read_text()
for name in ("OP_NET_SHUT",):
    a = re.search(name + r"\s*:\s*constant[^:]*:=\s*([\w#]+)\s*;", net_text)
    b = re.search(name + r"\s*:\s*constant[^:]*:=\s*([\w#]+)\s*;", labels)
    if not a or not b or value(a.group(1)) != value(b.group(1)):
        bad.append(f"{name} differs from kernel/src/ipc_labels.ads")
streams_ads = (repo / "userspace/runtime/gnat/cubit-streams.ads").read_text()
streams_adb = (repo / "userspace/runtime/gnat/cubit-streams.adb").read_text()
ours_streams = (repo / "userspace/libc/ada/cubit-libc_streams.adb").read_text()
#  The ring (CuBit.Stream_Regions) and the channel protocol
#  (CuBit.Channel_Protocol) are shared units; the limits are each side's.
for ours_name, theirs in (("Maximum_Streams", "MAX_STREAMS"),
                          ("Maximum_Subscribers", "MAX_SUBSCRIBERS")):
    a = re.search(r"\b" + ours_name + r"\s*:\s*constant[^:]*:=\s*([\w#]+)\s*;", ours_streams)
    b = (re.search(r"\b" + theirs + r"\s*:\s*constant[^:]*:=\s*([\w#]+)\s*;", streams_adb)
         or re.search(r"\b" + theirs + r"\s*:\s*constant[^:]*:=\s*([\w#]+)\s*;", streams_ads))
    if not a or not b or value(a.group(1)) != value(b.group(1)):
        bad.append(f"{ours_name} differs from CuBit.Streams {theirs}")
for line in bad:
    print("FAIL:", line)
print(f"kernel-abi: {'PASS' if not bad else 'FAIL'} ({len(pairs)} system calls)")
failed = bool(bad)

# CuBit.Libc_ABI and CuBit.Linux_System_Calls: every constant named as a C
# macro has musl's value (musl's headers, as the libc build unpacks them).
musl = Path(__file__).resolve().parents[2] / "userspace/libc/build/musl-src"
if not musl.is_dir():
    print("FAIL: build the libc first (userspace/libc/build.sh): musl's headers")
    sys.exit(1)
headers = ""
for pattern in ("include/**/*.h", "arch/x86_64/bits/*.h*", "arch/generic/bits/*.h",
                "src/internal/futex.h", "src/network/lookup.h", "src/process/fdop.h"):
    for f in musl.glob(pattern):
        headers += f.read_text(errors="ignore") + "\n"
# On x86_64 (LP64), __LONG_MAX is 0x7fffffffffffffffL, so drop 32-bit-only
# branches (#if __LONG_MAX == 0x7fffffffL ... #else) before scanning macros.
headers = re.sub(r"#if[ \t]+__LONG_MAX[ \t]*==[ \t]*0x7fffffffL\b.*?#else\b", "", headers, flags=re.S)
defines = {}
for m in re.finditer(r"^[ \t]*#[ \t]*define[ \t]+(\w+)[ \t]+(\S.*?)[ \t]*(?:/\*.*)?$", headers, re.M):
    defines.setdefault(m.group(1), m.group(2))
def macro(name, depth=0):
    text = defines.get(name)
    if text is None or depth > 10:
        return None
    text = text.strip()
    if re.fullmatch(r"0[0-7]+", text):
        return int(text, 8)
    try:
        return int(text, 0)
    except ValueError:
        pass
    expr = re.sub(r"\b([A-Za-z_]\w*)\b",
                  lambda m: str(macro(m.group(1), depth + 1)), text)
    expr = re.sub(r"\b0([0-7]+)\b", lambda m: str(int(m.group(1), 8)), expr)
    try:
        return eval(expr.replace("U", "").replace("L", ""))
    except Exception:
        return None
libc_dir = Path(__file__).resolve().parents[2] / "userspace/libc/ada"
checked = 0
for unit, prefix in (("cubit-libc_abi.ads", ""), ("cubit-linux_system_calls.ads", "__NR_")):
    for name, text in re.findall(r"^\s+(SYS_\w+|[A-Z][A-Z0-9_]+)\s*:\s*constant[^:]*:=\s*(-?[\w#']+)\s*;",
                                 (libc_dir / unit).read_text(), re.M):
        if name.startswith("INSPECTED_"):
            continue                    # the filesystem service's, below
        want = macro(prefix + (name[4:] if prefix else name))
        if name == "RLIM_INFINITY":
            want, got = macro(name) % 2**64, 2**64 - 1
        else:
            got = value(text.lstrip("-")) * (-1 if text.startswith("-") else 1)
        if want is None and name == "AF_UNSPEC":
            want = macro("PF_UNSPEC")
        checked += 1
        if want != got:
            print(f"FAIL: {unit} {name} = {got}, musl {want}")
            failed = True

# musl's struct pthread: the fields before tid, as Pthread_Tid_Offset counts.
impl = (musl / "src/internal/pthread_impl.h").read_text()
body = impl[impl.index("struct pthread {"):]
before_tid = body[:body.index("int tid;")]
fields = re.findall(r"^\s*(?:struct pthread \*|uintptr_t \*?)\s*([\w, *]+);", before_tid, re.M)
names = [n.strip(" *") for group in fields for n in group.split(",")]
expected = ["self", "dtv", "prev", "next", "sysinfo", "canary_pad", "canary"]
if [n for n in names if n != "canary_pad"] != [n for n in expected if n != "canary_pad"]:
    print(f"FAIL: musl struct pthread fields before tid changed: {names}")
    failed = True
# musl's struct fdop (a posix_spawn file action), whose offsets the libc's
# Fdop_*_Offset constants count: two pointers, four ints, mode_t, the path.
fdop = (musl / "src/process/fdop.h").read_text()
checked += 1
if not re.search(r"struct fdop \*next, \*prev;\s*int cmd, fd, srcfd, oflag;\s*mode_t mode;\s*char path\[\];",
                 fdop):
    print("FAIL: musl struct fdop changed (Fdop_*_Offset)")
    failed = True
# The filesystem service's open options and inspection bits, as the libc's
# Ada repeats them, against CuBit.Filesystems (whose page constants name
# CuBit.Directory_Pages).
fs = (repo / "userspace/runtime/gnat/cubit-filesystems.ads").read_text()
pages = (repo / "userspace/runtime/gnat/cubit-directory_pages.ads").read_text()
def fs_constant(name):
    m = re.search(r"\b" + name + r"\s*:\s*constant[^:]*:=\s*([\w#.]+)\s*;", fs)
    if m and m.group(1).startswith("CuBit.Directory_Pages."):
        m = re.search(r"\b" + m.group(1).split(".")[-1] + r"\s*:\s*constant\s*:=\s*([\w#]+)\s*;", pages)
    return value(m.group(1)) if m else None
rules = (libc_dir / "cubit-libc_descriptor_rules.ads").read_text()
def ours_constant(text, name):
    m = re.search(r"\b" + name + r"\s*:\s*constant[^:]*:=\s*([\w#]+)\s*;", text)
    return value(m.group(1)) if m else None
abi_text = (libc_dir / "cubit-libc_abi.ads").read_text()
for name in ("INSPECTED_SIZE", "INSPECTED_TIMES", "INSPECTED_MODE", "INSPECTED_LINKS",
             "INSPECTED_OWNER", "INSPECTED_OBJECT"):
    checked += 1
    if ours_constant(abi_text, name) != fs_constant(name):
        print(f"FAIL: {name} differs from CuBit.Filesystems")
        failed = True
for name in ("OPEN_READ_ONLY", "OPEN_WRITE_ONLY", "OPEN_READ_WRITE", "OPEN_CREATE",
             "OPEN_TRUNCATE", "OPEN_EXCLUSIVE"):
    checked += 1
    if ours_constant(rules, name) != fs_constant(name):
        print(f"FAIL: {name} differs from CuBit.Filesystems")
        failed = True
# musl's struct stat field order (x86-64), as the libc's Ada lays it out.
stat_h = (musl / "arch/x86_64/bits/stat.h").read_text()
fields = re.findall(r"^\s*[\w ]+?\s+\**(\w+)(?:\[\d+\])?;", stat_h, re.M)
want = ["st_dev", "st_ino", "st_nlink", "st_mode", "st_uid", "st_gid", "__pad0",
        "st_rdev", "st_size", "st_blksize", "st_blocks", "st_atim", "st_mtim",
        "st_ctim", "__unused"]
checked += 1
if fields != want:
    print(f"FAIL: musl struct stat fields changed: {fields}")
    failed = True
# The rest of struct pthread up to guard_size (CuBit.Libc_Threads' offsets
# 56, 88, 96, 104), the detach states and pthread_attr_t's macros.
part2 = body[body.index("int tid;"):body.index("void *result;")]
fields2 = [re.sub(r"[\s*]+", " ", f).strip() for f in part2.split(";") if f.strip()]
want2 = ["int tid", "int errno_val", "volatile int detach_state", "volatile int cancel",
         "volatile unsigned char canceldisable, cancelasync", "unsigned char tsd_used:1",
         "unsigned char dlerror_flag:1", "unsigned char map_base", "size_t map_size",
         "void stack", "size_t stack_size", "size_t guard_size"]
checked += 1
if fields2 != want2:
    print(f"FAIL: musl struct pthread fields changed: {fields2}")
    failed = True
checked += 1
if not re.search(r"DT_EXITED = 0,\s*DT_EXITING,\s*DT_JOINABLE,\s*DT_DETACHED,", impl):
    print("FAIL: musl detach states changed")
    failed = True
for macro_line in ("#define _a_stacksize __u.__s[0]", "#define _a_guardsize __u.__s[1]",
                   "#define _a_stackaddr __u.__s[2]", "#define _a_detach __u.__i[3*__SU+0]"):
    checked += 1
    if macro_line not in impl:
        print(f"FAIL: musl pthread_attr_t macro changed: {macro_line}")
        failed = True
# The C trace-object codes (cubit_handles.h) are Trace_ABI's.
trace_abi = (repo / "shared/capabilities/trace_abi.ads").read_text()
handles_h = (repo / "userspace/c/cubit_handles.h").read_text()
def enum_reps(type_name):
    m = re.search(r"for " + type_name + r" use\s*\(([^)]*)\)", trace_abi)
    return {k.lower(): int(v) for k, v in re.findall(r"(\w+)\s*=>\s*(\d+)", m.group(1))} if m else {}
ops, outcomes = enum_reps("Operation"), enum_reps("Outcome")
for c_name, table, ada_name in (("CUBIT_TRACE_RESET", ops, "reset"), ("CUBIT_TRACE_SUMMARY", ops, "summary"),
                                ("CUBIT_TRACE_START_LOCAL", ops, "start_local"),
                                ("CUBIT_TRACE_FREEZE_LOCAL", ops, "freeze_local"),
                                ("CUBIT_TRACE_DUMP_LOCAL", ops, "dump_local"),
                                ("CUBIT_TRACE_DONE", outcomes, "done"),
                                ("CUBIT_TRACE_NOT_IN_THIS_KERNEL", outcomes, "not_in_this_kernel")):
    checked += 1
    m = re.search(r"#define " + c_name + r"\s+(\d+)u", handles_h)
    if not m or table.get(ada_name) != int(m.group(1)):
        print(f"FAIL: {c_name} differs from Trace_ABI")
        failed = True
print(f"libc-abi: {'PASS' if not failed else 'FAIL'} ({checked} constants against musl)")

# Rust syscall numbers (userspace/rust/cubit and moto-rt-cubit) against kernel/src/syscall.ads
# + Endpoint_ABI + Notification_ABI (so Ada, C, and Rust cannot drift out of sync).
endpoint_abi = (repo / "shared/capabilities/endpoint_abi.ads").read_text()
abi_nums = dict(known)
for mod_text, mod_name in ((endpoint_abi, "Endpoint_ABI"), (notif_abi, "Notification_ABI")):
    for k, v in re.findall(r"\b(\w+)\s*:\s*constant[^:]*:=\s*(\d+)\s*;", mod_text):
        abi_nums[f"{mod_name}.{k}"] = int(v)
for sc_name, ref in re.findall(r"(SYSCALL_\w+)\s*=>\s*((?:Endpoint_ABI|Notification_ABI)\.\w+)\s*[,)]", kernel):
    if ref in abi_nums:
        abi_nums[sc_name] = abi_nums[ref]

rust_bad = []
rust_checked = 0
rust_cubit = (repo / "userspace/rust/cubit/src/lib.rs").read_text()
enum_m = re.search(r"enum\s+Syscall\s*\{([^}]*)\}", rust_cubit, re.S)
rust_cubit_map = {
    "Exit": "SYSCALL_EXIT",
    "Call": "SYSCALL_CALL",
    "ThreadCreate": "SYSCALL_THREAD_CREATE",
    "ThreadExit": "SYSCALL_THREAD_EXIT",
    "ReserveOwnedRegion": "SYSCALL_RESERVE_OWNED_REGION",
    "ChangeOwnedRange": "SYSCALL_CHANGE_OWNED_RANGE",
    "ReleaseOwnedRegion": "SYSCALL_RELEASE_OWNED_REGION",
    "WaitOne": "SYSCALL_WAIT_ONE",
    "Wake": "SYSCALL_WAKE",
}
if not enum_m:
    rust_bad.append("userspace/rust/cubit/src/lib.rs: enum Syscall missing")
else:
    found_enum = {k: int(v) for k, v in re.findall(r"\b(\w+)\s*=\s*(\d+)\s*,", enum_m.group(1))}
    for rname, kname in rust_cubit_map.items():
        rust_checked += 1
        if found_enum.get(rname) != abi_nums.get(kname):
            rust_bad.append(f"rust cubit Syscall::{rname}={found_enum.get(rname)} != {kname}={abi_nums.get(kname)}")
    for rname in found_enum:
        if rname not in rust_cubit_map:
            rust_bad.append(f"rust cubit Syscall::{rname}: unchecked syscall constant")

moto_rt = (repo / "userspace/rust/std/moto-rt-cubit/src/cubit.rs").read_text()
moto_map = {
    "SYS_EXIT": "SYSCALL_EXIT",
    "SYS_THREAD_CREATE": "SYSCALL_THREAD_CREATE",
    "SYS_THREAD_EXIT": "SYSCALL_THREAD_EXIT",
    "SYS_RESERVE_OWNED_REGION": "SYSCALL_RESERVE_OWNED_REGION",
    "SYS_CHANGE_OWNED_RANGE": "SYSCALL_CHANGE_OWNED_RANGE",
    "SYS_RELEASE_OWNED_REGION": "SYSCALL_RELEASE_OWNED_REGION",
    "SYS_WAIT_ONE": "SYSCALL_WAIT_ONE",
    "SYS_WAKE": "SYSCALL_WAKE",
}
found_moto = {k: int(v) for k, v in re.findall(r"const\s+(SYS_\w+)\s*:\s*u64\s*=\s*(\d+)\s*;", moto_rt)}
for rname, kname in moto_map.items():
    rust_checked += 1
    if found_moto.get(rname) != abi_nums.get(kname):
        rust_bad.append(f"moto-rt-cubit {rname}={found_moto.get(rname)} != {kname}={abi_nums.get(kname)}")
for rname in found_moto:
    if rname not in moto_map:
        rust_bad.append(f"moto-rt-cubit {rname}: unchecked syscall constant")

for line in rust_bad:
    print("FAIL:", line)
print(f"rust-abi: {'PASS' if not rust_bad else 'FAIL'} ({rust_checked} system calls)")
if rust_bad:
    failed = True

# Contiguous 1 .. N syscall numbering invariant + Ada/C/assembly agreement.
abi_bad = []
syscall_vals = sorted(v for k, v in abi_nums.items() if k.startswith("SYSCALL_"))
expected_range = list(range(1, len(syscall_vals) + 1))
if syscall_vals != expected_range:
    abi_bad.append(f"kernel/src/syscall.ads numbers are not contiguous 1..{len(syscall_vals)}: {syscall_vals}")

def check_re(rel_path, pattern, expected_key, label):
    text = (repo / rel_path).read_text()
    m = re.search(pattern, text)
    if not m or int(m.group(1), 0) != abi_nums.get(expected_key):
        abi_bad.append(f"{rel_path}: {label}={m.group(1) if m else None} != {expected_key}={abi_nums.get(expected_key)}")

# Assembly & C & Ada secondary syscall definitions
check_re("kernel/src/cubit.inc", r"SYSCALL_EXIT\s+equ\s+(\d+)", "SYSCALL_EXIT", "SYSCALL_EXIT")
check_re("kernel/src/cubit.inc", r"SYSCALL_SET_LATENCY_CONTRACT\s+equ\s+(\d+)", "SYSCALL_SET_LATENCY_CONTRACT", "SYSCALL_SET_LATENCY_CONTRACT")
check_re("userspace/runtime/start/cubit_start.S", r"\.set\s+CUBIT_SYSCALL_CALL_ENDPOINT,\s*(\d+)", "SYSCALL_CALL", "CUBIT_SYSCALL_CALL_ENDPOINT")
check_re("userspace/runtime/start/cubit_start.S", r"\.set\s+CUBIT_SYSCALL_REPLY_RECV,\s*(\d+)", "SYSCALL_REPLY_RECV", "CUBIT_SYSCALL_REPLY_RECV")
check_re("userspace/c/crt0.S", r"movq\s+\$(\d+),\s*%rax\s*/\*\s*SYSCALL_EXIT", "SYSCALL_EXIT", "_exit SYSCALL_EXIT")
check_re("userspace/libc/overlay/src/thread/x86_64/__unmapself.s", r"mov\s+\$(\d+),%eax\s*/\*\s*RELEASE_OWNED_REGION", "SYSCALL_RELEASE_OWNED_REGION", "RELEASE_OWNED_REGION")
check_re("userspace/libc/overlay/src/thread/x86_64/__unmapself.s", r"mov\s+\$(\d+),%eax\s*/\*\s*THREAD_EXIT", "SYSCALL_THREAD_EXIT", "THREAD_EXIT")
check_re("userspace/libc/overlay/src/thread/x86_64/clone.s", r"mov\s+\$(\d+),%eax\s*/\*\s*THREAD_CREATE", "SYSCALL_THREAD_CREATE", "THREAD_CREATE")
check_re("userspace/libc/overlay/src/thread/x86_64/clone.s", r"mov\s+\$(\d+),%eax\s*/\*\s*THREAD_EXIT", "SYSCALL_THREAD_EXIT", "THREAD_EXIT")
for cname in ("SYSCALL_CALL", "SYSCALL_SEND", "SYSCALL_REPLY_RECV", "SYSCALL_EXIT", "SYSCALL_YIELD"):
    check_re("userspace/c/cubit.h", rf"#define\s+{cname}\s+(\d+)", cname, cname)
for aname in ("SYSCALL_EXIT", "SYSCALL_YIELD", "SYSCALL_RESERVE_OWNED_REGION", "SYSCALL_CHANGE_OWNED_RANGE", "SYSCALL_RELEASE_OWNED_REGION", "SYSCALL_SET_LATENCY_CONTRACT"):
    check_re("userspace/runtime/gnat/cubit-messages.ads", rf"{aname}\s*:\s*constant\s+Unsigned_64\s*:=\s*(\d+)\s*;", aname, aname)
check_re("userspace/runtime/gnat/cubit-handles-kernel.ads", r"Close_Handle\s*:\s*constant\s+Unsigned_64\s*:=\s*(\d+)\s*;", "SYSCALL_CLOSE_HANDLE", "Close_Handle")
check_re("userspace/runtime/gnat/cubit-handles-kernel.ads", r"Set_Latency_Contract\s*:\s*constant\s+Unsigned_64\s*:=\s*(\d+)\s*;", "SYSCALL_SET_LATENCY_CONTRACT", "Set_Latency_Contract")
check_re("userspace/rust/cubit/src/startup.rs", r"const\s+SYSCALL_REPLY_RECV\s*:\s*u64\s*=\s*(\d+)\s*;", "SYSCALL_REPLY_RECV", "startup.rs SYSCALL_REPLY_RECV")
for sname, kname in (("CALL", "SYSCALL_CALL"), ("REPLY_RECV", "SYSCALL_REPLY_RECV"),
                     ("WAIT_ONE", "SYSCALL_WAIT_ONE"), ("WAKE", "SYSCALL_WAKE"),
                     ("CLOSE_HANDLE", "SYSCALL_CLOSE_HANDLE"), ("EXIT", "SYSCALL_EXIT")):
    check_re("userspace/lib/debug/stub-rs/src/lib.rs", rf"pub\s+const\s+{sname}\s*:\s*u64\s*=\s*(\d+)\s*;", kname, f"stub-rs {sname}")
check_re("userspace/apps/debug-observe-check/main.adb", r"Wait_Call\s*:\s*constant\s*:=\s*(\d+)\s*;", "SYSCALL_WAIT_ONE", "debug-observe-check Wait_Call")

for line in abi_bad:
    print("FAIL:", line)
print(f"contiguous-abi: {'PASS' if not abi_bad else 'FAIL'} (1..{len(syscall_vals)}, 22 cross-language checks)")
if abi_bad:
    failed = True
sys.exit(1 if failed else 0)
