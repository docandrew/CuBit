// SPDX-License-Identifier: MIT OR Apache-2.0
//! CuBit implementation of the moto-rt runtime table (docs/rust-std.md).
//!
//! Motor OS supplies this table from a VDSO; on CuBit the program carries it,
//! and `install` fills it before `main` over CuBit syscalls:
//! THREAD_CREATE/THREAD_EXIT, FUTEX_WAIT/FUTEX_WAKE, SBRK, GETTIME, WRITE
//! and EXIT (docs/threads.md). Operations CuBit does not offer yet (files,
//! sockets, processes, polling) return E_NOT_IMPLEMENTED.

use core::arch::{asm, global_asm};
use core::sync::atomic::{AtomicBool, AtomicU32, AtomicU64, AtomicUsize, Ordering};

use crate::RtVdsoVtable;
use crate::error::{E_NOT_IMPLEMENTED, E_OK, ErrorCode};

/// The runtime table (Motor OS maps it at a fixed address; here it is data).
pub static VTABLE: RtVdsoVtable = unsafe { core::mem::zeroed() };

// --- optional hooks -----------------------------------------------------------
//
// A program may link these (the Turso probe and the Config storage worker
// do, in userspace/services/config-storage/std_hooks.rs) to route std's
// system allocator, clock and randomness through CuBit services; without
// them the runtime uses syscalls. Weak: absent symbols read as None.
unsafe extern "C" {
    #[linkage = "extern_weak"]
    static cubit_std_allocate: Option<unsafe extern "C" fn(usize, usize) -> *mut u8>;
    #[linkage = "extern_weak"]
    static cubit_std_release: Option<unsafe extern "C" fn(*mut u8, usize, usize)>;
    #[linkage = "extern_weak"]
    static cubit_std_time: Option<unsafe extern "C" fn(bool, *mut u64, *mut u32) -> bool>;
    #[linkage = "extern_weak"]
    static cubit_std_random: Option<unsafe extern "C" fn(*mut u8, usize) -> bool>;
    // The user runtime's thread exit (CuBit.Thread_Areas), in programs with
    // Ada that uses the secondary stack: gives back the thread's stack.
    #[linkage = "extern_weak"]
    static __cubit_secondary_stack_release: Option<unsafe extern "C" fn()>;
    // CuAlloc's thread exit (CuAlloc_Native), in programs that link it:
    // the thread's heap is drained and left for the next thread to adopt.
    #[linkage = "extern_weak"]
    static cualloc_thread_exit: Option<unsafe extern "C" fn()>;
    // Logstore-routed diagnostic sinks (libc, Ada runtime, or cubit::logstore).
    #[linkage = "extern_weak"]
    static cubit_debug_write: Option<unsafe extern "C" fn(*const u8, usize)>;
    #[linkage = "extern_weak"]
    static cubit_debug_flush: Option<unsafe extern "C" fn()>;
    #[linkage = "extern_weak"]
    static cubit_console_put: Option<unsafe extern "C" fn(*const u8, u64)>;
}

fn hooked_allocator() -> Option<(unsafe extern "C" fn(usize, usize) -> *mut u8,
                                 unsafe extern "C" fn(*mut u8, usize, usize))> {
    match unsafe { (cubit_std_allocate, cubit_std_release) } {
        (Some(a), Some(r)) => Some((a, r)),
        _ => None,
    }
}

// --- lazy installation ----------------------------------------------------------

static INSTALL_STATE: AtomicU32 = AtomicU32::new(0); // 0 none, 1 installing, 2 done

/// Fill the table on first use. std calls it before main through moto-rt's
/// init; a Rust library linked into a program with another entry point
/// (Ada, C) reaches it on its first std call instead.
#[inline]
pub fn ensure_installed() {
    if INSTALL_STATE.load(Ordering::Acquire) == 2 {
        return;
    }
    if INSTALL_STATE.compare_exchange(0, 1, Ordering::Acquire, Ordering::Acquire).is_ok() {
        install();
        INSTALL_STATE.store(2, Ordering::Release);
    } else {
        while INSTALL_STATE.load(Ordering::Acquire) != 2 {
            core::hint::spin_loop();
        }
    }
}

/// For a program whose Rust library is hosted by Ada (it defines its own
/// __cubit_language_start: the Turso probe, the Config storage worker):
/// install the runtime, and with it the main thread's thread pointer, before
/// any Ada code runs. The Ada runtime finds each thread's secondary stack
/// through the thread pointer (CuBit.Thread_Areas).
#[unsafe(no_mangle)]
pub extern "C" fn cubit_rust_runtime_start() {
    ensure_installed();
}

// --- syscalls (contiguous 1 .. 14 ABI; 0 is invalid) -----------------------

const SYS_WAIT_ONE: u64 = 4;
const SYS_WAKE: u64 = 5;
const SYS_EXIT: u64 = 7;
const SYS_THREAD_CREATE: u64 = 9;
const SYS_THREAD_EXIT: u64 = 10;
const SYS_RESERVE_OWNED_REGION: u64 = 11;
const SYS_CHANGE_OWNED_RANGE: u64 = 12;
const SYS_RELEASE_OWNED_REGION: u64 = 13;
const OWNED_OP_COMMIT: u64 = 0;
// IPC revision 2 (shared/capabilities/notification_abi.ads): Wait on one
// object and Wake it; futexes are words of the process's own memory, in its
// private table (Private_Word), with microsecond deadlines.
const PRIVATE_WORD: u64 = 2;

const FUTEX_TIMED_OUT: u64 = 2;
const FOREVER: u64 = u64::MAX;

#[cfg(target_arch = "x86_64")]
#[inline(always)]
unsafe fn syscall(n: u64, a0: u64, a1: u64, a2: u64, a3: u64, a4: u64) -> u64 {
    let r;
    unsafe {
        asm!("syscall",
             inlateout("rax") n => r,
             in("rdi") a0, in("rsi") a1, in("rdx") a2, in("r10") a3, in("r8") a4,
             lateout("rcx") _, lateout("r11") _,
             options(nostack));
    }
    r
}

#[cfg(target_arch = "aarch64")]
#[inline(always)]
unsafe fn syscall(n: u64, a0: u64, a1: u64, a2: u64, a3: u64, a4: u64) -> u64 {
    let r;
    unsafe {
        asm!("svc #0",
             in("x8") n,
             inlateout("x0") a0 => r,
             inlateout("x1") a1 => _,
             inlateout("x2") a2 => _,
             inlateout("x3") a3 => _,
             inlateout("x4") a4 => _,
             inlateout("x5") 0u64 => _,
             inlateout("x6") 0u64 => _,
             lateout("x7") _,
             options(nostack));
    }
    r
}

fn debug_write(bytes: &[u8]) {
    if bytes.is_empty() {
        return;
    }
    unsafe {
        if let Some(f) = cubit_debug_write {
            f(bytes.as_ptr(), bytes.len());
        } else if let Some(f) = cubit_console_put {
            f(bytes.as_ptr(), bytes.len() as u64);
        }
    }
}

// The kernel's millisecond clock (msTicks), which WAIT deadlines use: one
// word of the clock publication, beside its seqlocked conversion
// (shared/time/clock_publication.ads, Milliseconds_Address). No system call.
const CLOCK_MILLISECONDS_ADDRESS: usize = 0x0000_5B00_0000_0000 + 64;

fn now_ms() -> u64 {
    unsafe {
        (*(CLOCK_MILLISECONDS_ADDRESS as *const AtomicU64)).load(Ordering::Acquire)
    }
}

fn futex_wait_raw(word: *const AtomicU32, expected: u32, deadline_ms: u64) -> u64 {
    let deadline_us = if deadline_ms == FOREVER {
        FOREVER
    } else {
        deadline_ms.checked_mul(1_000).unwrap_or(FOREVER)
    };
    unsafe { syscall(SYS_WAIT_ONE, PRIVATE_WORD, word as u64, expected as u64, deadline_us, 0) }
}

fn futex_wake_raw(word: *const AtomicU32, count: u64) -> u64 {
    let woken = unsafe { syscall(SYS_WAKE, PRIVATE_WORD, word as u64, count, 0, 0) };
    // A status (Notification_ABI.Status_First and above) wakes nobody.
    if woken >= 1 << 63 { 0 } else { woken }
}

// --- entry ------------------------------------------------------------------

// The program's entry is the shared one (userspace/runtime/start/
// cubit_start.S, CAP-003): it keeps the launch block's lengths (the startup
// table, CAP-002, for cubit::startup and Ada units linked into the program)
// and calls __cubit_language_start with the stack aligned for a SysV call.
// Here that runs std's motor_start, which runs moto-rt's init (install
// below) and then main.
//
// Both are weak defaults: a program whose Rust library is hosted by Ada
// (the Turso probe and the Config storage worker) defines its own
// __cubit_language_start, and has no Rust `main` for motor_start to name.
#[cfg(target_arch = "x86_64")]
global_asm!(include_str!("../../../../runtime/start/cubit_start.S"));
#[cfg(target_arch = "x86_64")]
global_asm!(
    ".weak __cubit_language_start",
    "__cubit_language_start:",
    // A tail jump: motor_start is entered as if called by _start, with
    // the stack aligned as the ABI requires.
    "    jmp motor_start",
    ".weak main",
    "main:",
    "    ud2",
);

#[cfg(target_arch = "aarch64")]
global_asm!(include_str!("../../../../runtime/start/cubit_start_aarch64.S"));
#[cfg(target_arch = "aarch64")]
global_asm!(
    ".weak __cubit_language_start",
    "__cubit_language_start:",
    "    b motor_start",
    ".weak main",
    "main:",
    "    brk #0",
);

// --- a futex mutex for the runtime's own state ------------------------------

struct Lock(AtomicU32);

impl Lock {
    const fn new() -> Self {
        Lock(AtomicU32::new(0))
    }
    fn lock(&self) {
        if self.0.compare_exchange(0, 1, Ordering::Acquire, Ordering::Relaxed).is_ok() {
            return;
        }
        while self.0.swap(2, Ordering::Acquire) != 0 {
            futex_wait_raw(&self.0, 2, FOREVER);
        }
    }
    fn unlock(&self) {
        if self.0.swap(0, Ordering::Release) == 2 {
            futex_wake_raw(&self.0, 1);
        }
    }
}

// --- memory: dlmalloc over owned regions ------------------------------------

struct OwnedRegion;

unsafe impl dlmalloc::Allocator for OwnedRegion {
    fn alloc(&self, size: usize) -> (*mut u8, usize, u32) {
        let size = (size + 0xFFFF) & !0xFFFF;
        if size == 0 {
            return (core::ptr::null_mut(), 0, 0);
        }
        let base = unsafe { syscall(SYS_RESERVE_OWNED_REGION, size as u64, 0, 0, 0, 0) };
        if base <= 4095 {
            return (core::ptr::null_mut(), 0, 0);
        }
        if unsafe { syscall(SYS_CHANGE_OWNED_RANGE, base, size as u64, OWNED_OP_COMMIT, 0, 0) } != 0 {
            unsafe { syscall(SYS_RELEASE_OWNED_REGION, base, size as u64, 0, 0, 0) };
            return (core::ptr::null_mut(), 0, 0);
        }
        (base as *mut u8, size, 0)
    }
    fn remap(&self, _: *mut u8, _: usize, _: usize, _: bool) -> *mut u8 {
        core::ptr::null_mut()
    }
    fn free_part(&self, ptr: *mut u8, _oldsize: usize, newsize: usize) -> bool {
        let old = _oldsize;
        if newsize >= old || (newsize & 0xFFF) != 0 || ((old - newsize) & 0xFFF) != 0 {
            return false;
        }
        unsafe {
            syscall(
                SYS_RELEASE_OWNED_REGION,
                (ptr as u64) + (newsize as u64),
                (old - newsize) as u64,
                0,
                0,
                0,
            ) == 0
        }
    }
    fn free(&self, ptr: *mut u8, size: usize) -> bool {
        if ptr.is_null() || size == 0 || (size & 0xFFF) != 0 {
            return false;
        }
        unsafe { syscall(SYS_RELEASE_OWNED_REGION, ptr as u64, size as u64, 0, 0, 0) == 0 }
    }
    fn can_release_part(&self, _: u32) -> bool {
        true
    }
    fn allocates_zeros(&self) -> bool {
        true
    }
    fn page_size(&self) -> usize {
        4096
    }
}

static HEAP_LOCK: Lock = Lock::new();
static mut HEAP: dlmalloc::Dlmalloc<OwnedRegion> =
    dlmalloc::Dlmalloc::new_with_allocator(OwnedRegion);

#[allow(static_mut_refs)]
fn with_heap<R>(f: impl FnOnce(&mut dlmalloc::Dlmalloc<OwnedRegion>) -> R) -> R {
    HEAP_LOCK.lock();
    // SAFETY: serialized by HEAP_LOCK.
    let r = f(unsafe { &mut HEAP });
    HEAP_LOCK.unlock();
    r
}

extern "C" fn rt_alloc(size: u64, align: u64) -> u64 {
    if let Some((allocate, _)) = hooked_allocator() {
        return unsafe { allocate(size as usize, align as usize) } as u64;
    }
    with_heap(|h| unsafe { h.malloc(size as usize, align as usize) }) as u64
}

extern "C" fn rt_alloc_zeroed(size: u64, align: u64) -> u64 {
    if let Some((allocate, _)) = hooked_allocator() {
        let p = unsafe { allocate(size as usize, align as usize) };
        if !p.is_null() {
            unsafe { core::ptr::write_bytes(p, 0, size as usize) };
        }
        return p as u64;
    }
    with_heap(|h| unsafe { h.calloc(size as usize, align as usize) }) as u64
}

extern "C" fn rt_dealloc(ptr: u64, size: u64, align: u64) {
    if ptr == 0 {
        return;
    }
    if let Some((_, release)) = hooked_allocator() {
        return unsafe { release(ptr as *mut u8, size as usize, align as usize) };
    }
    with_heap(|h| unsafe { h.free(ptr as *mut u8, size as usize, align as usize) })
}

extern "C" fn rt_realloc(ptr: u64, size: u64, align: u64, new_size: u64) -> u64 {
    if let Some((allocate, release)) = hooked_allocator() {
        let p = unsafe { allocate(new_size as usize, align as usize) };
        if !p.is_null() {
            unsafe {
                core::ptr::copy_nonoverlapping(ptr as *const u8, p, size.min(new_size) as usize);
                release(ptr as *mut u8, size as usize, align as usize);
            }
        }
        return p as u64;
    }
    with_heap(|h| unsafe {
        h.realloc(ptr as *mut u8, size as usize, align as usize, new_size as usize)
    }) as u64
}

fn heap_alloc(size: usize, align: usize) -> *mut u8 {
    rt_alloc_zeroed(size as u64, align as u64) as *mut u8
}

fn heap_free(ptr: *mut u8, size: usize, align: usize) {
    rt_dealloc(ptr as u64, size as u64, align as u64)
}

// --- time: milliseconds as ticks (coarse; see docs/rust-std.md) -------------

const TICKS_PER_SEC: u64 = 1_000;

extern "C" fn rt_instant_now() -> u64 {
    // Never zero: moto-rt treats a zero Instant as "not a time".
    now_ms() + 1
}

extern "C" fn rt_ticks_to_nanos(ticks: u64, hi: *mut u64, lo: *mut u64) {
    let nanos = ticks as u128 * 1_000_000;
    unsafe {
        *hi = (nanos >> 64) as u64;
        *lo = nanos as u64;
    }
}

/// Wall-clock nanoseconds at a monotonic tick: CuBit's wall clock belongs to
/// the clock service, reached through the cubit_std_time hook. Without it
/// there is no honest answer, so this fails loudly (as the Turso port did)
/// rather than inventing a date.
extern "C" fn rt_abs_ticks_to_nanos(ticks: u64, hi: *mut u64, lo: *mut u64) {
    let Some(clock) = (unsafe { cubit_std_time }) else {
        debug_write(b"cubit-rt: SystemTime needs the clock service (cubit_std_time hook)\n");
        exit_process(102);
    };
    let (mut secs, mut nanos) = (0u64, 0u32);
    if !unsafe { clock(true, &mut secs, &mut nanos) } || nanos >= 1_000_000_000 {
        debug_write(b"cubit-rt: CuBit clock authority unavailable\n");
        exit_process(102);
    }
    let wall_now = secs as u128 * 1_000_000_000 + nanos as u128;
    let age_ms = rt_instant_now().saturating_sub(ticks) as u128;
    let wall = wall_now.saturating_sub(age_ms * 1_000_000);
    unsafe {
        *hi = (wall >> 64) as u64;
        *lo = wall as u64;
    }
}

extern "C" fn rt_nanos_to_ticks(nanos: u64) -> u64 {
    nanos.div_ceil(1_000_000)
}

/// Absolute monotonic ms deadline for a relative timeout in ns (MAX: none).
fn deadline_after_nanos(nanos: u64) -> u64 {
    if nanos == u64::MAX {
        FOREVER
    } else {
        now_ms().saturating_add(nanos.div_ceil(1_000_000))
    }
}

// --- futexes ------------------------------------------------------------------

extern "C" fn rt_futex_wait(futex: *const AtomicU32, expected: u32, timeout_nanos: u64) -> u32 {
    let deadline = deadline_after_nanos(timeout_nanos);
    // std's contract: false only on timeout; spurious returns are allowed.
    if futex_wait_raw(futex, expected, deadline) == FUTEX_TIMED_OUT { 0 } else { 1 }
}

extern "C" fn rt_futex_wake(futex: *const AtomicU32) -> u32 {
    (futex_wake_raw(futex, 1) > 0) as u32
}

extern "C" fn rt_futex_wake_all(futex: *const AtomicU32) {
    futex_wake_raw(futex, u64::MAX);
}

// --- thread-local storage: keys index a per-thread block at the FS base ----
//
// The block is also an x86-64 ELF thread control block: its first word is
// its own address and the program's static TLS segment (PT_TLS) lies below
// it, so ELF thread-local variables of code linked into the program (the
// Ada runtime's secondary-stack slot, CuBit.Thread_Areas) work in every
// thread this runtime makes.

const MAX_KEYS: usize = 256;

#[cfg(target_arch = "x86_64")]
#[repr(C)]
struct TlsBlock {
    this: *mut TlsBlock,
    values: [*mut u8; MAX_KEYS],
}

#[cfg(target_arch = "aarch64")]
#[repr(C)]
struct TlsKeys {
    values: [*mut u8; MAX_KEYS],
}

static NEXT_KEY: AtomicUsize = AtomicUsize::new(1); // key 0 is never handed out
static DTORS: [AtomicU64; MAX_KEYS] = [const { AtomicU64::new(0) }; MAX_KEYS];

/// The static TLS segment, from the linker script (userspace/c/link.ld):
/// its image, the image's bytes, and the block the linker lays out for
/// the thread pointer (the segment's bytes rounded up to its alignment).
struct StaticTls {
    image: *const u8,
    image_bytes: usize,
    block_bytes: usize,
    align: usize,
}

fn static_tls() -> StaticTls {
    let (image, image_bytes, bytes, align): (usize, usize, usize, usize);
    // Absolute symbols: their addresses are the values. Read through asm so
    // the compiler assumes nothing of an address that may be zero.
    #[cfg(target_arch = "x86_64")]
    unsafe {
        asm!("lea {}, [rip + __cubit_tls_start]", out(reg) image, options(nostack, nomem));
        asm!("lea {}, [rip + __cubit_tls_image_bytes]", out(reg) image_bytes, options(nostack, nomem));
        asm!("lea {}, [rip + __cubit_tls_bytes]", out(reg) bytes, options(nostack, nomem));
        asm!("lea {}, [rip + __cubit_tls_align]", out(reg) align, options(nostack, nomem));
    }
    #[cfg(target_arch = "aarch64")]
    unsafe {
        asm!("ldr {}, =__cubit_tls_start", out(reg) image, options(nostack, nomem));
        asm!("ldr {}, =__cubit_tls_image_bytes", out(reg) image_bytes, options(nostack, nomem));
        asm!("ldr {}, =__cubit_tls_bytes", out(reg) bytes, options(nostack, nomem));
        asm!("ldr {}, =__cubit_tls_align", out(reg) align, options(nostack, nomem));
    }
    #[cfg(target_arch = "x86_64")]
    let align = align.max(align_of::<TlsBlock>());
    #[cfg(target_arch = "aarch64")]
    let align = align.max(16).max(align_of::<TlsKeys>());
    StaticTls { image: image as *const u8, image_bytes, block_bytes: bytes.next_multiple_of(align), align }
}

#[cfg(target_arch = "x86_64")]
fn tls_values() -> *mut [*mut u8; MAX_KEYS] {
    let block: *mut TlsBlock;
    unsafe { asm!("mov {}, fs:[0]", out(reg) block, options(nostack, readonly, preserves_flags)) };
    unsafe { &raw mut (*block).values }
}

#[cfg(target_arch = "aarch64")]
fn tls_values() -> *mut [*mut u8; MAX_KEYS] {
    let tp: *mut u8;
    unsafe { asm!("mrs {}, tpidr_el0", out(reg) tp, options(nostack, readonly, preserves_flags)) };
    let keys = unsafe { (tp as *mut TlsKeys).sub(1) };
    unsafe { &raw mut (*keys).values }
}

/// A new thread-pointer block with a copy of the static TLS image (Variant II
/// below TP on x86-64; Variant I above the 16-byte TCB on AArch64, with
/// `TlsKeys` placed immediately below TP so it never collides with `.tdata`).
#[cfg(target_arch = "x86_64")]
fn new_tls_block() -> *mut u8 {
    let tls = static_tls();
    let base = heap_alloc(tls.block_bytes + size_of::<TlsBlock>(), tls.align);
    if base.is_null() {
        return core::ptr::null_mut();
    }
    let block = unsafe {
        core::ptr::copy_nonoverlapping(tls.image, base, tls.image_bytes);
        base.add(tls.block_bytes) as *mut TlsBlock
    };
    unsafe { (*block).this = block };
    block as *mut u8
}

#[cfg(target_arch = "aarch64")]
fn new_tls_block() -> *mut u8 {
    let tls = static_tls();
    let keys_prefix = size_of::<TlsKeys>().next_multiple_of(tls.align);
    let tls_offset = 16usize.max(tls.align);
    let base = heap_alloc(keys_prefix + tls_offset + tls.block_bytes, tls.align);
    if base.is_null() {
        return core::ptr::null_mut();
    }
    let tp = unsafe { base.add(keys_prefix) };
    unsafe {
        (tp as *mut u64).write(tp as u64);
        (tp as *mut u64).add(1).write(0);
        if tls.image_bytes > 0 {
            core::ptr::copy_nonoverlapping(tls.image, tp.add(tls_offset), tls.image_bytes);
        }
    }
    tp
}

#[cfg(target_arch = "x86_64")]
fn free_tls_block(tp: *mut u8) {
    let tls = static_tls();
    heap_free(unsafe { tp.sub(tls.block_bytes) },
              tls.block_bytes + size_of::<TlsBlock>(), tls.align);
}

#[cfg(target_arch = "aarch64")]
fn free_tls_block(tp: *mut u8) {
    let tls = static_tls();
    let keys_prefix = size_of::<TlsKeys>().next_multiple_of(tls.align);
    let tls_offset = 16usize.max(tls.align);
    heap_free(unsafe { tp.sub(keys_prefix) },
              keys_prefix + tls_offset + tls.block_bytes, tls.align);
}

/// Leave this thread's CuAlloc heap for adoption, if the program has CuAlloc.
fn release_thread_heap() {
    if let Some(release) = unsafe { cualloc_thread_exit } {
        unsafe { release() };
    }
}

/// Give back the Ada runtime's secondary stack of this thread, if any.
fn release_secondary_stack() {
    if let Some(release) = unsafe { __cubit_secondary_stack_release } {
        unsafe { release() };
    }
}

extern "C" fn rt_tls_create(dtor: u64) -> usize {
    let key = NEXT_KEY.fetch_add(1, Ordering::Relaxed);
    if key >= MAX_KEYS {
        debug_write(b"cubit-rt: out of thread-local keys\n");
        exit_process(101);
    }
    DTORS[key].store(dtor, Ordering::Release);
    key
}

extern "C" fn rt_tls_set(key: usize, value: *mut u8) {
    unsafe { (*tls_values())[key] = value };
}

extern "C" fn rt_tls_get(key: usize) -> *mut u8 {
    unsafe { (*tls_values())[key] }
}

extern "C" fn rt_tls_destroy(key: usize) {
    DTORS[key].store(0, Ordering::Release);
}

/// Run destructors for this thread's values, as POSIX does (a few passes,
/// since a destructor may set other keys).
fn run_tls_dtors() {
    let values = tls_values();
    for _ in 0..4 {
        let mut ran = false;
        for key in 1..NEXT_KEY.load(Ordering::Relaxed).min(MAX_KEYS) {
            let value = unsafe { (*values)[key] };
            let dtor = DTORS[key].load(Ordering::Acquire);
            if !value.is_null() && dtor != 0 {
                unsafe { (*values)[key] = core::ptr::null_mut() };
                let f: unsafe extern "C" fn(*mut u8) = unsafe { core::mem::transmute(dtor as usize) };
                unsafe { f(value) };
                ran = true;
            }
        }
        if !ran {
            break;
        }
    }
}

// --- threads ------------------------------------------------------------------

#[repr(C)]
struct ThreadRecord {
    /// Nonzero while the thread runs; the kernel clears and wakes it at exit.
    exit_word: AtomicU32,
    thread_fn: extern "C" fn(u64),
    arg: u64,
    stack: *mut u8,
    stack_size: usize,
    tls: *mut u8,
}

const MIN_STACK: usize = 256 * 1024;

extern "C" fn thread_entry(record: *mut ThreadRecord) -> ! {
    let (f, arg) = unsafe { ((*record).thread_fn, (*record).arg) };
    f(arg);
    run_tls_dtors();
    release_thread_heap();
    release_secondary_stack();
    loop {
        unsafe { syscall(SYS_THREAD_EXIT, 0, 0, 0, 0, 0) };
    }
}

extern "C" fn rt_thread_spawn(thread_fn: extern "C" fn(u64), stack_size: usize, arg: u64) -> u64 {
    let stack_size = stack_size.max(MIN_STACK).next_multiple_of(4096);
    let stack = heap_alloc(stack_size, 4096);
    let tls = new_tls_block();
    let record = heap_alloc(size_of::<ThreadRecord>(), align_of::<ThreadRecord>()) as *mut ThreadRecord;
    if stack.is_null() || tls.is_null() || record.is_null() {
        return crate::error::E_OUT_OF_MEMORY as u64;
    }
    unsafe {
        record.write(ThreadRecord {
            exit_word: AtomicU32::new(1),
            thread_fn,
            arg,
            stack,
            stack_size,
            tls,
        });
    }
    #[cfg(target_arch = "x86_64")]
    // A SysV function expects RSP + 8 to be 16-byte aligned at entry.
    let sp = (stack as u64 + stack_size as u64) - 8;
    #[cfg(target_arch = "aarch64")]
    // AAPCS64 expects SP to be 16-byte aligned at entry.
    let sp = stack as u64 + stack_size as u64;
    let tid = unsafe {
        syscall(SYS_THREAD_CREATE, thread_entry as *const () as u64, sp, record as u64,
                tls as u64, &(*record).exit_word as *const AtomicU32 as u64)
    };
    if tid == u64::MAX {
        heap_free(stack, stack_size, 4096);
        free_tls_block(tls);
        heap_free(record as *mut u8, size_of::<ThreadRecord>(), align_of::<ThreadRecord>());
        return crate::error::E_OUT_OF_MEMORY as u64;
    }
    // The handle must be above u16::MAX (smaller values are error codes).
    record as u64
}

extern "C" fn rt_thread_join(handle: u64) -> ErrorCode {
    let record = handle as *mut ThreadRecord;
    let word = unsafe { &(*record).exit_word };
    loop {
        let v = word.load(Ordering::Acquire);
        if v == 0 {
            break;
        }
        futex_wait_raw(word, v, FOREVER);
    }
    // The thread is in the kernel for good: its stack and blocks are free.
    unsafe {
        heap_free((*record).stack, (*record).stack_size, 4096);
        free_tls_block((*record).tls);
    }
    heap_free(record as *mut u8, size_of::<ThreadRecord>(), align_of::<ThreadRecord>());
    E_OK
}

extern "C" fn rt_thread_sleep(deadline_ticks: u64) {
    // A timed wait on a private word nobody wakes.
    let word = AtomicU32::new(0);
    let deadline_ms = deadline_ticks.saturating_sub(1);
    while now_ms() < deadline_ms {
        futex_wait_raw(&word, 0, deadline_ms);
    }
}

extern "C" fn rt_thread_yield() {
    let word = AtomicU32::new(0);
    futex_wait_raw(&word, 0, 0);
}

extern "C" fn rt_thread_set_name(_: *const u8, _: usize) -> ErrorCode {
    E_OK
}

// --- process ------------------------------------------------------------------

fn debug_flush() {
    unsafe {
        if let Some(f) = cubit_debug_flush {
            f();
        }
    }
}

fn exit_process(code: i32) -> ! {
    debug_flush();
    loop {
        unsafe { syscall(SYS_EXIT, code as u64, 0, 0, 0, 0) };
    }
}

extern "C" fn rt_proc_exit(code: i32) -> ! {
    exit_process(code)
}

// --- stdio: stdout and stderr go to the debug output ------------------------

extern "C" fn rt_fs_write(fd: i32, buf: *const u8, len: usize) -> i64 {
    if fd == crate::FD_STDOUT || fd == crate::FD_STDERR {
        debug_write(unsafe { core::slice::from_raw_parts(buf, len) });
        len as i64
    } else {
        -(E_NOT_IMPLEMENTED as i64)
    }
}

extern "C" fn rt_fs_flush(fd: i32) -> ErrorCode {
    if fd == crate::FD_STDOUT || fd == crate::FD_STDERR {
        debug_flush();
    }
    E_OK
}

extern "C" fn rt_fs_is_terminal(_: i32) -> i32 {
    0
}

// --- utilities ------------------------------------------------------------------

#[cfg(target_arch = "x86_64")]
fn splitmix64_next(state: &mut u64) -> u64 {
    *state = state.wrapping_add(0x9E37_79B9_7F4A_7C15);
    let mut z = *state;
    z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
    z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
    z ^ (z >> 31)
}

#[cfg(target_arch = "aarch64")]
#[path = "aarch64_drbg.rs"]
mod aarch64_drbg;

extern "C" fn rt_fill_random_bytes(ptr: *mut u8, len: usize) {
    if let Some(random) = unsafe { cubit_std_random } {
        if unsafe { random(ptr, len) } {
            return;
        }
        debug_write(b"cubit-rt: CuBit random source unavailable\n");
        exit_process(103);
    }
    #[cfg(target_arch = "x86_64")]
    {
        let mut state: u64 = unsafe { core::arch::x86_64::_rdtsc() };
        let mut word: u64 = 0;
        for i in 0..len {
            if i % 8 == 0 {
                let mut r: u64 = 0;
                let ok: u8;
                unsafe { asm!("rdrand {r}", "setc {ok}", r = out(reg) r, ok = out(reg_byte) ok) };
                word = if ok != 0 { r } else { splitmix64_next(&mut state) };
            }
            unsafe { *ptr.add(i) = (word >> ((i % 8) * 8)) as u8 };
        }
    }
    #[cfg(target_arch = "aarch64")]
    {
        let dest = unsafe { core::slice::from_raw_parts_mut(ptr, len) };
        aarch64_drbg::fill(dest);
    }
}

extern "C" fn rt_num_cpus() -> usize {
    4
}

extern "C" fn rt_log_to_kernel(ptr: *const u8, len: usize) {
    debug_write(unsafe { core::slice::from_raw_parts(ptr, len) });
    debug_write(b"\n");
}

/// Every operation CuBit does not provide yet. Signed results (byte counts,
/// descriptors) read a negative value as an error, and an ErrorCode reads
/// its truncation as a (non-OK) error. Entries whose result is a u64 handle
/// or address get explicit implementations instead.
extern "C" fn rt_not_implemented() -> i64 {
    -(E_NOT_IMPLEMENTED as i64)
}

/// No command-line arguments or environment yet (procmgr's launch message
/// will carry them).
extern "C" fn rt_proc_args() -> u64 {
    0
}

extern "C" fn rt_proc_getenv(_: *const u8, _: usize) -> u64 {
    u64::MAX
}

extern "C" fn rt_vdso_entry(_version: u64) {}

// --- installation -----------------------------------------------------------------

fn set(slot: &AtomicU64, f: *const ()) {
    slot.store(f as usize as u64, Ordering::Relaxed);
}

/// Fill the table and give the installing thread (the main thread) its
/// thread-local block. Called once, through ensure_installed.
fn install() {
    let v = &VTABLE;
    // Every entry starts as "not implemented"; the table is a run of AtomicU64.
    let slots = unsafe {
        core::slice::from_raw_parts(v as *const RtVdsoVtable as *const AtomicU64,
                                    size_of::<RtVdsoVtable>() / 8)
    };
    for s in slots {
        set(s, rt_not_implemented as *const ());
    }
    set(&v.vdso_entry, rt_vdso_entry as *const ());
    v.vdso_bytes_sz.store(0, Ordering::Relaxed);

    set(&v.alloc, rt_alloc as *const ());
    set(&v.alloc_zeroed, rt_alloc_zeroed as *const ());
    set(&v.realloc, rt_realloc as *const ());
    set(&v.dealloc, rt_dealloc as *const ());

    set(&v.time_instant_now, rt_instant_now as *const ());
    set(&v.time_ticks_to_nanos, rt_ticks_to_nanos as *const ());
    set(&v.time_nanos_to_ticks, rt_nanos_to_ticks as *const ());
    v.time_ticks_in_sec.store(TICKS_PER_SEC, Ordering::Relaxed);
    set(&v.time_abs_ticks_to_nanos, rt_abs_ticks_to_nanos as *const ());

    set(&v.futex_wait, rt_futex_wait as *const ());
    set(&v.futex_wake, rt_futex_wake as *const ());
    set(&v.futex_wake_all, rt_futex_wake_all as *const ());

    set(&v.proc_exit, rt_proc_exit as *const ());
    set(&v.proc_args, rt_proc_args as *const ());
    set(&v.proc_get_full_env, rt_proc_args as *const ());
    set(&v.proc_getenv, rt_proc_getenv as *const ());

    set(&v.tls_create, rt_tls_create as *const ());
    set(&v.tls_set, rt_tls_set as *const ());
    set(&v.tls_get, rt_tls_get as *const ());
    set(&v.tls_destroy, rt_tls_destroy as *const ());

    set(&v.thread_spawn, rt_thread_spawn as *const ());
    set(&v.thread_sleep, rt_thread_sleep as *const ());
    set(&v.thread_yield, rt_thread_yield as *const ());
    set(&v.thread_set_name, rt_thread_set_name as *const ());
    set(&v.thread_join, rt_thread_join as *const ());

    set(&v.fs_write, rt_fs_write as *const ());
    set(&v.fs_flush, rt_fs_flush as *const ());
    set(&v.fs_is_terminal, rt_fs_is_terminal as *const ());

    set(&v.log_to_kernel, rt_log_to_kernel as *const ());
    set(&v.fill_random_bytes, rt_fill_random_bytes as *const ());
    set(&v.num_cpus, rt_num_cpus as *const ());

    // The main thread's thread-local block. Threads this runtime creates
    // get their own at THREAD_CREATE; nothing else on CuBit sets the thread
    // pointer in a Rust program.
    #[cfg(target_arch = "x86_64")]
    unsafe {
        let current: u64;
        asm!("rdfsbase {}", out(reg) current, options(nostack));
        if current == 0 {
            let block = new_tls_block();
            if block.is_null() {
                debug_write(b"cubit-rt: no thread-local block for the main thread\n");
                exit_process(101);
            }
            asm!("wrfsbase {}", in(reg) block as u64, options(nostack));
        }
    }
    #[cfg(target_arch = "aarch64")]
    unsafe {
        let current: u64;
        asm!("mrs {}, tpidr_el0", out(reg) current, options(nostack));
        if current == 0 {
            let block = new_tls_block();
            if block.is_null() {
                debug_write(b"cubit-rt: no thread-local block for the main thread\n");
                exit_process(101);
            }
            asm!("msr tpidr_el0, {}", in(reg) block as u64, options(nostack));
        }
    }
}
