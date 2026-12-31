// SPDX-License-Identifier: GPL-2.0
//! Stage 2 Bcachefs-in-Rust QEMU verification probe for CuBit.
//!
//! Exercises:
//! 1. Pure-Rust `logstore` ring publisher (`println!` -> `logstore.svc` -> serial).
//! 2. Pre-mount & live RSS measurement via `process-observer`.
//! 3. Concurrent `corosensei` kthread scheduling & timer sleep via `bcachefs_sched`.
//! 4. `CubitBlockBackend` over `filesystem.svc` IPC (`@nvme:1/bcachefs.img`) with
//!    a single reusable 64 KiB `CAP_MEMORY` loan (no whole-image RAM buffer).
//! 5. Real `OpenFs::open` on a host-formatted uncompressed bcachefs image,
//!    reading `/hello.txt`, creating & writing `/cubit-rw.txt` (>= 8 KiB),
//!    flushing journal + clean unmount, re-opening, and verifying exact bytes.

use core::ffi::c_void;
use core::sync::atomic::{AtomicU32, Ordering};
use std::sync::{Arc, Mutex};

use bcachefs_kernel::fs::OpenFs;
use bcachefs_kernel::opts::OptsGiven;
use bcachefs_kernel::os::bio::io_buf;
use bcachefs_kernel::os::blkdev::{self, CubitBlockBackend};
use bcachefs_kernel::os::checksum::{Checksum, Xxh64};
use bcachefs_kernel::posix::dev::dev_t;
use bcachefs_kernel::posix::inode::Owner;
use bcachefs_kernel::posix::inode_format::BCACHEFS_ROOT_INO;
use bcachefs_kernel::posix::inode_info::InodeInfo;
use bcachefs_kernel::posix::io::read_and_wait;
use bcachefs_kernel::posix::mode::{S_IFREG, umode_t};
use bcachefs_kernel::posix::namei::CreateFlags;
use bcachefs_kernel::snapshots::format::BCACHEFS_ROOT_SUBVOL;
use bcachefs_kernel::snapshots::subvolume::SubvolInum;
use bcachefs_kernel::util::alloc::Flags;
use bcachefs_kernel::util::errno::Errno;
use bcachefs_kernel::util::os_str::{OsStr, OsStrExt};

use cubit::startup::Table;
use cubit::{
    Endpoint, MappedMemory, Message, Process, RIGHT_READ, RIGHT_WRITE, SentHandle,
    process_observer,
};

include!(concat!(env!("CUBIT_BINDINGS_DIR"), "/bindings.rs"));

const PROCESS_NAME: &str = "com.cubit.bcachefs-spike";
const IMAGE_PATH: &[u8] = b"@nvme:1/bcachefs.img";
const EXPECTED_HELLO: &[u8] = b"Hello from CuBit bcachefs Stage 2!\n";
const RW_TEST_BYTES: usize = 12 * 1024; // 12 KiB (> 2 x 4 KiB blocks)

const OP_OPEN: u32 = 0x0001;
const OP_CLOSE: u32 = 0x0002;
const OP_FLUSH_FILE: u32 = 0x000C;
const OP_READ_AT: u32 = 0x000D;
const OP_WRITE_AT: u32 = 0x000E;

const REPLY_OK: u32 = 0xF000;
const REPLY_NO_SPACE: u32 = 0xF002;
const REPLY_READ_ONLY: u32 = 0xF003;
const REPLY_NOT_FOUND: u32 = 0xF00B;
const REPLY_DURABILITY_UNSUPPORTED: u32 = 0xF00D;
const REPLY_VOLUME_UNAVAILABLE: u32 = 0xF017;

const OPEN_READ_WRITE: u64 = 2;
const LOAN_PAGES: usize = 16;
const LOAN_BYTES: usize = LOAN_PAGES * 4096;

struct CubitFsBlockDevice {
    fs_ep: Endpoint,
    handle: u64,
    capacity: u64,
    loan: Mutex<MappedMemory>,
}

impl CubitFsBlockDevice {
    fn open(fs_ep: Endpoint, self_proc: &Process, path: &[u8]) -> Result<Self, &'static str> {
        let mut loan = MappedMemory::create(self_proc, LOAN_PAGES, true)
            .map_err(|_| "failed to allocate 64 KiB CAP_MEMORY loan")?;
        if path.len() > loan.byte_len() {
            return Err("image path exceeds loan buffer");
        }
        loan.as_mut_slice()[..path.len()].copy_from_slice(path);

        // Retry briefly while nvme.drv attaches @nvme:1 during Stage 1/2 boot.
        for attempt in 0..100 {
            let req = Message::new(OP_OPEN, 4, [0, path.len() as u64, OPEN_READ_WRITE, 0]);
            let sent = [SentHandle::copy_memory(loan.memory(), RIGHT_READ)];
            let (reply, mut rec) = fs_ep
                .call_with(req, &sent, 0)
                .map_err(|_| "OP_OPEN IPC call failed")?;
            let sent_taken = rec.sent_taken;
            rec.close_remaining();
            if !sent_taken {
                return Err("OP_OPEN capability loan was not accepted");
            }

            if reply.tag.label == REPLY_OK {
                let handle = reply.words[0];
                let capacity = reply.words[1];
                if handle == 0 || capacity == 0 {
                    return Err("OP_OPEN returned invalid handle or zero size");
                }
                return Ok(Self {
                    fs_ep,
                    handle,
                    capacity,
                    loan: Mutex::new(loan),
                });
            }

            if (reply.tag.label == REPLY_VOLUME_UNAVAILABLE || reply.tag.label == REPLY_NOT_FOUND)
                && attempt + 1 < 100
            {
                cubit::sleep_ms(50);
                continue;
            }

            println!(
                "bcachefs-spike: OP_OPEN failed with label={:#x} (attempt={})",
                reply.tag.label, attempt
            );
            return Err("OP_OPEN refused");
        }

        Err("OP_OPEN timed out waiting for @nvme:1")
    }

    fn map_reply_err(label: u32) -> Errno {
        match label {
            REPLY_READ_ONLY => Errno::EROFS,
            REPLY_NO_SPACE => Errno::ENOSPC,
            _ => Errno::EIO,
        }
    }
}

impl Drop for CubitFsBlockDevice {
    fn drop(&mut self) {
        let _ = self.flush();
        let _ = self
            .fs_ep
            .call(Message::new(OP_CLOSE, 1, [self.handle, 0, 0, 0]));
    }
}

impl CubitBlockBackend for CubitFsBlockDevice {
    fn capacity_bytes(&self) -> u64 {
        self.capacity
    }

    fn logical_block_size(&self) -> u32 {
        512
    }

    fn read_at(&self, offset: u64, buf: &mut [u8]) -> Result<usize, Errno> {
        let end = offset.checked_add(buf.len() as u64).ok_or(Errno::EIO)?;
        if end > self.capacity {
            return Err(Errno::EIO);
        }
        let loan = self.loan.lock().map_err(|_| Errno::EIO)?;
        let mut done = 0usize;
        while done < buf.len() {
            let chunk = (buf.len() - done).min(LOAN_BYTES);
            let req = Message::new(
                OP_READ_AT,
                4,
                [self.handle, 0, chunk as u64, offset + done as u64],
            );
            let sent = [SentHandle::copy_memory(loan.memory(), RIGHT_READ | RIGHT_WRITE)];
            let (reply, mut rec) = self.fs_ep.call_with(req, &sent, 0).map_err(|_| Errno::EIO)?;
            let taken = rec.sent_taken;
            rec.close_remaining();
            if !taken {
                return Err(Errno::EIO);
            }
            if reply.tag.label != REPLY_OK {
                return Err(Self::map_reply_err(reply.tag.label));
            }
            let n = usize::try_from(reply.words[0]).map_err(|_| Errno::EIO)?;
            if n == 0 || n > chunk {
                return Err(Errno::EIO);
            }
            buf[done..done + n].copy_from_slice(&loan.as_slice()[..n]);
            done += n;
        }
        Ok(done)
    }

    fn write_at(&self, offset: u64, buf: &[u8]) -> Result<usize, Errno> {
        let end = offset.checked_add(buf.len() as u64).ok_or(Errno::EIO)?;
        if end > self.capacity {
            return Err(Errno::EIO);
        }
        let mut loan = self.loan.lock().map_err(|_| Errno::EIO)?;
        let mut done = 0usize;
        while done < buf.len() {
            let chunk = (buf.len() - done).min(LOAN_BYTES);
            loan.as_mut_slice()[..chunk].copy_from_slice(&buf[done..done + chunk]);
            let req = Message::new(
                OP_WRITE_AT,
                4,
                [self.handle, 0, chunk as u64, offset + done as u64],
            );
            let sent = [SentHandle::copy_memory(loan.memory(), RIGHT_READ)];
            let (reply, mut rec) = self.fs_ep.call_with(req, &sent, 0).map_err(|_| Errno::EIO)?;
            let taken = rec.sent_taken;
            rec.close_remaining();
            if !taken {
                return Err(Errno::EIO);
            }
            if reply.tag.label != REPLY_OK {
                return Err(Self::map_reply_err(reply.tag.label));
            }
            let n = usize::try_from(reply.words[0]).map_err(|_| Errno::EIO)?;
            if n == 0 || n > chunk {
                return Err(Errno::EIO);
            }
            done += n;
        }
        Ok(done)
    }

    fn flush(&self) -> Result<(), Errno> {
        let reply = self
            .fs_ep
            .call(Message::new(OP_FLUSH_FILE, 1, [self.handle, 0, 0, 0]))
            .map_err(|_| Errno::EIO)?;
        if reply.tag.label == REPLY_OK || reply.tag.label == REPLY_DURABILITY_UNSUPPORTED {
            Ok(())
        } else {
            Err(Self::map_reply_err(reply.tag.label))
        }
    }
}

struct KthreadTestState {
    step: AtomicU32,
    completed: AtomicU32,
}

unsafe extern "C" fn kthread_worker_a(arg: *mut c_void) -> core::ffi::c_int {
    let st = unsafe { &*(arg as *const KthreadTestState) };
    while st.step.load(Ordering::Acquire) != 0 {
        bcachefs_sched::user::schedule();
    }
    st.step.store(1, Ordering::Release);
    bcachefs_sched::user::schedule();
    while st.step.load(Ordering::Acquire) != 2 {
        bcachefs_sched::user::schedule();
    }
    // Exercise timer sleep on corosensei kthread stack too.
    let timer_word = AtomicU32::new(0);
    let _ = bcachefs_sched::futex_wait(
        &timer_word,
        0,
        bcachefs_sched::Sleep::UNINTERRUPTIBLE.timeout(
            bcachefs_sched::time::Duration::from_millis(5),
            bcachefs_sched::time::Slack::Exact,
        ),
    );
    st.step.store(3, Ordering::Release);
    st.completed.fetch_add(1, Ordering::AcqRel);
    0
}

unsafe extern "C" fn kthread_worker_b(arg: *mut c_void) -> core::ffi::c_int {
    let st = unsafe { &*(arg as *const KthreadTestState) };
    while st.step.load(Ordering::Acquire) != 1 {
        bcachefs_sched::user::schedule();
    }
    st.step.store(2, Ordering::Release);
    bcachefs_sched::user::schedule();
    while st.step.load(Ordering::Acquire) != 3 {
        bcachefs_sched::user::schedule();
    }
    st.step.store(4, Ordering::Release);
    st.completed.fetch_add(1, Ordering::AcqRel);
    0
}

fn test_corosensei_kthreads() -> bool {
    let state = KthreadTestState {
        step: AtomicU32::new(0),
        completed: AtomicU32::new(0),
    };
    let arg = (&raw const state) as *mut c_void;

    let Some(ta) = bcachefs_sched::user::kthread_create(c"spike-a", kthread_worker_a, arg) else {
        println!("bcachefs-spike: failed to create kthread A");
        return false;
    };
    let Some(tb) = bcachefs_sched::user::kthread_create(c"spike-b", kthread_worker_b, arg) else {
        println!("bcachefs-spike: failed to create kthread B");
        unsafe { bcachefs_sched::user::kthread_stop(ta.as_ptr()) };
        return false;
    };

    unsafe {
        let pa = ta.as_ptr();
        let pb = tb.as_ptr();
        bcachefs_sched::user::get_task_struct(pa);
        bcachefs_sched::user::get_task_struct(pb);
        bcachefs_sched::user::wake_up_process(pa);
        bcachefs_sched::user::wake_up_process(pb);

        while state.completed.load(Ordering::Acquire) < 2 {
            bcachefs_sched::user::schedule();
        }

        bcachefs_sched::user::kthread_stop(pa);
        bcachefs_sched::user::kthread_stop(pb);
        bcachefs_sched::user::put_task_struct(pa);
        bcachefs_sched::user::put_task_struct(pb);
    }

    let final_step = state.step.load(Ordering::Acquire);
    let done = state.completed.load(Ordering::Acquire);
    let ok = final_step == 4 && done == 2;
    println!(
        "bcachefs-spike: corosensei kthreads = {} (step={}, completed={})",
        if ok { "PASS" } else { "FAIL" },
        final_step,
        done
    );
    ok
}

fn deterministic_payload(len: usize) -> Vec<u8> {
    let mut out = vec![0u8; len];
    for (i, b) in out.iter_mut().enumerate() {
        *b = ((i.wrapping_mul(131) ^ (i >> 8).wrapping_mul(17) ^ 0x5A) & 0xFF) as u8;
    }
    out
}

fn read_inode_all(inode: &InodeInfo) -> Result<Vec<u8>, &'static str> {
    let fs = inode.fs();
    let bi = inode.inode();
    let size = usize::try_from(bi.bi_size).map_err(|_| "file too large")?;
    if size == 0 {
        return Ok(Vec::new());
    }
    let block_bytes = fs.block_bytes() as usize;
    let aligned_len = size.next_multiple_of(block_bytes.max(512));
    let mut buf = vec![0u8; aligned_len];
    read_and_wait(fs, inode.inum(), 0, &bi, &mut buf).map_err(|_| "read_and_wait failed")?;
    buf.truncate(size);
    Ok(buf)
}

fn sample_rss(observer: Option<&Endpoint>, self_proc: &Process) -> Option<(u32, u64)> {
    let ep = observer?;
    process_observer::own_rss_frames(ep, self_proc, PROCESS_NAME)
}

fn main() {
    let _ = cubit::logstore::ensure_open();
    println!("bcachefs-spike: starting Stage 2 on CuBit");
    bcachefs_kernel::os::module::cubit_module_init();

    let table = Table::from_start().expect("startup table present");
    let self_proc = table.self_process().expect("self-process handle present");
    let fs_ep = startup::filesystem(&table).expect("filesystem endpoint present");
    let observer_ep = startup::process_observer(&table);

    let h = Xxh64::new(0).chain_update(b"").finalize();
    let xxh_ok = h == 0xef46_db37_51d8_e999;
    println!(
        "bcachefs-spike: xxh64 self-check = {} ({:#018x})",
        if xxh_ok { "PASS" } else { "FAIL" },
        h
    );

    if let Some((frames, bytes)) = sample_rss(observer_ep.as_ref(), &self_proc) {
        println!(
            "bcachefs-spike: pre_mount_rss_frames={} pre_mount_rss_kib={}",
            frames,
            bytes / 1024
        );
    }

    let backend = match CubitFsBlockDevice::open(fs_ep, &self_proc, IMAGE_PATH) {
        Ok(dev) => {
            println!(
                "bcachefs-spike: opened @nvme:1/bcachefs.img ({} MiB)",
                dev.capacity_bytes() >> 20
            );
            Arc::new(dev)
        }
        Err(e) => {
            println!("bcachefs-spike: failed to open @nvme:1/bcachefs.img: {e}");
            println!("BCACHEFS-SPIKE: FAIL");
            cubit::logstore::flush();
            cubit::exit(1);
        }
    };

    blkdev::register_device("bch0", backend);

    let root_inum = SubvolInum {
        subvol: BCACHEFS_ROOT_SUBVOL,
        inum: BCACHEFS_ROOT_INO as u64,
    };

    let fs_ok = bcachefs_sched::user::run_in_kthread(c"bch-stage2", || {
        let sched_ok = test_corosensei_kthreads();
        if !sched_ok {
            return false;
        }

        // 1. Mount host-formatted uncompressed bcachefs image.
        let mut opts = OptsGiven::default();
        let open_fs = match OpenFs::open([c"bch0"].into_iter(), &mut opts, None) {
            Ok(fs) => {
                println!("bcachefs-spike: OpenFs::open mounted bch0 PASS");
                fs
            }
            Err(e) => {
                println!("bcachefs-spike: OpenFs::open failed: {e}");
                return false;
            }
        };

        // 2. Lookup root inode and read /hello.txt via POSIX VFS APIs.
        let root = match InodeInfo::get(&open_fs, root_inum) {
            Ok(r) => r,
            Err(e) => {
                println!("bcachefs-spike: root inode lookup failed: {e}");
                return false;
            }
        };

        let hello_inode = match root.lookup(OsStr::from_bytes(b"hello.txt")) {
            Ok(i) => i,
            Err(e) => {
                println!("bcachefs-spike: lookup hello.txt failed: {e}");
                return false;
            }
        };

        let hello_bytes = match read_inode_all(&hello_inode) {
            Ok(b) => b,
            Err(e) => {
                println!("bcachefs-spike: read hello.txt failed: {e}");
                return false;
            }
        };

        if hello_bytes != EXPECTED_HELLO {
            println!(
                "bcachefs-spike: hello.txt mismatch (got {} bytes, expected {})",
                hello_bytes.len(),
                EXPECTED_HELLO.len()
            );
            return false;
        }
        println!(
            "bcachefs-spike: read /hello.txt ({} bytes) PASS",
            hello_bytes.len()
        );
        drop(hello_inode);

        // 3. Create /cubit-rw.txt, write >= 8 KiB payload, flush journal & unmount.
        let payload = deterministic_payload(RW_TEST_BYTES);
        let rw_inode = match root.create(
            Owner::ROOT,
            Some(OsStr::from_bytes(b"cubit-rw.txt")),
            S_IFREG | umode_t(0o644),
            dev_t::default(),
            None,
            SubvolInum::default(),
            CreateFlags::empty(),
            |_, _, _, _| Ok(()),
        ) {
            Ok(i) => i,
            Err(e) => {
                println!("bcachefs-spike: create cubit-rw.txt failed: {e}");
                return false;
            }
        };

        let block_bytes = open_fs.block_bytes() as usize;
        let aligned_len = payload.len().next_multiple_of(block_bytes.max(512));
        let mut wbuf = match io_buf(aligned_len, Flags::empty()) {
            Ok(b) => b,
            Err(e) => {
                println!("bcachefs-spike: io_buf allocation failed: {e}");
                return false;
            }
        };
        wbuf[..payload.len()].copy_from_slice(&payload);

        if let Err(e) = rw_inode.write_buf(0, wbuf, payload.len() as u64) {
            println!("bcachefs-spike: write_buf cubit-rw.txt failed: {e}");
            return false;
        }
        let mut flushed_seq = 0u64;
        if let Err(e) = rw_inode.flush_journal(&mut flushed_seq) {
            println!("bcachefs-spike: flush_journal failed: {e}");
            return false;
        }
        println!(
            "bcachefs-spike: write+flush /cubit-rw.txt ({} bytes, seq={}) PASS",
            payload.len(),
            flushed_seq
        );

        drop(rw_inode);
        drop(root);
        if let Err(e) = open_fs.exit() {
            println!("bcachefs-spike: OpenFs::exit failed: {e}");
            return false;
        }

        // 4. Re-open with a fresh OpenFs::open and verify /cubit-rw.txt persists byte-for-byte.
        let mut opts2 = OptsGiven::default();
        let open_fs2 = match OpenFs::open([c"bch0"].into_iter(), &mut opts2, None) {
            Ok(fs) => fs,
            Err(e) => {
                println!("bcachefs-spike: reopen OpenFs::open failed: {e}");
                return false;
            }
        };

        let root2 = match InodeInfo::get(&open_fs2, root_inum) {
            Ok(r) => r,
            Err(e) => {
                println!("bcachefs-spike: reopen root inode failed: {e}");
                return false;
            }
        };

        let rw_inode2 = match root2.lookup(OsStr::from_bytes(b"cubit-rw.txt")) {
            Ok(i) => i,
            Err(e) => {
                println!("bcachefs-spike: reopen lookup cubit-rw.txt failed: {e}");
                return false;
            }
        };

        let readback = match read_inode_all(&rw_inode2) {
            Ok(b) => b,
            Err(e) => {
                println!("bcachefs-spike: reopen read cubit-rw.txt failed: {e}");
                return false;
            }
        };

        if readback != payload {
            println!(
                "bcachefs-spike: cubit-rw.txt readback mismatch (got {} bytes, expected {})",
                readback.len(),
                payload.len()
            );
            return false;
        }
        println!(
            "bcachefs-spike: reopen+readback /cubit-rw.txt ({} bytes) PASS",
            readback.len()
        );

        // 5. Measure live RSS while bcachefs is mounted and active.
        if let Some((frames, bytes)) = sample_rss(observer_ep.as_ref(), &self_proc) {
            println!(
                "bcachefs-spike: live_rss_frames={} live_rss_bytes={} live_rss_kib={}",
                frames,
                bytes,
                bytes / 1024
            );
        } else {
            println!("bcachefs-spike: process-observer unavailable");
            return false;
        }

        drop(rw_inode2);
        drop(root2);
        if let Err(e) = open_fs2.exit() {
            println!("bcachefs-spike: second OpenFs::exit failed: {e}");
            return false;
        }
        true
    });

    blkdev::unregister_device("bch0");

    if xxh_ok && fs_ok {
        println!("BCACHEFS-SPIKE: PASS");
        cubit::logstore::flush();
    } else {
        println!("BCACHEFS-SPIKE: FAIL");
        cubit::logstore::flush();
        cubit::exit(1);
    }
}
