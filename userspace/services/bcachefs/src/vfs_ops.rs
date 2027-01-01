// SPDX-License-Identifier: GPL-2.0-only
//! Bcachefs `VfsBackendHandler` bridging `CuBit.Volume_Backend_Protocol` to
//! `bcachefs-kernel` userspace POSIX/VFS APIs over `BlockRingClient`.

use std::collections::BTreeMap;
use std::ffi::CString;
use std::sync::atomic::{AtomicU32, AtomicUsize, Ordering};
use std::sync::{Arc, RwLock};

use bcachefs_kernel::errcode::BchError;
use bcachefs_kernel::fs::{FsFlag, OpenFs};
use bcachefs_kernel::opts::OptsGiven;
use bcachefs_kernel::os::bio::io_buf;
use bcachefs_kernel::os::blkdev::{self, CubitBlockBackend};
use bcachefs_kernel::os::iattr::{ATTR_CTIME, ATTR_MTIME, ATTR_SIZE};
use bcachefs_kernel::posix::dev::dev_t;
use bcachefs_kernel::posix::dirent::{self, DirEmit};
use bcachefs_kernel::posix::dirent_format::DType;
use bcachefs_kernel::posix::inode::Owner;
use bcachefs_kernel::posix::inode_format::BCACHEFS_ROOT_INO;
use bcachefs_kernel::posix::inode_info::{InodeInfo, Vfs};
use bcachefs_kernel::posix::io::read_and_wait;
use bcachefs_kernel::posix::mode::{S_IFREG, umode_t};
use bcachefs_kernel::posix::namei::CreateFlags;
use bcachefs_kernel::posix::str_hash;
use bcachefs_kernel::sb::io::{BCACHE_MAGIC, BCHFS_MAGIC};
use bcachefs_kernel::snapshots::format::BCACHEFS_ROOT_SUBVOL;
use bcachefs_kernel::snapshots::subvolume::SubvolInum;
use bcachefs_kernel::util::alloc::Flags;
use bcachefs_kernel::util::errno::Errno;
use bcachefs_kernel::util::os_str::{OsStr, OsStrExt};

use cubit::Process;
use cubit_block_ring::{
    BACKEND_BCACHEFS, BackendDirEntry, BlockError, BlockRingClient, DEFAULT_DATA_PAGES,
    FLAG_DURABLE_FLUSH, FLAG_JOURNALED, FLAG_READ_ONLY, FlushMode, MAX_DIR_NAME_BYTES,
    MountReply, MountRequest, OBJECT_KIND_DIRECTORY, OBJECT_KIND_REGULAR, OBJECT_KIND_SYMLINK,
    OBJECT_KIND_UNKNOWN, ObjectAttrRecord, REPLY_ACCESS_DENIED, REPLY_ALREADY_EXISTS, REPLY_ERR,
    REPLY_IO_ERROR, REPLY_MALFORMED_FILESYSTEM, REPLY_NO_SPACE, REPLY_NOT_FOUND,
    REPLY_OUT_OF_RANGE, REPLY_READ_ONLY, REPLY_UNSUPPORTED_FS, REPLY_WRONG_OBJECT_TYPE,
    ReadDirReply, RebindRequest, VfsBackendHandler, VolumeStatRecord, WriteReply,
};

fn map_block_err(err: BlockError) -> Errno {
    match err {
        BlockError::ReadOnly => Errno::EROFS,
        BlockError::OutOfRange => Errno::EINVAL,
        _ => Errno::EIO,
    }
}

fn map_bch_err(err: &BchError) -> u32 {
    if err.matches(Errno::ENOENT) {
        REPLY_NOT_FOUND
    } else if err.matches(Errno::EEXIST) {
        REPLY_ALREADY_EXISTS
    } else if err.matches(Errno::ENOTDIR) || err.matches(Errno::EISDIR) {
        REPLY_WRONG_OBJECT_TYPE
    } else if err.matches(Errno::EROFS) {
        REPLY_READ_ONLY
    } else if err.matches(Errno::ENOSPC) {
        REPLY_NO_SPACE
    } else if err.matches(Errno::EACCES) || err.matches(Errno::EPERM) {
        REPLY_ACCESS_DENIED
    } else if err.matches(Errno::EINVAL) {
        REPLY_OUT_OF_RANGE
    } else if err.matches(Errno::EIO) {
        REPLY_IO_ERROR
    } else {
        REPLY_ERR
    }
}

/// Thread-safe `CubitBlockBackend` wrapping a swappable `BlockRingClient` so
/// `Op_Rebind` can swap the backing block driver endpoint without invalidating
/// `OpenFs` or `Mount_ID`.
struct RingBlockDevice {
    ring: RwLock<Arc<BlockRingClient>>,
}

impl RingBlockDevice {
    fn new(ring: BlockRingClient) -> Self {
        Self {
            ring: RwLock::new(Arc::new(ring)),
        }
    }

    fn current_ring(&self) -> Arc<BlockRingClient> {
        Arc::clone(&*self.ring.read().expect("ring lock poisoned"))
    }

    fn swap_ring(&self, new_ring: BlockRingClient) -> Arc<BlockRingClient> {
        let mut guard = self.ring.write().expect("ring lock poisoned");
        core::mem::replace(&mut *guard, Arc::new(new_ring))
    }
}

impl CubitBlockBackend for RingBlockDevice {
    fn capacity_bytes(&self) -> u64 {
        self.current_ring().capacity_bytes()
    }

    fn logical_block_size(&self) -> u32 {
        self.current_ring().logical_block_size()
    }

    fn read_at(&self, offset: u64, buf: &mut [u8]) -> Result<usize, Errno> {
        self.current_ring().read_at(offset, buf).map_err(map_block_err)
    }

    fn write_at(&self, offset: u64, buf: &[u8]) -> Result<usize, Errno> {
        self.current_ring()
            .write_at(offset, buf)
            .map_err(map_block_err)
    }

    fn flush(&self) -> Result<(), Errno> {
        self.current_ring().flush().map_err(map_block_err)
    }
}

/// Check sectors 7 (`SbLayout` at 3584) and 8 (`Sb` at 4096) for bcachefs magic
/// before handing the device to `OpenFs::open`, so ext2/FAT32 volumes fail
/// immediately with `REPLY_UNSUPPORTED_FS` (`0xF019`).
fn probe_bcachefs_superblock(ring: &BlockRingClient) -> Result<bool, BlockError> {
    const PROBE_OFFSET: u64 = 7 * 512;
    const PROBE_LEN: usize = 1024;
    if ring.capacity_bytes() < PROBE_OFFSET + PROBE_LEN as u64 {
        return Ok(false);
    }
    let mut probe = [0u8; PROBE_LEN];
    let n = ring.read_at(PROBE_OFFSET, &mut probe)?;
    if n < PROBE_LEN {
        return Ok(false);
    }
    let layout_magic = &probe[0..16];
    let sb_magic = &probe[512 + 24..512 + 40];
    Ok(layout_magic == BCHFS_MAGIC
        || layout_magic == BCACHE_MAGIC
        || sb_magic == BCHFS_MAGIC
        || sb_magic == BCACHE_MAGIC)
}

fn kind_from_mode(mode: umode_t) -> u32 {
    if mode.is_dir() {
        OBJECT_KIND_DIRECTORY
    } else if mode.is_lnk() {
        OBJECT_KIND_SYMLINK
    } else if mode.is_reg() {
        OBJECT_KIND_REGULAR
    } else {
        OBJECT_KIND_UNKNOWN
    }
}

fn kind_from_dtype(d: DType) -> u8 {
    match d {
        DType::dir | DType::subvol => OBJECT_KIND_DIRECTORY as u8,
        DType::lnk => OBJECT_KIND_SYMLINK as u8,
        DType::reg => OBJECT_KIND_REGULAR as u8,
        _ => OBJECT_KIND_UNKNOWN as u8,
    }
}

fn inode_to_attr(inode: &InodeInfo) -> ObjectAttrRecord {
    let fs = inode.fs();
    let bi = inode.inode();
    let size_bytes = if bi.bi_mode.is_dir() {
        0
    } else {
        inode.v.size().max(bi.bi_size)
    };
    let modified_sec = fs.time_to_timespec(bi.bi_mtime as i64).tv_sec.max(0) as u64;
    let changed_sec = fs.time_to_timespec(bi.bi_ctime as i64).tv_sec.max(0) as u64;
    let accessed_sec = fs.time_to_timespec(bi.bi_atime as i64).tv_sec.max(0) as u64;
    ObjectAttrRecord {
        object_id: inode.inum().inum,
        size_bytes,
        modified_sec,
        changed_sec,
        accessed_sec,
        generation: bi.bi_generation,
        mode: u32::from(bi.bi_mode.0),
        nlink: bi.nlink(),
        uid: bi.bi_uid,
        gid: bi.bi_gid,
        object_flags: 0,
        kind: kind_from_mode(bi.bi_mode),
        reserved: 0,
    }
}

fn valid_component(name: &[u8]) -> bool {
    !name.is_empty()
        && name.len() <= MAX_DIR_NAME_BYTES
        && name != b"."
        && name != b".."
        && !name.iter().any(|&b| b == 0 || b == b'/')
}

struct MountedVolume {
    dev_name: String,
    backend: Arc<RingBlockDevice>,
    open_fs: OpenFs,
    window_first_block: u64,
    window_blocks: u64,
    transfer_pages: usize,
    read_only: bool,
    durable_flush: bool,
    subvols: BTreeMap<u64, u32>,
}

// SAFETY: `MountedVolume` is owned exclusively by `BcachefsVfsState` in the
// single-threaded IPC server loop, and `OpenFs` is thread-safe across `run_in_kthread`.
unsafe impl Send for MountedVolume {}

impl MountedVolume {
    fn subvol_for(&self, object_id: u64) -> SubvolInum {
        let subvol = self
            .subvols
            .get(&object_id)
            .copied()
            .unwrap_or(BCACHEFS_ROOT_SUBVOL);
        SubvolInum {
            subvol,
            inum: object_id,
        }
    }

    fn record_subvol(&mut self, inum: SubvolInum) {
        if inum.subvol != BCACHEFS_ROOT_SUBVOL {
            self.subvols.insert(inum.inum, inum.subvol);
        }
    }

    fn mount_flags(&self) -> u32 {
        (if self.read_only { FLAG_READ_ONLY } else { 0 })
            | FLAG_JOURNALED
            | (if self.durable_flush {
                FLAG_DURABLE_FLUSH
            } else {
                0
            })
    }
}

struct CollectedEntry {
    inum: SubvolInum,
    next_cursor: u64,
    kind: u8,
    name: Vec<u8>,
}

struct BatchEmitter {
    pos: u64,
    subvol: u32,
    max_entries: usize,
    entries: Vec<CollectedEntry>,
    truncated: bool,
}

impl DirEmit for BatchEmitter {
    fn pos(&self) -> u64 {
        self.pos
    }

    fn set_pos(&mut self, pos: u64) {
        self.pos = pos;
    }

    fn emit(&mut self, name: &[u8], pos: u64, ino: u64, d_type: DType) -> bool {
        if self.entries.len() >= self.max_entries {
            self.truncated = true;
            return false;
        }
        if !valid_component(name) {
            return true;
        }
        self.entries.push(CollectedEntry {
            inum: SubvolInum {
                subvol: self.subvol,
                inum: ino,
            },
            next_cursor: pos.saturating_add(1),
            kind: kind_from_dtype(d_type),
            name: name.to_vec(),
        });
        true
    }
}

const WORKER_IDLE: u32 = 0;
const WORKER_PENDING: u32 = 1;
const WORKER_STOP: u32 = 2;

struct WorkerChannel {
    state: AtomicU32,
    task_fn: AtomicUsize,
    task_data: AtomicUsize,
}

/// Persistent single-kthread executor bridge with a pre-allocated 256 KiB
/// coroutine stack. Eliminates per-RPC kthread spawn, 256 KiB stack
/// allocation, and RCU teardown overhead.
struct KthreadWorker {
    ch: Arc<WorkerChannel>,
    handle: Option<std::thread::JoinHandle<()>>,
}

impl KthreadWorker {
    fn new() -> Self {
        let ch = Arc::new(WorkerChannel {
            state: AtomicU32::new(WORKER_IDLE),
            task_fn: AtomicUsize::new(0),
            task_data: AtomicUsize::new(0),
        });
        let worker_ch = Arc::clone(&ch);
        let handle = std::thread::spawn(move || {
            bcachefs_sched::user::run_in_kthread(c"bch-vfs-worker", move || loop {
                let mut s = worker_ch.state.load(Ordering::Acquire);
                if s == WORKER_IDLE {
                    for _ in 0..256 {
                        core::hint::spin_loop();
                        s = worker_ch.state.load(Ordering::Acquire);
                        if s != WORKER_IDLE {
                            break;
                        }
                    }
                }
                while s == WORKER_IDLE {
                    let _ = bcachefs_sched::futex_wait(
                        &worker_ch.state,
                        WORKER_IDLE,
                        bcachefs_sched::Sleep::UNINTERRUPTIBLE,
                    );
                    s = worker_ch.state.load(Ordering::Acquire);
                }
                if s == WORKER_STOP {
                    break;
                }
                // SAFETY: main thread stored a valid function pointer and job
                // pointer before transitioning `state` to `WORKER_PENDING` with
                // `Release`, and waits until `WORKER_IDLE` before returning.
                unsafe {
                    let func: unsafe fn(*mut u8) =
                        core::mem::transmute(worker_ch.task_fn.load(Ordering::Relaxed));
                    let data = worker_ch.task_data.load(Ordering::Relaxed) as *mut u8;
                    func(data);
                }
                worker_ch.state.store(WORKER_IDLE, Ordering::Release);
                bcachefs_sched::user::cubit_futex_wake(&worker_ch.state, 1);
            });
        });
        Self {
            ch,
            handle: Some(handle),
        }
    }

    fn run<F: FnOnce() -> R + Send, R: Send>(&mut self, f: F) -> R {
        struct Job<F, R> {
            f: Option<F>,
            ret: Option<R>,
        }
        unsafe fn tramp<F: FnOnce() -> R, R>(ptr: *mut u8) {
            let j = unsafe { &mut *(ptr as *mut Job<F, R>) };
            let func = j.f.take().expect("worker job closure");
            j.ret = Some(func());
        }

        let mut job = Job {
            f: Some(f),
            ret: None,
        };
        let ch = &self.ch;
        ch.task_fn
            .store(tramp::<F, R> as *const () as usize, Ordering::Relaxed);
        ch.task_data
            .store((&raw mut job) as usize, Ordering::Relaxed);
        ch.state.store(WORKER_PENDING, Ordering::Release);
        bcachefs_sched::futex_wake(&raw const ch.state, 1);

        let mut spins = 0usize;
        loop {
            if ch.state.load(Ordering::Acquire) == WORKER_IDLE {
                return job.ret.take().expect("worker job result");
            }
            if spins < 2048 {
                spins += 1;
                core::hint::spin_loop();
            } else {
                bcachefs_sched::user::cubit_futex_wait(&ch.state, WORKER_PENDING, None);
                spins = 0;
            }
        }
    }
}

impl Drop for KthreadWorker {
    fn drop(&mut self) {
        self.ch.state.store(WORKER_STOP, Ordering::Release);
        bcachefs_sched::futex_wake(&raw const self.ch.state, 1);
        if let Some(h) = self.handle.take() {
            let _ = h.join();
        }
    }
}

pub struct BcachefsVfsState {
    self_proc: Process,
    worker: KthreadWorker,
    next_mount_id: u64,
    mounts: BTreeMap<u64, MountedVolume>,
}

impl BcachefsVfsState {
    pub fn new(self_proc: Process) -> Self {
        Self {
            self_proc,
            worker: KthreadWorker::new(),
            next_mount_id: 1,
            mounts: BTreeMap::new(),
        }
    }

    fn get_mount(&mut self, mount_id: u64) -> Result<&mut MountedVolume, u32> {
        self.mounts.get_mut(&mount_id).ok_or(REPLY_ERR)
    }
}

impl VfsBackendHandler for BcachefsVfsState {
    fn mount(&mut self, req: MountRequest) -> Result<MountReply, u32> {
        let transfer_pages = usize::try_from(req.transfer_pages)
            .unwrap_or(DEFAULT_DATA_PAGES)
            .max(DEFAULT_DATA_PAGES);
        let ring = BlockRingClient::open(
            req.block_endpoint,
            &self.self_proc,
            req.window_first_block,
            req.window_blocks,
            transfer_pages,
        )
        .map_err(|e| match e {
            BlockError::NoDevice | BlockError::OutOfRange => REPLY_ERR,
            _ => REPLY_IO_ERROR,
        })?;

        match probe_bcachefs_superblock(&ring) {
            Ok(true) => {}
            Ok(false) => {
                ring.close();
                return Err(REPLY_UNSUPPORTED_FS);
            }
            Err(_) => {
                ring.close();
                return Err(REPLY_IO_ERROR);
            }
        }

        let desc = ring.description();
        let read_only = desc.is_read_only();
        let durable_flush = desc.can_persist();
        let window_first_block = ring.window_first_block();
        let window_blocks = ring.window_blocks();

        let mount_id = self.next_mount_id;
        self.next_mount_id = self.next_mount_id.wrapping_add(1).max(1);
        let dev_name = format!("bch-m{mount_id}");
        let dev_cname = CString::new(dev_name.as_str()).map_err(|_| REPLY_ERR)?;
        let backend = Arc::new(RingBlockDevice::new(ring));
        let backend_dyn: Arc<dyn CubitBlockBackend> = backend.clone();
        blkdev::register_device(dev_name.clone(), backend_dyn);

        let open_res = self.worker.run(|| {
            let mut opts = OptsGiven::default();
            if read_only {
                opts.read_only = Some(true);
            }
            OpenFs::open([dev_cname.as_c_str()].into_iter(), &mut opts, None)
        });

        let open_fs = match open_res {
            Ok(fs) => fs,
            Err(e) => {
                blkdev::unregister_device(&dev_name);
                backend.current_ring().close();
                if e.matches(bcachefs_kernel::errcode::Errcode::invalid_sb_magic) {
                    return Err(REPLY_UNSUPPORTED_FS);
                }
                return Err(if e.matches(Errno::EIO) {
                    REPLY_IO_ERROR
                } else {
                    REPLY_MALFORMED_FILESYSTEM
                });
            }
        };

        let block_size = u32::try_from(open_fs.block_bytes()).unwrap_or(4096);
        let mounted_ro = read_only || !open_fs.flags.get(FsFlag::rw);
        let mut subvols = BTreeMap::new();
        subvols.insert(BCACHEFS_ROOT_INO as u64, BCACHEFS_ROOT_SUBVOL);

        let vol = MountedVolume {
            dev_name,
            backend,
            open_fs,
            window_first_block,
            window_blocks,
            transfer_pages,
            read_only: mounted_ro,
            durable_flush,
            subvols,
        };
        let flags = vol.mount_flags();
        self.mounts.insert(mount_id, vol);

        Ok(MountReply {
            mount_id,
            root_object_id: BCACHEFS_ROOT_INO as u64,
            backend_kind: BACKEND_BCACHEFS,
            flags,
            block_size,
            feature_bits: 0,
        })
    }

    fn flush_volume(&mut self, mount_id: u64, mode: FlushMode) -> Result<bool, u32> {
        match mode {
            FlushMode::Flush | FlushMode::DetachClean => {
                let vol = self.mounts.get_mut(&mount_id).ok_or(REPLY_ERR)?;
                let fs_ptr = &*vol.open_fs as *const bcachefs_kernel::fs::Fs as usize;
                let backend = vol.backend.clone();
                let res = self.worker.run(move || {
                    // SAFETY: `vol.open_fs` remains alive for the synchronous kthread call.
                    let fs = unsafe { &*(fs_ptr as *const bcachefs_kernel::fs::Fs) };
                    if fs.flags.get(FsFlag::rw) {
                        fs.journal.flush()?;
                    }
                    Ok::<(), BchError>(())
                });
                res.map_err(|e| map_bch_err(&e))?;
                backend.flush().map_err(|e| match e {
                    Errno::EROFS => REPLY_READ_ONLY,
                    _ => REPLY_IO_ERROR,
                })?;
                if matches!(mode, FlushMode::DetachClean) {
                    vol.read_only = true;
                }
                Ok(false)
            }
            FlushMode::Retire => {
                let vol = self.mounts.remove(&mount_id).ok_or(REPLY_ERR)?;
                let dev_name = vol.dev_name;
                let backend = vol.backend;
                let open_fs = vol.open_fs;
                let res = self.worker.run(move || {
                    if open_fs.flags.get(FsFlag::rw) {
                        let _ = open_fs.journal.flush();
                    }
                    open_fs.exit()
                });
                blkdev::unregister_device(&dev_name);
                backend.current_ring().close();
                res.map_err(|e| map_bch_err(&e))?;
                Ok(false)
            }
        }
    }

    fn rebind(&mut self, req: RebindRequest) -> Result<(), u32> {
        let self_proc = self.self_proc;
        let vol = self.mounts.get_mut(&req.mount_id).ok_or(REPLY_ERR)?;
        let fs_ptr = &*vol.open_fs as *const bcachefs_kernel::fs::Fs as usize;
        let old_backend = vol.backend.clone();

        let _ = self.worker.run(move || {
            // SAFETY: `vol.open_fs` remains alive for the synchronous kthread call.
            let fs = unsafe { &*(fs_ptr as *const bcachefs_kernel::fs::Fs) };
            if fs.flags.get(FsFlag::rw) {
                let _ = fs.journal.flush();
            }
        });
        let _ = old_backend.flush();

        let new_ring = BlockRingClient::open(
            req.block_endpoint,
            &self_proc,
            vol.window_first_block,
            vol.window_blocks,
            vol.transfer_pages,
        )
        .map_err(|_| REPLY_IO_ERROR)?;

        let old_ring = vol.backend.swap_ring(new_ring);
        old_ring.close();
        Ok(())
    }

    fn stat_volume(&mut self, mount_id: u64) -> Result<VolumeStatRecord, u32> {
        let vol = self.get_mount(mount_id)?;
        let flags = vol.mount_flags();
        let fs_ptr = &*vol.open_fs as *const bcachefs_kernel::fs::Fs as usize;
        let root_inum = SubvolInum {
            subvol: BCACHEFS_ROOT_SUBVOL,
            inum: BCACHEFS_ROOT_INO as u64,
        };

        self.worker.run(move || {
            // SAFETY: `vol.open_fs` remains alive for the synchronous kthread call.
            let fs = unsafe { &*(fs_ptr as *const bcachefs_kernel::fs::Fs) };
            let root = InodeInfo::get(fs, root_inum).map_err(|e| map_bch_err(&e))?;
            let s = fs.statfs(&root.io_opts());
            let dirty_flag = u32::from(fs.flags.get(FsFlag::sb_dirty));
            Ok(VolumeStatRecord {
                backend_kind: BACKEND_BCACHEFS,
                flags,
                block_size: u32::try_from(s.bsize).unwrap_or(4096),
                dirty_flag,
                total_blocks: s.blocks,
                free_blocks: s.bfree,
                releasing_blocks: 0,
                total_inodes: s.files,
                free_inodes: s.ffree,
                reserved: 0,
            })
        })
    }

    fn lookup_path(&mut self, mount_id: u64, rel_path: &[u8]) -> Result<ObjectAttrRecord, u32> {
        if rel_path.iter().any(|&b| b == 0) {
            return Err(REPLY_ACCESS_DENIED);
        }
        let vol = self.mounts.get_mut(&mount_id).ok_or(REPLY_ERR)?;
        let fs_ptr = &*vol.open_fs as *const bcachefs_kernel::fs::Fs as usize;
        let path_vec = rel_path.to_vec();

        let (found_inum, attr) = self.worker.run(move || {
                // SAFETY: `vol.open_fs` remains alive for the synchronous kthread call.
                let fs = unsafe { &*(fs_ptr as *const bcachefs_kernel::fs::Fs) };
                let mut cur = InodeInfo::get(
                    fs,
                    SubvolInum {
                        subvol: BCACHEFS_ROOT_SUBVOL,
                        inum: BCACHEFS_ROOT_INO as u64,
                    },
                )
                .map_err(|e| map_bch_err(&e))?;

                for raw_comp in path_vec.split(|&b| b == b'/') {
                    if raw_comp.is_empty() {
                        continue;
                    }
                    if !valid_component(raw_comp) {
                        return Err(REPLY_ACCESS_DENIED);
                    }
                    if !cur.inode().is_dir() {
                        return Err(REPLY_NOT_FOUND);
                    }
                    cur = cur
                        .lookup(OsStr::from_bytes(raw_comp))
                        .map_err(|e| map_bch_err(&e))?;
                }
                Ok((cur.inum(), inode_to_attr(&cur)))
            })?;

        vol.record_subvol(found_inum);
        Ok(attr)
    }

    fn lookup_child(
        &mut self,
        mount_id: u64,
        dir_object_id: u64,
        name: &[u8],
    ) -> Result<ObjectAttrRecord, u32> {
        if !valid_component(name) {
            return Err(REPLY_ACCESS_DENIED);
        }
        let vol = self.mounts.get_mut(&mount_id).ok_or(REPLY_ERR)?;
        let dir_inum = vol.subvol_for(dir_object_id);
        let fs_ptr = &*vol.open_fs as *const bcachefs_kernel::fs::Fs as usize;
        let name_vec = name.to_vec();

        let (found_inum, attr) = self.worker.run(move || {
                // SAFETY: `vol.open_fs` remains alive for the synchronous kthread call.
                let fs = unsafe { &*(fs_ptr as *const bcachefs_kernel::fs::Fs) };
                let dir = InodeInfo::get(fs, dir_inum).map_err(|e| map_bch_err(&e))?;
                if !dir.inode().is_dir() {
                    return Err(REPLY_WRONG_OBJECT_TYPE);
                }
                let child = dir
                    .lookup(OsStr::from_bytes(&name_vec))
                    .map_err(|e| map_bch_err(&e))?;
                Ok((child.inum(), inode_to_attr(&child)))
            })?;

        vol.record_subvol(found_inum);
        Ok(attr)
    }

    fn stat_object(&mut self, mount_id: u64, object_id: u64) -> Result<ObjectAttrRecord, u32> {
        let vol = self.get_mount(mount_id)?;
        let inum = vol.subvol_for(object_id);
        let fs_ptr = &*vol.open_fs as *const bcachefs_kernel::fs::Fs as usize;

        self.worker.run(move || {
            // SAFETY: `vol.open_fs` remains alive for the synchronous kthread call.
            let fs = unsafe { &*(fs_ptr as *const bcachefs_kernel::fs::Fs) };
            let inode = InodeInfo::get(fs, inum).map_err(|e| map_bch_err(&e))?;
            Ok(inode_to_attr(&inode))
        })
    }

    fn read_dir(
        &mut self,
        mount_id: u64,
        dir_object_id: u64,
        cursor: u64,
        want_stat: bool,
        out: &mut [BackendDirEntry],
    ) -> Result<ReadDirReply, u32> {
        let vol = self.mounts.get_mut(&mount_id).ok_or(REPLY_ERR)?;
        let dir_inum = vol.subvol_for(dir_object_id);
        let fs_ptr = &*vol.open_fs as *const bcachefs_kernel::fs::Fs as usize;
        let max_entries = out.len();

        let (collected, next_cursor, at_end) = self.worker.run(move || {
                // SAFETY: `vol.open_fs` remains alive for the synchronous kthread call.
                let fs = unsafe { &*(fs_ptr as *const bcachefs_kernel::fs::Fs) };
                let dir = InodeInfo::get(fs, dir_inum).map_err(|e| map_bch_err(&e))?;
                let bi = dir.inode();
                if !bi.is_dir() {
                    return Err(REPLY_WRONG_OBJECT_TYPE);
                }
                let mut hash_info = str_hash::hash_info_init(fs, &bi).map_err(|e| map_bch_err(&e))?;
                let mut emitter = BatchEmitter {
                    pos: cursor,
                    subvol: dir_inum.subvol,
                    max_entries,
                    entries: Vec::new(),
                    truncated: false,
                };
                dirent::readdir(fs, dir_inum, &mut hash_info, &mut emitter)
                    .map_err(|e| map_bch_err(&e))?;

                let mut attrs = Vec::with_capacity(emitter.entries.len());
                for item in &emitter.entries {
                    let stat = if want_stat {
                        InodeInfo::get(fs, item.inum).ok().map(|i| inode_to_attr(&i))
                    } else {
                        None
                    };
                    attrs.push(stat);
                }
                let entries_with_stats: Vec<(CollectedEntry, Option<ObjectAttrRecord>)> =
                    emitter.entries.into_iter().zip(attrs).collect();
                Ok((entries_with_stats, emitter.pos, !emitter.truncated))
            })?;

        let count = collected.len().min(out.len());
        for (i, (item, stat)) in collected.into_iter().take(count).enumerate() {
            vol.record_subvol(item.inum);
            let mut entry = BackendDirEntry {
                object_id: item.inum.inum,
                next_cursor: item.next_cursor,
                kind: item.kind,
                ..Default::default()
            };
            let _ = entry.set_name(&item.name);
            if let Some(a) = stat {
                entry.size_bytes = a.size_bytes;
                entry.modified_sec = a.modified_sec;
                entry.changed_sec = a.changed_sec;
                entry.accessed_sec = a.accessed_sec;
                entry.mode = a.mode;
                entry.nlink = a.nlink;
                entry.uid = a.uid;
                entry.gid = a.gid;
                entry.has_stat = 1;
            }
            out[i] = entry;
        }

        Ok(ReadDirReply {
            entry_count: count as u64,
            next_cursor,
            at_end,
        })
    }

    fn read_data(
        &mut self,
        mount_id: u64,
        object_id: u64,
        offset: u64,
        buf: &mut [u8],
    ) -> Result<u64, u32> {
        if buf.is_empty() {
            return Ok(0);
        }
        let vol = self.get_mount(mount_id)?;
        let inum = vol.subvol_for(object_id);
        let fs_ptr = &*vol.open_fs as *const bcachefs_kernel::fs::Fs as usize;
        let dst_ptr = buf.as_mut_ptr() as usize;
        let req_len = buf.len();

        self.worker.run(move || {
            // SAFETY: `vol.open_fs` and `buf` remain alive for the synchronous kthread call.
            let fs = unsafe { &*(fs_ptr as *const bcachefs_kernel::fs::Fs) };
            let dst = unsafe { core::slice::from_raw_parts_mut(dst_ptr as *mut u8, req_len) };
            let inode = InodeInfo::get(fs, inum).map_err(|e| map_bch_err(&e))?;
            let bi = inode.inode();
            if bi.is_dir() {
                return Err(REPLY_WRONG_OBJECT_TYPE);
            }
            let file_size = inode.v.size().max(bi.bi_size);
            if offset >= file_size {
                return Ok(0);
            }
            let to_read = usize::try_from((file_size - offset).min(req_len as u64))
                .map_err(|_| REPLY_OUT_OF_RANGE)?;
            if to_read == 0 {
                return Ok(0);
            }

            let align = (fs.block_bytes() as u64).max(512);
            let aligned_start = offset & !(align - 1);
            let aligned_end = offset
                .checked_add(to_read as u64)
                .ok_or(REPLY_OUT_OF_RANGE)?
                .next_multiple_of(align);
            let aligned_len =
                usize::try_from(aligned_end - aligned_start).map_err(|_| REPLY_OUT_OF_RANGE)?;
            if aligned_start == offset && aligned_len == to_read {
                read_and_wait(fs, inum, offset, &bi, &mut dst[..to_read])
                    .map_err(|e| map_bch_err(&e))?;
            } else {
                let mut tmp = vec![0u8; aligned_len];
                read_and_wait(fs, inum, aligned_start, &bi, &mut tmp)
                    .map_err(|e| map_bch_err(&e))?;
                let head = (offset - aligned_start) as usize;
                dst[..to_read].copy_from_slice(&tmp[head..head + to_read]);
            }
            Ok(to_read as u64)
        })
    }

    fn write_data(
        &mut self,
        mount_id: u64,
        object_id: u64,
        offset: u64,
        data: &[u8],
    ) -> Result<WriteReply, u32> {
        let vol = self.get_mount(mount_id)?;
        if vol.read_only {
            return Err(REPLY_READ_ONLY);
        }
        let inum = vol.subvol_for(object_id);
        let fs_ptr = &*vol.open_fs as *const bcachefs_kernel::fs::Fs as usize;
        let src_ptr = data.as_ptr() as usize;
        let src_len = data.len();

        self.worker.run(move || {
            // SAFETY: `vol.open_fs` and `data` remain alive for the synchronous kthread call.
            let fs = unsafe { &*(fs_ptr as *const bcachefs_kernel::fs::Fs) };
            let payload = unsafe { core::slice::from_raw_parts(src_ptr as *const u8, src_len) };
            let inode = InodeInfo::get(fs, inum).map_err(|e| map_bch_err(&e))?;
            let bi = inode.inode();
            if bi.is_dir() {
                return Err(REPLY_WRONG_OBJECT_TYPE);
            }
            let old_size = inode.v.size().max(bi.bi_size);
            if payload.is_empty() {
                let mtime_sec = fs.time_to_timespec(bi.bi_mtime as i64).tv_sec.max(0) as u64;
                return Ok(WriteReply {
                    bytes_written: 0,
                    new_size_bytes: old_size,
                    modified_sec: mtime_sec,
                });
            }

            let end_offset = offset
                .checked_add(payload.len() as u64)
                .ok_or(REPLY_OUT_OF_RANGE)?;
            let new_i_size = old_size.max(end_offset);

            let align = (fs.block_bytes() as u64).max(512);
            let aligned_start = offset & !(align - 1);
            let aligned_end = end_offset.next_multiple_of(align);
            let aligned_len =
                usize::try_from(aligned_end - aligned_start).map_err(|_| REPLY_OUT_OF_RANGE)?;

            let mut wbuf = io_buf(aligned_len, Flags::empty()).map_err(|_| REPLY_ERR)?;
            wbuf.fill(0);

            if aligned_start < old_size
                && (offset > aligned_start || end_offset < aligned_end.min(old_size))
            {
                let mut existing = vec![0u8; aligned_len];
                read_and_wait(fs, inum, aligned_start, &bi, &mut existing)
                    .map_err(|e| map_bch_err(&e))?;
                let valid_bytes = usize::try_from(
                    (old_size - aligned_start).min(aligned_len as u64),
                )
                .unwrap_or(aligned_len);
                wbuf[..valid_bytes].copy_from_slice(&existing[..valid_bytes]);
            }

            let head = (offset - aligned_start) as usize;
            wbuf[head..head + payload.len()].copy_from_slice(&payload);

            inode
                .write_buf(aligned_start, wbuf, new_i_size)
                .map_err(|e| map_bch_err(&e))?;
            inode
                .update_lock()
                .write_size(new_i_size, ATTR_MTIME | ATTR_CTIME)
                .map_err(|e| map_bch_err(&e))?;

            let updated_bi = inode.inode();
            let modified_sec = fs
                .time_to_timespec(updated_bi.bi_mtime as i64)
                .tv_sec
                .max(0) as u64;
            Ok(WriteReply {
                bytes_written: payload.len() as u64,
                new_size_bytes: new_i_size,
                modified_sec,
            })
        })
    }

    fn create_file(
        &mut self,
        mount_id: u64,
        dir_object_id: u64,
        name: &[u8],
    ) -> Result<ObjectAttrRecord, u32> {
        if !valid_component(name) {
            return Err(REPLY_ACCESS_DENIED);
        }
        let vol = self.mounts.get_mut(&mount_id).ok_or(REPLY_ERR)?;
        if vol.read_only {
            return Err(REPLY_READ_ONLY);
        }
        let dir_inum = vol.subvol_for(dir_object_id);
        let fs_ptr = &*vol.open_fs as *const bcachefs_kernel::fs::Fs as usize;
        let name_vec = name.to_vec();

        let (created_inum, attr) = self.worker.run(move || {
                // SAFETY: `vol.open_fs` remains alive for the synchronous kthread call.
                let fs = unsafe { &*(fs_ptr as *const bcachefs_kernel::fs::Fs) };
                let dir = InodeInfo::get(fs, dir_inum).map_err(|e| map_bch_err(&e))?;
                if !dir.inode().is_dir() {
                    return Err(REPLY_WRONG_OBJECT_TYPE);
                }
                let created = dir
                    .create(
                        Owner::ROOT,
                        Some(OsStr::from_bytes(&name_vec)),
                        S_IFREG | umode_t(0o644),
                        dev_t::default(),
                        None,
                        SubvolInum::default(),
                        CreateFlags::empty(),
                        |_, _, _, _| Ok(()),
                    )
                    .map_err(|e| map_bch_err(&e))?;
                Ok((created.inum(), inode_to_attr(&created)))
            })?;

        vol.record_subvol(created_inum);
        Ok(attr)
    }

    fn resize_file(
        &mut self,
        mount_id: u64,
        object_id: u64,
        new_size: u64,
    ) -> Result<ObjectAttrRecord, u32> {
        let vol = self.get_mount(mount_id)?;
        if vol.read_only {
            return Err(REPLY_READ_ONLY);
        }
        let inum = vol.subvol_for(object_id);
        let fs_ptr = &*vol.open_fs as *const bcachefs_kernel::fs::Fs as usize;

        self.worker.run(move || {
            // SAFETY: `vol.open_fs` remains alive for the synchronous kthread call.
            let fs = unsafe { &*(fs_ptr as *const bcachefs_kernel::fs::Fs) };
            let inode = InodeInfo::get(fs, inum).map_err(|e| map_bch_err(&e))?;
            let bi = inode.inode();
            if bi.is_dir() {
                return Err(REPLY_WRONG_OBJECT_TYPE);
            }
            let old_size = inode.v.size().max(bi.bi_size);
            if new_size < old_size {
                let block_bytes = (fs.block_bytes() as u64).max(512);
                let tail_off = new_size % block_bytes;
                if tail_off != 0 {
                    let block_start = new_size - tail_off;
                    let mut block_data = vec![0u8; block_bytes as usize];
                    read_and_wait(fs, inum, block_start, &bi, &mut block_data)
                        .map_err(|e| map_bch_err(&e))?;
                    let mut wbuf =
                        io_buf(block_bytes as usize, Flags::empty()).map_err(|_| REPLY_ERR)?;
                    wbuf[..tail_off as usize].copy_from_slice(&block_data[..tail_off as usize]);
                    wbuf[tail_off as usize..].fill(0);
                    inode
                        .write_buf(block_start, wbuf, new_size)
                        .map_err(|e| map_bch_err(&e))?;
                }
                inode
                    .truncate_extents(new_size)
                    .map_err(|e| map_bch_err(&e))?;
            }
            inode
                .update_lock()
                .write_size(new_size, ATTR_SIZE | ATTR_MTIME | ATTR_CTIME)
                .map_err(|e| map_bch_err(&e))?;
            Ok(inode_to_attr(&inode))
        })
    }

    fn on_shutdown(&mut self) {
        let keys: Vec<u64> = self.mounts.keys().copied().collect();
        for mount_id in keys {
            let _ = self.flush_volume(mount_id, FlushMode::Retire);
        }
    }
}
