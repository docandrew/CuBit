// SPDX-License-Identifier: MIT OR Apache-2.0
//! IPC + zero-syscall `Volume_Backend_Ring` v2 server loop and typed dispatch
//! for `CuBit.Volume_Backend_Protocol` (`0x0501..0x0514`).
//!
//! This is the Rust counterpart to Ada's `CuBit.Foundation.Filesystem`: any
//! Rust filesystem service (e.g. `bcachefs.svc`) gets NAPI busy-poll, Dekker
//! sleep arming, pre-mapped 1 MiB zero-copy arenas, and automatic legacy IPC
//! loan fallback while keeping strict GPL-2.0/GPL-3.0 process isolation.

use core::ptr::NonNull;
use core::sync::atomic::{AtomicU32, Ordering, fence};

use cubit::memory::PAGE_BYTES;
use cubit::{
    Endpoint, EndpointRecv, MappedMemory, MemoryObject, Message, NotificationWaitable,
    NotificationWaker, Process, RIGHT_READ, ReceiveResult, ReceivedHandles, ReplyTarget,
    SentHandle,
};

use crate::protocol::*;

/// `Domain_Identities.System_Domain = (Initial_Generation=1 << 24) | System_Slot=1`.
pub const SYSTEM_DOMAIN_ID: u64 = 0x0100_0001;

/// `CuBit.Handles.Notifications.Channel_Root_Badge = 2 ** 4`.
const CHANNEL_ROOT_BADGE: u64 = 1 << 4;

// CuBit.Request_Channels header offsets (bytes).
const SUBMITTED_AT: usize = 0;
const REAPED_AT: usize = 64;
const CLIENT_WAITING_AT: usize = 128;
const CLIENT_SKIP_AT: usize = 136;
const ROOM_WAITING_AT: usize = 192;

const COMPLETED_AT: usize = 0;
const TAKEN_AT: usize = 64;
const SERVER_WAITING_AT: usize = 128;
const RING_AT: usize = PAGE_BYTES;

const SLOT_MASK: u32 = (RING_SLOTS - 1) as u32;
const MAX_DRAIN_BATCH: usize = 32;
const BUSY_POLL_SPINS: usize = 4096;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FlushMode {
    Flush = 0,
    DetachClean = 1,
    Retire = 2,
}

impl FlushMode {
    pub fn from_word(w: u64) -> Option<Self> {
        match w {
            0 => Some(Self::Flush),
            1 => Some(Self::DetachClean),
            2 => Some(Self::Retire),
            _ => None,
        }
    }
}

#[derive(Debug)]
pub struct MountRequest {
    pub volume_key: u64,
    pub window_first_block: u64,
    pub window_blocks: u64,
    pub transfer_pages: u64,
    pub block_endpoint: Endpoint,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct MountReply {
    pub mount_id: u64,
    pub root_object_id: u64,
    pub backend_kind: u32,
    pub flags: u32,
    pub block_size: u32,
    pub feature_bits: u64,
}

#[derive(Debug)]
pub struct RebindRequest {
    pub mount_id: u64,
    pub block_endpoint: Endpoint,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ReadDirReply {
    pub entry_count: u64,
    pub next_cursor: u64,
    pub at_end: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct WriteReply {
    pub bytes_written: u64,
    pub new_size_bytes: u64,
    pub modified_sec: u64,
}

pub trait VfsBackendHandler {
    fn mount(&mut self, req: MountRequest) -> Result<MountReply, u32>;
    fn flush_volume(&mut self, mount_id: u64, mode: FlushMode) -> Result<bool, u32>;
    fn rebind(&mut self, req: RebindRequest) -> Result<(), u32>;
    fn stat_volume(&mut self, mount_id: u64) -> Result<VolumeStatRecord, u32>;
    fn lookup_path(&mut self, mount_id: u64, rel_path: &[u8]) -> Result<ObjectAttrRecord, u32>;
    fn lookup_child(
        &mut self,
        mount_id: u64,
        dir_object_id: u64,
        name: &[u8],
    ) -> Result<ObjectAttrRecord, u32>;
    fn stat_object(&mut self, mount_id: u64, object_id: u64) -> Result<ObjectAttrRecord, u32>;
    fn read_dir(
        &mut self,
        mount_id: u64,
        dir_object_id: u64,
        cursor: u64,
        want_stat: bool,
        out: &mut [BackendDirEntry],
    ) -> Result<ReadDirReply, u32>;
    fn read_data(
        &mut self,
        mount_id: u64,
        object_id: u64,
        offset: u64,
        buf: &mut [u8],
    ) -> Result<u64, u32>;
    fn write_data(
        &mut self,
        mount_id: u64,
        object_id: u64,
        offset: u64,
        data: &[u8],
    ) -> Result<WriteReply, u32>;
    fn create_file(
        &mut self,
        mount_id: u64,
        dir_object_id: u64,
        name: &[u8],
    ) -> Result<ObjectAttrRecord, u32>;
    fn resize_file(
        &mut self,
        mount_id: u64,
        object_id: u64,
        new_size: u64,
    ) -> Result<ObjectAttrRecord, u32>;

    fn on_shutdown(&mut self) {}
}

struct MappedLoan {
    _mem: MemoryObject,
    ptr: NonNull<u8>,
    len: usize,
}

impl MappedLoan {
    fn map_from(
        handles: &mut ReceivedHandles,
        min_bytes: usize,
        writable: bool,
    ) -> Result<Self, u32> {
        let mem = handles.take_memory(0).ok_or(REPLY_ERR)?;
        let pages = mem.page_count() as usize;
        let bytes = pages.saturating_mul(PAGE_BYTES);
        if bytes < min_bytes.max(1) {
            return Err(REPLY_OUT_OF_RANGE);
        }
        let ptr = mem.map(writable).map_err(|_| REPLY_ERR)?;
        Ok(Self {
            _mem: mem,
            ptr,
            len: bytes,
        })
    }

    fn as_slice(&self) -> &[u8] {
        // SAFETY: `ptr` maps `self.len` readable bytes for the lifetime of `self._mem`.
        unsafe { core::slice::from_raw_parts(self.ptr.as_ptr(), self.len) }
    }

    fn as_mut_slice(&mut self) -> &mut [u8] {
        // SAFETY: `ptr` maps `self.len` writable bytes exclusively for the lifetime of `self._mem`.
        unsafe { core::slice::from_raw_parts_mut(self.ptr.as_ptr(), self.len) }
    }
}

/// Active `Volume_Backend_Ring` v2 server session.
struct ActiveBackendRing {
    client_mem: MemoryObject,
    client_base: NonNull<u8>,
    server_mem: MappedMemory,
    peer_waker: NotificationWaker,
    arena_bytes: usize,
    // Submission consumer state
    req_consumed: u32,
    req_available: u32,
    // Completion producer state
    ans_produced: u32,
    ans_fill: u32,
    owed: u32,
    // Doorbell arming state
    arming: u32,
    rung_arming: u32,
    rung_room: u32,
}

impl ActiveBackendRing {
    #[inline]
    fn load_client_u32(&self, offset: usize) -> u32 {
        // SAFETY: `client_base` maps `>= RING_CLIENT_HDR_PAGES * PAGE_BYTES` readable bytes.
        unsafe {
            (*(self.client_base.as_ptr().add(offset) as *const AtomicU32)).load(Ordering::Acquire)
        }
    }

    #[inline]
    fn store_server_u32(&mut self, offset: usize, val: u32) {
        // SAFETY: `server_mem` maps `>= RING_SERVER_HDR_PAGES * PAGE_BYTES` writable bytes.
        unsafe {
            (*(self.server_mem.as_mut_ptr().add(offset) as *const AtomicU32))
                .store(val, Ordering::Release);
        }
    }

    #[inline]
    fn load_server_u32(&self, offset: usize) -> u32 {
        // SAFETY: `server_mem` maps `>= RING_SERVER_HDR_PAGES * PAGE_BYTES` readable bytes.
        unsafe {
            (*(self.server_mem.as_ptr().add(offset) as *const AtomicU32)).load(Ordering::Relaxed)
        }
    }

    #[inline]
    fn read_sqe(&self, slot: u32) -> RingSubmission {
        debug_assert!((slot as usize) < RING_SLOTS);
        // SAFETY: page 1 of `client_base` holds `RING_SLOTS` `RingSubmission` entries.
        unsafe {
            let ptr = self
                .client_base
                .as_ptr()
                .add(RING_AT)
                .cast::<RingSubmission>()
                .add(slot as usize);
            core::ptr::read_volatile(ptr)
        }
    }

    #[inline]
    fn write_cqe(&mut self, slot: u32, cqe: RingCompletion) {
        debug_assert!((slot as usize) < RING_SLOTS);
        // SAFETY: page 1 of `server_mem` holds `RING_SLOTS` `RingCompletion` entries.
        unsafe {
            let ptr = self
                .server_mem
                .as_mut_ptr()
                .add(RING_AT)
                .cast::<RingCompletion>()
                .add(slot as usize);
            core::ptr::write_volatile(ptr, cqe);
        }
    }

    #[inline]
    fn in_arena(&self) -> &[u8] {
        // SAFETY: client mapped `RING_CLIENT_ARENA_OFF + arena_bytes` readable bytes.
        unsafe {
            core::slice::from_raw_parts(
                self.client_base.as_ptr().add(RING_CLIENT_ARENA_OFF),
                self.arena_bytes,
            )
        }
    }

    #[inline]
    fn out_arena_mut(&mut self) -> &mut [u8] {
        let len = self.arena_bytes;
        &mut self.server_mem.as_mut_slice()[RING_SERVER_ARENA_OFF..RING_SERVER_ARENA_OFF + len]
    }

    fn can_take(&mut self) -> bool {
        let submitted = self.load_client_u32(SUBMITTED_AT);
        let ahead = submitted.wrapping_sub(self.req_consumed);
        if ahead <= RING_SLOTS as u32 && ahead >= self.req_available {
            self.req_available = ahead;
        }
        let reaped = self.load_client_u32(REAPED_AT);
        let peer_consumed = self.ans_produced.wrapping_sub(self.ans_fill);
        let freed = reaped.wrapping_sub(peer_consumed);
        if freed <= self.ans_fill {
            self.ans_fill -= freed;
        }
        let comp_space = (RING_SLOTS as u32).saturating_sub(self.ans_fill);
        self.req_available > 0 && self.owed < comp_space
    }

    fn take(&mut self) -> Option<RingSubmission> {
        if !self.can_take() {
            return None;
        }
        fence(Ordering::Acquire);
        let sqe = self.read_sqe(self.req_consumed & SLOT_MASK);
        fence(Ordering::Acquire);
        self.req_consumed = self.req_consumed.wrapping_add(1);
        self.req_available -= 1;
        self.owed += 1;
        self.store_server_u32(TAKEN_AT, self.req_consumed);
        fence(Ordering::SeqCst);

        let room_armed = self.load_client_u32(ROOM_WAITING_AT);
        if room_armed != 0 && room_armed != self.rung_room {
            self.rung_room = room_armed;
            let _ = self.peer_waker.wake(false);
        }
        Some(sqe)
    }

    fn complete(&mut self, cqe: RingCompletion) {
        let slot = self.ans_produced & SLOT_MASK;
        self.write_cqe(slot, cqe);
        self.ans_produced = self.ans_produced.wrapping_add(1);
        self.ans_fill += 1;
        self.owed = self.owed.saturating_sub(1);

        fence(Ordering::Release);
        self.store_server_u32(COMPLETED_AT, self.ans_produced);
        fence(Ordering::SeqCst);

        let armed = self.load_client_u32(CLIENT_WAITING_AT);
        fence(Ordering::Acquire);
        let skip = self.load_client_u32(CLIENT_SKIP_AT);
        if (skip & 1) == 0 && armed != 0 && armed != self.rung_arming {
            self.rung_arming = armed;
            let _ = self.peer_waker.wake(false);
        }
    }

    fn disarm_for_requests(&mut self) {
        if self.load_server_u32(SERVER_WAITING_AT) != 0 {
            self.store_server_u32(SERVER_WAITING_AT, 0);
        }
    }

    /// Returns `true` if armed and caller may safely sleep; `false` if work arrived.
    fn arm_for_requests(&mut self) -> bool {
        self.arming = if self.arming == u32::MAX {
            1
        } else {
            self.arming + 1
        };
        self.store_server_u32(SERVER_WAITING_AT, self.arming);
        fence(Ordering::SeqCst);
        if self.can_take() {
            self.store_server_u32(SERVER_WAITING_AT, 0);
            return false;
        }
        true
    }
}

impl Drop for ActiveBackendRing {
    fn drop(&mut self) {
        let _ = self.client_mem.unmap();
        let _ = self.server_mem.revoke_peers();
    }
}

fn scalar_reply(label: u32, w0: u64) -> Message {
    Message::new(label, 1, [w0, 0, 0, 0])
}

fn ring_error(token: u64, label: u32) -> RingCompletion {
    RingCompletion {
        token,
        reply_label: label,
        word_count: 0,
        ..Default::default()
    }
}

fn ring_words(token: u64, label: u32, word_count: u32, words: [u64; 4]) -> RingCompletion {
    RingCompletion {
        token,
        reply_label: label,
        word_count,
        w0: words[0],
        w1: words[1],
        w2: words[2],
        w3: words[3],
        data_len: 0,
        reserved: 0,
    }
}

fn dispatch_ring_op<H: VfsBackendHandler>(
    handler: &mut H,
    ring: &mut ActiveBackendRing,
    sqe: RingSubmission,
) -> RingCompletion {
    let tok = sqe.token;
    match sqe.opcode {
        OP_FLUSH_VOLUME => {
            let Some(mode) = FlushMode::from_word(sqe.w1) else {
                return ring_error(tok, REPLY_ERR);
            };
            match handler.flush_volume(sqe.w0, mode) {
                Ok(dirty) => ring_words(tok, REPLY_OK, 1, [u64::from(dirty), 0, 0, 0]),
                Err(code) => ring_error(tok, code),
            }
        }
        OP_STAT_VOLUME => {
            if ring.arena_bytes < VOLUME_STAT_RECORD_BYTES {
                return ring_error(tok, REPLY_OUT_OF_RANGE);
            }
            match handler.stat_volume(sqe.w0) {
                Ok(stat) => {
                    if stat.encode(ring.out_arena_mut()).is_err() {
                        ring_error(tok, REPLY_ERR)
                    } else {
                        ring_error(tok, REPLY_OK)
                    }
                }
                Err(code) => ring_error(tok, code),
            }
        }
        OP_LOOKUP_PATH => {
            let Ok(path_len) = usize::try_from(sqe.w1) else {
                return ring_error(tok, REPLY_OUT_OF_RANGE);
            };
            if path_len > ring.arena_bytes || ring.arena_bytes < OBJECT_ATTR_RECORD_BYTES {
                return ring_error(tok, REPLY_OUT_OF_RANGE);
            }
            let path = ring.in_arena()[..path_len].to_vec();
            match handler.lookup_path(sqe.w0, &path) {
                Ok(attr) => {
                    if attr.encode(ring.out_arena_mut()).is_err() {
                        ring_error(tok, REPLY_ERR)
                    } else {
                        ring_error(tok, REPLY_OK)
                    }
                }
                Err(code) => ring_error(tok, code),
            }
        }
        OP_LOOKUP_CHILD => {
            let Ok(name_len) = usize::try_from(sqe.w2) else {
                return ring_error(tok, REPLY_OUT_OF_RANGE);
            };
            if name_len > ring.arena_bytes || ring.arena_bytes < OBJECT_ATTR_RECORD_BYTES {
                return ring_error(tok, REPLY_OUT_OF_RANGE);
            }
            let name = ring.in_arena()[..name_len].to_vec();
            match handler.lookup_child(sqe.w0, sqe.w1, &name) {
                Ok(attr) => {
                    if attr.encode(ring.out_arena_mut()).is_err() {
                        ring_error(tok, REPLY_ERR)
                    } else {
                        ring_error(tok, REPLY_OK)
                    }
                }
                Err(code) => ring_error(tok, code),
            }
        }
        OP_STAT_OBJECT => {
            if ring.arena_bytes < OBJECT_ATTR_RECORD_BYTES {
                return ring_error(tok, REPLY_OUT_OF_RANGE);
            }
            match handler.stat_object(sqe.w0, sqe.w1) {
                Ok(attr) => {
                    if attr.encode(ring.out_arena_mut()).is_err() {
                        ring_error(tok, REPLY_ERR)
                    } else {
                        ring_error(tok, REPLY_OK)
                    }
                }
                Err(code) => ring_error(tok, code),
            }
        }
        OP_READ_DIR => {
            let max_entries = (ring.arena_bytes / BACKEND_DIR_ENTRY_BYTES).min(MAX_DIR_BATCH);
            if max_entries == 0 {
                return ring_error(tok, REPLY_NO_SPACE);
            }
            let mut batch = vec![BackendDirEntry::default(); max_entries];
            let want_stat = (sqe.w3 & READ_DIR_FLAG_WANT_STAT) != 0;
            match handler.read_dir(sqe.w0, sqe.w1, sqe.w2, want_stat, &mut batch) {
                Ok(r) => {
                    let count = (r.entry_count as usize).min(max_entries);
                    let dst = ring.out_arena_mut();
                    for (i, entry) in batch[..count].iter().enumerate() {
                        let off = i * BACKEND_DIR_ENTRY_BYTES;
                        if entry
                            .encode(&mut dst[off..off + BACKEND_DIR_ENTRY_BYTES])
                            .is_err()
                        {
                            return ring_error(tok, REPLY_ERR);
                        }
                    }
                    ring_words(
                        tok,
                        REPLY_OK,
                        3,
                        [count as u64, r.next_cursor, u64::from(r.at_end), 0],
                    )
                }
                Err(code) => ring_error(tok, code),
            }
        }
        OP_READ_DATA => {
            let Ok(count) = usize::try_from(sqe.w3) else {
                return ring_error(tok, REPLY_OUT_OF_RANGE);
            };
            if count == 0 {
                return ring_words(tok, REPLY_OK, 1, [0, 0, 0, 0]);
            }
            if count > ring.arena_bytes {
                return ring_error(tok, REPLY_OUT_OF_RANGE);
            }
            let dst = &mut ring.out_arena_mut()[..count];
            match handler.read_data(sqe.w0, sqe.w1, sqe.w2, dst) {
                Ok(bytes_read) => ring_words(tok, REPLY_OK, 1, [bytes_read, 0, 0, 0]),
                Err(code) => ring_error(tok, code),
            }
        }
        OP_WRITE_DATA => {
            let Ok(count) = usize::try_from(sqe.w3) else {
                return ring_error(tok, REPLY_OUT_OF_RANGE);
            };
            if count == 0 {
                return ring_words(tok, REPLY_OK, 3, [0, 0, 0, 0]);
            }
            if count > ring.arena_bytes {
                return ring_error(tok, REPLY_OUT_OF_RANGE);
            }
            // Zero-copy read directly from producer-owned RO client arena.
            let src = &ring.in_arena()[..count];
            match handler.write_data(sqe.w0, sqe.w1, sqe.w2, src) {
                Ok(r) => ring_words(
                    tok,
                    REPLY_OK,
                    3,
                    [r.bytes_written, r.new_size_bytes, r.modified_sec, 0],
                ),
                Err(code) => ring_error(tok, code),
            }
        }
        OP_CREATE_FILE => {
            let Ok(name_len) = usize::try_from(sqe.w2) else {
                return ring_error(tok, REPLY_OUT_OF_RANGE);
            };
            if name_len > ring.arena_bytes || ring.arena_bytes < OBJECT_ATTR_RECORD_BYTES {
                return ring_error(tok, REPLY_OUT_OF_RANGE);
            }
            let name = ring.in_arena()[..name_len].to_vec();
            match handler.create_file(sqe.w0, sqe.w1, &name) {
                Ok(attr) => {
                    if attr.encode(ring.out_arena_mut()).is_err() {
                        ring_error(tok, REPLY_ERR)
                    } else {
                        ring_error(tok, REPLY_OK)
                    }
                }
                Err(code) => ring_error(tok, code),
            }
        }
        OP_RESIZE_FILE => {
            if ring.arena_bytes < OBJECT_ATTR_RECORD_BYTES {
                return ring_error(tok, REPLY_OUT_OF_RANGE);
            }
            match handler.resize_file(sqe.w0, sqe.w1, sqe.w2) {
                Ok(attr) => {
                    if attr.encode(ring.out_arena_mut()).is_err() {
                        ring_error(tok, REPLY_ERR)
                    } else {
                        ring_error(tok, REPLY_OK)
                    }
                }
                Err(code) => ring_error(tok, code),
            }
        }
        OP_UNLINK | OP_RECLAIM_OBJECT | OP_RENAME | OP_MKDIR | OP_RMDIR | OP_READ_DIR_PAGES => {
            ring_error(tok, REPLY_UNSUPPORTED_OBJECT)
        }
        _ => ring_error(tok, REPLY_ERR),
    }
}

fn handle_open_ring(
    recv: EndpointRecv,
    self_proc: &Process,
    thread_root: &NotificationWaitable,
    active_ring: &mut Option<ActiveBackendRing>,
    msg: &Message,
    mut handles: ReceivedHandles,
) {
    if msg.tag.length < 2
        || msg.words[0] == 0
        || msg.words[0] > RING_MAX_PAGES as u64
        || msg.words[1] != RING_PROTOCOL_VERSION
        || handles.count() < 2
    {
        handles.close_remaining();
        let _ = recv.answer_current(&scalar_reply(REPLY_ERR, 0), &[]);
        return;
    }

    let data_pages = msg.words[0] as usize;
    let min_client_bytes = (RING_CLIENT_HDR_PAGES + data_pages) * PAGE_BYTES;
    let server_pages = RING_SERVER_HDR_PAGES + data_pages;

    let Some(client_mem) = handles.take_memory(0) else {
        handles.close_remaining();
        let _ = recv.answer_current(&scalar_reply(REPLY_ERR, 0), &[]);
        return;
    };
    let Some(peer_waker) = handles.take_waker(1) else {
        handles.close_remaining();
        let _ = recv.answer_current(&scalar_reply(REPLY_ERR, 0), &[]);
        return;
    };
    handles.close_remaining();

    let client_bytes = (client_mem.page_count() as usize).saturating_mul(PAGE_BYTES);
    if client_bytes < min_client_bytes {
        let _ = recv.answer_current(&scalar_reply(REPLY_ERR, 0), &[]);
        return;
    }
    let Ok(client_base) = client_mem.map(false) else {
        let _ = recv.answer_current(&scalar_reply(REPLY_ERR, 0), &[]);
        return;
    };
    let Ok(mut server_mem) = MappedMemory::create(self_proc, server_pages, true) else {
        let _ = client_mem.unmap();
        let _ = recv.answer_current(&scalar_reply(REPLY_NO_SPACE, 0), &[]);
        return;
    };
    server_mem.as_mut_slice()[..PAGE_BYTES].fill(0);

    let Ok(own_waker) = thread_root.mint_waker(CHANNEL_ROOT_BADGE, false) else {
        let _ = client_mem.unmap();
        let _ = recv.answer_current(&scalar_reply(REPLY_ERR, 0), &[]);
        return;
    };

    let arena_bytes = data_pages * PAGE_BYTES;
    let reply = Message::new(REPLY_OK, 1, [arena_bytes as u64, 0, 0, 0]);
    let sent = [
        SentHandle::copy_memory(server_mem.memory(), RIGHT_READ),
        SentHandle::move_waker(own_waker),
    ];
    if !recv.answer_current(&reply, &sent) {
        sent[1].close_untaken();
        let _ = client_mem.unmap();
        return;
    }

    *active_ring = Some(ActiveBackendRing {
        client_mem,
        client_base,
        server_mem,
        peer_waker,
        arena_bytes,
        req_consumed: 0,
        req_available: 0,
        ans_produced: 0,
        ans_fill: 0,
        owed: 0,
        arming: 0,
        rung_arming: 0,
        rung_room: 0,
    });
}

fn dispatch_ipc<H: VfsBackendHandler>(
    recv: EndpointRecv,
    self_proc: &Process,
    thread_root: Option<&NotificationWaitable>,
    active_ring: &mut Option<ActiveBackendRing>,
    handler: &mut H,
    msg: &Message,
    mut handles: ReceivedHandles,
) {
    if msg.sender_domain != SYSTEM_DOMAIN_ID {
        handles.close_remaining();
        let _ = recv.answer_current(&scalar_reply(REPLY_ACCESS_DENIED, 0), &[]);
        return;
    }

    if msg.tag.label == OP_OPEN_BACKEND_RING {
        if let Some(root) = thread_root {
            handle_open_ring(recv, self_proc, root, active_ring, msg, handles);
        } else {
            handles.close_remaining();
            let _ = recv.answer_current(&scalar_reply(REPLY_ERR, 0), &[]);
        }
        return;
    }
    if msg.tag.label == OP_CLOSE_BACKEND_RING {
        handles.close_remaining();
        *active_ring = None;
        let _ = recv.answer_current(&scalar_reply(REPLY_OK, 0), &[]);
        return;
    }

    let reply = match msg.tag.label {
        OP_MOUNT => {
            if msg.tag.length != 4 {
                handles.close_remaining();
                scalar_reply(REPLY_ERR, 0)
            } else if let Some(ep) = handles.take_endpoint(0) {
                handles.close_remaining();
                let req = MountRequest {
                    volume_key: msg.words[0],
                    window_first_block: msg.words[1],
                    window_blocks: msg.words[2],
                    transfer_pages: msg.words[3],
                    block_endpoint: ep,
                };
                match handler.mount(req) {
                    Ok(r) => Message::new(
                        REPLY_OK,
                        4,
                        [
                            r.mount_id,
                            r.root_object_id,
                            pack_mount_info(r.backend_kind, r.flags, r.block_size),
                            r.feature_bits,
                        ],
                    ),
                    Err(code) => scalar_reply(code, 0),
                }
            } else {
                handles.close_remaining();
                scalar_reply(REPLY_ERR, 0)
            }
        }
        OP_FLUSH_VOLUME => {
            handles.close_remaining();
            if msg.tag.length < 2 {
                scalar_reply(REPLY_ERR, 0)
            } else if let Some(mode) = FlushMode::from_word(msg.words[1]) {
                match handler.flush_volume(msg.words[0], mode) {
                    Ok(dirty) => scalar_reply(REPLY_OK, u64::from(dirty)),
                    Err(code) => scalar_reply(code, 0),
                }
            } else {
                scalar_reply(REPLY_ERR, 0)
            }
        }
        OP_REBIND => {
            if msg.tag.length < 1 {
                handles.close_remaining();
                scalar_reply(REPLY_ERR, 0)
            } else if let Some(ep) = handles.take_endpoint(0) {
                handles.close_remaining();
                let req = RebindRequest {
                    mount_id: msg.words[0],
                    block_endpoint: ep,
                };
                match handler.rebind(req) {
                    Ok(()) => scalar_reply(REPLY_OK, 0),
                    Err(code) => scalar_reply(code, 0),
                }
            } else {
                handles.close_remaining();
                scalar_reply(REPLY_ERR, 0)
            }
        }
        OP_STAT_VOLUME => {
            if msg.tag.length < 1 {
                handles.close_remaining();
                scalar_reply(REPLY_ERR, 0)
            } else {
                match MappedLoan::map_from(&mut handles, VOLUME_STAT_RECORD_BYTES, true) {
                    Ok(mut loan) => {
                        handles.close_remaining();
                        match handler.stat_volume(msg.words[0]) {
                            Ok(stat) => {
                                if stat.encode(loan.as_mut_slice()).is_err() {
                                    scalar_reply(REPLY_ERR, 0)
                                } else {
                                    scalar_reply(REPLY_OK, 0)
                                }
                            }
                            Err(code) => scalar_reply(code, 0),
                        }
                    }
                    Err(code) => {
                        handles.close_remaining();
                        scalar_reply(code, 0)
                    }
                }
            }
        }
        OP_LOOKUP_PATH => {
            if msg.tag.length < 2 {
                handles.close_remaining();
                scalar_reply(REPLY_ERR, 0)
            } else if let Ok(path_len) = usize::try_from(msg.words[1]) {
                let min_bytes = OBJECT_ATTR_RECORD_BYTES.max(path_len);
                match MappedLoan::map_from(&mut handles, min_bytes, true) {
                    Ok(mut loan) => {
                        handles.close_remaining();
                        let path = loan.as_slice()[..path_len].to_vec();
                        match handler.lookup_path(msg.words[0], &path) {
                            Ok(attr) => {
                                if attr.encode(loan.as_mut_slice()).is_err() {
                                    scalar_reply(REPLY_ERR, 0)
                                } else {
                                    scalar_reply(REPLY_OK, 0)
                                }
                            }
                            Err(code) => scalar_reply(code, 0),
                        }
                    }
                    Err(code) => {
                        handles.close_remaining();
                        scalar_reply(code, 0)
                    }
                }
            } else {
                handles.close_remaining();
                scalar_reply(REPLY_OUT_OF_RANGE, 0)
            }
        }
        OP_LOOKUP_CHILD => {
            if msg.tag.length < 3 {
                handles.close_remaining();
                scalar_reply(REPLY_ERR, 0)
            } else if let Ok(name_len) = usize::try_from(msg.words[2]) {
                let min_bytes = OBJECT_ATTR_RECORD_BYTES.max(name_len);
                match MappedLoan::map_from(&mut handles, min_bytes, true) {
                    Ok(mut loan) => {
                        handles.close_remaining();
                        let name = loan.as_slice()[..name_len].to_vec();
                        match handler.lookup_child(msg.words[0], msg.words[1], &name) {
                            Ok(attr) => {
                                if attr.encode(loan.as_mut_slice()).is_err() {
                                    scalar_reply(REPLY_ERR, 0)
                                } else {
                                    scalar_reply(REPLY_OK, 0)
                                }
                            }
                            Err(code) => scalar_reply(code, 0),
                        }
                    }
                    Err(code) => {
                        handles.close_remaining();
                        scalar_reply(code, 0)
                    }
                }
            } else {
                handles.close_remaining();
                scalar_reply(REPLY_OUT_OF_RANGE, 0)
            }
        }
        OP_STAT_OBJECT => {
            if msg.tag.length < 2 {
                handles.close_remaining();
                scalar_reply(REPLY_ERR, 0)
            } else {
                match MappedLoan::map_from(&mut handles, OBJECT_ATTR_RECORD_BYTES, true) {
                    Ok(mut loan) => {
                        handles.close_remaining();
                        match handler.stat_object(msg.words[0], msg.words[1]) {
                            Ok(attr) => {
                                if attr.encode(loan.as_mut_slice()).is_err() {
                                    scalar_reply(REPLY_ERR, 0)
                                } else {
                                    scalar_reply(REPLY_OK, 0)
                                }
                            }
                            Err(code) => scalar_reply(code, 0),
                        }
                    }
                    Err(code) => {
                        handles.close_remaining();
                        scalar_reply(code, 0)
                    }
                }
            }
        }
        OP_READ_DIR => {
            if msg.tag.length < 4 {
                handles.close_remaining();
                scalar_reply(REPLY_ERR, 0)
            } else {
                match MappedLoan::map_from(&mut handles, PAGE_BYTES, true) {
                    Ok(mut loan) => {
                        handles.close_remaining();
                        let max_entries = (loan.len / BACKEND_DIR_ENTRY_BYTES).min(MAX_DIR_BATCH);
                        let mut batch = vec![BackendDirEntry::default(); max_entries];
                        let want_stat = (msg.words[3] & READ_DIR_FLAG_WANT_STAT) != 0;
                        match handler.read_dir(
                            msg.words[0],
                            msg.words[1],
                            msg.words[2],
                            want_stat,
                            &mut batch,
                        ) {
                            Ok(r) => {
                                let count = (r.entry_count as usize).min(max_entries);
                                let dst = loan.as_mut_slice();
                                let mut ok = true;
                                for (i, entry) in batch[..count].iter().enumerate() {
                                    let off = i * BACKEND_DIR_ENTRY_BYTES;
                                    if entry
                                        .encode(&mut dst[off..off + BACKEND_DIR_ENTRY_BYTES])
                                        .is_err()
                                    {
                                        ok = false;
                                        break;
                                    }
                                }
                                if ok {
                                    Message::new(
                                        REPLY_OK,
                                        3,
                                        [count as u64, r.next_cursor, u64::from(r.at_end), 0],
                                    )
                                } else {
                                    scalar_reply(REPLY_ERR, 0)
                                }
                            }
                            Err(code) => scalar_reply(code, 0),
                        }
                    }
                    Err(code) => {
                        handles.close_remaining();
                        scalar_reply(code, 0)
                    }
                }
            }
        }
        OP_READ_DATA => {
            if msg.tag.length < 4 {
                handles.close_remaining();
                scalar_reply(REPLY_ERR, 0)
            } else if let Ok(count) = usize::try_from(msg.words[3]) {
                match MappedLoan::map_from(&mut handles, count.max(1), true) {
                    Ok(mut loan) => {
                        handles.close_remaining();
                        match handler.read_data(
                            msg.words[0],
                            msg.words[1],
                            msg.words[2],
                            &mut loan.as_mut_slice()[..count],
                        ) {
                            Ok(bytes_read) => scalar_reply(REPLY_OK, bytes_read),
                            Err(code) => scalar_reply(code, 0),
                        }
                    }
                    Err(code) => {
                        handles.close_remaining();
                        scalar_reply(code, 0)
                    }
                }
            } else {
                handles.close_remaining();
                scalar_reply(REPLY_OUT_OF_RANGE, 0)
            }
        }
        OP_WRITE_DATA => {
            if msg.tag.length < 4 {
                handles.close_remaining();
                scalar_reply(REPLY_ERR, 0)
            } else if let Ok(count) = usize::try_from(msg.words[3]) {
                match MappedLoan::map_from(&mut handles, count.max(1), false) {
                    Ok(loan) => {
                        handles.close_remaining();
                        match handler.write_data(
                            msg.words[0],
                            msg.words[1],
                            msg.words[2],
                            &loan.as_slice()[..count],
                        ) {
                            Ok(r) => Message::new(
                                REPLY_OK,
                                3,
                                [r.bytes_written, r.new_size_bytes, r.modified_sec, 0],
                            ),
                            Err(code) => scalar_reply(code, 0),
                        }
                    }
                    Err(code) => {
                        handles.close_remaining();
                        scalar_reply(code, 0)
                    }
                }
            } else {
                handles.close_remaining();
                scalar_reply(REPLY_OUT_OF_RANGE, 0)
            }
        }
        OP_CREATE_FILE => {
            if msg.tag.length < 3 {
                handles.close_remaining();
                scalar_reply(REPLY_ERR, 0)
            } else if let Ok(name_len) = usize::try_from(msg.words[2]) {
                let min_bytes = OBJECT_ATTR_RECORD_BYTES.max(name_len);
                match MappedLoan::map_from(&mut handles, min_bytes, true) {
                    Ok(mut loan) => {
                        handles.close_remaining();
                        let name = loan.as_slice()[..name_len].to_vec();
                        match handler.create_file(msg.words[0], msg.words[1], &name) {
                            Ok(attr) => {
                                if attr.encode(loan.as_mut_slice()).is_err() {
                                    scalar_reply(REPLY_ERR, 0)
                                } else {
                                    scalar_reply(REPLY_OK, 0)
                                }
                            }
                            Err(code) => scalar_reply(code, 0),
                        }
                    }
                    Err(code) => {
                        handles.close_remaining();
                        scalar_reply(code, 0)
                    }
                }
            } else {
                handles.close_remaining();
                scalar_reply(REPLY_OUT_OF_RANGE, 0)
            }
        }
        OP_RESIZE_FILE => {
            if msg.tag.length < 3 {
                handles.close_remaining();
                scalar_reply(REPLY_ERR, 0)
            } else {
                match MappedLoan::map_from(&mut handles, OBJECT_ATTR_RECORD_BYTES, true) {
                    Ok(mut loan) => {
                        handles.close_remaining();
                        match handler.resize_file(msg.words[0], msg.words[1], msg.words[2]) {
                            Ok(attr) => {
                                if attr.encode(loan.as_mut_slice()).is_err() {
                                    scalar_reply(REPLY_ERR, 0)
                                } else {
                                    scalar_reply(REPLY_OK, 0)
                                }
                            }
                            Err(code) => scalar_reply(code, 0),
                        }
                    }
                    Err(code) => {
                        handles.close_remaining();
                        scalar_reply(code, 0)
                    }
                }
            }
        }
        OP_UNLINK | OP_RECLAIM_OBJECT | OP_RENAME | OP_MKDIR | OP_RMDIR | OP_READ_DIR_PAGES => {
            handles.close_remaining();
            scalar_reply(REPLY_UNSUPPORTED_OBJECT, 0)
        }
        _ => {
            handles.close_remaining();
            scalar_reply(REPLY_ERR, 0)
        }
    };

    let _ = recv.answer_current(&reply, &[]);
}

fn drain_ring<H: VfsBackendHandler>(
    handler: &mut H,
    ring: &mut ActiveBackendRing,
) -> bool {
    ring.disarm_for_requests();
    let mut found = false;
    for _ in 0..MAX_DRAIN_BATCH {
        let Some(sqe) = ring.take() else {
            break;
        };
        let cqe = dispatch_ring_op(handler, ring, sqe);
        ring.complete(cqe);
        found = true;
    }
    found
}

pub struct VfsBackendServer;

impl VfsBackendServer {
    pub fn run<H: VfsBackendHandler>(recv: EndpointRecv, self_proc: Process, handler: &mut H) {
        let thread_root = NotificationWaitable::create(&self_proc)
            .ok()
            .filter(|n| n.bind_thread().is_ok());
        let mut active_ring: Option<ActiveBackendRing> = None;
        let mut idle_spins: usize = 0;

        loop {
            if let Some(ring) = active_ring.as_mut() {
                if drain_ring(handler, ring) {
                    idle_spins = 0;
                    continue;
                }
                if idle_spins < BUSY_POLL_SPINS {
                    // Check for occasional control IPC without blocking while spinning.
                    if (idle_spins & 63) == 0 {
                        match recv.reply_recv(ReplyTarget::NoReply, 2, 0) {
                            ReceiveResult::Received {
                                sender: _,
                                message,
                                handles,
                            } => {
                                dispatch_ipc(
                                    recv,
                                    &self_proc,
                                    thread_root.as_ref(),
                                    &mut active_ring,
                                    handler,
                                    &message,
                                    handles,
                                );
                                idle_spins = 0;
                                continue;
                            }
                            ReceiveResult::EndpointEnded
                            | ReceiveResult::RightMoved
                            | ReceiveResult::Refused => {
                                drop(active_ring.take());
                                handler.on_shutdown();
                                break;
                            }
                            ReceiveResult::NotificationWoken(_) | ReceiveResult::TimedOut => {}
                        }
                    }
                    idle_spins += 1;
                    core::hint::spin_loop();
                    continue;
                }
                // Arm ring doorbell with Dekker ordering before sleeping in ReplyRecv.
                if !ring.arm_for_requests() {
                    idle_spins = 0;
                    continue;
                }
            }

            match recv.reply_recv(ReplyTarget::NoReply, 2, u64::MAX) {
                ReceiveResult::Received {
                    sender: _,
                    message,
                    handles,
                } => {
                    dispatch_ipc(
                        recv,
                        &self_proc,
                        thread_root.as_ref(),
                        &mut active_ring,
                        handler,
                        &message,
                        handles,
                    );
                    idle_spins = 0;
                }
                ReceiveResult::NotificationWoken(_) | ReceiveResult::TimedOut => {
                    idle_spins = 0;
                }
                ReceiveResult::EndpointEnded
                | ReceiveResult::RightMoved
                | ReceiveResult::Refused => {
                    drop(active_ring.take());
                    handler.on_shutdown();
                    break;
                }
            }
        }
    }
}
