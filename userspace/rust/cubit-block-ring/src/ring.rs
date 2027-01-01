// SPDX-License-Identifier: MIT OR Apache-2.0
//! Persistent zero-copy `Block_Ring_Client` matching `CuBit.Block_Devices`,
//! `CuBit.Block_Ring_Layout`, `CuBit.Request_Channels`, `CuBit.Slot_Rings`, and
//! `CuBit.Block_Ring_Client`.

use core::ptr::NonNull;
use core::sync::atomic::{AtomicU32, Ordering, fence};
use std::sync::Mutex;

use cubit::memory::PAGE_BYTES;
use cubit::{
    Endpoint, MappedMemory, MemoryObject, Message, NotificationWaitable, NotificationWaker,
    Process, RIGHT_READ, SentHandle, WaitOutcome, monotonic_ms,
};

pub const OP_DESCRIBE_DEVICE: u32 = 0x0212;
pub const OP_OPEN_RING: u32 = 0x0215;
pub const OP_CLOSE_RING: u32 = 0x0216;

const REPLY_OK: u32 = 0xF000;
const REPLY_NO_DEVICE: u32 = 0xF002;

pub const FEATURE_READ_ONLY: u64 = 1 << 0;
pub const FEATURE_REMOVABLE: u64 = 1 << 1;
pub const FEATURE_FLUSH: u64 = 1 << 2;
pub const FEATURE_SCATTER_GATHER: u64 = 1 << 3;
pub const FEATURE_VOLATILE: u64 = 1 << 4;
pub const FEATURE_VOLATILE_CACHE: u64 = 1 << 5;
pub const FEATURE_FUA: u64 = 1 << 6;

const PROTOCOL_VERSION: u64 = 1;
const SLOT_BITS: usize = 5;
const RING_SLOTS: usize = 1 << SLOT_BITS;
const SLOT_MASK: u32 = (RING_SLOTS - 1) as u32;
pub const MAX_DATA_PAGES: usize = 256;
pub const DEFAULT_DATA_PAGES: usize = 128;

const CLIENT_RING_PAGES: usize = 2;
const SERVER_RING_PAGES: usize = 2;
const RING_AT: usize = PAGE_BYTES;
const CLIENT_ARENA_OFFSET: usize = CLIENT_RING_PAGES * PAGE_BYTES;
const SERVER_ARENA_OFFSET: usize = SERVER_RING_PAGES * PAGE_BYTES;

// CuBit.Request_Channels header offsets (bytes).
const SUBMITTED_AT: usize = 0;
const REAPED_AT: usize = 64;
const CLIENT_WAITING_AT: usize = 128;
const CLIENT_SKIP_AT: usize = 136;

const COMPLETED_AT: usize = 0;
const TAKEN_AT: usize = 64;
const SERVER_WAITING_AT: usize = 128;

const OP_READ: u16 = 1;
const OP_WRITE: u16 = 2;
const OP_FLUSH: u16 = 3;

const FLAG_NONE: u16 = 0;

const STATUS_OK: u32 = 0;
const STATUS_READ_ONLY: u32 = 2;

const BUSY_POLL_SPINS: usize = 512;

#[repr(C, align(8))]
#[derive(Clone, Copy, Default)]
struct Submission {
    tag: u64,
    first_block: u64,
    block_count: u32,
    arena_offset: u32,
    opcode: u16,
    flags: u16,
    reserved: u32,
}

#[repr(C, align(8))]
#[derive(Clone, Copy, Default)]
struct Completion {
    tag: u64,
    moved: u64,
    status: u32,
    reserved_lo: u32,
    reserved_hi: u64,
}

const _: () = {
    assert!(core::mem::size_of::<Submission>() == 32);
    assert!(core::mem::size_of::<Completion>() == 32);
    assert!(RING_SLOTS * core::mem::size_of::<Submission>() <= PAGE_BYTES);
    assert!(RING_SLOTS * core::mem::size_of::<Completion>() <= PAGE_BYTES);
};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum BlockError {
    NoDevice,
    InvalidDescription,
    RingSetupFailed,
    ReadOnly,
    OutOfRange,
    IoError,
    Poisoned,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct DeviceDescription {
    pub block_count: u64,
    pub logical_block_size: u32,
    pub physical_block_size: u32,
    pub max_transfer_blocks: u32,
    pub features: u64,
    pub media: u8,
}

impl DeviceDescription {
    pub fn is_read_only(&self) -> bool {
        (self.features & FEATURE_READ_ONLY) != 0
    }

    pub fn is_volatile(&self) -> bool {
        (self.features & FEATURE_VOLATILE) != 0
    }

    pub fn has_volatile_cache(&self) -> bool {
        (self.features & FEATURE_VOLATILE_CACHE) != 0
    }

    pub fn supports_flush(&self) -> bool {
        (self.features & FEATURE_FLUSH) != 0
    }

    pub fn can_persist(&self) -> bool {
        !self.is_volatile() && (!self.has_volatile_cache() || self.supports_flush())
    }
}

fn valid_block_size(v: u64) -> bool {
    matches!(v, 512 | 1024 | 2048 | 4096 | 8192 | 16384 | 32768 | 65536)
}

pub fn describe_device(ep: &Endpoint) -> Result<DeviceDescription, BlockError> {
    let reply = ep
        .call(Message::new(OP_DESCRIBE_DEVICE, 0, [0; 4]))
        .map_err(|_| BlockError::IoError)?;
    if reply.tag.label == REPLY_NO_DEVICE {
        return Err(BlockError::NoDevice);
    }
    if reply.tag.label != REPLY_OK || reply.tag.length != 4 {
        return Err(BlockError::InvalidDescription);
    }
    let block_count = reply.words[0];
    let logical = reply.words[1] & 0xFFFF_FFFF;
    let physical = reply.words[1] >> 32;
    let max_transfer = reply.words[2];
    let features = reply.words[3] & 0xFFFF_FFFF;
    let media = ((reply.words[3] >> 32) & 0xFF) as u8;
    let version = reply.words[3] >> 48;

    let persistence_promises = FEATURE_FLUSH | FEATURE_FUA | FEATURE_VOLATILE_CACHE;
    if block_count == 0
        || max_transfer == 0
        || max_transfer > u64::from(u32::MAX)
        || !valid_block_size(logical)
        || !valid_block_size(physical)
        || physical < logical
        || media > 3
        || (reply.words[3] & 0x0000_FF00_0000_0000) != 0
        || ((features & FEATURE_VOLATILE) != 0 && (features & persistence_promises) != 0)
        || (features & (FEATURE_VOLATILE_CACHE | FEATURE_FLUSH)) == FEATURE_VOLATILE_CACHE
        || version != PROTOCOL_VERSION
    {
        return Err(BlockError::InvalidDescription);
    }

    Ok(DeviceDescription {
        block_count,
        logical_block_size: logical as u32,
        physical_block_size: physical as u32,
        max_transfer_blocks: max_transfer as u32,
        features,
        media,
    })
}

struct RingInner {
    endpoint: Endpoint,
    closed: bool,
    poisoned: bool,
    client_mem: MappedMemory,
    server_mem: MemoryObject,
    server_base: NonNull<u8>,
    arena_bytes: usize,
    client_wait: NotificationWaitable,
    driver_waker: NotificationWaker,
    produced: u32,
    fill: u32,
    consumed: u32,
    available: u32,
    pending: u32,
    arming: u32,
    rung_arming: u32,
    next_tag: u64,
}

// SAFETY: Access to `RingInner` is serialized by `Mutex<RingInner>` and the shared
// memory mappings remain valid for the lifetime of `RingInner`.
unsafe impl Send for RingInner {}

impl RingInner {
    #[inline]
    fn load_server_u32(&self, offset: usize) -> u32 {
        // SAFETY: `server_base` maps `>= SERVER_RING_PAGES * PAGE_BYTES` readable bytes.
        unsafe { (*((self.server_base.as_ptr().add(offset)) as *const AtomicU32)).load(Ordering::Acquire) }
    }

    #[inline]
    fn store_client_u32(&mut self, offset: usize, val: u32) {
        // SAFETY: `client_mem` maps `>= CLIENT_RING_PAGES * PAGE_BYTES` writable bytes.
        unsafe {
            (*((self.client_mem.as_mut_ptr().add(offset)) as *const AtomicU32))
                .store(val, Ordering::Release);
        }
    }

    #[inline]
    fn write_sqe(&mut self, slot: u32, sub: Submission) {
        debug_assert!((slot as usize) < RING_SLOTS);
        // SAFETY: Page 1 of `client_mem` holds `RING_SLOTS` `Submission` entries.
        unsafe {
            let ptr = self
                .client_mem
                .as_mut_ptr()
                .add(RING_AT)
                .cast::<Submission>()
                .add(slot as usize);
            core::ptr::write_volatile(ptr, sub);
        }
    }

    #[inline]
    fn read_cqe(&self, slot: u32) -> Completion {
        debug_assert!((slot as usize) < RING_SLOTS);
        // SAFETY: Page 1 of `server_base` holds `RING_SLOTS` `Completion` entries.
        unsafe {
            let ptr = self
                .server_base
                .as_ptr()
                .add(RING_AT)
                .cast::<Completion>()
                .add(slot as usize);
            core::ptr::read_volatile(ptr)
        }
    }

    fn write_arena_slice(&mut self, data: &[u8]) {
        debug_assert!(data.len() <= self.arena_bytes);
        let dst = &mut self.client_mem.as_mut_slice()[CLIENT_ARENA_OFFSET..CLIENT_ARENA_OFFSET + data.len()];
        dst.copy_from_slice(data);
    }

    fn read_arena_slice(&self, out: &mut [u8]) {
        debug_assert!(out.len() <= self.arena_bytes);
        // SAFETY: `server_base + SERVER_ARENA_OFFSET` maps `arena_bytes` readable bytes.
        let src = unsafe {
            core::slice::from_raw_parts(
                self.server_base.as_ptr().add(SERVER_ARENA_OFFSET),
                out.len(),
            )
        };
        out.copy_from_slice(src);
    }

    fn can_submit(&mut self) -> bool {
        let taken = self.load_server_u32(TAKEN_AT);
        let peer_consumed = self.produced.wrapping_sub(self.fill);
        let freed = taken.wrapping_sub(peer_consumed);
        if freed <= self.fill {
            self.fill -= freed;
        }
        (self.fill as usize) < RING_SLOTS && (self.pending as usize) < RING_SLOTS
    }

    fn completions_waiting(&mut self) -> bool {
        let completed = self.load_server_u32(COMPLETED_AT);
        let ahead = completed.wrapping_sub(self.consumed);
        if ahead <= RING_SLOTS as u32 && ahead >= self.available {
            self.available = ahead;
        }
        self.available > 0
    }

    fn submit_and_wait(
        &mut self,
        first_block: u64,
        block_count: u32,
        arena_offset: u32,
        opcode: u16,
    ) -> Result<Completion, BlockError> {
        if self.closed || self.poisoned {
            return Err(BlockError::Poisoned);
        }
        if !self.can_submit() {
            return Err(BlockError::IoError);
        }

        let tag = self.next_tag;
        self.next_tag = self.next_tag.wrapping_add(1).max(1);
        let slot = self.produced & SLOT_MASK;
        self.write_sqe(
            slot,
            Submission {
                tag,
                first_block,
                block_count,
                arena_offset,
                opcode,
                flags: FLAG_NONE,
                reserved: 0,
            },
        );
        self.produced = self.produced.wrapping_add(1);
        self.fill += 1;
        self.pending += 1;

        fence(Ordering::Release);
        self.store_client_u32(SUBMITTED_AT, self.produced);
        fence(Ordering::SeqCst);

        let armed = self.load_server_u32(SERVER_WAITING_AT);
        if armed != 0 && armed != self.rung_arming {
            self.rung_arming = armed;
            let _ = self.driver_waker.wake(false);
        }

        let mut spins = 0usize;
        loop {
            if self.completions_waiting() {
                fence(Ordering::Acquire);
                let cqe = self.read_cqe(self.consumed & SLOT_MASK);
                fence(Ordering::Acquire);
                self.consumed = self.consumed.wrapping_add(1);
                self.available -= 1;
                if self.pending > 0 {
                    self.pending -= 1;
                } else {
                    self.poisoned = true;
                    return Err(BlockError::Poisoned);
                }
                self.store_client_u32(REAPED_AT, self.consumed);

                if cqe.tag != tag {
                    self.poisoned = true;
                    return Err(BlockError::Poisoned);
                }
                return Ok(cqe);
            }

            if spins < BUSY_POLL_SPINS {
                spins += 1;
                core::hint::spin_loop();
                continue;
            }

            // Dekker-ordered sleep on NotificationWaitable.
            self.store_client_u32(CLIENT_SKIP_AT, 0);
            self.arming = if self.arming == u32::MAX { 1 } else { self.arming + 1 };
            self.store_client_u32(CLIENT_WAITING_AT, self.arming);
            fence(Ordering::SeqCst);

            if self.completions_waiting() {
                self.store_client_u32(CLIENT_WAITING_AT, 0);
                spins = 0;
                continue;
            }

            let wait_res = self.client_wait.wait(u64::MAX);
            self.store_client_u32(CLIENT_WAITING_AT, 0);
            match wait_res {
                WaitOutcome::Bits(_) => {
                    spins = 0;
                }
                WaitOutcome::TimedOut | WaitOutcome::Busy => {
                    let _ = monotonic_ms();
                    spins = 0;
                }
                WaitOutcome::Ended | WaitOutcome::Revoked | WaitOutcome::Refused => {
                    self.poisoned = true;
                    return Err(BlockError::Poisoned);
                }
            }
        }
    }

    fn shutdown(&mut self) {
        if self.closed {
            return;
        }
        self.closed = true;
        let _ = self.endpoint.call(Message::new(OP_CLOSE_RING, 0, [0; 4]));
        let _ = self.server_mem.unmap();
        let _ = self.client_mem.revoke_peers();
        self.endpoint.close();
    }
}

impl Drop for RingInner {
    fn drop(&mut self) {
        self.shutdown();
    }
}

/// Persistent zero-copy block ring client against a CuBit block driver endpoint.
pub struct BlockRingClient {
    desc: DeviceDescription,
    window_first_block: u64,
    window_blocks: u64,
    capacity_bytes: u64,
    inner: Mutex<RingInner>,
}

impl BlockRingClient {
    /// Open a persistent block ring on `endpoint` (taking ownership of `endpoint`,
    /// closing it on failure or drop).
    ///
    /// `window_first_block` is the starting logical block of the volume window (0 for
    /// whole-disk), and `window_blocks` is its block count (0 for remainder of disk).
    pub fn open(
        endpoint: Endpoint,
        self_proc: &Process,
        window_first_block: u64,
        window_blocks: u64,
        requested_data_pages: usize,
    ) -> Result<Self, BlockError> {
        let desc = match describe_device(&endpoint) {
            Ok(d) => d,
            Err(e) => {
                endpoint.close();
                return Err(e);
            }
        };

        if window_first_block >= desc.block_count {
            endpoint.close();
            return Err(BlockError::OutOfRange);
        }
        let max_avail = desc.block_count - window_first_block;
        let effective_blocks = if window_blocks == 0 {
            max_avail
        } else if window_blocks <= max_avail {
            window_blocks
        } else {
            endpoint.close();
            return Err(BlockError::OutOfRange);
        };
        let capacity_bytes = effective_blocks
            .checked_mul(u64::from(desc.logical_block_size))
            .ok_or_else(|| {
                endpoint.close();
                BlockError::InvalidDescription
            })?;

        let data_pages = requested_data_pages.clamp(DEFAULT_DATA_PAGES, MAX_DATA_PAGES);
        let client_mem = match MappedMemory::create(self_proc, CLIENT_RING_PAGES + data_pages, true) {
            Ok(m) => m,
            Err(_) => {
                endpoint.close();
                return Err(BlockError::RingSetupFailed);
            }
        };
        let client_wait = match NotificationWaitable::create(self_proc) {
            Ok(w) => w,
            Err(_) => {
                endpoint.close();
                return Err(BlockError::RingSetupFailed);
            }
        };
        let client_waker = match client_wait.mint_waker(1, false) {
            Ok(w) => w,
            Err(_) => {
                endpoint.close();
                return Err(BlockError::RingSetupFailed);
            }
        };

        let req = Message::new(OP_OPEN_RING, 4, [data_pages as u64, 0, 0, 0]);
        let sent = [
            SentHandle::copy_memory(client_mem.memory(), RIGHT_READ),
            SentHandle::move_waker(client_waker),
        ];
        let call_res = endpoint.call_with(req, &sent, 2);
        let [_, waker_sent] = sent;
        let (reply, mut rec) = match call_res {
            Ok(r) => r,
            Err(_) => {
                waker_sent.close_untaken();
                endpoint.close();
                return Err(BlockError::RingSetupFailed);
            }
        };

        let arena_bytes = data_pages * PAGE_BYTES;
        if !rec.sent_taken
            || reply.tag.label != REPLY_OK
            || reply.tag.length != 1
            || reply.words[0] != arena_bytes as u64
            || rec.count() != 2
        {
            if !rec.sent_taken {
                waker_sent.close_untaken();
            }
            if reply.tag.label == REPLY_OK {
                let _ = endpoint.call(Message::new(OP_CLOSE_RING, 0, [0; 4]));
            }
            rec.close_remaining();
            endpoint.close();
            return Err(BlockError::RingSetupFailed);
        }

        let Some(server_mem) = rec.take_memory(0) else {
            let _ = endpoint.call(Message::new(OP_CLOSE_RING, 0, [0; 4]));
            rec.close_remaining();
            endpoint.close();
            return Err(BlockError::RingSetupFailed);
        };
        let Some(driver_waker) = rec.take_waker(1) else {
            let _ = endpoint.call(Message::new(OP_CLOSE_RING, 0, [0; 4]));
            rec.close_remaining();
            endpoint.close();
            return Err(BlockError::RingSetupFailed);
        };

        let min_server_pages = (SERVER_RING_PAGES + data_pages) as u64;
        if server_mem.page_count() < min_server_pages {
            let _ = endpoint.call(Message::new(OP_CLOSE_RING, 0, [0; 4]));
            endpoint.close();
            return Err(BlockError::RingSetupFailed);
        }

        let Ok(server_base) = server_mem.map(false) else {
            let _ = endpoint.call(Message::new(OP_CLOSE_RING, 0, [0; 4]));
            endpoint.close();
            return Err(BlockError::RingSetupFailed);
        };

        Ok(Self {
            desc,
            window_first_block,
            window_blocks: effective_blocks,
            capacity_bytes,
            inner: Mutex::new(RingInner {
                endpoint,
                closed: false,
                poisoned: false,
                client_mem,
                server_mem,
                server_base,
                arena_bytes,
                client_wait,
                driver_waker,
                produced: 0,
                fill: 0,
                consumed: 0,
                available: 0,
                pending: 0,
                arming: 0,
                rung_arming: 0,
                next_tag: 1,
            }),
        })
    }

    pub fn description(&self) -> DeviceDescription {
        self.desc
    }

    pub fn capacity_bytes(&self) -> u64 {
        self.capacity_bytes
    }

    pub fn logical_block_size(&self) -> u32 {
        self.desc.logical_block_size
    }

    pub fn window_first_block(&self) -> u64 {
        self.window_first_block
    }

    pub fn window_blocks(&self) -> u64 {
        self.window_blocks
    }

    fn read_blocks_locked(
        &self,
        inner: &mut RingInner,
        rel_block: u64,
        out: &mut [u8],
    ) -> Result<(), BlockError> {
        let lbs = self.desc.logical_block_size as usize;
        if out.len() % lbs != 0 {
            return Err(BlockError::OutOfRange);
        }
        let total_blocks = (out.len() / lbs) as u64;
        if rel_block
            .checked_add(total_blocks)
            .is_none_or(|end| end > self.window_blocks)
        {
            return Err(BlockError::OutOfRange);
        }

        let max_chunk_blocks = ((inner.arena_bytes / lbs) as u64)
            .min(u64::from(self.desc.max_transfer_blocks))
            .max(1);
        let mut done_blocks = 0u64;
        while done_blocks < total_blocks {
            let chunk_blocks = (total_blocks - done_blocks).min(max_chunk_blocks);
            let chunk_bytes = (chunk_blocks as usize) * lbs;
            let cqe = inner.submit_and_wait(
                self.window_first_block + rel_block + done_blocks,
                chunk_blocks as u32,
                0,
                OP_READ,
            )?;
            if cqe.status != STATUS_OK || cqe.moved != chunk_bytes as u64 {
                return Err(BlockError::IoError);
            }
            let off = (done_blocks as usize) * lbs;
            inner.read_arena_slice(&mut out[off..off + chunk_bytes]);
            done_blocks += chunk_blocks;
        }
        Ok(())
    }

    fn write_blocks_locked(
        &self,
        inner: &mut RingInner,
        rel_block: u64,
        data: &[u8],
    ) -> Result<(), BlockError> {
        if self.desc.is_read_only() {
            return Err(BlockError::ReadOnly);
        }
        let lbs = self.desc.logical_block_size as usize;
        if data.len() % lbs != 0 {
            return Err(BlockError::OutOfRange);
        }
        let total_blocks = (data.len() / lbs) as u64;
        if rel_block
            .checked_add(total_blocks)
            .is_none_or(|end| end > self.window_blocks)
        {
            return Err(BlockError::OutOfRange);
        }

        let max_chunk_blocks = ((inner.arena_bytes / lbs) as u64)
            .min(u64::from(self.desc.max_transfer_blocks))
            .max(1);
        let mut done_blocks = 0u64;
        while done_blocks < total_blocks {
            let chunk_blocks = (total_blocks - done_blocks).min(max_chunk_blocks);
            let chunk_bytes = (chunk_blocks as usize) * lbs;
            let off = (done_blocks as usize) * lbs;
            inner.write_arena_slice(&data[off..off + chunk_bytes]);
            let cqe = inner.submit_and_wait(
                self.window_first_block + rel_block + done_blocks,
                chunk_blocks as u32,
                0,
                OP_WRITE,
            )?;
            if cqe.status == STATUS_READ_ONLY {
                return Err(BlockError::ReadOnly);
            }
            if cqe.status != STATUS_OK || cqe.moved != chunk_bytes as u64 {
                return Err(BlockError::IoError);
            }
            done_blocks += chunk_blocks;
        }
        Ok(())
    }

    pub fn read_at(&self, offset: u64, buf: &mut [u8]) -> Result<usize, BlockError> {
        if buf.is_empty() {
            return Ok(0);
        }
        let end = offset.checked_add(buf.len() as u64).ok_or(BlockError::OutOfRange)?;
        if end > self.capacity_bytes {
            return Err(BlockError::OutOfRange);
        }
        let lbs = u64::from(self.desc.logical_block_size);
        let mut inner = self.inner.lock().map_err(|_| BlockError::Poisoned)?;

        if offset % lbs == 0 && (buf.len() as u64) % lbs == 0 {
            self.read_blocks_locked(&mut inner, offset / lbs, buf)?;
            return Ok(buf.len());
        }

        let first_block = offset / lbs;
        let last_block = (end - 1) / lbs;
        let block_count = (last_block - first_block + 1) as usize;
        let mut scratch = vec![0u8; block_count * (lbs as usize)];
        self.read_blocks_locked(&mut inner, first_block, &mut scratch)?;
        let head = (offset % lbs) as usize;
        buf.copy_from_slice(&scratch[head..head + buf.len()]);
        Ok(buf.len())
    }

    pub fn write_at(&self, offset: u64, buf: &[u8]) -> Result<usize, BlockError> {
        if self.desc.is_read_only() {
            return Err(BlockError::ReadOnly);
        }
        if buf.is_empty() {
            return Ok(0);
        }
        let end = offset.checked_add(buf.len() as u64).ok_or(BlockError::OutOfRange)?;
        if end > self.capacity_bytes {
            return Err(BlockError::OutOfRange);
        }
        let lbs = u64::from(self.desc.logical_block_size);
        let mut inner = self.inner.lock().map_err(|_| BlockError::Poisoned)?;

        if offset % lbs == 0 && (buf.len() as u64) % lbs == 0 {
            self.write_blocks_locked(&mut inner, offset / lbs, buf)?;
            return Ok(buf.len());
        }

        let first_block = offset / lbs;
        let last_block = (end - 1) / lbs;
        let block_count = (last_block - first_block + 1) as usize;
        let mut scratch = vec![0u8; block_count * (lbs as usize)];
        let head = (offset % lbs) as usize;
        if head != 0 || (end % lbs) != 0 {
            self.read_blocks_locked(&mut inner, first_block, &mut scratch)?;
        }
        scratch[head..head + buf.len()].copy_from_slice(buf);
        self.write_blocks_locked(&mut inner, first_block, &scratch)?;
        Ok(buf.len())
    }

    pub fn flush(&self) -> Result<(), BlockError> {
        if !self.desc.supports_flush() {
            return Ok(());
        }
        let mut inner = self.inner.lock().map_err(|_| BlockError::Poisoned)?;
        let cqe = inner.submit_and_wait(0, 0, 0, OP_FLUSH)?;
        if cqe.status == STATUS_READ_ONLY {
            return Err(BlockError::ReadOnly);
        }
        if cqe.status != STATUS_OK {
            return Err(BlockError::IoError);
        }
        Ok(())
    }

    pub fn close(&self) {
        if let Ok(mut inner) = self.inner.lock() {
            inner.shutdown();
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn slot_ring_wraparound_distance() {
        let produced: u32 = u32::MAX - 3;
        let after = produced.wrapping_add(5);
        assert_eq!(after.wrapping_sub(produced), 5);
        assert_eq!(after & SLOT_MASK, 1);
    }
}
