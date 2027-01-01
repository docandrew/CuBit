// SPDX-License-Identifier: MIT OR Apache-2.0
//! Pure-Rust `logstore.svc` ring publisher (`CuBit.Log_Publish_Rings`,
//! `CuBit.Channel_Protocol`, `CuBit.Datagram_Rings`, `CuBit.Log_Records`).
//!
//! Enables pure-Rust executables (such as `bcachefs-spike.app` and
//! `bcachefs.svc`) to emit `println!` / `debug_write` lines to `logstore.svc`
//! and QEMU `test-console` without linking `libc.a` or `libgnat-user.a`.

use core::ptr::NonNull;
use core::sync::atomic::{AtomicBool, AtomicU64, Ordering, fence};

use crate::sync::RawMutex;
use crate::{
    Endpoint, MemoryObject, NotificationWaker, Process, RIGHT_READ, SentHandle, monotonic_ms,
    wait_timer_until_us,
};

#[cfg(feature = "start-symbols")]
use crate::startup::Table;

const OP_OPEN_PRODUCING: u32 = 0x0E00;
const OP_KICK: u32 = 0x0E03;
const REPLY_OK: u32 = 0xF000;

const PAGE_BYTES: usize = 4096;
const RING_PAGES: usize = 16;
const REGION_PAGES: u64 = 1 + (RING_PAGES as u64);
const RING_BYTES: usize = RING_PAGES * PAGE_BYTES;
const CONTROL_BYTES: usize = PAGE_BYTES;

const PRODUCED_OFFSET: usize = 0;
const ELEMENT_OFFSET: usize = 256;
const SHED_OFFSET: usize = 384;

const CONSUMED_OFFSET: usize = 0;
const CONSUMER_WAITING_OFFSET: usize = 64;
const MINIMUM_WORD_OFFSET: usize = 128;

const LOG_RECORD_SCHEMA: u64 = 0x4C4F_4752_4543_0001;
const MAX_LINE_BYTES: usize = 512;
const LOG_HEADER_BYTES: usize = 32;
const LOG_FIELD_BYTES: usize = 32;
const LOG_MAXIMUM_FIELDS: usize = 8;
/// `CuBit.Log_Publish_Rings.Maximum_Entry_Bytes` (`CuBit.Log_Records.Wire_Count'Last = 800`).
const CONTRACT_WIRE_SIZE: u64 =
    (LOG_HEADER_BYTES + LOG_MAXIMUM_FIELDS * LOG_FIELD_BYTES + MAX_LINE_BYTES) as u64;
const MAX_WIRE_BYTES: usize = LOG_HEADER_BYTES + LOG_FIELD_BYTES + MAX_LINE_BYTES;

const _: () = {
    assert!(CONTRACT_WIRE_SIZE == 800);
};

const fn contract_words() -> [u64; 3] {
    let w0 = LOG_RECORD_SCHEMA;
    let w1 = CONTRACT_WIRE_SIZE | (1u64 << 32) | (1u64 << 48);
    let w2 = 1u64 | (3u64 << 8) | ((RING_PAGES as u64) << 16) | (1u64 << 24) | (1u64 << 40);
    [w0, w1, w2]
}

const SEVERITY_DEBUG: u8 = 1;
const FIELD_TRUTH: u8 = 4;
const KIND_DATA: u8 = 0;
const KIND_PAD: u8 = 1;
const HEADER_BYTES: usize = 4;
const FLUSH_WAIT_MS: u64 = 200;

#[derive(Clone, Copy, PartialEq, Eq)]
enum ChannelState {
    Unopened,
    Open,
    Refused,
}

struct LineFramer {
    buf: [u8; MAX_LINE_BYTES],
    len: usize,
}

impl LineFramer {
    const fn new() -> Self {
        Self {
            buf: [0; MAX_LINE_BYTES],
            len: 0,
        }
    }

    fn feed(&mut self, b: u8) -> bool {
        if b == b'\n' {
            return true;
        }
        if b == b'\r' {
            return false;
        }
        let ch = if (b < b' ' && b != b'\t') || b == 0x7F {
            b'?'
        } else {
            b
        };
        self.buf[self.len] = ch;
        self.len += 1;
        self.len == MAX_LINE_BYTES
    }

    fn clear(&mut self) {
        self.len = 0;
    }
}

fn valid_utf8_text(bytes: &[u8]) -> bool {
    let mut rem = 0usize;
    let mut low = 0x80u8;
    let mut high = 0xBFu8;
    for &b in bytes {
        if rem != 0 {
            if b < low || b > high {
                return false;
            }
            rem -= 1;
            low = 0x80;
            high = 0xBF;
        } else if (0x20..=0x7E).contains(&b) || b == 9 {
            // printable ASCII or TAB
        } else if (0xC2..=0xDF).contains(&b) {
            rem = 1;
        } else if (0xE0..=0xEF).contains(&b) {
            rem = 2;
            if b == 0xE0 {
                low = 0xA0;
            }
            if b == 0xED {
                high = 0x9F;
            }
        } else if (0xF0..=0xF4).contains(&b) {
            rem = 3;
            if b == 0xF0 {
                low = 0x90;
            }
            if b == 0xF4 {
                high = 0x8F;
            }
        } else {
            return false;
        }
    }
    rem == 0
}

fn sanitize_plain(bytes: &mut [u8]) {
    if !valid_utf8_text(bytes) {
        for b in bytes.iter_mut() {
            if *b > 127 || (*b < b' ' && *b != b'\t') || *b == 0x7F {
                *b = b'?';
            }
        }
    }
}

struct Publisher {
    state: ChannelState,
    endpoint: Option<Endpoint>,
    channel_id: u64,
    _own_mem: Option<MemoryObject>,
    _peer_mem: Option<MemoryObject>,
    peer_waker: Option<NotificationWaker>,
    region_base: usize,
    peer_base: usize,
    produced: u32,
    fill: usize,
    framer: LineFramer,
    losses: u64,
}

impl Publisher {
    const fn new() -> Self {
        Self {
            state: ChannelState::Unopened,
            endpoint: None,
            channel_id: 0,
            _own_mem: None,
            _peer_mem: None,
            peer_waker: None,
            region_base: 0,
            peer_base: 0,
            produced: 0,
            fill: 0,
            framer: LineFramer::new(),
            losses: 0,
        }
    }

    fn read_region_word(&self, offset: usize) -> u64 {
        // SAFETY: `region_base` maps `REGION_PAGES * 4096` bytes while Open.
        unsafe { (*((self.region_base + offset) as *const AtomicU64)).load(Ordering::Relaxed) }
    }

    fn write_region_word(&self, offset: usize, value: u64, order: Ordering) {
        // SAFETY: `region_base` maps `REGION_PAGES * 4096` bytes while Open.
        unsafe { (*((self.region_base + offset) as *const AtomicU64)).store(value, order) };
    }

    fn read_peer_word(&self, offset: usize, order: Ordering) -> u64 {
        // SAFETY: `peer_base` maps 4096 readable bytes while Open.
        unsafe { (*((self.peer_base + offset) as *const AtomicU64)).load(order) }
    }

    fn open_with(&mut self, endpoint: Endpoint, self_proc: Process) -> bool {
        self.state = ChannelState::Refused;
        let Ok(own_mem) = MemoryObject::create(&self_proc, REGION_PAGES, true, true) else {
            return false;
        };
        let Ok(region_ptr) = own_mem.map(true) else {
            return false;
        };
        self.region_base = region_ptr.as_ptr() as usize;
        self.write_region_word(ELEMENT_OFFSET, LOG_RECORD_SCHEMA & 0xFFFF, Ordering::Relaxed);

        let [w0, w1, w2] = contract_words();

        let req = crate::Message::new(OP_OPEN_PRODUCING, 4, [w0, w1, w2, 0]);
        let sent = [SentHandle::copy_memory(&own_mem, RIGHT_READ)];
        let Ok((reply, mut rec)) = endpoint.call_with(req, &sent, 2) else {
            self.region_base = 0;
            return false;
        };

        if !rec.sent_taken
            || reply.tag.label != REPLY_OK
            || (reply.words[2] != 0 && reply.words[2] != RING_PAGES as u64)
        {
            self.region_base = 0;
            return false;
        }

        let (peer_waker, peer_mem) = if rec.count() >= 2 {
            (rec.take_waker(0), rec.take_memory(1))
        } else if rec.count() == 1 {
            (None, rec.take_memory(0))
        } else {
            self.region_base = 0;
            return false;
        };

        let Some(peer_mem) = peer_mem else {
            self.region_base = 0;
            return false;
        };
        let Ok(peer_ptr) = peer_mem.map(false) else {
            self.region_base = 0;
            return false;
        };

        self.endpoint = Some(endpoint);
        self.channel_id = reply.words[0];
        self._own_mem = Some(own_mem);
        self._peer_mem = Some(peer_mem);
        self.peer_waker = peer_waker;
        self.peer_base = peer_ptr.as_ptr() as usize;
        self.state = ChannelState::Open;
        true
    }

    #[cfg(feature = "start-symbols")]
    fn ensure_open_from_start(&mut self) -> bool {
        if self.state == ChannelState::Open {
            return true;
        }
        if self.state == ChannelState::Refused {
            return false;
        }
        let Some(table) = Table::from_start() else {
            self.state = ChannelState::Refused;
            return false;
        };
        let Some(ep) = table.endpoint("logstore") else {
            self.state = ChannelState::Refused;
            return false;
        };
        let Some(proc_h) = table.self_process() else {
            self.state = ChannelState::Refused;
            return false;
        };
        self.open_with(ep, proc_h)
    }

    fn minimum_severity(&self) -> u8 {
        if self.state != ChannelState::Open {
            return 0;
        }
        let v = self.read_peer_word(MINIMUM_WORD_OFFSET, Ordering::Relaxed);
        if v <= 5 { v as u8 } else { 0 }
    }

    fn kick(&self) {
        if let Some(waker) = &self.peer_waker {
            let _ = waker.wake(false);
        } else if let Some(ep) = &self.endpoint {
            let msg = crate::Message::new(OP_KICK, 1, [self.channel_id, 0, 0, 0]);
            let _ = ep.send(msg, 0);
        }
    }

    fn put_console_record(&mut self, text: &mut [u8]) {
        if text.is_empty() || text.len() > MAX_LINE_BYTES {
            return;
        }
        if SEVERITY_DEBUG < self.minimum_severity() {
            return;
        }
        sanitize_plain(text);

        let mut wire = [0u8; MAX_WIRE_BYTES];
        wire[0..4].copy_from_slice(b"CLOG");
        wire[4] = 2; // Field_Format (version 2)
        wire[5] = SEVERITY_DEBUG;
        wire[6] = 0; // Unspecified clock
        wire[7] = 0; // flags
        let len_u16 = text.len() as u16;
        wire[8..10].copy_from_slice(&len_u16.to_le_bytes());
        wire[10] = 1; // 1 field ("console")
        // Field 0 at offset 32..64
        wire[32..39].copy_from_slice(b"console");
        wire[32 + 16] = FIELD_TRUTH;
        wire[32 + 24..32 + 32].copy_from_slice(&1u64.to_le_bytes());
        let used = 64 + text.len();
        wire[64..used].copy_from_slice(text);

        let consumed = (self.read_peer_word(CONSUMED_OFFSET, Ordering::Acquire) & 0xFFFF_FFFF) as u32;
        let old_consumed = self.produced.wrapping_sub(self.fill as u32);
        let freed = consumed.wrapping_sub(old_consumed) as usize;
        if freed <= self.fill {
            self.fill -= freed;
        }

        let needed = HEADER_BYTES + ((used + 3) & !3);
        if needed > RING_BYTES {
            self.losses = self.losses.saturating_add(1);
            return;
        }

        let first = (self.produced as usize) & (RING_BYTES - 1);
        let space = RING_BYTES - self.fill;
        let first_len = space.min(RING_BYTES - first);
        let second_len = space - first_len;

        let (tail, start) = if first_len >= needed {
            (0usize, first)
        } else if first_len + second_len == space
            && first_len == RING_BYTES - first
            && second_len >= needed
            && first_len >= HEADER_BYTES
        {
            (first_len, 0usize)
        } else {
            let shed = self.read_region_word(SHED_OFFSET);
            self.write_region_word(SHED_OFFSET, shed.saturating_add(1), Ordering::Relaxed);
            self.losses = self.losses.saturating_add(1);
            return;
        };

        // SAFETY: `region_base + CONTROL_BYTES` maps `RING_BYTES` writable bytes.
        let ring = unsafe {
            core::slice::from_raw_parts_mut(
                NonNull::new_unchecked((self.region_base + CONTROL_BYTES) as *mut u8).as_ptr(),
                RING_BYTES,
            )
        };

        if tail > 0 {
            let pad_len = (tail - HEADER_BYTES) as u16;
            ring[first] = (pad_len & 0xFF) as u8;
            ring[first + 1] = (pad_len >> 8) as u8;
            ring[first + 2] = KIND_PAD;
            ring[first + 3] = 0;
        }

        let data_len = used as u16;
        ring[start] = (data_len & 0xFF) as u8;
        ring[start + 1] = (data_len >> 8) as u8;
        ring[start + 2] = KIND_DATA;
        ring[start + 3] = 0;
        ring[start + HEADER_BYTES..start + HEADER_BYTES + used].copy_from_slice(&wire[..used]);

        self.produced = self.produced.wrapping_add((tail + needed) as u32);
        self.fill += tail + needed;

        self.write_region_word(PRODUCED_OFFSET, u64::from(self.produced), Ordering::Release);
        fence(Ordering::SeqCst);
        if self.read_peer_word(CONSUMER_WAITING_OFFSET, Ordering::Acquire) != 0 {
            self.kick();
        }
    }

    fn flush_line(&mut self) {
        if self.framer.len == 0 {
            return;
        }
        #[cfg(feature = "start-symbols")]
        let open = self.ensure_open_from_start();
        #[cfg(not(feature = "start-symbols"))]
        let open = self.state == ChannelState::Open;

        if open {
            let len = self.framer.len;
            let mut tmp = [0u8; MAX_LINE_BYTES];
            tmp[..len].copy_from_slice(&self.framer.buf[..len]);
            self.put_console_record(&mut tmp[..len]);
        } else {
            self.losses = self.losses.saturating_add(1);
        }
        self.framer.clear();
    }

    fn write_bytes(&mut self, bytes: &[u8]) {
        for &b in bytes {
            if self.framer.feed(b) {
                self.flush_line();
            }
        }
    }

    fn flush_ring(&mut self) {
        if self.framer.len > 0 {
            self.flush_line();
        }
        if self.state != ChannelState::Open {
            return;
        }
        for waited in 0..FLUSH_WAIT_MS {
            let consumed = (self.read_peer_word(CONSUMED_OFFSET, Ordering::Acquire) & 0xFFFF_FFFF) as u32;
            if consumed == self.produced {
                return;
            }
            if waited == 0 {
                self.kick();
            }
            let deadline_us = monotonic_ms().saturating_add(1).saturating_mul(1_000);
            wait_timer_until_us(deadline_us);
        }
    }
}

static GUARD: RawMutex = RawMutex::new();
static INSIDE: AtomicBool = AtomicBool::new(false);
static mut PUBLISHER: Publisher = Publisher::new();

fn with_publisher(f: impl FnOnce(&mut Publisher)) {
    if INSIDE.load(Ordering::Relaxed) {
        return;
    }
    GUARD.lock();
    INSIDE.store(true, Ordering::Relaxed);
    // SAFETY: Protected by `GUARD` and `INSIDE` reentrancy guard.
    #[allow(static_mut_refs)]
    unsafe {
        f(&mut PUBLISHER);
    }
    INSIDE.store(false, Ordering::Relaxed);
    // SAFETY: Lock is held by the current caller.
    unsafe { GUARD.unlock() };
}

/// Explicitly initialize the `logstore` ring from the startup table.
/// Returns `true` if the `logstore` channel is open.
#[cfg(feature = "start-symbols")]
pub fn ensure_open() -> bool {
    let mut ok = false;
    with_publisher(|p| {
        ok = p.ensure_open_from_start();
    });
    ok
}

/// Explicitly open the `logstore` ring using the given endpoint and process handle.
pub fn open_with(endpoint: Endpoint, self_proc: Process) -> bool {
    let mut ok = false;
    with_publisher(|p| {
        if p.state == ChannelState::Unopened {
            ok = p.open_with(endpoint, self_proc);
        } else {
            ok = p.state == ChannelState::Open;
        }
    });
    ok
}

/// Write bytes to the `logstore` publisher (line-framed into console log records).
pub fn write(bytes: &[u8]) {
    if bytes.is_empty() {
        return;
    }
    with_publisher(|p| p.write_bytes(bytes));
}

/// Flush any buffered line and wait briefly (`<= 200 ms`) for `logstore.svc`
/// to consume all published records.
pub fn flush() {
    with_publisher(|p| p.flush_ring());
}

/// Weak-hook implementations consumed by `moto-rt-cubit` when `feature = "logstore"`
/// is enabled (pure-Rust binaries linking zero `libc.a` / `libgnat-user.a`).
#[cfg(feature = "logstore")]
#[unsafe(no_mangle)]
pub extern "C" fn cubit_debug_write(ptr: *const u8, len: usize) {
    if ptr.is_null() || len == 0 {
        return;
    }
    // SAFETY: Caller passes valid slice `(ptr, len)` for the duration of the call.
    let bytes = unsafe { core::slice::from_raw_parts(ptr, len) };
    write(bytes);
}

#[cfg(feature = "logstore")]
#[unsafe(no_mangle)]
pub extern "C" fn cubit_debug_flush() {
    flush();
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn log_publish_contract_matches_ada_layout() {
        let [w0, w1, w2] = contract_words();
        assert_eq!(w0, 0x4C4F_4752_4543_0001);
        assert_eq!(w1, 0x0001_0001_0000_0320);
        assert_eq!(w2, 0x0000_0100_0110_0301);
    }
}
